;;;;;
;;;;; Building Phase - Purchasing Units and Planets
;;;;;
;;;;; The building phase is the third phase of each turn, where players spend credits to purchase
;;;;; military units, support units, and planets. Unlike expenses (which cost multiple resources),
;;;;; building only costs credits (though projections need to track other classes of resources).
;;;;;
;;;;; This phase uses htmx for dynamic validation, showing players in real-time whether they can
;;;;; afford their selected purchases before submitting, as well as making projections into the next
;;;;; turn, since purchases made in this phase affect income and expenses in the following phase.
;;;;;

;;;;; Logical Structure:
;;;;;
;;;;; 1)  building-page ← calculate-max-quantities, calculate-fit-quantities
;;;;;     └─ ui/phase-shell
;;;;;        ├─ biff/form
;;;;;        │  ├─ ui/phase-body
;;;;;        │  │  ├─ ui/flash-notice
;;;;;        │  │  ├─ ui/snapshot-section
;;;;;        │  │  ├─ ui/section-label "Projected Resources"
;;;;;        │  │  ├─ projection-grid
;;;;;        │  │  │  └─ projection-card  (×3: Credits, Food, Fuel)
;;;;;        │  │  │     └─ projection-row  (per resource value)
;;;;;        │  │  ├─ ui/section-label "Build Orders"
;;;;;        │  │  ├─ build-table
;;;;;        │  │  │  └─ build-row  (per purchase-rows)
;;;;;        │  │  ├─ ui/section-label "Impact"
;;;;;        │  │  └─ build-credits-row
;;;;;        │  └─ ui/phase-warning
;;;;;        └─ ui/phase-action-bar
;;;;;           ├─ ui/action-bar-link "Pause"
;;;;;           └─ ui/submit-button "Continue to Action"
;;;;;
;;;;; 2)  calculate-building-oob ← parse-purchase-quantities, calculate-purchase-cost,
;;;;;                               calculate-resources-after-purchases, valid-purchase?,
;;;;;                               calculate-max-quantities, calculate-fit-quantities  (HTMX OOB handler)
;;;;;
;;;;; 3)  apply-building ← parse-purchase-quantities, calculate-purchase-cost,
;;;;;                       calculate-resources-after-purchases, valid-purchase?

(ns com.star-empire-elite.pages.app.building
  (:require [clojure.string :as str]
            [com.biffweb :as biff]
            [com.star-empire-elite.ui :as ui]
            [com.star-empire-elite.utils :as utils]
            [com.star-empire-elite.pages.app.expenses :as expenses]))


;;;;
;;;; Calculations
;;;;

(def purchase-rows
  [{:group "Ground Forces"
    :label "Soldiers"         :abbrev "Soldiers"
    :qty-key :soldiers        :cost-key :game/soldier-cost}
   {:group "Ground Forces"
    :label "Transports"       :abbrev "Transport"
    :qty-key :transports      :cost-key :game/transport-cost
    :fit-tooltip "Buy transport shortfall to carry all soldiers"}
   {:group "Ground Forces"
    :label "Generals"         :abbrev "Generals"
    :qty-key :generals        :cost-key :game/general-cost
    :fit-tooltip "Buy general shortfall to command all soldiers"}
   {:group "Ground Forces"
    :label "Agents"           :abbrev "Agents"
    :qty-key :agents          :cost-key :game/agent-cost}
   {:group "Space Forces"
    :label "Fighters"         :abbrev "Fighters"
    :qty-key :fighters        :cost-key :game/fighter-cost}
   {:group "Space Forces"
    :label "Carriers"         :abbrev "Carriers"
    :qty-key :carriers        :cost-key :game/carrier-cost
    :fit-tooltip "Buy carrier shortfall to carry all fighters"}
   {:group "Space Forces"
    :label "Admirals"         :abbrev "Admirals"
    :qty-key :admirals        :cost-key :game/admiral-cost
    :fit-tooltip "Buy admiral shortfall to command all fighters"}
   {:group "Space Forces"
    :label "Defence Stations" :abbrev "Def Stns"
    :qty-key :stations        :cost-key :game/station-cost}
   {:group "Space Forces"
    :label "Command Ships"    :abbrev "Cmd Ships"
    :qty-key :cmd-ships       :cost-key :game/cmd-ship-cost}
   {:group "Planets"
    :label "Ore Planets"      :abbrev "Ore Plts"
    :qty-key :ore-planets     :cost-key :game/ore-planet-cost
    :holdings-key :player/ore-planets}
   {:group "Planets"
    :label "Energy Planets"   :abbrev "Erg Plts"
    :qty-key :erg-planets     :cost-key :game/erg-planet-cost
    :holdings-key :player/erg-planets}
   {:group "Planets"
    :label "Military Planets" :abbrev "Mil Plts"
    :qty-key :mil-planets     :cost-key :game/mil-planet-cost
    :holdings-key :player/mil-planets}])

(def building-hx-include
  (str/join ","
            (for [row purchase-rows]
              (str "[name='" (name (:qty-key row)) "']"))))

;;; Planet Cost Ramp
;;; Flat (ore/erg/mil) unit costs apply to every purchase row except the three planet types,
;;; which instead charge more per planet as the player's own holdings of that type climb toward
;;; a per-game threshold (x) and beyond — see constants.clj's Planet Cost Ramp comment for why.
;;; The functions below are grouped here, right before their one caller (total-cost), so the
;;; row-cost dispatch and everything built on it stay next to each other for easier reading.

(defn- planet-ramp-bounds
  "Resolve this game's [x y] planet-cost-ramp thresholds. Guards against a misconfigured
  y <= x (which would make the ramp's slope undefined — division by zero) by widening y to
  x + 1.

  [game game-map] -> [x long, y long]"
  [game]
  (let [x (:game/planet-cost-ramp-min game)
        y (:game/planet-cost-ramp-max game)]
    [x (max y (inc x))]))

(defn- planet-cost
  "Total cost to buy `quantity` more of a planet type, given the player's current `holdings` of
  that type and the [x y] ramp bounds. Below x, each unit costs base-cost (1x). From x to y,
  cost rises linearly to 2x base-cost. Beyond y it keeps rising at the same slope — there is no
  cap, so a large enough purchase keeps getting proportionally more expensive.

  Splits the batch into units priced at 1x (while holdings stay below x) and units priced along
  the ramp, then sums the ramp portion via the arithmetic-series closed form instead of a
  per-unit loop — this stays fast even for a purchase of trillions of units.

  Uses auto-promoting arithmetic (+' *') for the ramp-count^2 term in that closed form: it
  overflows Long/MAX_VALUE well before quantity reaches realistic purchase sizes, so a plain +/*
  here would throw instead of giving a silently wrong answer (Clojure's default operators are
  checked — see utils.clj). The final result is clamped to utils/max-resource-amount (no real
  credits balance exceeds that anyway) before returning, so every caller always gets back an
  ordinary long and never has to handle a bignum itself. Note that clamping alone isn't enough:
  once +'/*' promotes to a BigInt, it STAYS a BigInt even after later arithmetic brings the value
  back down below the clamp — (min bigint-in-range long) just returns the BigInt unchanged — so
  each return path also wraps in `long` to coerce back down.

  [base-cost long, holdings long, quantity long, x long, y long] -> long"
  [base-cost holdings quantity x y]
  (if (<= quantity 0)
    0
    (let [flat-count (max 0 (min quantity (- x holdings)))
          ramp-count (- quantity flat-count)
          flat-cost  (*' flat-count base-cost)]
      (if (zero? ramp-count)
        (long (min flat-cost utils/max-resource-amount))
        (let [ramp-start (max holdings x)
              a          (- ramp-start x)             ; ramp offset of the first ramp unit
              span       (- y x)
              ;; sum_{k=0}^{ramp-count-1} (a+k) = ramp-count*a + ramp-count*(ramp-count-1)/2
              offset-sum (+' (*' ramp-count a)
                              (quot (*' ramp-count (dec ramp-count)) 2))
              numerator  (*' base-cost offset-sum)
              ;; Exact rational extra cost = base-cost * offset-sum / span; round half-up.
              extra      (quot (+' numerator (quot span 2)) span)
              ramp-cost  (+' (*' ramp-count base-cost) extra)
              total      (+' flat-cost ramp-cost)]
          (long (min total utils/max-resource-amount)))))))

(defn- max-affordable-quantity
  "Largest quantity q such that (planet-cost base-cost holdings q x y) <= budget, found by
  binary search rather than inverting the ramp's quadratic directly — avoids solving via
  floating-point sqrt, which would risk the same class of precision bug this codebase has
  already hit elsewhere at large magnitudes. planet-cost is non-decreasing in q (every
  additional unit costs at least as much as the one before), so the search is valid.

  [base-cost long, holdings long, budget long, x long, y long] -> long"
  [base-cost holdings budget x y]
  (if (neg? budget)
    0
    (loop [lo 0 hi utils/max-unit-quantity]
      (if (>= lo hi)
        lo
        (let [mid (+ lo (quot (+ (- hi lo) 1) 2))]
          (if (<= (planet-cost base-cost holdings mid x y) budget)
            (recur mid hi)
            (recur lo (dec mid))))))))

(defn- row-cost
  "Cost to buy `quantity` more of a single purchase row. Rows with a :holdings-key (the three
  planet types) price progressively via planet-cost, using the player's current holdings of
  that type; every other row keeps the flat quantity × cost-per-unit price.

  [row purchase-row, player player-map, game game-map, quantity long] -> long"
  [row player game quantity]
  (if-let [holdings-key (:holdings-key row)]
    (let [[x y] (planet-ramp-bounds game)]
      (planet-cost (get game (:cost-key row)) (get player holdings-key 0) quantity x y))
    (* quantity (get game (:cost-key row)))))

(defn- total-cost
  "Sum of row-cost across all purchasable items (flat for units, progressive for planets).

  [player player-map, quantities purchase-quantities, game game-map] -> int"
  [player quantities game]
  (reduce + (for [row purchase-rows]
              (row-cost row player game (get quantities (:qty-key row))))))

(defn calculate-purchase-cost
  "Calculate total credits needed for all purchases based on game constants.

  [player player-map, quantities purchase-quantities, game game-map] -> {:total-cost int}"
  [player quantities game]
  {:total-cost (total-cost player quantities game)})

(defn calculate-max-quantities
  "Calculate the maximum total quantity of each item that can be selected.

  For each item, the max is computed after accounting for credits committed
  to all other items, but not the current item's own selected quantity. This
  keeps an item's max stable when the player enters that item's current max,
  while still reducing it when other purchases consume credits.

  [player player-map, quantities purchase-quantities, game game-map] -> {:soldiers int, :transports int, ...}"
  [player quantities game]
  (let [credits (:player/credits player)
        selected-total-cost (total-cost player quantities game)]
    (into {}
          (for [row purchase-rows
                :let [qty-key            (:qty-key row)
                      holdings-key       (:holdings-key row)
                      cost-per-unit      (get game (:cost-key row))
                      current-cost       (row-cost row player game (get quantities qty-key 0))
                      other-cost         (- selected-total-cost current-cost)
                      remaining-for-this (- credits other-cost)
                      max-qty            (if holdings-key
                                           (let [[x y] (planet-ramp-bounds game)]
                                             (max-affordable-quantity
                                              cost-per-unit (get player holdings-key 0)
                                              remaining-for-this x y))
                                           (max 0 (quot remaining-for-this cost-per-unit)))]]
            [qty-key max-qty]))))

(defn calculate-fit-quantities
  "Calculate the clamped 'fit' quantity for each capacity unit: the number of
   additional units needed so that all soldiers/fighters (current + pending
   purchases) are carried and commanded, limited by what the player can afford.

   fit = clamp(ceil(projected-covered-units / capacity) - owned-capacity-units,
               0, max-qty)

   Notes on the formula:
   - projected-covered-units includes the player's CURRENT soldiers/fighters PLUS
     whatever quantity is pending in this form's soldiers/fighters input, so the
     natural workflow ('max soldiers, then fit transports') gives a live answer.
   - We subtract only OWNED capacity units, not pending ones, because the button
     REPLACES the input value rather than adding to it (same semantics as max).
   - max-qty comes from calculate-max-quantities, which already accounts for
     credits committed to all OTHER rows but not this row's own input — exactly
     right for a replace-style button.

   [player player-map, quantities purchase-quantities, max-quantities map, game game-map]
   -> {:transports int, :generals int, :carriers int, :admirals int}"
  [player quantities max-quantities game]
  (let [soldiers-per-transport (:game/soldiers-per-transport game)
        soldiers-per-general   (:game/soldiers-per-general   game)
        fighters-per-carrier   (:game/fighters-per-carrier   game)
        fighters-per-admiral   (:game/fighters-per-admiral   game)
        proj-soldiers (+ (:player/soldiers player) (get quantities :soldiers 0))
        proj-fighters (+ (:player/fighters player) (get quantities :fighters 0))
        ;; Integer ceiling division: (ceil a/b) = (a + b - 1) / b using integer division.
        ;; Plain (quot soldiers capacity) would under-buy: e.g. 101 soldiers needs 2 transports
        ;; (capacity 100), but quot gives 1 — leaving 1 soldier uncarried. Ceiling ensures full coverage.
        ceil-div      (fn [n d] (if (zero? n) 0 (quot (+ n d -1) d)))
        ;; Clamp: never buy a negative quantity, never exceed what credits allow.
        clamp         (fn [v max-v] (max 0 (min v max-v)))]
    {:transports (clamp (- (ceil-div proj-soldiers soldiers-per-transport)
                           (:player/transports player))
                        (get max-quantities :transports 0))
     :generals   (clamp (- (ceil-div proj-soldiers soldiers-per-general)
                           (:player/generals player))
                        (get max-quantities :generals 0))
     :carriers   (clamp (- (ceil-div proj-fighters fighters-per-carrier)
                           (:player/carriers player))
                        (get max-quantities :carriers 0))
     :admirals   (clamp (- (ceil-div proj-fighters fighters-per-admiral)
                           (:player/admirals player))
                        (get max-quantities :admirals 0))}))

(defn calculate-resources-after-purchases
  "Calculate player resources after executing purchases.

  [player player-map, quantities purchase-quantities, cost-info {:total-cost int}] -> {:credits int, :soldiers int, ...}"
  [player quantities cost-info]
  (reduce (fn [m row]
            (update m (:qty-key row) + (get quantities (:qty-key row) 0)))
          (update (utils/player-snapshot player) :credits - (:total-cost cost-info))
          purchase-rows))

(defn valid-purchase?
  "Returns true if player has enough credits for all purchases.

  [resources-after snapshot-map] -> boolean"
  [resources-after]
  (>= (:credits resources-after) 0))

(defn projected-unit-counts
  "Player's unit counts after proposed purchases and new mil-planet production, keyed by the
  :player/... keys expenses/unit-upkeep-rates expects. Shared by projection-grid and its HTMX
  OOB handler so both compute military-food/military-fuel via expenses/unit-upkeep instead of
  each re-deriving which units pay what.

  [player player-map, quantities purchase-quantities,
   mil-output {:soldiers int, :fighters int, :stations int}] -> {:player/soldiers int, ...}"
  [player quantities mil-output]
  {:player/soldiers   (+ (:player/soldiers   player) (:soldiers   quantities 0) (:soldiers mil-output))
   :player/fighters   (+ (:player/fighters   player) (:fighters   quantities 0) (:fighters mil-output))
   :player/stations   (+ (:player/stations   player) (:stations   quantities 0) (:stations mil-output))
   :player/agents     (+ (:player/agents     player) (:agents     quantities 0))
   :player/generals   (+ (:player/generals   player) (:generals   quantities 0))
   :player/admirals   (+ (:player/admirals   player) (:admirals   quantities 0))
   :player/transports (+ (:player/transports player) (:transports quantities 0))
   :player/carriers   (+ (:player/carriers   player) (:carriers   quantities 0))
   :player/cmd-ships  (+ (:player/cmd-ships  player) (:cmd-ships  quantities 0))})


;;;;
;;;; UI Components
;;;; - Projections Data
;;;; - Build Table
;;;; - Credit Impact
;;;;

;;;
;;; The Projection Grid shows next-turn resource projections for Credits, Food, and Fuel, each in a
;;; card.  Each card has a signed total aside and pill rows showing Current, Planets, Military, and
;;; a fourth source (Taxes or Population).  Dynamic rows update via HTMX OOB as the player adjusts
;;; purchase inputs.
;;;
;;; Projection Grid:
;;; - projection-row:  one pill for a projection value, with optional OOB id
;;; - projection-card: one card with title, signed total aside, and projection rows
;;; - projection-grid: three cards (Credits, Food, Fuel) in a 3-column grid
;;;

(defn- projection-row
  "Render one projection pill row for a resource value.
  All rows display regardless of value. Supports optional :id for HTMX OOB targeting.

  [label str, amount int, & [{:keys [id]}]] -> hiccup"
  [label amount & [{:keys [id]}]]
  (ui/info-pill {:key label :label label :value amount :signed? true :id id}))

(defn- projection-card
  "Render one projection card with title, signed total aside, and projection rows.
  Supports optional total-id for HTMX OOB targeting of the aside.

  [title str, total int, total-id str-or-nil, & body hiccup] -> hiccup"
  [title total total-id & body]
  [:div
   {:class "flex flex-col gap-1 py-1.5 px-2 border border-game-border rounded-game bg-game-card"}
   [:div.flex.justify-between.items-baseline
    [:span.text-base.font-bold.text-green-400 title]
    [:span.font-bold
     (cond-> {:class (str "text-[14px] " (if (neg? total) "text-amber-400" "text-green-400"))
              :style {:text-shadow "0 0 10px rgba(61,220,132,0.25)"}}
       total-id (assoc :id total-id))
     (ui/format-signed-number total)]]
   [:div {:class "flex flex-col gap-0.5"}
    body]])

(defn- projection-grid
  "Render the projection grid: three cards (Credits, Food, Fuel) in a 3-column grid, each showing
  next-turn projections accounting for proposed purchases. Credits 'Current' row reflects credits
  after the proposed build cost is deducted.

  [player player-map, game game-map, quantities purchase-quantities] -> hiccup"
  [player game quantities]
  (let [required          (expenses/calculate-expenses player game)
        ;; Planet counts including proposed purchases
        new-ore-planets   (+ (:player/ore-planets player) (:ore-planets quantities))
        new-erg-planets   (+ (:player/erg-planets player) (:erg-planets quantities))
        new-mil-planets   (+ (:player/mil-planets player) (:mil-planets quantities))
        new-total-planets (+ new-ore-planets new-erg-planets new-mil-planets)

        ;; Military counts including proposed purchases + new mil planet production
        mil-soldiers      (* new-mil-planets (:game/mil-planet-soldiers game))
        mil-fighters      (* new-mil-planets (:game/mil-planet-fighters game))
        mil-stations      (* new-mil-planets (:game/mil-planet-stations game))
        proj-soldiers     (+ (:player/soldiers player) (:soldiers quantities) mil-soldiers)
        proj-fighters     (+ (:player/fighters player) (:fighters quantities) mil-fighters)
        proj-stations     (+ (:player/stations player) (:stations quantities) mil-stations)
        proj-generals     (+ (:player/generals player) (:generals quantities))
        proj-admirals     (+ (:player/admirals player) (:admirals quantities))
        proj-counts       (projected-unit-counts player quantities
                            {:soldiers mil-soldiers :fighters mil-fighters :stations mil-stations})

        ;; Credits
        credits-current   (- (:player/credits player)
                             (:total-cost (calculate-purchase-cost player quantities game)))
        planets-cr        (- (* new-ore-planets (:game/ore-planet-credits game))
                             (* new-total-planets (:game/planet-upkeep-credits game)))
        military-cr       (- (+ (* proj-soldiers (:game/soldier-upkeep-credits game))
                                (* proj-fighters (:game/fighter-upkeep-credits game))
                                (* proj-stations (:game/station-upkeep-credits game))
                                (* proj-generals (:game/general-upkeep-credits game))
                                (* proj-admirals (:game/admiral-upkeep-credits game))
                                (* (:player/transports proj-counts) (:game/transport-upkeep-credits game))
                                (* (:player/carriers   proj-counts) (:game/carrier-upkeep-credits   game))
                                (* (:player/cmd-ships  proj-counts) (:game/cmd-ship-upkeep-credits  game))
                                (* (:player/agents     proj-counts) (:game/agent-upkeep-credits     game))))
        tax-cr            (* (:player/population player) (:game/population-tax-credits game))
        credits-total     (+ credits-current planets-cr military-cr tax-cr)

        ;; Food
        food-current      (:player/food player)
        planets-food      (- (* new-erg-planets (:game/erg-planet-food game))
                             (* new-total-planets (:game/planet-upkeep-food game)))
        military-food     (- (expenses/unit-upkeep proj-counts game :food-key))
        pop-food          (- (:population-food required))
        food-total        (+ food-current planets-food military-food pop-food)

        ;; Fuel
        fuel-current      (:player/fuel player)
        planets-fuel      (* new-erg-planets (:game/erg-planet-fuel game))
        military-fuel     (- (expenses/unit-upkeep proj-counts game :fuel-key))
        pop-fuel          (- (:population-fuel required))
        fuel-total        (+ fuel-current planets-fuel military-fuel pop-fuel)]

    [:div {:class "grid grid-cols-3 gap-2"}
     (projection-card "Credits" credits-total "projection-credits-total"
                      (projection-row "Current"  credits-current {:id "credits-pill-current"})
                      (projection-row "Planets"  planets-cr      {:id "credits-pill-planets"})
                      (projection-row "Military" military-cr     {:id "credits-pill-military"})
                      (projection-row "Taxes"    tax-cr))
     (projection-card "Food" food-total "projection-food-total"
                      (projection-row "Current"    food-current)
                      (projection-row "Planets"    planets-food  {:id "food-pill-planets"})
                      (projection-row "Military"   military-food {:id "food-pill-military"})
                      (projection-row "Population" pop-food))
     (projection-card "Fuel" fuel-total "projection-fuel-total"
                      (projection-row "Current"    fuel-current)
                      (projection-row "Planets"    planets-fuel  {:id "fuel-pill-planets"})
                      (projection-row "Military"   military-fuel {:id "fuel-pill-military"})
                      (projection-row "Population" pop-fuel))]))

;;;
;;; The Build Table shows purchasable units and planets with per-unit cost, max affordable quantity,
;;; a numeric input, and line cost.  A "max" button beside each input fills in the maximum affordable
;;; quantity.  Capacity rows (transports, generals, carriers, admirals) also carry a hidden fit-qty
;;; span that the Phase 3 "fit" button reads.
;;;
;;; Build Table:
;;; - build-row:   one row for a single purchasable item
;;; - build-table: full table with header and all purchase rows
;;;

(defn- build-row
  "Render one purchase row with item name, unit cost, max affordable, build input, and line cost.
  For capacity rows (those with a :fit-tooltip in their spec), also renders a hidden span carrying
  the fit quantity so the fit button can read it without a round-trip.

  The 'Each' column for planet rows shows the marginal cost of the NEXT unit at the player's
  current holdings (row-cost with quantity 1) — correct regardless of batch size, per
  planet-cost's docstring. The line-cost column is the true integrated cost of purchase-qty
  units, not cost-per-unit × purchase-qty, since that product would misrepresent a batch that
  spans the ramp.

  [row map, purchase-qty int, max-qty int, fit-qty int-or-nil, game game-map, player player-map] -> hiccup"
  [row purchase-qty max-qty fit-qty game player]
  (let [player-id     (:xt/id player)
        cost-per-unit (row-cost row player game 1)
        item-cost     (row-cost row player game purchase-qty)
        cost-id       (str "cost-" (name (:qty-key row)))
        max-qty-id    (str "max-qty-" (name (:qty-key row)))
        can-afford?   (not (neg? max-qty))]
    [:div.building-purchase-grid
     {:class "items-center gap-2 py-1 px-3 border-b border-game-divider bg-game-row"}

     ;; Item name: abbreviated on mobile, full on desktop
     [:div.text-base.font-bold.text-green-400
      [:span.lg:hidden (:abbrev row)]
      [:span.hidden.lg:inline (:label row)]]

     ;; Each (cost per unit)
     [:div.text-base.text-right.text-game-green-muted
      (ui/format-number cost-per-unit)]

     ;; Max affordable
     [:div.text-base.text-right
      {:class (if can-afford? "text-game-green-soft" "text-game-green-dark")}
      [:span {:id max-qty-id
              :data-value (str (if (neg? max-qty) 0 max-qty))}
       (ui/format-number (if (neg? max-qty) 0 max-qty))]]

     ;; Build input + max button. relative so the fit button (absolute) anchors to this group.
     [:div.flex.items-center.justify-center.min-w-0
      [:div.flex.items-center.gap-1.translate-x-4.min-w-0.relative
       [:div.min-w-0
        {:class "w-[min(120px,100%)]"}
        (ui/numeric-input (name (:qty-key row)) purchase-qty player-id
                          "/calculate-building" building-hx-include
                          {:input-class "text-xs lg:text-sm text-right min-w-0"
                           :input-style {:color "#7ab88a"
                                         :border-color "#2d6644"
                                         :padding-top "1px"
                                         :padding-bottom "1px"}})]
       [:button.text-xs.shrink-0.border.border-game-green-border.bg-transparent.text-game-green-muted.py-px.px-1.rounded-sm.cursor-pointer.whitespace-nowrap
        {:type "button"
         :onclick (str "var s=document.getElementById('" max-qty-id "');"
                       "var i=document.querySelector('[name=\"" (name (:qty-key row)) "\"]');"
                       "if(s&&i){i.value=s.dataset.value||'0';"
                                 "i.dispatchEvent(new Event('input',{bubbles:true}));}")}
        "max"]
       ;; fit button (capacity rows only) — hangs off the right of the input+max group.
       ;; Reads the pre-calculated fit value from the hidden #fit-qty-<key> span.
       (when (some? fit-qty)
         (let [fit-qty-id (str "fit-qty-" (name (:qty-key row)))]
           [:button
            {:type "button"
             :title (:fit-tooltip row)
             :onclick (str "var s=document.getElementById('" fit-qty-id "');"
                           "var i=document.querySelector('[name=\"" (name (:qty-key row)) "\"]');"
                           "if(s&&i){i.value=s.dataset.value||'0';"
                                     "i.dispatchEvent(new Event('input',{bubbles:true}));}")
             :class "absolute top-1/2 -translate-y-1/2 left-[calc(100%+4px)] border border-game-green-border bg-transparent text-game-green-muted text-xs py-px px-1 rounded-sm cursor-pointer whitespace-nowrap"}
            "sf"         ; button label
           ]             ; closes [:button
         )               ; closes (let [fit-qty-id ...]
       )                 ; closes (when
      ]                  ; closes [:div.flex...relative  (inner flex)
     ]                   ; closes [:div.flex...justify-center  (outer flex)

     ;; Line cost
     [:div.text-base.text-right
      {:class (if (pos? item-cost) "text-green-400" "text-game-green-dark")}
      [:span {:id cost-id}
       (if (pos? item-cost)
         (ui/format-number item-cost)
         "—")]]

     ;; Hidden fit-qty span (capacity rows only — display:none, takes no grid space).
     ;; The fit button reads data-value from here; kept as the last grid child.
     (when (some? fit-qty)
       [:span.hidden {:id (str "fit-qty-" (name (:qty-key row)))
                      :data-value (str fit-qty)}])]))

(defn- build-table
  "Render the full build orders table with header and all purchase rows,
  grouped by :group with a subheading row at the top of each group.

  [player player-map, game game-map, quantities purchase-quantities,
   max-quantities map, fit-quantities map] -> hiccup"
  [player game quantities max-quantities fit-quantities]
  (let [groups (partition-by :group purchase-rows)]
    [:div.overflow-hidden.rounded-game.bg-game-surface
     {:class "border border-game-border"}
     (ui/purchase-table-header "Each" "Build" "Cost" {:action-btn-placeholder "max"})
     (for [group groups]
       (list
         (ui/table-group-header (:group (first group)))
         (for [row group
               :let [qty-key      (:qty-key row)
                     purchase-qty (get quantities qty-key 0)
                     max-qty      (get max-quantities qty-key 0)
                     ;; nil for rows without :fit-tooltip; non-nil triggers hidden span in build-row
                     fit-qty      (when (:fit-tooltip row)
                                    (get fit-quantities qty-key))]]
           (build-row row purchase-qty max-qty fit-qty game player))))]))

;;;
;;; Credit Impact shows the before/after effect of the build order on credits
;;; using ui/impact-row with a deduction bar.
;;;
;;; - build-credits-row: single credits impact row
;;;

(defn- build-credits-row
  "Render the credits row in the Credit Impact section using ui/impact-row.

  [player player-map, cost int] -> hiccup"
  [player cost]
  (ui/impact-row "Credits" (:player/credits player) (- (:player/credits player) cost)
                 "build" "glow-build-credits"))

;;;;
;;;; Actions
;;;;

(defn- parse-purchase-quantities
  "Parse all purchase quantity inputs from request params.

  [params ring-params] -> {:soldiers int, :transports int, ...}"
  [params]
  (into {} (for [row purchase-rows]
             [(:qty-key row) (utils/parse-numeric-input (get params (:qty-key row)) utils/max-unit-quantity)])))

(defn apply-building
  "Commit purchases to the database, advance to action phase, and redirect.
  If purchases are no longer affordable against current player state (e.g. credits lost to an
                                                                           incoming attack between page load and submit), redirects back to the building page without writing.

  [ctx ring-ctx] -> ring-response (303 redirect to action or building)"
  [{:keys [path-params params biff/db session] :as ctx}]
  (utils/with-player-and-game [player game player-id] ctx
    (if-let [redirect (utils/validate-phase player 3 player-id)]
      redirect
      (let [quantities      (parse-purchase-quantities params)
            cost-info       (calculate-purchase-cost player quantities game)
            resources-after (calculate-resources-after-purchases player quantities cost-info)]
        (if-not (valid-purchase? resources-after)
          {:status  303
           :headers {"location" (str "/app/game/" player-id "/building")}
           :session (utils/flash session :warn
                                 "Submission rejected due to a change in your empire (enemy attack or espionage). Please review and resubmit.")}
          (do
            (biff/submit-tx ctx
                            [{:db/doc-type :player
                              :db/op :update
                              :xt/id player-id
                              :player/credits      (:credits resources-after)
                              :player/soldiers     (:soldiers resources-after)
                              :player/transports   (:transports resources-after)
                              :player/generals     (:generals resources-after)
                              :player/fighters     (:fighters resources-after)
                              :player/carriers     (:carriers resources-after)
                              :player/admirals     (:admirals resources-after)
                              :player/stations     (:stations resources-after)
                              :player/cmd-ships    (:cmd-ships resources-after)
                              :player/agents       (:agents resources-after)
                              :player/ore-planets  (:ore-planets resources-after)
                              :player/erg-planets  (:erg-planets resources-after)
                              :player/mil-planets  (:mil-planets resources-after)
                              :player/current-phase 4
                              :player/score        (utils/calculate-score
                                                     game (merge player (utils/qualify-snapshot resources-after)))}])
            {:status 303
             :headers {"location" (str "/app/game/" player-id "/action")}}))))))

(defn calculate-building-oob
  "Provide HTMX out-of-band updates as user changes purchase inputs.
  Updates the max quantities, fit quantities, item costs, credit deduction bar,
  after-credits, and submit button.

  [ctx ring-ctx] -> hiccup (via biff/render)"
  [{:keys [path-params params biff/db] :as ctx}]
  (utils/with-player-and-game [player game player-id] ctx
    (let [quantities      (parse-purchase-quantities params)
          cost-info       (calculate-purchase-cost player quantities game)
          resources-after (calculate-resources-after-purchases player quantities cost-info)
          affordable?     (valid-purchase? resources-after)
          max-quantities  (calculate-max-quantities player quantities game)
          fit-quantities  (calculate-fit-quantities player quantities max-quantities game)
          total           (:total-cost cost-info)
          credits-after   (:credits resources-after)
          after-cls       (str "font-bold " (if (neg? credits-after) "text-red-400" "text-green-400"))
          item-costs      (into {} (for [row purchase-rows]
                                     [(:qty-key row) (row-cost row player game (get quantities (:qty-key row)))]))
          ;; Projection values (same computation as projection-grid)
          required          (expenses/calculate-expenses player game)
          new-ore-planets   (+ (:player/ore-planets player) (:ore-planets quantities))
          new-erg-planets   (+ (:player/erg-planets player) (:erg-planets quantities))
          new-mil-planets   (+ (:player/mil-planets player) (:mil-planets quantities))
          new-total-planets (+ new-ore-planets new-erg-planets new-mil-planets)
          mil-soldiers      (* new-mil-planets (:game/mil-planet-soldiers game))
          mil-fighters      (* new-mil-planets (:game/mil-planet-fighters game))
          mil-stations      (* new-mil-planets (:game/mil-planet-stations game))
          proj-soldiers     (+ (:player/soldiers player) (:soldiers quantities) mil-soldiers)
          proj-fighters     (+ (:player/fighters player) (:fighters quantities) mil-fighters)
          proj-stations     (+ (:player/stations player) (:stations quantities) mil-stations)
          proj-generals     (+ (:player/generals player) (:generals quantities))
          proj-admirals     (+ (:player/admirals player) (:admirals quantities))
          proj-counts       (projected-unit-counts player quantities
                              {:soldiers mil-soldiers :fighters mil-fighters :stations mil-stations})
          credits-current   (- (:player/credits player) total)
          planets-cr        (- (* new-ore-planets (:game/ore-planet-credits game))
                               (* new-total-planets (:game/planet-upkeep-credits game)))
          military-cr       (- (+ (* proj-soldiers (:game/soldier-upkeep-credits game))
                                  (* proj-fighters (:game/fighter-upkeep-credits game))
                                  (* proj-stations (:game/station-upkeep-credits game))
                                  (* proj-generals (:game/general-upkeep-credits game))
                                  (* proj-admirals (:game/admiral-upkeep-credits game))
                                  (* (:player/transports proj-counts) (:game/transport-upkeep-credits game))
                                  (* (:player/carriers   proj-counts) (:game/carrier-upkeep-credits   game))
                                  (* (:player/cmd-ships  proj-counts) (:game/cmd-ship-upkeep-credits  game))
                                  (* (:player/agents     proj-counts) (:game/agent-upkeep-credits     game))))
          tax-cr            (* (:player/population player) (:game/population-tax-credits game))
          credits-total     (+ credits-current planets-cr military-cr tax-cr)
          planets-food      (- (* new-erg-planets (:game/erg-planet-food game))
                               (* new-total-planets (:game/planet-upkeep-food game)))
          military-food     (- (expenses/unit-upkeep proj-counts game :food-key))
          food-total        (+ (:player/food player) planets-food military-food
                               (- (:population-food required)))
          planets-fuel      (* new-erg-planets (:game/erg-planet-fuel game))
          military-fuel     (- (expenses/unit-upkeep proj-counts game :fuel-key))
          fuel-total        (+ (:player/fuel player) planets-fuel military-fuel
                               (- (:population-fuel required)))
          oob-total  (fn [id t]
                       [:span.font-bold
                        {:id id :hx-swap-oob "true"
                         :class (str "text-[14px] " (if (neg? t) "text-amber-400" "text-green-400"))
                         :style {:text-shadow "0 0 10px rgba(61,220,132,0.25)"}}
                        (ui/format-signed-number t)])]
      (biff/render
        [:div
         ;; Renew HTMX swap-target placeholder for the next request
         [:div#resources-after]
         ;; OOB: projection pills — dynamic rows
         (ui/proj-pill-oob "credits-pill-current"  "Current"  credits-current)
         (ui/proj-pill-oob "credits-pill-planets"  "Planets"  planets-cr)
         (ui/proj-pill-oob "credits-pill-military" "Military" military-cr)
         (ui/proj-pill-oob "food-pill-planets"     "Planets"  planets-food)
         (ui/proj-pill-oob "food-pill-military"    "Military" military-food)
         (ui/proj-pill-oob "fuel-pill-planets"     "Planets"  planets-fuel)
         (ui/proj-pill-oob "fuel-pill-military"    "Military" military-fuel)
         ;; OOB: projection card totals
         (oob-total "projection-credits-total" credits-total)
         (oob-total "projection-food-total"    food-total)
         (oob-total "projection-fuel-total"    fuel-total)
         ;; OOB: impact row — after-credits spans (mobile + desktop)
         [:span#after-build-credits-m {:hx-swap-oob "true" :class after-cls} (ui/format-number credits-after)]
         [:span#after-build-credits-d {:hx-swap-oob "true" :class after-cls} (ui/format-number credits-after)]
         ;; OOB: impact row — deduction bar (desktop)
         [:div#bar-build-credits {:hx-swap-oob "true"} (ui/svg-indicator-bar :loss (:player/credits player) total "glow-build-credits")]
         ;; OOB: impact row — change display (mobile + desktop)
         (let [delta      (- credits-after (:player/credits player))
               change-cls (str "tracking-[0.03em] "
                               (if (zero? delta) "text-game-green-muted" "text-green-400"))
               change-val (cond
                            (zero? delta) "0"
                            (pos? delta)  [:<> "+" (ui/format-number delta)]
                            :else         [:<> "−" (ui/format-number (Math/abs (long delta)))])]
           (list
             [:span#change-build-credits-m {:hx-swap-oob "true" :class change-cls} change-val]
             [:span#change-build-credits-d {:hx-swap-oob "true" :class change-cls} change-val]))
         ;; OOB: max quantities per item
         (for [[item-key max-qty] max-quantities]
           [:span {:id (str "max-qty-" (name item-key))
                   :hx-swap-oob "true"
                   :key (str "max-" item-key)
                   :data-value (str (if (neg? max-qty) 0 max-qty))
                   :class (if (or (zero? max-qty) (neg? max-qty)) "text-game-green-dark" "text-game-green-soft")}
            (ui/format-number (if (neg? max-qty) 0 max-qty))])
         ;; OOB: fit quantities for capacity rows (transports, generals, carriers, admirals).
         ;; Kept hidden — the Phase 3 fit button reads data-value from these.
         (for [[item-key fit-qty] fit-quantities]
           [:span.hidden {:id (str "fit-qty-" (name item-key))
                          :hx-swap-oob "true"
                          :key (str "fit-" item-key)
                          :data-value (str fit-qty)}])
         ;; OOB: item line costs
         (for [[item-key cost] item-costs]
           [:span {:id (str "cost-" (name item-key))
                   :hx-swap-oob "true"
                   :key item-key
                   :class (if (pos? cost) "text-green-400" "text-game-green-dark")}
            (if (pos? cost) (ui/format-number cost) "—")])
         ;; OOB: insufficient-credits warning
         (ui/phase-warning-div "building-warning"
                               (when (not affordable?) "⚠ Insufficient credits to pay expenses.")
                               {:oob? true})
         ;; OOB: submit button
         (ui/submit-button affordable? "Continue to Action" {:hx-swap-oob "true"})]))))

;;;;
;;;; Page
;;;;

(defn building-page
  "Show purchase options for buying units and planets, with snapshot, projections, and credit impact.

  [{:keys [player game flash]}] -> hiccup"
  [{:keys [player game flash]}]
  (let [player-id        (:xt/id player)
        zero-quantities  (into {} (map (fn [row] [(:qty-key row) 0]) purchase-rows))
        max-quantities   (calculate-max-quantities player zero-quantities game)
        fit-quantities   (calculate-fit-quantities player zero-quantities max-quantities game)]
    (ui/phase-shell
      player
      game
      "Building Phase"
      (biff/form
        {:action (str "/app/game/" player-id "/apply-building") :method "post" :class  "m-0"}
        (ui/phase-body
          player
          (ui/flash-notice flash)
          (ui/snapshot-section player)
          (ui/section-label "Projected Resources" "‣ Next Turn + Build Orders")
          (projection-grid player game zero-quantities)
          (ui/section-label "Build Orders")
          [:div
           (build-table player game zero-quantities max-quantities fit-quantities)]
          (ui/section-label "Impact")
          [:div
           [:div.overflow-hidden.rounded-game.bg-game-surface
            {:class "border border-game-border"}
            (ui/deduction-table-header)
            (build-credits-row player 0)]]
          [:div#resources-after.hidden])
        (ui/phase-warning "building-warning")
        (ui/phase-action-bar
          (ui/action-bar-link (str "/app/game/" player-id) "Pause")
          (ui/submit-button true "Continue to Action"))))))
