;;;;;
;;;;; Expenses Phase - Empire Upkeep
;;;;;
;;;;; The expenses phase is the second phase of each round where players pay upkeep costs for their
;;;;; planets, military units, and population. Unlike the income phase, expenses require player
;;;;; decisions, and they can choose how much to pay for each category, with underpayment resulting
;;;;; in various penalties.  As a result this page (and those in other phases) need to be able to 
;;;;; accept input, and should be interactive.
;;;;;
;;;;; This webpage uses htmx for dynamic validation, showing players in real-time whether they can
;;;;; afford their selected expense amounts before submitting.
;;;;;

;;;;; Logical Structure:
;;;;;
;;;;; 1)  expenses-page ← calculate-expenses, calculate-expense-totals, initial-valid-expenses?
;;;;;     └─ ui/phase-shell
;;;;;        ├─ biff/form
;;;;;        │  ├─ ui/phase-body
;;;;;        │  │  ├─ ui/flash-notice
;;;;;        │  │  ├─ ui/snapshot-section
;;;;;        │  │  ├─ ui/section-label "Expenses"
;;;;;        │  │  ├─ expense-grid
;;;;;        │  │  │  └─ expense-card  (×3: Credits, Food, Fuel)
;;;;;        │  │  │     └─ expense-row  (per category with non-zero cost)
;;;;;        │  │  ├─ ui/section-label "Choices and Impact"
;;;;;        │  │  └─ expense-table
;;;;;        │  │     ├─ ui/impact-table-header
;;;;;        │  │     └─ expense-table-row  (×3: Credits, Food, Fuel)
;;;;;        │  └─ ui/phase-warning
;;;;;        └─ ui/phase-action-bar
;;;;;           ├─ ui/action-bar-link "Pause"
;;;;;           ├─ ui/action-bar-link "Go to Exchange"
;;;;;           └─ ui/submit-button "Continue to Building"
;;;;;
;;;;; 2)  calculate-expenses-oob ← parse-expense-quantities, calculate-resources-after-expenses,
;;;;;                               valid-expenses? (HTMX OOB handler)
;;;;;
;;;;; 3)  apply-expenses ← parse-expense-quantities, calculate-expenses, calculate-expense-totals,
;;;;;                       calculate-resources-after-expenses, calculate-expense-stability-penalty,
;;;;;                       valid-expenses?

(ns com.star-empire-elite.pages.app.expenses
  (:require [clojure.string :as str]
            [com.biffweb :as biff]
            [com.star-empire-elite.constants :as const]
            [com.star-empire-elite.ui :as ui]
            [com.star-empire-elite.utils :as utils]))


;;;;
;;;; Calculations
;;;;

(defn population-upkeep
  "Cost of feeding/fueling population, in one resource (food or fuel).

  Linear below saturation (pop * rate), same as every other upkeep in this file. Above
  saturation, growth bends to logarithmic instead: an empire-crashing population still
  costs something, but no longer scales 1:1 with a count that can run into the quadrillions.
  Value and slope match exactly at the saturation point, so there is no cliff — just a bend.
  saturation <= 0 disables the bend (always linear), the same convention resolve-population
  uses for a zero planet capacity.

  [population int, rate int, saturation int] -> int"
  [population rate saturation]
  (if (or (<= saturation 0) (<= population saturation))
    (* population rate)
    (long (Math/round (* rate saturation (+ 1.0 (Math/log (/ population saturation))))))))

(def unit-upkeep-rates
  "Single source of truth for which player unit counts owe food/fuel upkeep, and which game
  constant sets each rate. calculate-expenses below, exchange's calculate-expense-reduction,
  and building's projection grid all read this table instead of each hard-coding which units
  pay what — adding a unit type, or changing which resource it pays, means editing one row
  here rather than every call site.

  [{:player-key keyword, :food-key keyword, :fuel-key keyword}, ...]"
  [{:player-key :player/soldiers   :food-key :game/soldier-upkeep-food    :fuel-key :game/soldier-upkeep-fuel}
   {:player-key :player/agents     :food-key :game/agent-upkeep-food     :fuel-key :game/agent-upkeep-fuel}
   {:player-key :player/generals   :food-key :game/general-upkeep-food   :fuel-key :game/general-upkeep-fuel}
   {:player-key :player/admirals   :food-key :game/admiral-upkeep-food   :fuel-key :game/admiral-upkeep-fuel}
   {:player-key :player/fighters   :food-key :game/fighter-upkeep-food   :fuel-key :game/fighter-upkeep-fuel}
   {:player-key :player/stations   :food-key :game/station-upkeep-food   :fuel-key :game/station-upkeep-fuel}
   {:player-key :player/transports :food-key :game/transport-upkeep-food :fuel-key :game/transport-upkeep-fuel}
   {:player-key :player/carriers   :food-key :game/carrier-upkeep-food   :fuel-key :game/carrier-upkeep-fuel}
   {:player-key :player/cmd-ships  :food-key :game/cmd-ship-upkeep-food  :fuel-key :game/cmd-ship-upkeep-fuel}])

(defn unit-upkeep
  "Total food or fuel upkeep owed across every unit type in unit-upkeep-rates.

  [player player-map, game game-map, resource (:food-key or :fuel-key)] -> int"
  [player game resource]
  (reduce + (for [{:keys [player-key] :as row} unit-upkeep-rates
                  :let [rate-key (resource row)]]
              (* (get player player-key 0) (get game rate-key)))))

(defn calculate-expenses
  "Calculate required upkeep costs for all empire assets using game constants.

  [player player-map, game game-map] -> {:planets-credits int,   :planets-food int,
                                         :soldiers-credits int,  :fighters-credits int,
                                         :stations-credits int,  :generals-credits int,
                                         :admirals-credits int,  :transports-credits int,
                                         :carriers-credits int,  :cmd-ships-credits int,
                                         :agents-credits int,
                                         :military-food int,     :military-fuel int,
                                         :population-food int,   :population-fuel int}"
  [player game]
  (let [planet-count (+ (:player/mil-planets player)
                        (:player/erg-planets player)
                        (:player/ore-planets player))
        pop          (:player/population player)
        saturation   (get game :game/population-upkeep-saturation const/population-upkeep-saturation)]
    ;; Keys such as :player/soldiers are fully qualified keys in the player map.
    ;;                    asset-count-for-player       upkeep-cost-per-asset-in-game)
    {:planets-credits   (* planet-count                (:game/planet-upkeep-credits    game))
     :planets-food      (* planet-count                (:game/planet-upkeep-food       game))
     :soldiers-credits  (* (:player/soldiers   player) (:game/soldier-upkeep-credits   game))
     :fighters-credits  (* (:player/fighters   player) (:game/fighter-upkeep-credits   game))
     :stations-credits  (* (:player/stations   player) (:game/station-upkeep-credits   game))
     :generals-credits  (* (:player/generals   player) (:game/general-upkeep-credits   game))
     :admirals-credits  (* (:player/admirals   player) (:game/admiral-upkeep-credits   game))
     :transports-credits (* (:player/transports player) (:game/transport-upkeep-credits game))
     :carriers-credits   (* (:player/carriers   player) (:game/carrier-upkeep-credits   game))
     :cmd-ships-credits  (* (:player/cmd-ships  player) (:game/cmd-ship-upkeep-credits  game))
     :agents-credits     (* (:player/agents     player) (:game/agent-upkeep-credits     game))
     ;; Every unit's food/fuel upkeep is summed via unit-upkeep-rates (above) rather than
     ;; listed per unit type here — a 4th consumer of either resource is one new row there.
     :military-food    (unit-upkeep player game :food-key)
     :military-fuel    (unit-upkeep player game :fuel-key)
     :population-food  (population-upkeep pop (:game/population-upkeep-food game) saturation)
     :population-fuel  (population-upkeep pop (:game/population-upkeep-fuel game) saturation)}))

(defn calculate-expense-totals
  "Aggregate per-category required expenses into per-resource totals.
  These are the minimum payments needed to avoid stability penalties.

  [required expenses-map] -> {:credits int, :food int, :fuel int}"
  [required]
  {:credits (+ (:planets-credits    required) (:soldiers-credits   required)
               (:fighters-credits   required) (:stations-credits   required)
               (:generals-credits   required) (:admirals-credits   required)
               (:transports-credits required) (:carriers-credits   required)
               (:cmd-ships-credits  required) (:agents-credits     required))
   :food    (+ (:planets-food     required) (:military-food    required)
               (:population-food  required))
   :fuel    (+ (:military-fuel    required) (:population-fuel  required))})

(defn clamp-payments-to-required
  "Cap each payment to the required total for that resource. Overpaying is silently
  treated as paying exactly the required amount — no resources are lost to excess.

  [required-totals {:credits int, :food int, :fuel int},
   payments        {:credits-pay int, :food-pay int, :fuel-pay int}]
  -> payments-map with each value clamped to its required total"
  [required-totals payments]
  {:credits-pay (min (:credits-pay payments) (:credits required-totals))
   :food-pay    (min (:food-pay    payments) (:food    required-totals))
   :fuel-pay    (min (:fuel-pay    payments) (:fuel    required-totals))})

(defn calculate-resources-after-expenses
  "Calculate player resources after deducting total expense payments.

  [player player-map, payments payments-map] -> {:credits int, :food int, :fuel int}"
  [player payments]
  (-> (utils/player-snapshot player)
      (update :credits - (:credits-pay payments))
      (update :food    - (:food-pay    payments))
      (update :fuel    - (:fuel-pay    payments))))

(defn valid-expenses?
  "Returns true if all spendable resources after expenses are non-negative.

  [resources-after resources-map] -> boolean"
  [resources-after]
  (and (>= (:credits resources-after) 0)
       (>= (:food    resources-after) 0)
       (>= (:fuel    resources-after) 0)))

(defn- initial-valid-expenses?
  "Returns true if the player can afford their required expenses when paying the full required
  amount on each resource. Used by expenses-page to set the initial state of the submit button
  before the player has made any input adjustments.

  [player player-map, required-totals totals-map] -> boolean"
  [player required-totals]
  (valid-expenses?
    (calculate-resources-after-expenses
      player
      {:credits-pay (:credits required-totals)
       :food-pay    (:food    required-totals)
       :fuel-pay    (:fuel    required-totals)})))

(defn calculate-expense-stability-penalty
  "Calculate stability penalty for underpaying expenses.
  Compares per-resource payments against required totals; sums fractional shortfalls
  across the three resources (so the total fraction can range from 0 to 3, not 0 to 1).
  Returns 0 when all resources are fully covered or the game constant is 0.

  [required-totals totals-map, payments payments-map, game game-map] -> int"
  [required-totals payments game]
  (let [pairs          [[:credits :credits-pay]
                        [:food    :food-pay]
                        [:fuel    :fuel-pay]]
        total-fraction (reduce + (for [[required-key pay-key] pairs
                                       :let [required  (get required-totals required-key 0)
                                             paid      (get payments pay-key 0)
                                             shortfall (max 0 (- required paid))]]
                                   (double (/ shortfall (max 1 required)))))]
    (long (* total-fraction (:game/expense-stability-penalty game))))) ; Round down


;;;;
;;;; UI Components
;;;; - Expense Grid
;;;; - Expense Table
;;;;

;;;
;;; The Expense Grid shows required expenses for three resources: Credits, Food, and Fuel, each in
;;; a card.  Each card contains a header/aside showing the total owed, plus rows breaking down the
;;; expense by relevant category (Planets, Military, Population).
;;;
;;; Expense Grid:
;;; - expense-row:  one pill for a category, showing a single signed expense
;;; - expense-card: one card with title, signed total aside, and expense rows
;;; - expense-grid: three cards (Credits, Food, Fuel) in a 3-column grid
;;;

(defn- expense-row
  "Render one expense row pill for a category with a non-zero amount.
  Returns nil when the value is nil or zero, so cards can call all rows uniformly.

  [category keyword, expense-map map] -> hiccup or nil"
  [category expense-map]
  (let [amount (category expense-map)]
    (when (and amount (pos? amount))
      (ui/info-pill {:key category :label (str/capitalize (name category)) :value (- amount) :signed? true}))))

(defn- expense-card
  "Render one expense card with title, signed total aside, and breakdown rows.
  Calls expense-row for all three categories; nils do not display.

  [title str, total int, expense-map map] -> hiccup"
  [title total expense-map]
  [:div
   {:class "flex flex-col gap-1 py-1.5 px-2 border border-game-border rounded-game bg-game-card"}
   [:div.flex.justify-between.items-baseline
    [:span.text-base.font-bold.text-green-400 title]
    [:span.text-xs.text-game-green-muted (ui/format-signed-number (- total))]]
   [:div {:class "flex flex-col gap-0.5"}
    (expense-row :planets    expense-map)
    (expense-row :military   expense-map)
    (expense-row :population expense-map)]])

(defn- expense-grid
  "Render the expense grid: three cards (Credits, Food, Fuel) in a 3-column grid,
  each showing the minimum required payment and its breakdown. Totals are signed negative,
  and do not update based on player inputs.

  [required expenses-map, required-totals totals-map] -> hiccup"
  [required required-totals]
  [:div {:class "grid grid-cols-3 gap-2"}
   (expense-card "Credits" (:credits required-totals)
     {:planets  (:planets-credits required)
      :military (+ (:soldiers-credits   required)
                   (:fighters-credits   required)
                   (:stations-credits   required)
                   (:generals-credits   required)
                   (:admirals-credits   required)
                   (:transports-credits required)
                   (:carriers-credits   required)
                   (:cmd-ships-credits  required)
                   (:agents-credits     required))})
   (expense-card "Food" (:food required-totals)
     {:planets    (:planets-food required)
      :military   (:military-food required)
      :population (:population-food required)})
   (expense-card "Fuel" (:fuel required-totals)
     {:military   (:military-fuel required)
      :population (:population-fuel required)})])

;;;
;;; The Expense Table shows the player's payment choices and their impact on resources.  Unlike the
;;; income table, expense rows are interactive: each contains a numeric input with HTMX live-update
;;; so the player sees real-time validation as they adjust payments.  The layout uses dual mobile/
;;; desktop rows because the input elements need separate DOM ids for OOB updates.
;;;
;;; Expense Table:
;;; - expense-table-row:    a single editable row with HTMX input (dual mobile/desktop variants)
;;; - expense-table:        assembles header and three rows (Credits, Food, Fuel)
;;;

(defn- expense-table-row
  "Render one expense row for the expense table.
  Emits two variants: a 4-column mobile row (no bar column) and a 5-column
  desktop row (with the SVG indicator bar), aligned with expense-table-header.
  The change column contains a numeric input with HTMX live-update integration.
  The after column contains id spans for HTMX OOB updates.

  [name str, before int, payment int, filter-id str, field-name str,
   player-id uuid, hx-include str] -> hiccup"
  [name before payment filter-id field-name player-id hx-include]
  (let [after       (- before payment)
        slug        (str/lower-case name)
        row-class   "items-center gap-2 py-1 px-3 border-b border-game-divider bg-game-row"
        name-cell   [:div.text-base.font-bold.text-green-400 name]
        before-cell [:div.text-base.text-right.text-game-green-muted
                     (ui/format-number before)]
        after-class (str "font-bold " (if (neg? after) "text-red-400" "text-green-400"))
        ;; after-cell-m/d might seem like duplicate code; but if two elements share the same id (as 
        ;; would be the case if we used after-cell for both), then only one element (the first) would 
        ;; get updated dynamically.  So even though only one value is shown at a time, they are both 
        ;; part of the page, and so we need both to update each time any update is warranted.
        after-cell-m [:div.text-base.text-right
                      [:span {:id (str "after-" slug "-m") :class after-class}
                       (ui/format-number after)]]
        after-cell-d [:div.text-base.text-right
                      [:span {:id (str "after-" slug "-d") :class after-class}
                       (ui/format-number after)]]
        ;; Mobile row uses display-only input (no name, no HTMX) to avoid duplicate
        ;; field submission — both rows are always in the DOM, only CSS hides one.
        input-style  {:color "#7ab88a" :border-color "#2d6644"
                      :padding-top "1px" :padding-bottom "1px"}
        ;; change-cell-m/d might also seem like duplicate code; but here, we set up the elements with 
        ;; their own names, but where change-cell-m is a mirror of change-cell-d (the authoritative 
        ;; element).
        change-cell-m [:div.justify-self-end
                       {:class "w-[min(140px,100%)]"}
                       (ui/numeric-input field-name payment player-id
                                         "/calculate-expenses" hx-include
                                         {:input-class   "text-xs text-right"
                                          :input-style   input-style
                                          :display-only? true
                                          :mirror-of     field-name
                                          :prefix        "—"})]
        change-cell-d [:div.justify-self-end
                       {:class "w-[min(140px,100%)]"}
                       (ui/numeric-input field-name payment player-id
                                         "/calculate-expenses" hx-include
                                         {:input-class "text-xs lg:text-sm text-right"
                                          :input-style input-style
                                          :prefix      "—"})]]
    [:<>

     ;; Mobile
     [:div.expense-row-mobile
      {:class (str "md:hidden " row-class)}
      name-cell 
      before-cell 
      change-cell-m 
      after-cell-m]

     ;; Desktop
     [:div.expense-row-desktop
      {:class (str "hidden md:grid " row-class)}
      name-cell
      [:div {:id (str "bar-" slug)} (ui/svg-indicator-bar :loss before payment filter-id)]
      before-cell 
      change-cell-d 
      after-cell-d]]))

(defn- expense-table
  "Render the Impact table: three editable rows where the player chooses credits/food/fuel
  payments against required totals.

  [player player-map, required-totals totals-map, player-id uuid, hx-include str] -> hiccup"
  [player required-totals player-id hx-include]
  [:div
   [:div.overflow-hidden.border.border-game-border.rounded-game.bg-game-surface
    ;; Call table header with expense prefix
    (ui/impact-table-header "expense")
    ;; Table rows
    (expense-table-row "Credits" (:player/credits player) (:credits required-totals)
                       "glow-credits" "credits-pay" player-id hx-include)
    (expense-table-row "Food"    (:player/food    player) (:food    required-totals)
                       "glow-food"    "food-pay"    player-id hx-include)
    (expense-table-row "Fuel"    (:player/fuel    player) (:fuel    required-totals)
                       "glow-fuel"    "fuel-pay"    player-id hx-include)]])


;;;;
;;;; Actions
;;;;

(defn- parse-expense-quantities
  "Parse the three total expense payment inputs from request params.
  Invalid or missing values default to 0.

  [params ring-params] -> {:credits-pay int, :food-pay int, :fuel-pay int}"
  [params]
  {:credits-pay (utils/parse-numeric-input (:credits-pay params) utils/max-resource-amount)
   :food-pay    (utils/parse-numeric-input (:food-pay    params) utils/max-resource-amount)
   :fuel-pay    (utils/parse-numeric-input (:fuel-pay    params) utils/max-resource-amount)})

(defn apply-expenses
  "Commit expense payments to the database and advance to the building phase.
  If expenses are no longer affordable against current player state (e.g. resources lost to an
  incoming attack between page load and submit), redirects back to the expenses page without writing.

  [ctx ring-ctx] -> ring-response (303 redirect to building or expenses)"
  [{:keys [path-params params biff/db session] :as ctx}]
  (utils/with-player-and-game [player game player-id] ctx
    (if-let [redirect (utils/validate-phase player 2 player-id)]
      redirect
      (let [payments        (parse-expense-quantities params)
            required        (calculate-expenses player game)
            required-totals (calculate-expense-totals required)
            ;; Silently cap payments so overpaying doesn't drain extra resources
            payments        (clamp-payments-to-required required-totals payments)
            resources-after (calculate-resources-after-expenses player payments)
            penalty         (calculate-expense-stability-penalty required-totals payments game)]
        (if-not (valid-expenses? resources-after)
          {:status  303
           :headers {"location" (str "/app/game/" player-id "/expenses")}
           :session (utils/flash session :warn
                      "Submission rejected due to a change in your empire (enemy attack or espionage). Please review and resubmit.")}
          (do
            ;; Write to the db
            (biff/submit-tx 
              ctx
              [{:db/doc-type                       :player
                :db/op                             :update
                :xt/id                             player-id
                :player/credits                    (:credits resources-after)
                :player/food                       (:food resources-after)
                :player/fuel                       (:fuel resources-after)
                :player/expense-stability-penalty  penalty
                :player/current-phase              3
                :player/score                      (utils/calculate-score
                                                     game (assoc player
                                                       :player/credits (:credits resources-after)
                                                       :player/food    (:food resources-after)
                                                       :player/fuel    (:fuel resources-after)))}])
            {:status 303
             :headers {"location" (str "/app/game/" player-id "/building")}}))))))

(defn calculate-expenses-oob
  "Return HTMX out-of-band fragments updating the after-column cells, warning, and submit button
  in real time as the player adjusts expense inputs.

  [ctx ring-ctx] -> hiccup (HTMX oob fragments)"
  [{:keys [path-params params biff/db] :as ctx}]
  (utils/with-player-and-game [player game player-id] ctx
    (let [payments        (parse-expense-quantities params)
          resources-after (calculate-resources-after-expenses player payments)
          valid?          (valid-expenses? resources-after)
          oob-span        (fn [id v]
                            [:span {:id id
                                    :hx-swap-oob "true"
                                    :class (str "font-bold " 
                                                (if (neg? v) "text-red-400" "text-green-400"))}
                             (ui/format-number v)])
          oob-bar         (fn [id before payment filter-id]
                            [:div {:id id :hx-swap-oob "true"}
                             (ui/svg-indicator-bar :loss before payment filter-id)])]
      (biff/render
        [:div
         ;; Renew the HTMX swap-target placeholder for the next request
         [:div#resources-after]
         ;; OOB: after-column spans in the resource table (mobile + desktop variants)
         (oob-span "after-credits-m" (:credits resources-after 0))
         (oob-span "after-credits-d" (:credits resources-after 0))
         (oob-span "after-food-m"    (:food    resources-after 0))
         (oob-span "after-food-d"    (:food    resources-after 0))
         (oob-span "after-fuel-m"    (:fuel    resources-after 0))
         (oob-span "after-fuel-d"    (:fuel    resources-after 0))
         ;; OOB: deduction bars (desktop only)
         (oob-bar "bar-credits" (:player/credits player) (:credits-pay payments) "glow-credits")
         (oob-bar "bar-food"    (:player/food    player) (:food-pay    payments) "glow-food")
         (oob-bar "bar-fuel"    (:player/fuel    player) (:fuel-pay    payments) "glow-fuel")
         ;; OOB: insufficient-resources warning
         (ui/phase-warning-div "expense-warning"
           (when (not valid?) "⚠ Insufficient resources to pay expenses.")
           {:oob? true})
         ;; OOB: submit button
         (ui/submit-button valid? "Continue to Building" {:hx-swap-oob "true"})]))))


;;;;
;;;; Page
;;;;

(defn expenses-page
  "Show expenses page for the curernt turn. This comprises required expenses and input fields for the 
  player to choose payment amounts.  Htmx dynamic updates are needed.

  [{:keys [player game flash]}] -> hiccup"
  [{:keys [player game flash]}]
  (let [player-id      (:xt/id player)
        expenses       (calculate-expenses player game)
        expense-totals (calculate-expense-totals expenses)
        valid?         (initial-valid-expenses? player expense-totals)
        ;; hx-include covers all three payment inputs so every change re-evaluates all resources
        hx-include     "[name='credits-pay'],[name='food-pay'],[name='fuel-pay']"]
    (ui/phase-shell
      player
      game
      "Expenses Phase"
      (biff/form
        {:action (str "/app/game/" player-id "/apply-expenses") :method "post" :class "m-0"}
        (ui/phase-body
          player
          ;; Flash if necessary
          (ui/flash-notice flash)
          ;; Empire status
          (ui/snapshot-section player)
          ;; Required expense summary
          (ui/section-label "Expenses" "‣ Current Turn")
          (expense-grid expenses expense-totals)
          ;; Outgoing expenses
          (ui/section-label "Choices and Impact")
          (expense-table player expense-totals player-id hx-include)
          ;; HTMX OOB swap target: renewed each request by calculate-expenses-oob
          [:div#resources-after.hidden])
        (ui/phase-warning "expense-warning")
        (ui/phase-action-bar
          (ui/action-bar-link (str "/app/game/" player-id) "Pause")
          (ui/action-bar-link (str "/app/game/" player-id "/exchange") "Go to Exchange")
          (ui/submit-button valid? "Continue to Building"))))))

