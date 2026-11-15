;;;;;
;;;;; Combat - Pure Combat and Espionage Resolution
;;;;;
;;;;; Pure functions only — no DB access, no side effects. All combat and espionage outcomes
;;;;; are computed here and returned as data maps. Callers (outcomes-handler in app.clj) are
;;;;; responsible for persisting results and applying stat changes.
;;;;;
;;;;; Combat model (two-phase):
;;;;;  - Effective forces are capped by transport/carrier capacity and general/admiral command limits
;;;;;  - Combat resolves in two sequential phases: Space then Ground
;;;;;  - Space phase: fighters, carriers, admirals, cmd-ships vs fighters, admirals, cmd-ships, stations
;;;;;  - Ground phase: soldiers, transports, generals, agents vs soldiers, generals, agents
;;;;;  - Space margin carries over as a bonus to the space winner's ground power
;;;;;  - Ground phase determines the battle winner, captures, and losses
;;;;;  - Generals/admirals/agents are capped multipliers, not raw power contributors
;;;;;

(ns com.star-empire-elite.combat
  (:require [com.star-empire-elite.constants :as const]))

;;;;
;;;; Force Calculations
;;;;

(defn effective-forces
  "Compute effective force counts, capped by transport and general capacity.

  [game game-map, player player-map] -> force-map"
  [game player]
  (let [soldiers-per-transport (:game/soldiers-per-transport game)
        soldiers-per-general   (:game/soldiers-per-general   game)
        fighters-per-carrier   (:game/fighters-per-carrier   game)
        fighters-per-admiral   (:game/fighters-per-admiral   game)]
    {:soldiers   (min (:player/soldiers player)
                      (* (:player/transports player) soldiers-per-transport)
                      (* (:player/generals   player) soldiers-per-general))
     :fighters   (min (:player/fighters player)
                      (* (:player/carriers player) fighters-per-carrier)
                      (* (:player/admirals player) fighters-per-admiral))
     :transports (:player/transports player)
     :generals   (:player/generals   player)
     :carriers   (:player/carriers   player)
     :admirals   (:player/admirals   player)
     :cmd-ships  (:player/cmd-ships  player)
     :stations   0
     ;; Agents carry no base power and are not tracked by compute-losses.
     ;; They exist in the force map so the ground multiplier helper can read them.
     :agents     (:player/agents player)}))

(defn effective-defending-forces
  "Compute effective force counts for a defender. Defenders have no transport cap (soldiers and
  fighters are already where they need to be to defend against an attack), and stations are
  included.

  [game game-map, player player-map] -> force-map"
  [game player]
  (let [soldiers-per-general (:game/soldiers-per-general game)
        fighters-per-admiral (:game/fighters-per-admiral game)]
    (-> (effective-forces game player)
        (assoc :soldiers  (min (:player/soldiers player)
                               (* (:player/generals player) soldiers-per-general))
               :fighters  (min (:player/fighters player)
                               (* (:player/admirals player) fighters-per-admiral))
               :stations  (:player/stations player)))))

;;;;
;;;; Phase Partitioning
;;;;

(defn- space-forces
  "Select the space-phase subset from a force map.

  [forces force-map] -> force-map"
  [forces]
  (select-keys forces [:fighters :carriers :admirals :cmd-ships :stations]))

(defn- ground-forces
  "Select the ground-phase subset from a force map.

  [forces force-map] -> force-map"
  [forces]
  (select-keys forces [:soldiers :transports :generals :agents]))

;;;;
;;;; Multiplier Helpers
;;;;

(defn- space-multiplier
  "Compute the space-phase power multiplier: 1.0 + capped admiral bonus + capped cmd-ship bonus.
  Cmd-ships also contribute raw power via base-power — this is their command-coordination
  bonus on top of that, capped so it plateaus rather than snowballing with fleet size.

  [game game-map, forces force-map] -> double"
  [game forces]
  (+ 1.0
     (min (:game/admiral-mult-cap game)
          (* (get forces :admirals 0) (:game/admiral-mult-rate game)))
     (min (:game/cmd-ship-mult-cap game)
          (* (get forces :cmd-ships 0) (:game/cmd-ship-mult-rate game)))))

(defn- ground-multiplier
  "Compute the ground-phase power multiplier: 1.0 + capped general bonus + capped agent bonus.

  [game game-map, forces force-map] -> double"
  [game forces]
  (+ 1.0
     (min (:game/general-mult-cap game)
          (* (get forces :generals 0) (:game/general-mult-rate game)))
     (min (:game/agent-mult-cap game)
          (* (get forces :agents 0) (:game/agent-mult-rate game)))))

;;;;
;;;; Base Power
;;;;

(defn base-power
  "Sum the raw power of a force set. Command units (generals, admirals) no longer contribute
  raw power — they act as capped multipliers instead. Stations are counted only for defenders.

  [game game-map, forces force-map, attacker? bool] -> number"
  [game forces attacker?]
  (+ (* (get forces :soldiers  0) (:game/soldier-power  game))
     (* (get forces :fighters  0) (:game/fighter-power  game))
     (* (get forces :cmd-ships 0) (:game/cmd-ship-power game))
     (if attacker? 0 (* (get forces :stations 0) (:game/station-power game)))))

(defn random-factor
  "Return a random multiplier in [1 - variance, 1 + variance]. Defaults to the global
  combat-variance constant — callers that don't yet thread a per-game variance through
  (e.g. espionage-roll) keep working unchanged until they do.

  ([] -> float)
  ([variance double] -> float)"
  ([] (random-factor const/combat-variance))
  ([variance]
   (+ (- 1.0 variance)
      (* (rand) (* 2 variance)))))

;;;;
;;;; Phase Resolution
;;;;

(defn- resolve-phase
  "Resolve a single combat phase. Computes base-power × multiplier × random-factor for each
  side and returns the phase result.

  [game game-map, att-forces force-map, def-forces force-map,
   att-mult double, def-mult double, att-is-attacker? bool] -> phase-result"
  [game att-forces def-forces att-mult def-mult att-is-attacker?]
  (let [variance  (:game/combat-variance game)
        att-base  (base-power game att-forces att-is-attacker?)
        def-base  (base-power game def-forces false)
        att-roll  (* att-base att-mult (random-factor variance))
        def-roll  (* def-base def-mult (random-factor variance))
        att-wins? (> att-roll def-roll)
        max-roll  (max att-roll def-roll)
        margin    (if (zero? max-roll) 0.0 (/ (Math/abs (- att-roll def-roll)) max-roll))]
    {:att-wins? att-wins?
     :margin    margin
     :att-roll  att-roll
     :def-roll  def-roll}))

;;;;
;;;; Treaty Ally Pooling
;;;; A treaty ally's forces don't fight as a separate party — a fraction of them folds into
;;;; the side they're reinforcing for the whole two-phase engagement below, then real losses
;;;; are split back out afterward in the same proportion each contributed. Side-agnostic:
;;;; resolve-combat calls these once for the defender's side (defence allies) and once for
;;;; the attacker's side (offence allies) using the exact same functions.
;;;;

(def contributable-units
  "Unit types a treaty ally can contribute a fraction of. Cmd-ships and stations are too few
  and valuable to split across empires, and agents aren't a combat unit (see the Espionage
  Resolution section below) — none of the three are ever contributed."
  [:soldiers :transports :generals :fighters :carriers :admirals])

(defn ally-contribution
  "The units ally commits at rate — floor(rate × count) for each contributable unit type.
  Taking rate as a plain number (not game) keeps this reusable for any treaty kind with its
  own contribution rate (defence and offence today, each with its own rate).

  [rate double, ally player-map] -> unit-map (plain keys, e.g. :soldiers)"
  [rate ally]
  {:soldiers   (long (* rate (:player/soldiers   ally)))
   :transports (long (* rate (:player/transports ally)))
   :generals   (long (* rate (:player/generals   ally)))
   :fighters   (long (* rate (:player/fighters   ally)))
   :carriers   (long (* rate (:player/carriers   ally)))
   :admirals   (long (* rate (:player/admirals   ally)))})

(defn- add-contribution
  "Add one ally's contribution onto player's :player/* unit counts.

  [player player-map, contribution unit-map] -> player-map"
  [player {:keys [soldiers transports generals fighters carriers admirals]}]
  (-> player
      (update :player/soldiers   + soldiers)
      (update :player/transports + transports)
      (update :player/generals   + generals)
      (update :player/fighters   + fighters)
      (update :player/carriers   + carriers)
      (update :player/admirals   + admirals)))

(defn pool-forces
  "Add every ally's contribution onto base-player's :player/* unit counts, pooling them into
  one combined fighting force. Only the six contributable unit counts change — planets,
  resources, and every other field pass through unchanged, since captures and stability
  still belong to base-player alone, not the pooled force that merely fought on their behalf.

  [base-player player-map, contributions seq-of-unit-map] -> player-map"
  [base-player contributions]
  (reduce add-contribution base-player contributions))

(defn split-losses
  "Split pool-loss (the amount a pooled unit-type total just lost) back out across shares —
  a seq of [id contributed] pairs, each contributed being how much of that unit type that
  participant put into the pool — proportionally to each share's contribution, using the
  largest-remainder method so the parts always sum to exactly pool-loss and no share loses
  more than it contributed. The same technique as select-planets above and
  resolution/distribute-breakaway-planets, generalized from a fixed three categories to any
  number of shares.

  [pool-loss int, shares seq-of-[id int]] -> {id int}"
  [pool-loss shares]
  (let [total (reduce + (map second shares))]
    (if (zero? total)
      (zipmap (map first shares) (repeat 0))
      (let [fracs      (for [[id n] shares] [id (* pool-loss (/ (double n) total))])
            bases      (for [[id frac] fracs] [id (long frac)])
            base-sum   (reduce + (map second bases))
            leftover   (- pool-loss base-sum)
            remainders (map (fn [[id frac] [_ base]] [id (- frac base)]) fracs bases)
            ;; Hand the leftover units, one each, to the shares with the biggest fractional
            ;; remainder — same largest-remainder technique as select-planets.
            extra-ids  (->> remainders (sort-by second >) (take leftover) (map first) set)
            caps       (into {} shares)]
        (into {}
          (for [[id base] bases]
            [id (min (caps id) (+ base (if (extra-ids id) 1 0)))]))))))

(defn split-side-losses
  "Divide side-losses (the pooled loss map a side just took, keyed exactly like resolve-
  combat's :attacker-losses/:defender-losses) back out across own-player and the allies
  whose forces were pooled into that side. For each contributable unit type, own-player's
  share is weighted by their own full stock of that unit and each ally's by what they
  contributed (see split-losses); every other key (cmd-ships, stations) goes entirely to
  own-player, since allies never contribute those.

  [side-losses loss-map, own-player player-map, allies seq-of-{:id :name :contribution}]
  -> {:own loss-map, :allies seq-of-{:ally-id :ally-name :contributed :losses}}"
  [side-losses own-player allies]
  (let [own-stock (ally-contribution 1.0 own-player)
        per-unit  (into {}
                    (for [unit contributable-units]
                      (let [shares (cons [:own (get own-stock unit 0)]
                                          (for [a allies] [(:id a) (get-in a [:contribution unit] 0)]))]
                        [unit (split-losses (get side-losses unit 0) shares)])))
        own-losses  (merge (select-keys side-losses [:cmd-ships :stations])
                            (into {} (for [unit contributable-units]
                                       [unit (get-in per-unit [unit :own] 0)])))
        ally-losses (for [a allies]
                      {:ally-id     (:id a)
                       :ally-name   (:name a)
                       :contributed (:contribution a)
                       :losses      (into {} (for [unit contributable-units]
                                                [unit (get-in per-unit [unit (:id a)] 0)]))})]
    {:own own-losses :allies ally-losses}))

;;;;
;;;; Attack Resolution
;;;;

(defn- phase-losses
  "Apply a loss rate to each unit type in a phase force map, flooring at 0.
  Works with any subset of unit keys (space or ground phase).

  [forces force-map, rate double] -> losses-map"
  [forces rate]
  (into {} (map (fn [[k v]] [k (max 0 (long (* v rate)))]) forces)))

(defn- cmd-ship-losses
  "Apply the dampened cmd-ship loss rate (phase rate x cmd-ship-loss-mult), flooring at 0.
  Command ships cost far more than any other unit and are held in small numbers, so they
  are exempted from the flat per-phase rate the rest of the space force takes.

  [forces force-map, rate double, mult double] -> long"
  [forces rate mult]
  (max 0 (long (* (get forces :cmd-ships 0) rate mult))))

(defn- select-planets
  "Select n planets from the defender's pool, distributed across mil/erg/ore proportionally
  to the defender's current holdings of each (largest-remainder method — the total always
  equals n exactly, the same technique resolution/distribute-breakaway-planets uses for
  breakaway losses). Deliberately proportional rather than a per-planet random sample:
  sampling without replacement needs one sequence element per planet the defender owns,
  which is unbounded in the defender's planet count and can exhaust the heap once that
  count runs into the millions.

  [defender player-map, n int] -> transfer-map"
  [defender n]
  (let [mil   (:player/mil-planets defender)
        erg   (:player/erg-planets defender)
        ore   (:player/ore-planets defender)
        total (+ mil erg ore)]
    (if (zero? total)
      {:mil 0 :erg 0 :ore 0}
      (let [mil-frac  (* n (/ (double mil) total))
            erg-frac  (* n (/ (double erg) total))
            ore-frac  (* n (/ (double ore) total))
            mil-base  (long mil-frac)
            erg-base  (long erg-frac)
            ore-base  (long ore-frac)
            remainder (- n mil-base erg-base ore-base)
            by-frac   (sort-by second >
                        [[:mil (- mil-frac mil-base)]
                         [:erg (- erg-frac erg-base)]
                         [:ore (- ore-frac ore-base)]])
            extras    (set (map first (take remainder by-frac)))]
        {:mil (min mil (+ mil-base (if (extras :mil) 1 0)))
         :erg (min erg (+ erg-base (if (extras :erg) 1 0)))
         :ore (min ore (+ ore-base (if (extras :ore) 1 0)))}))))

(defn resolve-combat
  "Resolve a full two-phase combat engagement between attacker and defender.
  Space resolves first; the space margin carries over to buff the space winner's ground power.
  Ground determines the battle winner, captures, and losses.

  Loss model (per phase): close fights are bloody for both sides; blowouts are bloody
  only for the loser. The loser's rate rises with margin; the winner's rate falls.
  Space units take losses from the space margin; ground units from the ground margin.

  The engagement multiplier (raid=0.1, invade=1.0) scales the defender's power
  participation AND loss exposure in both phases.

  opts optionally carries :defender-allies and/or :attacker-allies — the defender's live
  defending allies (Defence or Full treaty) and the attacker's live attacking allies (Offence
  or Full treaty) (player-maps) whose forces join the fight (see ally-contribution). Each
  side's allies are pooled into that
  side's effective force for the whole engagement, so :attacker-counts/:attacker-losses and
  :defender-counts/:defender-losses below are POOLED totals — what the OTHER side actually
  fought. :attacker-own-counts/:attacker-own-losses and :defender-own-counts/:defender-own-
  losses are each side's real share alone, and :attacker-allies/:defender-allies list each
  ally's contribution and losses (see split-side-losses). With no allies on a side, its
  pooled and own fields match exactly, same as before this option existed.

  UUIDs stored as strings for safe pr-str round-trip.

  ([game game-map, attacker player-map, defender player-map, mode keyword] -> result-map)
  ([game game-map, attacker player-map, defender player-map, mode keyword,
    opts {:defender-allies seq-of-player-map, :attacker-allies seq-of-player-map}]
    -> result-map)"
  ([game attacker defender mode] (resolve-combat game attacker defender mode {}))
  ([game attacker defender mode {:keys [defender-allies attacker-allies]
                                  :or   {defender-allies [] attacker-allies []}}]
  (let [;; Falls back to the constant for a game created before these fields existed in
        ;; game-config/field-specs — an older game's entity was never snapshotted with them,
        ;; so (:game/... game) alone would be nil here (and nil * count NPEs below) for any
        ;; pre-existing game, not just a freshly-created one.
        def-rate        (or (:game/defence-treaty-contribution-rate game)
                            const/defence-treaty-contribution-rate)
        att-rate        (or (:game/offence-treaty-contribution-rate game)
                            const/offence-treaty-contribution-rate)
        def-allies      (for [ally defender-allies]
                          {:id           (:xt/id ally)
                           :name         (:player/empire-name ally)
                           :contribution (ally-contribution def-rate ally)})
        att-allies      (for [ally attacker-allies]
                          {:id           (:xt/id ally)
                           :name         (:player/empire-name ally)
                           :contribution (ally-contribution att-rate ally)})
        pooled-defender (pool-forces defender (map :contribution def-allies))
        pooled-attacker (pool-forces attacker (map :contribution att-allies))

        att-forces  (effective-forces game pooled-attacker)
        def-forces  (effective-defending-forces game pooled-defender)

        ;; Engagement fraction: governs defender power participation and loss exposure
        engagement  (case mode
                      :raid   (:game/raid-defense-multiplier   game)
                      :invade (:game/invade-defense-multiplier game))

        ;; Phase partitions
        att-space   (space-forces att-forces)
        def-space   (space-forces def-forces)
        att-ground  (ground-forces att-forces)
        def-ground  (ground-forces def-forces)

        ;; Space phase — defender power scaled by engagement
        att-space-mult (space-multiplier game att-space)
        def-space-mult (* (space-multiplier game def-space) engagement)
        space-result   (resolve-phase game att-space def-space att-space-mult def-space-mult true)

        ;; Carryover: space margin × space-carryover constant
        carryover      (* (:margin space-result) (:game/space-carryover game))

        ;; Ground multipliers with engagement and space carryover
        att-ground-mult (ground-multiplier game att-ground)
        def-ground-mult (* (ground-multiplier game def-ground) engagement)
        att-ground-mult (if (:att-wins? space-result)
                          (* att-ground-mult (+ 1.0 carryover))
                          att-ground-mult)
        def-ground-mult (if (:att-wins? space-result)
                          def-ground-mult
                          (* def-ground-mult (+ 1.0 carryover)))

        ;; Ground phase — determines the battle outcome
        ground-result  (resolve-phase game att-ground def-ground att-ground-mult def-ground-mult true)

        att-wins?      (:att-wins? ground-result)
        space-margin   (:margin space-result)
        ground-margin  (:margin ground-result)

        ;; Loss curves
        loss-floor  (:game/combat-loss-floor game)
        loser-cap   (:game/combat-loser-cap  game)
        winner-max  (:game/combat-winner-max game)
        loser-rate  (fn [m] (min loser-cap (+ loss-floor (* (- loser-cap loss-floor) m))))
        winner-rate (fn [m] (* winner-max (- 1.0 m)))
        cmd-ship-mult (:game/cmd-ship-loss-mult game)

        ;; Space-phase losses. Cmd-ships still count toward space power/margin above,
        ;; but take a dampened share of the phase's loss rate (see cmd-ship-losses).
        space-att-wins?    (:att-wins? space-result)
        att-space-rate     (if space-att-wins? (winner-rate space-margin) (loser-rate space-margin))
        def-space-rate     (if space-att-wins? (loser-rate space-margin) (winner-rate space-margin))
        def-space-engaged  (update-vals def-space #(long (* engagement %)))
        att-space-losses   (assoc (phase-losses att-space att-space-rate)
                                  :cmd-ships (cmd-ship-losses att-space att-space-rate cmd-ship-mult))
        def-space-losses   (assoc (phase-losses def-space-engaged def-space-rate)
                                  :cmd-ships (cmd-ship-losses def-space-engaged def-space-rate cmd-ship-mult))

        ;; Ground-phase losses (agents excluded — they don't take combat losses)
        att-ground-combat  (dissoc att-ground :agents)
        def-ground-combat  (dissoc def-ground :agents)
        att-ground-rate    (if att-wins? (winner-rate ground-margin) (loser-rate ground-margin))
        def-ground-rate    (if att-wins? (loser-rate ground-margin) (winner-rate ground-margin))
        def-ground-engaged (update-vals def-ground-combat #(long (* engagement %)))
        att-ground-losses  (phase-losses att-ground-combat att-ground-rate)
        def-ground-losses  (phase-losses def-ground-engaged def-ground-rate)

        ;; Merged losses across phases
        attacker-losses (merge att-space-losses att-ground-losses)
        defender-losses (merge def-space-losses def-ground-losses)

        ;; Capture model — driven off ground margin with per-mode caps
        planet-cap   (case mode
                       :raid   (:game/raid-planet-capture-cap   game)
                       :invade (:game/invade-planet-capture-cap game))
        resource-cap (case mode
                       :raid   (:game/raid-resource-capture-cap   game)
                       :invade (:game/invade-resource-capture-cap game))

        def-total-planets (+ (:player/mil-planets  defender)
                             (:player/erg-planets  defender)
                             (:player/ore-planets  defender))
        planets-count       (if att-wins? (long (* planet-cap ground-margin def-total-planets)) 0)
        planets-transferred (select-planets defender planets-count)

        resources-mult     (if att-wins? (* resource-cap ground-margin) 0.0)
        credits-captured   (long (* resources-mult (:player/credits defender)))
        food-captured      (long (* resources-mult (:player/food    defender)))
        fuel-captured      (long (* resources-mult (:player/fuel    defender)))

        ;; Acquisition penalty: annexing territory costs stability
        captured-total     (+ (:mil planets-transferred) (:erg planets-transferred) (:ore planets-transferred))
        penalty-per-planet (:game/capture-stability-penalty-per-planet game)
        penalty-cap        (:game/capture-stability-penalty-cap game)
        capture-penalty    (min penalty-cap (* penalty-per-planet captured-total))

        ;; Split each side's pooled losses back out to the real player and each ally, in
        ;; proportion to what each put in — see split-side-losses. With no allies this just
        ;; hands the whole loss back as :own.
        att-split (split-side-losses attacker-losses attacker att-allies)
        def-split (split-side-losses defender-losses defender def-allies)]

    {:attacker-id     (str (:xt/id attacker))
     :attacker-name   (:player/empire-name attacker)
     :defender-id     (str (:xt/id defender))
     :defender-name   (:player/empire-name defender)
     :mode            mode
     ;; POOLED totals — what the defender actually fought, attacker plus every contributing
     ;; offence ally. See :attacker-own-counts below for the real attacker alone.
     :attacker-counts {:soldiers   (:player/soldiers   pooled-attacker)
                       :transports (:player/transports pooled-attacker)
                       :generals   (:player/generals   pooled-attacker)
                       :fighters   (:player/fighters   pooled-attacker)
                       :carriers   (:player/carriers   pooled-attacker)
                       :admirals   (:player/admirals   pooled-attacker)
                       :cmd-ships  (:player/cmd-ships  pooled-attacker)}
     :attacker-own-counts {:soldiers   (:player/soldiers   attacker)
                           :transports (:player/transports attacker)
                           :generals   (:player/generals   attacker)
                           :fighters   (:player/fighters   attacker)
                           :carriers   (:player/carriers   attacker)
                           :admirals   (:player/admirals   attacker)
                           :cmd-ships  (:player/cmd-ships  attacker)}
     ;; POOLED totals — what the attacker actually fought against, defender plus every
     ;; contributing defence ally. See :defender-own-counts below for the real defender alone.
     :defender-counts {:soldiers   (:player/soldiers   pooled-defender)
                       :transports (:player/transports pooled-defender)
                       :generals   (:player/generals   pooled-defender)
                       :fighters   (:player/fighters   pooled-defender)
                       :carriers   (:player/carriers   pooled-defender)
                       :admirals   (:player/admirals   pooled-defender)
                       :cmd-ships  (:player/cmd-ships  pooled-defender)
                       :stations   (:player/stations   pooled-defender)}
     :defender-own-counts {:soldiers   (:player/soldiers   defender)
                           :transports (:player/transports defender)
                           :generals   (:player/generals   defender)
                           :fighters   (:player/fighters   defender)
                           :carriers   (:player/carriers   defender)
                           :admirals   (:player/admirals   defender)
                           :cmd-ships  (:player/cmd-ships  defender)
                           :stations   (:player/stations   defender)}
     :attacker-forces att-forces
     :defender-forces def-forces
     ;; Top-level roll/margin keys map to ground phase for backward compatibility
     :attacker-roll   (:att-roll ground-result)
     :defender-roll   (:def-roll ground-result)
     :attacker-wins?  att-wins?
     :margin          ground-margin
     ;; POOLED losses — see :attacker-counts above. :attacker-own-losses/:attacker-allies
     ;; split this back out to who actually lost what (see split-side-losses).
     :attacker-losses attacker-losses
     :attacker-own-losses (:own att-split)
     :attacker-allies      (:allies att-split)
     ;; POOLED losses — see :defender-counts above. :defender-own-losses/:defender-allies
     ;; split this back out to who actually lost what (see split-side-losses).
     :defender-losses defender-losses
     :defender-own-losses (:own def-split)
     :defender-allies      (:allies def-split)
     :planets-transferred planets-transferred
     :resources-captured  {:credits credits-captured
                           :food    food-captured
                           :fuel    fuel-captured}
     ;; Acquisition penalty (stability cost to attacker for captured planets)
     :attacker-stability-penalty capture-penalty
     ;; Phase sub-results for display
     :space-result    space-result
     :space-carryover carryover
     :ground-result   ground-result})))

;;;;
;;;; Strike Resolution
;;;;

(defn resolve-strike
  "Resolve a standoff strike: the attacker dispatches up to strike-max-dispatch cmd-ships, each
  destroying strike-damage-rate of the defender's non-station military. Dispatched ships may be
  intercepted independently by the defender's stations. Agents are dug in and dispersed, so they
  take losses at only strike-agent-mult of the normal damage rate. No planet capture or resource
  theft. UUIDs stored as strings for safe pr-str round-trip.
  [game game-map, attacker player-map, defender player-map] -> result-map"
  [game attacker defender]
  (let [damage-rate-per-ship (:game/strike-damage-rate       game)
        max-dispatch         (:game/strike-max-dispatch      game)
        interception-rate    (:game/strike-interception-rate game)
        interception-cap     (:game/strike-interception-cap  game)
        agent-mult           (:game/strike-agent-mult        game)
        committed            (:player/cmd-ships attacker)
        dispatched           (min max-dispatch committed)
        intercept-chance     (min interception-cap (* (:player/stations defender) interception-rate))
        ships-lost           (count (filter #(< % intercept-chance)
                                            (repeatedly dispatched #(Math/random))))
        ships-through        (- dispatched ships-lost)
        damage-rate          (* ships-through damage-rate-per-ship)]
    {:mode                :strike
     :attacker-id         (str (:xt/id attacker))
     :attacker-name       (:player/empire-name attacker)
     :defender-id         (str (:xt/id defender))
     :defender-name       (:player/empire-name defender)
     :defender-stations   (:player/stations defender)
     :cmd-ships-committed committed
     :cmd-ships-dispatched dispatched
     :cmd-ships-lost      ships-lost
     :damage-rate         damage-rate
     :defender-losses     (if (zero? committed)
                            {:soldiers 0 :transports 0 :generals 0
                             :fighters 0 :carriers 0  :admirals 0 :stations 0 :agents 0}
                            {:soldiers   (long (* damage-rate (:player/soldiers   defender)))
                             :transports (long (* damage-rate (:player/transports defender)))
                             :generals   (long (* damage-rate (:player/generals   defender)))
                             :fighters   (long (* damage-rate (:player/fighters   defender)))
                             :carriers   (long (* damage-rate (:player/carriers   defender)))
                             :admirals   (long (* damage-rate (:player/admirals   defender)))
                             :stations   (long (* damage-rate (:player/stations   defender)))
                             :agents     (long (* damage-rate agent-mult (:player/agents defender)))})}))


;;;;
;;;; Espionage Resolution
;;;;

(defn- op-failure-rate
  "Look up an espionage op's agent-defection rate from the game entity.

  [game game-map, op keyword] -> double"
  [game op]
  (case op
    :spy    (:game/spy-defection-rate    game)
    :incite (:game/incite-defection-rate game)
    :bomb   (:game/bomb-defection-rate   game)
    :defect (:game/defect-defection-rate game)))

(defn- effective-defense-agents
  "Apply the diminishing-returns soft cap to a defender's engaged agent count.
  Agents defend at face value up to the threshold T; surplus beyond T is raised to
  an exponent < 1, so each additional agent contributes less than the last.

  effective = agents                        when agents ≤ T
  effective = T + (agents − T)^exp          when agents > T

  [game game-map, agents number] -> double"
  [game agents]
  (let [t   (double (:game/espionage-defense-threshold game))
        exp (:game/espionage-defense-exponent game)]
    (if (<= agents t)
      (double agents)
      (+ t (Math/pow (- agents t) exp)))))

(defn- espionage-roll
  "Compute attacker/defender agent rolls and determine the winner.
  Returns {:att-roll float, :def-roll float, :att-wins? bool,
           :agents-lost long|nil, :agents-captured long|nil}.
  Both loss keys are nil on success. On failure:
    :agents-lost    — agents the attacker loses (always present, all ops).
    :agents-captured — agents the defender gains (= agents-lost for transfer ops;
                       0 for bomb, whose failed agents are destroyed, not captured).
  The optional def-mult scales the defender's agent count before the soft cap is applied.

  [game game-map, attacker player-map, defender player-map, op keyword] -> roll-map
  [game game-map, attacker player-map, defender player-map, op keyword, def-mult float] -> roll-map"
  ([game attacker defender op] (espionage-roll game attacker defender op 1.0))
  ([game attacker defender op def-mult]
   (let [variance    (:game/combat-variance game)
         defection-min (:game/espionage-defection-min game)
         att-agents  (:player/agents attacker)
         def-engaged (effective-defense-agents game (* (:player/agents defender) def-mult))
         att-roll    (* att-agents (random-factor variance))
         def-roll    (* def-engaged (random-factor variance))
         att-wins?   (> att-roll def-roll)
         rate        (op-failure-rate game op)
         transfer?   (not= op :bomb)]
     {:att-roll        att-roll
      :def-roll        def-roll
      :att-wins?       att-wins?
      :agents-lost     (when-not att-wins?
                         (min att-agents
                              (max defection-min
                                   (long (* att-agents rate)))))
      :agents-captured (when-not att-wins?
                         (if transfer?
                           (min att-agents
                                (max defection-min
                                     (long (* att-agents rate))))
                           0))})))

(defn resolve-espionage
  "Resolve an espionage attempt. Agent counts are compared with ±variance random rolls. Returns a
  result map including intel snapshot on success. UUIDs stored as strings for safe pr-str round-trip.

  [game game-map, attacker player-map, defender player-map] -> result-map"
  [game attacker defender]
  (let [{:keys [att-wins? agents-lost agents-captured]} (espionage-roll game attacker defender :spy)]
    {:op             "spy"
     :attacker-id    (str (:xt/id attacker))
     :defender-id    (str (:xt/id defender))
     :defender-name  (:player/empire-name defender)
     :attacker-wins? att-wins?
     :agents-lost    agents-lost
     :agents-captured agents-captured
     :intel (when att-wins?
              {:soldiers   (:player/soldiers   defender)
               :transports (:player/transports defender)
               :generals   (:player/generals   defender)
               :fighters   (:player/fighters   defender)
               :carriers   (:player/carriers   defender)
               :admirals   (:player/admirals   defender)
               :stations   (:player/stations   defender)
               :cmd-ships  (:player/cmd-ships  defender)
               :agents     (:player/agents     defender)})}))

(defn- incite-damage
  "Compute the stability damage a successful incite inflicts on a target.
  Two mechanisms limit the damage:
    1. Diminishing returns — damage scales with (stability / 100), so a healthy empire
       takes the full base hit while an already-shaky one barely moves.
    2. Hard floor — incite alone cannot push stability below incite-stability-floor (70).
       This keeps incited victims out of the breakaway-danger zone (~80%/turn planet loss
       at stability 0) and turns incite into sustained pressure rather than a kill.

  [game game-map, target-stability number] -> long"
  [game target-stability]
  (let [damage (:game/incite-stability-damage game)
        floor  (:game/incite-stability-floor  game)
        raw    (* damage (/ (double target-stability) 100.0))
        room   (max 0 (- target-stability floor))]
    (long (Math/round (double (min raw room))))))

(defn resolve-incite
  "Resolve an incite operation. Agent counts are compared with ±variance random rolls. On success,
  the defender's stability is damaged (diminishing with current stability, floored at 70).
  On failure, agents are captured. UUIDs stored as strings for safe pr-str round-trip.

  [game game-map, attacker player-map, defender player-map] -> result-map"
  [game attacker defender]
  (let [{:keys [att-wins? agents-lost agents-captured]} (espionage-roll game attacker defender :incite)]
    {:op               "incite"
     :attacker-id      (str (:xt/id attacker))
     :defender-id      (str (:xt/id defender))
     :defender-name    (:player/empire-name defender)
     :attacker-wins?   att-wins?
     :stability-damage (when att-wins? (incite-damage game (:player/stability defender)))
     :agents-lost      agents-lost
     :agents-captured  agents-captured}))

(defn resolve-bomb
  "Resolve a bombing operation against the target empire's ground and space forces.
  On success, soldiers, transports, fighters, and carriers are destroyed at a rate drawn
  uniformly from [bomb-damage-rate-lo, bomb-damage-rate-hi] — not a fixed percentage, so
  identical successful bombs still vary in how much damage they do.
  On failure, agents are captured. UUIDs stored as strings for safe pr-str round-trip.

  [game game-map, attacker player-map, defender player-map] -> result-map"
  [game attacker defender]
  (let [{:keys [att-wins? agents-lost agents-captured]} (espionage-roll game attacker defender :bomb)
        lo          (:game/bomb-damage-rate-lo game)
        hi          (:game/bomb-damage-rate-hi game)
        ;; Drawn once per bomb, the same way fate events draw their multiplier from [lo hi].
        damage-rate (+ lo (* (rand) (- hi lo)))]
    {:op                   "bomb"
     :attacker-id          (str (:xt/id attacker))
     :defender-id          (str (:xt/id defender))
     :defender-name        (:player/empire-name defender)
     :attacker-wins?       att-wins?
     :soldiers             (when att-wins? (long (* (:player/soldiers   defender) damage-rate)))
     :transports           (when att-wins? (long (* (:player/transports defender) damage-rate)))
     :fighters             (when att-wins? (long (* (:player/fighters   defender) damage-rate)))
     :carriers             (when att-wins? (long (* (:player/carriers   defender) damage-rate)))
     :agents-lost          agents-lost
     :agents-captured      agents-captured}))

(defn resolve-defect
  "Resolve a defection operation against the target empire's agent pool.
  Only 10% of the defender's agents defend, making this viable against agent-massing opponents.
  On success, a fraction of the defender's agents transfer to the attacker (capped).
  On failure, agents are captured. UUIDs stored as strings for safe pr-str round-trip.
  [game game-map, attacker player-map, defender player-map] -> result-map"
  [game attacker defender]
  (let [def-mult  (:game/defect-defense-multiplier game)
        rate      (:game/defect-transfer-rate      game)
        {:keys [att-wins? agents-lost agents-captured]} (espionage-roll game attacker defender :defect def-mult)]
    {:op               "defect"
     :attacker-id      (str (:xt/id attacker))
     :defender-id      (str (:xt/id defender))
     :defender-name    (:player/empire-name defender)
     :attacker-wins?   att-wins?
     :agents-lost      agents-lost
     :agents-captured  agents-captured
     ;; Transfer up to rate% of defender's agents, but no more than rate% of attacker's agents.
     ;; A large spy network is required to absorb a large defection.
     :agents-defected  (when att-wins?
                         (long (* rate (min (:player/agents defender)
                                           (:player/agents attacker)))))}))
