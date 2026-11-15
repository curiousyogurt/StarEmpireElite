;;;;;
;;;;; Resolution - Turn Event Resolution and Persistence
;;;;;
;;;;; Resolves all turn events (combat, espionage, population growth, stability) on the first
;;;;; outcomes page load, persisting results and caching them so page refreshes show identical
;;;;; results without re-rolling. Each step is idempotent: a cached result is returned without
;;;;; writing to the database again.
;;;;;
;;;;; Public API: resolve-turn!, calculate-stability-breakaway, calculate-stability-recovery
;;;;;

(ns com.star-empire-elite.resolution
  (:require [clojure.edn                      :as edn]
            [com.biffweb               :as biff]
            [com.star-empire-elite.combat     :as combat]
            [com.star-empire-elite.constants  :as const]
            [com.star-empire-elite.diplomacy  :as diplomacy]
            [com.star-empire-elite.events     :as events]
            [com.star-empire-elite.fate       :as fate]
            [com.star-empire-elite.utils      :as utils]
            [xtdb.api                         :as xt]))

;;;;
;;;; Helpers
;;;;

;;; A peace treaty only breaks for a hostile action — an Action-phase attack or an espionage
;;; attempt — against an *active* treaty partner — see diplomacy.clj's lifecycle doc comment
;;; for why a merely :proposed treaty is immune (it hasn't "arrived" yet). Called once per
;;; attack or espionage attempt, on the fresh-resolve path only. The treaty breaks whether or
;;; not the attack/espionage succeeds — the hostile act itself is what ends it.
;;;
;;; already-broken-id guards against a same-turn double break: resolve-combat and
;;; resolve-espionage both read alliances off the one (:biff/db ctx) snapshot resolve-turn
;;; captured for the whole turn, and resolve-combat's submit-tx (which sets the alliance to
;;; :broken) does not refresh that snapshot. So if the Action-phase attack already broke this
;;; same alliance, resolve-espionage's own read of it moments later would still see it as
;;; :active and break it a second time — producing a duplicate :treaty-broken news event (see
;;; resolve-turn). Passing the id resolve-combat already broke lets this call recognize "this
;;; one's already gone" instead of relying on the stale read.
(defn- break-treaty-if-active
  "If attacker-id and defender-id currently hold an active peace treaty, return the updated
  (now :broken) alliance map; else nil, including when that treaty's :xt/id is
  already-broken-id (it was already broken earlier this same turn resolution — see note
  above). Pure data — the caller adds :db/doc-type and includes it in the same submit-tx as
  the battle or espionage attempt, so the break applies atomically with it. alliances is
  attacker-id's own live alliances (already loaded by the caller — see resolve-combat's
  Invade/Raid branch, which also needs them for treaty-allies and would otherwise query the
  same (game-id, attacker-id) pair twice).

  [alliances seq-of-alliance-map (attacker-id's), attacker-id uuid, defender-id uuid,
   now Date, already-broken-id uuid-or-nil] -> alliance-map | nil"
  [alliances attacker-id defender-id now already-broken-id]
  (let [treaty (diplomacy/active-treaty-between alliances attacker-id defender-id)]
    (when (and treaty (not= (:xt/id treaty) already-broken-id))
      (diplomacy/break-by-attack treaty attacker-id now))))

(defn- treaty-allies
  "player-id's active allies, of any kind in kinds, who are eligible to join a fight against
  enemy-id: excludes enemy-id itself, any already-eliminated partner, and any partner who
  separately holds an active treaty with enemy-id — of either kind, peace or defence, say —
  rather than fight their own treaty partner (that treaty itself is untouched; sitting out
  isn't a hostile act, so nothing breaks). Help comes only from player-id's direct
  partners — it doesn't chain to a partner's own partners. kinds is a set (see
  const/kinds-where) rather than one named kind, so the defending side pulls in every kind
  whose allies defend and the attacking side every kind whose allies attack — a future kind
  with both capabilities needs no change here. alliances is player-id's own live alliances
  (already loaded by the caller, same reasoning as break-treaty-if-active above).

  Each returned ally's real :alliance/kind rides along (not assumed from kinds, which may
  contain more than one kind) — so a caller recording what kind of ally helped (see
  ally-update-tx) always stores the truth, not a guess.

  [db xtdb-db, game-id uuid, alliances seq-of-alliance-map (player-id's), kinds
   set-of-keyword, player-id uuid, enemy-id uuid] -> seq-of-{:player player-map, :kind keyword}"
  [db game-id alliances kinds player-id enemy-id]
  (let [ally-ids       (disj (diplomacy/partner-ids-of-kinds alliances player-id kinds) enemy-id)
        ;; One batched query for every candidate ally's OWN alliances, instead of a separate
        ;; alliances-for-player round-trip per ally — see diplomacy/alliances-for-players.
        ally-alliances (when (seq ally-ids) (diplomacy/alliances-for-players db game-id ally-ids))
        sits-out?      (fn [ally-id]
                          (some? (diplomacy/active-treaty-between ally-alliances ally-id enemy-id)))]
    (for [ally-id ally-ids
          :let [ally (xt/entity db ally-id)
                kind (:alliance/kind (diplomacy/active-treaty-between alliances player-id ally-id))]
          :when (and ally
                     (not= (:player/status ally) const/player-status-eliminated)
                     (not (sits-out? ally-id)))]
      {:player ally :kind kind})))

;;; One tx map per ally whose forces joined a fight — subtracts their losses, recomputes
;;; score, and records an alert-ready summary. role/kind are carried in the summary (not just
;;; implied) so a :full treaty's allies reuse this same function and the same
;;; :player/incoming-ally-battles field/alert/card regardless of which side they joined.
(defn- ally-update-tx
  "[ally player-map, game game-map, role keyword, kind keyword, battle-result battle-result-map,
   ally-result {:ally-id :ally-name :contributed :losses}] -> tx-map"
  [ally game role kind battle-result ally-result]
  (let [losses         (:losses ally-result)
        new-soldiers   (max 0 (- (:player/soldiers   ally) (:soldiers   losses 0)))
        new-transports (max 0 (- (:player/transports ally) (:transports losses 0)))
        new-generals   (max 0 (- (:player/generals   ally) (:generals   losses 0)))
        new-fighters   (max 0 (- (:player/fighters   ally) (:fighters   losses 0)))
        new-carriers   (max 0 (- (:player/carriers   ally) (:carriers   losses 0)))
        new-admirals   (max 0 (- (:player/admirals   ally) (:admirals   losses 0)))
        summary        (pr-str {:role            role
                                 :kind            kind
                                 :attacker-name   (:attacker-name battle-result)
                                 :defender-name   (:defender-name battle-result)
                                 :mode            (:mode battle-result)
                                 :attacker-wins?  (:attacker-wins? battle-result)
                                 :contributed     (:contributed ally-result)
                                 :losses          losses
                                 ;; So the ally's own outcomes card can show the OTHER side's
                                 ;; OWN loss (never pooled with the opponent's own allies, if
                                 ;; any — same own-vs-pooled principle as combat-card's
                                 ;; opp-losses) as the main right-column figure, with the
                                 ;; opponent's own allies' share derived by subtracting this
                                 ;; from the pooled fields right below — see
                                 ;; outcomes/ally-battle-card. A defending ally's opponent is
                                 ;; the attacker, an attacking ally's opponent is the defender.
                                 :attacker-own-losses (:attacker-own-losses battle-result)
                                 :defender-own-losses (:defender-own-losses battle-result)
                                 ;; POOLED — the whole opposing side's loss, including any of
                                 ;; their own treaty allies. Kept alongside the -own- fields
                                 ;; above so ally-battle-card can derive "how much the
                                 ;; opponent's own allies absorbed" the same way it derives
                                 ;; its own teammates' share below (pooled minus own).
                                 :attacker-losses (:attacker-losses battle-result)
                                 :defender-losses (:defender-losses battle-result)
                                 ;; So the ally's own card can also show its TEAMMATES'
                                 ;; (the real combatant plus any co-allies) lumped
                                 ;; contribution/loss, by subtracting this ally's own
                                 ;; :contributed/:losses above from the whole side's pooled
                                 ;; totals — see outcomes/ally-battle-card.
                                 :attacker-counts (:attacker-counts battle-result)
                                 :defender-counts (:defender-counts battle-result)})]
    {:db/doc-type        :player
     :db/op              :update
     :xt/id              (:xt/id ally)
     :player/soldiers    new-soldiers
     :player/transports  new-transports
     :player/generals    new-generals
     :player/fighters    new-fighters
     :player/carriers    new-carriers
     :player/admirals    new-admirals
     :player/score       (utils/calculate-score
                            game (assoc ally
                                   :player/soldiers   new-soldiers :player/transports new-transports
                                   :player/generals   new-generals :player/fighters   new-fighters
                                   :player/carriers   new-carriers :player/admirals   new-admirals))
     :player/incoming-ally-battles
     (utils/capped-conj (:player/incoming-ally-battles ally) summary)
     :player/incoming-seq (utils/next-incoming-seq ally 1)}))

;;;;
;;;; Stability Calculations
;;;;

;;; Keys a breakaway draws down by the same fraction as planets. Agents are excluded because
;;; they're the espionage track (already lost/gained via spy, bomb, defect); galaxars is
;;; excluded as a premium/rare resource that shouldn't be swept up in a stability roll.
(def breakaway-loss-keys
  [:player/population :player/credits :player/food :player/fuel
   :player/soldiers :player/transports :player/fighters :player/carriers
   :player/cmd-ships :player/stations :player/generals :player/admirals])

(defn- distribute-breakaway-planets
  "Distribute n planet losses proportionally across ore/erg/mil counts.
  Uses largest-remainder method so the total always equals n exactly.

  [ore int, erg int, mil int, n int] -> {:ore int, :erg int, :mil int}"
  [ore erg mil n]
  (let [total (+ ore erg mil)]
    (if (zero? total)
      {:ore 0 :erg 0 :mil 0}
      (let [ore-frac (* n (/ (double ore) total))
            erg-frac (* n (/ (double erg) total))
            mil-frac (* n (/ (double mil) total))
            ore-base (long ore-frac)
            erg-base (long erg-frac)
            mil-base (long mil-frac)
            remainder (- n ore-base erg-base mil-base)
            by-frac  (sort-by second >
                       [[:ore (- ore-frac ore-base)]
                        [:erg (- erg-frac erg-base)]
                        [:mil (- mil-frac mil-base)]])
            extras   (set (map first (take remainder by-frac)))]
        {:ore (min ore (+ ore-base (if (extras :ore) 1 0)))
         :erg (min erg (+ erg-base (if (extras :erg) 1 0)))
         :mil (min mil (+ mil-base (if (extras :mil) 1 0)))}))))

(defn calculate-stability-breakaway
  "Roll for a stability breakaway event. Returns a result map whether or not
  a breakaway occurs; :triggered? indicates whether the empire fractured.

  On trigger, the same :fraction is applied to planets and to every key in
  breakaway-loss-keys. Planets round up (so a trigger always costs at least one
  planet) while population/resources/units round down — a small stockpile
  shouldn't be wiped out by rounding the way a single planet unavoidably is.

  [player player-map, game game-map] -> result-map"
  [player game]
  (let [stability  (:player/stability player)
        threshold  (:game/stability-breakaway-threshold game)
        cap        (/ (:game/stability-breakaway-cap game) 100.0)
        roll       (inc (rand-int 100))
        triggered? (> roll (+ stability threshold))]
    (if-not triggered?
      {:roll roll :stability stability :triggered? false}
      (let [ore   (:player/ore-planets player)
            erg   (:player/erg-planets player)
            mil   (:player/mil-planets player)
            total (+ ore erg mil)
            fraction      (min cap (/ (double (- roll stability threshold)) 100.0))
            planets-lost  (max 1 (long (Math/ceil (* fraction total))))
            lost          (distribute-breakaway-planets ore erg mil planets-lost)
            resources-lost (into {}
                             (map (fn [k] [k (long (* fraction (get player k 0)))]))
                             breakaway-loss-keys)]
        {:roll           roll
         :stability      stability
         :triggered?     true
         :fraction       fraction
         :ore-lost       (:ore lost)
         :erg-lost       (:erg lost)
         :mil-lost       (:mil lost)
         :total-lost     planets-lost
         :resources-lost resources-lost}))))

(defn- breakaway-player-updates
  "Compute the post-breakaway :player/* values for a triggered result.
  Pure — resolve-stability-breakaway applies these via tx and to the in-memory player.

  [player player-map, result triggered-result-map] -> player-map"
  [player result]
  (merge
    {:player/ore-planets (- (:player/ore-planets player) (:ore-lost result))
     :player/erg-planets (- (:player/erg-planets player) (:erg-lost result))
     :player/mil-planets (- (:player/mil-planets player) (:mil-lost result))}
    (into {}
      (map (fn [[k lost]] [k (- (get player k 0) lost)]))
      (:resources-lost result))))

(defn calculate-stability-recovery
  "Roll for a stability recovery event. Only call when expenses were fully paid
  and stability is below 100. Triggers if roll < max(stability, 50), so higher
  stability means a greater chance of recovery, with a 50% floor.

  [player player-map, game game-map] -> result-map"
  [player game]
  (let [stability  (:player/stability player)
        amount     (:game/stability-recovery-amount game)
        floor      (:game/stability-recovery-floor game)
        roll       (inc (rand-int 100))
        target     (max stability floor)
        triggered? (< roll target)]
    {:roll       roll
     :stability  stability
     :triggered? triggered?
     :amount     (when triggered? (min amount (- 100 stability)))}))

;;;;
;;;; Resolution Steps
;;;;

(defn- resolve-combat
  "Resolve combat on first load; return cached result on refresh.
  Returns [result updated-player broken-alliance] where result is nil if no attack was
  pending, and broken-alliance is the now-:broken alliance map if this attack broke an
  active peace treaty (nil otherwise, including on every cache-hit — the break, like the
  battle, only happens once, on first resolve)."
  [ctx player-id player game]
  (let [db             (:biff/db ctx)
        pending-attack (:player/pending-attack player)
        mode           (:player/pending-attack-mode player)
        stored-battle  (some-> (:player/last-battle-result player) edn/read-string)]
    (if-not pending-attack
      [nil player nil]
      (let [defender (xt/entity db pending-attack)]
        (if (and stored-battle (= (:defender-id stored-battle) (str pending-attack)))
          ;; Cache hit — changes already applied; player entity is fresh on this request
          [stored-battle player nil]
          (if (= mode :strike)
            ;; --- Strike branch ---
            (let [raw-result    (combat/resolve-strike game player defender)
                  ;; already-broken-id is nil: Action phase resolves first, so nothing could
                  ;; already be broken this turn yet (see break-treaty-if-active above).
                  broken-alliance (break-treaty-if-active
                                    (diplomacy/alliances-for-player db (:player/game player) player-id)
                                    player-id (:xt/id defender) (java.util.Date.) nil)
                  result        (cond-> raw-result
                                  broken-alliance (assoc :treaty-broken? true
                                                          :treaty-broken-kind (:alliance/kind broken-alliance)))
                  dl            (:defender-losses result)
                  ships-lost    (:cmd-ships-lost result)
                  att-cmd-ships (max 0 (- (:player/cmd-ships player) ships-lost))
                  def-soldiers   (max 0 (- (:player/soldiers   defender) (:soldiers   dl)))
                  def-transports (max 0 (- (:player/transports defender) (:transports dl)))
                  def-generals   (max 0 (- (:player/generals   defender) (:generals   dl)))
                  def-fighters   (max 0 (- (:player/fighters   defender) (:fighters   dl)))
                  def-carriers   (max 0 (- (:player/carriers   defender) (:carriers   dl)))
                  def-admirals   (max 0 (- (:player/admirals   defender) (:admirals   dl)))
                  def-stations   (max 0 (- (:player/stations   defender) (:stations   dl)))
                  def-agents     (max 0 (- (:player/agents     defender) (:agents     dl)))]
              (biff/submit-tx
                ctx
                (cond->
                  [{:db/doc-type :player :db/op :update :xt/id player-id
                    :player/last-battle-result (pr-str result)
                    :player/cmd-ships att-cmd-ships
                    :player/score     (utils/calculate-score
                                        game (assoc player :player/cmd-ships att-cmd-ships))}
                   {:db/doc-type :player :db/op :update :xt/id (:xt/id defender)
                    :player/soldiers   def-soldiers
                    :player/transports def-transports
                    :player/generals   def-generals
                    :player/fighters   def-fighters
                    :player/carriers   def-carriers
                    :player/admirals   def-admirals
                    :player/stations   def-stations
                    :player/agents     def-agents
                    :player/score      (utils/calculate-score
                                         game (assoc defender
                                           :player/soldiers   def-soldiers
                                           :player/generals   def-generals
                                           :player/fighters   def-fighters
                                           :player/admirals   def-admirals
                                           :player/stations   def-stations
                                           :player/agents     def-agents))
                    :player/incoming-attacks
                    (utils/capped-conj (:player/incoming-attacks defender) (pr-str result))
                    ;; One new ACTION alert row, plus a DIPLOMACY row when this strike also
                    ;; broke an active peace treaty — see utils/next-incoming-seq.
                    :player/incoming-seq
                    (utils/next-incoming-seq defender (if broken-alliance 2 1))}]
                  broken-alliance (conj (assoc broken-alliance :db/doc-type :alliance))))
              [result (assoc player :player/cmd-ships att-cmd-ships) broken-alliance])
            ;; --- Invade / Raid branch ---
            (let [;; Both sides' active treaty allies (if any) are pooled into their
                  ;; respective fighting force for the whole engagement — see
                  ;; combat/resolve-combat's :defender-allies/:attacker-allies options.
                  ;; Strike has no unit-vs-unit battle, so only invade/raid ever gather
                  ;; allies. kinds are picked by capability (const/kinds-where), not by name,
                  ;; so a :full treaty's allies join either side automatically.
                  ;; def-alliances/att-alliances are each loaded once and reused below —
                  ;; att-alliances also by break-treaty-if-active just below, instead of
                  ;; that querying the same (game-id, player-id) pair a second time.
                  def-alliances (diplomacy/alliances-for-player db (:player/game player) (:xt/id defender))
                  att-alliances (diplomacy/alliances-for-player db (:player/game player) player-id)
                  def-allies (treaty-allies db (:player/game player) def-alliances
                                            (const/kinds-where :defends?) (:xt/id defender) player-id)
                  att-allies (treaty-allies db (:player/game player) att-alliances
                                            (const/kinds-where :attacks?) player-id (:xt/id defender))
                  result  (combat/resolve-combat game player defender mode
                                                  {:defender-allies (map :player def-allies)
                                                   :attacker-allies (map :player att-allies)})
                  ;; Each side's own share of its pooled loss — see :attacker-own-losses/
                  ;; :defender-own-losses in combat/resolve-combat. Each ally's own share is
                  ;; applied separately below (see ally-txs), never subtracted from the real
                  ;; attacker/defender here.
                  al      (:attacker-own-losses result)
                  dl      (:defender-own-losses result)
                  raw-pt  (or (:planets-transferred result) {:mil 0 :erg 0 :ore 0})
                  pt-mil  (min (:mil raw-pt) (:player/mil-planets defender))
                  pt-erg  (min (:erg raw-pt) (:player/erg-planets defender))
                  pt-ore  (min (:ore raw-pt) (:player/ore-planets defender))
                  ;; already-broken-id is nil here too — see the strike branch above.
                  broken-alliance (break-treaty-if-active
                                    att-alliances player-id (:xt/id defender) (java.util.Date.) nil)
                  capped       (cond-> (assoc result :planets-transferred {:mil pt-mil :erg pt-erg :ore pt-ore})
                                 broken-alliance (assoc :treaty-broken? true
                                                         :treaty-broken-kind (:alliance/kind broken-alliance)))
                  rc           (or (:resources-captured capped) {:credits 0 :food 0 :fuel 0})
                  rc-credits   (:credits rc)
                  rc-food      (:food    rc)
                  rc-fuel      (:fuel    rc)
                  att-soldiers   (max 0 (- (:player/soldiers   player) (:soldiers   al)))
                  att-transports (max 0 (- (:player/transports player) (:transports al)))
                  att-generals   (max 0 (- (:player/generals   player) (:generals   al)))
                  att-fighters   (max 0 (- (:player/fighters   player) (:fighters   al)))
                  att-carriers   (max 0 (- (:player/carriers   player) (:carriers   al)))
                  att-admirals   (max 0 (- (:player/admirals   player) (:admirals   al)))
                  att-cmd-ships  (max 0 (- (:player/cmd-ships  player) (:cmd-ships  al)))
                  att-mil-plts   (+ (:player/mil-planets  player) pt-mil)
                  att-erg-plts   (+ (:player/erg-planets  player) pt-erg)
                  att-ore-plts   (+ (:player/ore-planets  player) pt-ore)
                  att-credits    (+ (:player/credits      player) rc-credits)
                  att-food       (+ (:player/food         player) rc-food)
                  att-fuel       (+ (:player/fuel         player) rc-fuel)
                  def-soldiers   (max 0 (- (:player/soldiers    defender) (:soldiers   dl)))
                  def-transports (max 0 (- (:player/transports  defender) (:transports dl)))
                  def-generals   (max 0 (- (:player/generals    defender) (:generals   dl)))
                  def-fighters   (max 0 (- (:player/fighters    defender) (:fighters   dl)))
                  def-carriers   (max 0 (- (:player/carriers    defender) (:carriers   dl)))
                  def-admirals   (max 0 (- (:player/admirals    defender) (:admirals   dl)))
                  def-cmd-ships  (max 0 (- (:player/cmd-ships   defender) (:cmd-ships  dl)))
                  def-stations   (max 0 (- (:player/stations    defender) (:stations   dl)))
                  def-mil-plts   (max 0 (- (:player/mil-planets defender) pt-mil))
                  def-erg-plts   (max 0 (- (:player/erg-planets defender) pt-erg))
                  def-ore-plts   (max 0 (- (:player/ore-planets defender) pt-ore))
                  def-credits    (max 0 (- (:player/credits     defender) rc-credits))
                  def-food       (max 0 (- (:player/food        defender) rc-food))
                  def-fuel       (max 0 (- (:player/fuel        defender) rc-fuel))
                  ;; One tx map per treaty ally whose forces joined this fight (see
                  ;; ally-update-tx) — matched back to the {:player :kind} entries in
                  ;; def-allies/att-allies above by :ally-id, since :defender-allies/
                  ;; :attacker-allies only carry each ally's id/name/contribution/losses,
                  ;; not their full player map or their treaty's real kind. Using each
                  ;; ally's actual :alliance/kind here (not a hard-coded :defence/:offence)
                  ;; is what let a :full treaty's allies reuse ally-update-tx with no
                  ;; change to this call site.
                  def-ally-txs (for [ally-result (:defender-allies capped)
                                     :let [entry (first (filter #(= (:xt/id (:player %)) (:ally-id ally-result))
                                                                def-allies))]
                                     :when entry]
                                 (ally-update-tx (:player entry) game :defending (:kind entry) capped ally-result))
                  att-ally-txs (for [ally-result (:attacker-allies capped)
                                     :let [entry (first (filter #(= (:xt/id (:player %)) (:ally-id ally-result))
                                                                att-allies))]
                                     :when entry]
                                 (ally-update-tx (:player entry) game :attacking (:kind entry) capped ally-result))]
              (biff/submit-tx
                ctx
                (into
                (cond->
                [{:db/doc-type :player :db/op :update :xt/id player-id
                  :player/last-battle-result (pr-str capped)
                  :player/soldiers     att-soldiers
                  :player/transports   att-transports
                  :player/generals     att-generals
                  :player/fighters     att-fighters
                  :player/carriers     att-carriers
                  :player/admirals     att-admirals
                  :player/cmd-ships    att-cmd-ships
                  :player/mil-planets  att-mil-plts
                  :player/erg-planets  att-erg-plts
                  :player/ore-planets  att-ore-plts
                  :player/credits      att-credits
                  :player/food         att-food
                  :player/fuel         att-fuel
                  :player/score        (utils/calculate-score
                                         game (assoc player
                                           :player/soldiers     att-soldiers
                                           :player/generals     att-generals
                                           :player/fighters     att-fighters
                                           :player/admirals     att-admirals
                                           :player/cmd-ships    att-cmd-ships
                                           :player/mil-planets  att-mil-plts
                                           :player/erg-planets  att-erg-plts
                                           :player/ore-planets  att-ore-plts
                                           :player/credits      att-credits
                                           :player/food         att-food
                                           :player/fuel         att-fuel))}
                 {:db/doc-type :player :db/op :update :xt/id (:xt/id defender)
                  :player/soldiers     def-soldiers
                  :player/transports   def-transports
                  :player/generals     def-generals
                  :player/fighters     def-fighters
                  :player/carriers     def-carriers
                  :player/admirals     def-admirals
                  :player/cmd-ships    def-cmd-ships
                  :player/stations     def-stations
                  :player/mil-planets  def-mil-plts
                  :player/erg-planets  def-erg-plts
                  :player/ore-planets  def-ore-plts
                  :player/credits      def-credits
                  :player/food         def-food
                  :player/fuel         def-fuel
                  :player/score        (utils/calculate-score
                                         game (assoc defender
                                           :player/soldiers     def-soldiers
                                           :player/generals     def-generals
                                           :player/fighters     def-fighters
                                           :player/admirals     def-admirals
                                           :player/cmd-ships    def-cmd-ships
                                           :player/stations     def-stations
                                           :player/mil-planets  def-mil-plts
                                           :player/erg-planets  def-erg-plts
                                           :player/ore-planets  def-ore-plts
                                           :player/credits      def-credits
                                           :player/food         def-food
                                           :player/fuel         def-fuel))
                  :player/incoming-attacks
                  (utils/capped-conj (:player/incoming-attacks defender) (pr-str capped))
                  ;; See the strike branch above for why this counts separately from the
                  ;; capped incoming-attacks vector.
                  :player/incoming-seq
                  (utils/next-incoming-seq defender (if broken-alliance 2 1))}]
                  broken-alliance (conj (assoc broken-alliance :db/doc-type :alliance)))
                (concat def-ally-txs att-ally-txs)))
              [capped
               (merge player
                      {:player/soldiers     att-soldiers
                       :player/transports   att-transports
                       :player/generals     att-generals
                       :player/fighters     att-fighters
                       :player/carriers     att-carriers
                       :player/admirals     att-admirals
                       :player/cmd-ships    att-cmd-ships
                       :player/mil-planets  att-mil-plts
                       :player/erg-planets  att-erg-plts
                       :player/ore-planets  att-ore-plts
                       :player/credits      att-credits
                       :player/food         att-food
                       :player/fuel         att-fuel})
               broken-alliance])))))))

(defn- resolve-espionage
  "Resolve espionage on first load; return cached result on refresh.
  Returns [result updated-player broken-alliance] where result is nil if no espionage was
  pending, and broken-alliance is the now-:broken alliance map if this espionage attempt
  broke an active peace treaty with the target (nil otherwise, including on every cache-hit
  — the break, like the attempt itself, only happens once, on first resolve). The treaty
  breaks whether the attempt succeeds or fails — see break-treaty-if-active above.

  combat-broken-alliance is whatever resolve-combat broke earlier this same turn resolution
  (or nil) — passed through so that an espionage attempt against the very same ally an
  Action-phase attack just broke a treaty with doesn't break it again and double the
  :treaty-broken news event; see break-treaty-if-active's already-broken-id note."
  [ctx player-id player game combat-broken-alliance]
  (let [db                   (:biff/db ctx)
        pending-espionage    (:player/pending-espionage player)
        pending-espionage-op (:player/pending-espionage-op player)
        stored-espionage     (some-> (:player/last-espionage-result player) edn/read-string)]
    (if-not pending-espionage
      [nil player nil]
      (let [target (xt/entity db pending-espionage)]
        (if (and stored-espionage (= (:defender-id stored-espionage) (str pending-espionage)))
          ;; Cache hit — changes already applied on first load
          [stored-espionage player nil]
          ;; Fresh resolve
          (let [incite?     (= pending-espionage-op "incite")
                bomb?       (= pending-espionage-op "bomb")
                defect?     (= pending-espionage-op "defect")
                broken-alliance (break-treaty-if-active
                                   (diplomacy/alliances-for-player db (:player/game player) player-id)
                                   player-id (:xt/id target) (java.util.Date.)
                                   (:xt/id combat-broken-alliance))
                raw-result  (cond
                              incite?  (combat/resolve-incite    game player target)
                              bomb?    (combat/resolve-bomb      game player target)
                              defect?  (combat/resolve-defect    game player target)
                              :else    (combat/resolve-espionage game player target))
                result      (cond-> raw-result
                              broken-alliance (assoc :treaty-broken? true
                                                      :treaty-broken-kind (:alliance/kind broken-alliance)))
                att-wins?      (:attacker-wins? result)
                agents-lost    (or (:agents-lost result) 0)
                agents-captured (or (:agents-captured result) 0)
                stab-dmg       (or (:stability-damage result) 0)
                ;; combat/resolve-* only ever sets :agents-lost when the attacker loses (see
                ;; combat.clj), so the fail branch and the incite/bomb/defect branches (each
                ;; gated on att-wins?) can never both fire for the same resolve — at most one
                ;; of these four ever applies. A plain successful "spy" leaves none of them
                ;; set at all (spying success is silent), which is why treaty-fields below is
                ;; merged in rather than being its own branch here: it's the one update that
                ;; can fire independently of (or together with) whichever op-fields above do.
                op-fields   (cond
                              (pos? agents-lost)
                              {:player/agents (+ (or (:player/agents target) 0) agents-captured)
                               :player/incoming-espionage-fails
                               (utils/capped-conj (:player/incoming-espionage-fails target)
                                            (cond incite? "incite" bomb? "bomb" defect? "defect" :else "spy"))
                               :player/incoming-espionage-agents-gained
                               (+ (or (:player/incoming-espionage-agents-gained target) 0) agents-captured)}

                              (and incite? att-wins? (pos? stab-dmg))
                              {:player/stability (max 0 (- (:player/stability target) stab-dmg))
                               :player/incoming-incite-stability-lost
                               (+ (or (:player/incoming-incite-stability-lost target) 0) stab-dmg)}

                              (and bomb? att-wins?)
                              (let [sd           (or (:soldiers   result) 0)
                                    td           (or (:transports result) 0)
                                    fd           (or (:fighters   result) 0)
                                    cd           (or (:carriers   result) 0)
                                    new-soldiers (max 0 (- (:player/soldiers target) sd))
                                    new-fighters (max 0 (- (:player/fighters target) fd))]
                                {:player/soldiers   new-soldiers
                                 :player/transports (max 0 (- (:player/transports target) td))
                                 :player/fighters   new-fighters
                                 :player/carriers   (max 0 (- (:player/carriers   target) cd))
                                 :player/score      (utils/calculate-score
                                                      game (assoc target
                                                        :player/soldiers new-soldiers
                                                        :player/fighters new-fighters))
                                 :player/incoming-bomb-result
                                 (pr-str {:attacker-name (:player/empire-name player)
                                          :soldiers      sd
                                          :transports    td
                                          :fighters      fd
                                          :carriers      cd})})

                              (and defect? att-wins?)
                              (let [n (or (:agents-defected result) 0)]
                                {:player/agents (max 0 (- (or (:player/agents target) 0) n))
                                 :player/incoming-defect-agents-lost
                                 (+ (or (:player/incoming-defect-agents-lost target) 0) n)}))
                treaty-fields (when broken-alliance
                                {:player/incoming-espionage-treaty-broken
                                 (utils/capped-conj (:player/incoming-espionage-treaty-broken target)
                                                     (:player/empire-name player))})
                ;; op-fields and treaty-fields never collide on a key, so merging them is safe
                ;; and keeps every :xt/id target update inside this ONE map — biff's :db/op
                ;; :update builds one match+put pair per map, so two separate maps updating
                ;; the same entity in one submit-tx would have the second map's match checked
                ;; against a stale pre-tx snapshot that the first map's put already changed, a
                ;; deterministic failure retries can't fix. :player/incoming-seq is bumped once
                ;; per distinct alert row this map is about to add (the op result, and/or the
                ;; treaty-broken notice).
                target-fields (merge op-fields treaty-fields)
                alert-count   (+ (if op-fields 1 0) (if treaty-fields 1 0))]
            (biff/submit-tx
              ctx
              (remove nil?
                      [{:db/doc-type :player :db/op :update :xt/id player-id
                        :player/last-espionage-result (pr-str result)
                        :player/agents (max 0 (- (:player/agents player) agents-lost))}
                       (when target-fields
                         (merge {:db/doc-type :player :db/op :update :xt/id (:xt/id target)
                                 :player/incoming-seq (utils/next-incoming-seq target alert-count)}
                                target-fields))
                       (when broken-alliance (assoc broken-alliance :db/doc-type :alliance))]))
            (let [agents-gained (if (and defect? att-wins?) (or (:agents-defected result) 0) 0)]
              [result
               (assoc player :player/agents
                      (max 0 (+ (- (:player/agents player) agents-lost) agents-gained)))
               broken-alliance])))))))

(defn- resolve-population
  "Resolve population growth on first load; return cached result on refresh.
  Returns [growth updated-player] where growth is the population increase (may be 0)."
  [ctx player-id player game]
  (let [cached (:player/last-population-growth player)]
    (if (some? cached)
      [cached player]
      (let [capacity-per-planet (:game/pop-capacity-per-planet game)
            growth-rate         (:game/pop-growth-rate         game)
            growth-per-planet   (:game/pop-growth-per-planet   game)
            random-min          (:game/pop-random-min          game)
            random-max          (:game/pop-random-max          game)
            pop      (:player/population player)
            planets  (+ (:player/ore-planets  player)
                        (:player/erg-planets  player)
                        (:player/mil-planets  player))
            capacity (* planets capacity-per-planet)
            raw      (+ (* pop growth-rate)
                        (* planets growth-per-planet))
            crowding (if (zero? capacity) 0.0 (max 0.0 (- 1.0 (/ pop capacity))))
            rnd         (+ random-min
                           (* (rand) (- random-max random-min)))
            raw-growth  (* raw crowding rnd)
            growth-int  (long raw-growth)
            growth-frac (- raw-growth growth-int)
            growth      (max 0 (+ growth-int (if (< (rand) growth-frac) 1 0)))]
        (biff/submit-tx ctx
                        [{:db/doc-type :player :db/op :update :xt/id player-id
                          :player/population             (+ pop growth)
                          :player/last-population-growth growth}])
        [growth (-> player
                    (assoc :player/population             (+ pop growth))
                    (assoc :player/last-population-growth growth))]))))

(defn- resolve-expense-penalty
  "Apply the expense stability penalty on first load; return cached result on refresh.
  Returns [penalty updated-player] where penalty is nil if no penalty applies."
  [ctx player-id player _game]
  (let [pending-penalty (:player/expense-stability-penalty player)
        last-penalty    (:player/last-expense-stability-penalty player)]
    (cond
      (some? last-penalty)
      [last-penalty player]

      (or (nil? pending-penalty) (zero? pending-penalty))
      [nil player]

      :else
      (let [new-stability (max 0 (- (:player/stability player) pending-penalty))]
        (biff/submit-tx ctx
                        [{:db/doc-type                           :player
                          :db/op                                 :update
                          :xt/id                                 player-id
                          :player/stability                      new-stability
                          :player/last-expense-stability-penalty pending-penalty
                          :player/expense-stability-penalty      nil}])
        [pending-penalty (-> player
                              (assoc :player/stability                      new-stability)
                              (assoc :player/last-expense-stability-penalty pending-penalty))]))))

(defn- resolve-stability-breakaway
  "Roll for a stability breakaway on first load; return cached result on refresh.
  Returns [result updated-player]."
  [ctx player-id player game]
  (let [stored (some-> (:player/last-stability-breakaway player) edn/read-string)]
    (if (some? stored)
      [stored player]
      (let [result (calculate-stability-breakaway player game)]
        (if-not (:triggered? result)
          (do (biff/submit-tx ctx
                              [{:db/doc-type                     :player
                                :db/op                           :update
                                :xt/id                           player-id
                                :player/last-stability-breakaway (pr-str result)}])
              [result player])
          (let [updates (breakaway-player-updates player result)]
            (biff/submit-tx ctx
                            [(merge
                               {:db/doc-type                     :player
                                :db/op                           :update
                                :xt/id                           player-id
                                :player/last-stability-breakaway (pr-str result)}
                               updates)])
            [result (merge player updates)]))))))

(defn- resolve-stability-recovery
  "Roll for a stability recovery on first load; return cached result on refresh.
  Only eligible when expenses were fully paid and no breakaway triggered this turn.
  Returns [result updated-player] where result is nil if not eligible."
  [ctx player-id player game pending-penalty breakaway-result]
  (let [stored             (some-> (:player/last-stability-recovery player) edn/read-string)
        recovery-eligible? (and (some? pending-penalty)
                                (zero? pending-penalty)
                                (not (:triggered? breakaway-result))
                                (< (:player/stability player) 100))]
    (cond
      (some? stored)
      [stored player]

      (not recovery-eligible?)
      [nil player]

      :else
      (let [result (calculate-stability-recovery player game)]
        (if-not (:triggered? result)
          (do (biff/submit-tx ctx
                              [{:db/doc-type                    :player
                                :db/op                          :update
                                :xt/id                          player-id
                                :player/last-stability-recovery (pr-str result)}])
              [result player])
          (let [new-stability (min 100 (+ (:player/stability player) (:amount result)))]
            (biff/submit-tx ctx
                            [{:db/doc-type                    :player
                              :db/op                          :update
                              :xt/id                          player-id
                              :player/stability               new-stability
                              :player/last-stability-recovery (pr-str result)}])
            [result (assoc player :player/stability new-stability)]))))))

(defn- resolve-capture-penalty
  "Apply the acquisition stability penalty on first load; return cached result on refresh.
  Runs after breakaway and recovery so it doesn't affect this turn's breakaway roll —
  the reduced stability persists into next turn.
  Returns [penalty updated-player] where penalty is nil if no penalty applies.

  [ctx ring-ctx, player-id uuid, player player-map, battle-result map|nil] -> [int|nil player-map]"
  [ctx player-id player battle-result]
  (let [last-penalty (:player/last-capture-stability-penalty player)]
    (cond
      (some? last-penalty)
      [last-penalty player]

      (or (nil? battle-result)
          (nil? (:attacker-stability-penalty battle-result))
          (zero? (:attacker-stability-penalty battle-result)))
      [nil player]

      :else
      (let [penalty       (:attacker-stability-penalty battle-result)
            new-stability (max 0 (- (:player/stability player) penalty))]
        (biff/submit-tx ctx
          [{:db/doc-type                          :player
            :db/op                                :update
            :xt/id                                player-id
            :player/stability                     new-stability
            :player/last-capture-stability-penalty penalty}])
        [penalty (-> player
                     (assoc :player/stability                      new-stability)
                     (assoc :player/last-capture-stability-penalty penalty))]))))

(defn- resolve-fate
  "Roll for a fate event on first load; return cached result on refresh.
  Skips entirely for an eliminated or zero-planet player — they have nothing to lose or gain.
  Passes rand as the rng so the roll is non-deterministic in production.
  Returns [result updated-player] where result is nil if no event triggered."
  [ctx player-id player game total-planets]
  (let [cached (some-> (:player/last-fate-result player) edn/read-string)]
    (cond
      ;; Cache hit — result already applied on a prior page load.
      (some? (:player/last-fate-result player))
      [cached player]

      ;; Skip for eliminated or zero-planet players.
      (zero? total-planets)
      [nil player]

      :else
      (let [db     (:biff/db ctx)
            others (utils/get-other-players db (:player/game player) player-id)
            ;; active = this player + non-eliminated others in the same game.
            active (cons player others)
            result (fate/roll-fate player game active rand)]
        (if (nil? result)
          ;; No event — cache nil so refreshes skip the roll.
          (do (biff/submit-tx ctx
                [{:db/doc-type              :player
                  :db/op                    :update
                  :xt/id                    player-id
                  :player/last-fate-result  (pr-str nil)}])
              [nil player])
          ;; Event triggered — apply each delta, clamp to zero, update player.
          (let [effect      (:effect result)
                spill       (:stability-spill result 0)
                total-planets-now total-planets
                resourced-player
                (reduce (fn [p [k delta]]
                          (let [cur (get p k 0)
                                raw (max 0 (+ cur delta))
                                ;; Migration wave: clamp population to planet capacity.
                                new (if (= k :player/population)
                                      (min raw (* total-planets-now
                                               (:game/pop-capacity-per-planet game)))
                                      raw)]
                            (assoc p k (long new))))
                        player
                        effect)
                ;; Whatever the disaster couldn't collect (already spent down) costs stability
                ;; instead of being forgiven — see fate/entry-stability-spill.
                new-player
                (if (pos? spill)
                  (update resourced-player :player/stability #(max 0 (- (or % 0) spill)))
                  resourced-player)
                updates (into {:db/doc-type             :player
                               :db/op                   :update
                               :xt/id                   player-id
                               :player/last-fate-result (pr-str result)}
                              (cond-> (for [[k _] effect] [k (get new-player k)])
                                (pos? spill) (conj [:player/stability (:player/stability new-player)])))]
            (biff/submit-tx ctx [updates])
            [result new-player]))))))

;;;;
;;;; Turn Resolution
;;;;

(defn resolve-turn
  "Resolve all turn events for the player on first outcomes page load; serve cached
  results on refresh. Steps: combat → espionage → population → expense penalty →
  stability breakaway → stability recovery → elimination check.

  An Action-phase attack OR an espionage attempt against an active peace-treaty partner
  breaks that treaty, as part of the combat step (resolve-combat) or the espionage step
  (resolve-espionage) respectively — each broken alliance produces its own :treaty-broken
  event here, and :battle-result / :espionage-result each carry their own :treaty-broken?
  flag for outcomes/outcomes-page. If both steps target the same ally in the same turn, only
  the Action-phase break counts — resolve-espionage is told what resolve-combat already
  broke so the same treaty is never broken (and reported) twice; see break-treaty-if-active.

  After resolution, writes game-event documents for any freshly resolved results.
  Cache-hit results (already persisted on a prior page load) do not produce duplicate
  events — the cache fields on the original player entity are checked before resolution
  to distinguish fresh vs cached.

  Returns a map suitable for passing directly to outcomes/outcomes-page.

  [ctx ring-ctx, player-id uuid, player player-map, game game-map] -> outcomes-map"
  [ctx player-id player game]
  (let [;; Snapshot cache state before resolution to detect fresh results
        combat-cached?    (some? (:player/last-battle-result player))
        espionage-cached? (some? (:player/last-espionage-result player))
        breakaway-cached? (some? (:player/last-stability-breakaway player))
        fate-cached?      (some? (:player/last-fate-result player))

        [battle-result p1 combat-broken-alliance]     (resolve-combat    ctx player-id player game)
        [espionage-result p2 espionage-broken-alliance] (resolve-espionage ctx player-id p1     game
                                                                           combat-broken-alliance)
        [pop-growth       p3] (resolve-population          ctx player-id p2     game)
        [expense-penalty  p4] (resolve-expense-penalty     ctx player-id p3     game)
        [breakaway-result p5] (resolve-stability-breakaway ctx player-id p4     game)
        ;; Read the original pending penalty (set in expenses phase, not modified by resolution)
        ;; to determine recovery eligibility — zero means expenses were fully paid this turn.
        pending-penalty       (:player/expense-stability-penalty player)
        [recovery-result  p6] (resolve-stability-recovery  ctx player-id p5     game
                                                             pending-penalty breakaway-result)
        [capture-penalty  p7] (resolve-capture-penalty   ctx player-id p6     battle-result)
        total-planets         (+ (:player/ore-planets p7)
                                 (:player/erg-planets  p7)
                                 (:player/mil-planets  p7))
        ;; Fate resolves after all other steps; skipped for zero-planet (eliminated) players.
        [fate-result      p8] (resolve-fate ctx player-id p7 game total-planets)
        eliminated?           (zero? total-planets)

        ;; Build event metadata shared by all events this resolution
        event-meta {:game-id (:player/game player)
                    :turn    (:player/current-turn player)
                    :round   (:player/current-round player)
                    :at      (java.util.Date.)}

        ;; Collect events only for freshly resolved (non-cached) results
        events (cond-> []
                 (and battle-result (not combat-cached?))
                 (conj (events/event-of-battle-result battle-result event-meta))

                 ;; combat-broken-alliance is only ever non-nil on the same fresh-resolve path
                 ;; as battle-result (see resolve-combat), so no separate cache check is needed.
                 combat-broken-alliance
                 (conj (events/event-of-treaty
                         combat-broken-alliance :treaty-broken
                         {player-id (:attacker-name battle-result)
                          (diplomacy/partner-id combat-broken-alliance player-id) (:defender-name battle-result)}
                         event-meta))

                 ;; Same reasoning as combat-broken-alliance above, but for an espionage
                 ;; attempt — espionage-result itself has no :attacker-name field (see
                 ;; combat.clj's resolve-espionage/-incite/-bomb/-defect), so the attacker's
                 ;; name comes from player directly instead. espionage-broken-alliance can
                 ;; never be the same alliance as combat-broken-alliance — resolve-espionage
                 ;; was passed combat-broken-alliance and treats that one as already broken
                 ;; (see break-treaty-if-active) — so this never double-records the same
                 ;; treaty break as two events.
                 espionage-broken-alliance
                 (conj (events/event-of-treaty
                         espionage-broken-alliance :treaty-broken
                         {player-id (:player/empire-name player)
                          (diplomacy/partner-id espionage-broken-alliance player-id) (:defender-name espionage-result)}
                         event-meta))

                 (and espionage-result (not espionage-cached?))
                 (into (events/event-of-espionage-result
                         espionage-result
                         (:player/empire-name player)
                         event-meta))

                 (and breakaway-result (:triggered? breakaway-result) (not breakaway-cached?))
                 (conj (events/event-of-breakaway
                         breakaway-result player-id
                         (:player/empire-name player) event-meta))

                 ;; Only record a fate event when the effect is non-zero, or when a dodged
                 ;; disaster still spilled into a stability penalty.
                 (and fate-result (not fate-cached?)
                      (or (pos? (reduce (fn [acc [_k v]] (+ acc (Math/abs (long v)))) 0
                                        (:effect fate-result)))
                          (pos? (:stability-spill fate-result 0))))
                 (conj (events/event-of-fate
                         fate-result player-id
                         (:player/empire-name player) event-meta))

                 (and eliminated? (not= (:player/status p8) const/player-status-eliminated))
                 (conj (events/event-of-elimination
                         player-id (:player/empire-name player) event-meta)))]

    (when (and eliminated? (not= (:player/status p8) const/player-status-eliminated))
      (biff/submit-tx ctx [{:db/doc-type   :player
                            :db/op         :update
                            :xt/id         player-id
                            :player/status const/player-status-eliminated}]))
    (events/record-events! ctx events)
    {:player           p8
     :game             game
     :battle-result    battle-result
     :espionage-result espionage-result
     :pop-growth       pop-growth
     :expense-penalty  expense-penalty
     :capture-penalty  capture-penalty
     :breakaway-result breakaway-result
     :recovery-result  recovery-result
     :fate-result      fate-result
     :eliminated?      eliminated?}))
