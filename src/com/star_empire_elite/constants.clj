;;;;;
;;;;; Constants - Game-Wide Configuration Values
;;;;;
;;;;; All tuneable values for the game live here. Game entities are seeded from these constants
;;;;; at creation time so values are snapshotted per-game. Player-facing balance (costs, rates,
;;;;; combat power) can be adjusted here without touching logic code.
;;;;;

(ns com.star-empire-elite.constants)

;;;;
;;;; Access Control
;;;;

(def admin-emails #{"darcyotto@bennington.edu"})

(def allowed-email-domain "bennington.edu")
(def whitelisted-emails   #{"darcyotto@gmail.com" "danher@unc.edu"})

;;;;
;;;; Logging
;;;;

(def enable-game-logging false)

;;;;
;;;; Incoming History Retention
;;;; :player/incoming-attacks and :player/incoming-espionage-fails accumulate one entry per
;;;; attack/failed-espionage-attempt received, and are only cleared when the defender completes
;;;; apply-outcomes. A defender who goes idle for many turns while under repeated attack would
;;;; otherwise grow these vectors (and the pr-str'd result strings inside them) without bound.
;;;; This caps how many of the most recent entries are kept; older ones are dropped rather than
;;;; shown, since only the newest few are meaningfully actionable on the outcomes page anyway.
;;;;

(def incoming-history-cap 20)

;;;;
;;;; Alert Chip
;;;; The status-line alert chip's fold-out panel (com.star-empire-elite.alerts) groups and
;;;; dedupes incoming messages, then shows at most this many rows; the rest are counted in the
;;;; panel footer as hidden, with full detail still available on the Outcomes phase page.
;;;;

(def alert-max-rows 8)

;;;;
;;;; Turn Structure
;;;;

(def turns-per-round        6)
(def rounds-per-day         2)
(def minutes-between-rounds 120)
(def game-duration-days     7)

;;;;
;;;; Diplomacy
;;;; The diplomacy window opens once per round, after the last turn's Outcomes phase (see
;;;; phase 7 in resolution.clj / app.clj). alliance-slots caps how many treaties — active plus
;;;; outgoing proposals — a player can hold at once.
;;;;

(def alliance-slots 3)

;;;;
;;;; Treaty Kinds
;;;; Single source of truth for the treaty kinds a player can propose. diplomacy.clj's
;;;; proposable-kinds, the diplomacy page's Propose-a-Treaty radios, ui/treaty-indicator,
;;;; alerts, and news all derive their options and display text from this table, so adding a
;;;; new kind means adding one row here, not editing every call site separately — :full
;;;; (offence+defence combined) is the proof: it's just a row with both flags true.
;;;;
;;;; :label is the full word, used in prose (the guide, alerts, news) and tooltips, where
;;;; space isn't tight. :button is the short form shown ON the deferred radio buttons
;;;; themselves (Propose a Treaty, switch-kind) — those sit in narrow table columns
;;;; alongside Accept/Decline/Withdraw/End, so every kind's button is kept to a similar
;;;; short width rather than wrapping or squeezing its column — see diplomacy.clj's
;;;; button-label.
;;;;
;;;; :defends?/:attacks? mark which side of a fight a kind's allies join (see kinds-where) —
;;;; resolution.clj asks "which kinds defend" / "which kinds attack" rather than naming
;;;; :defence or :offence directly, so :full needing both flags true was a new row, not a
;;;; call-site change.
;;;;

(def treaty-kinds
  [{:kind :peace   :label "Peace"   :button "Peace" :marker "P" :defends? false :attacks? false}
   {:kind :defence :label "Defence" :button "Def"   :marker "D" :defends? true  :attacks? false}
   {:kind :offence :label "Offence" :button "Off"   :marker "O" :defends? false :attacks? true}
   {:kind :full    :label "Full"    :button "Full"  :marker "F" :defends? true  :attacks? true}])

(defn kinds-where
  "The set of treaty kinds whose treaty-kinds row has flag set to true — e.g.
  (kinds-where :defends?) => #{:defence}. Centralizes the kind -> capability lookup so
  callers ask for a capability rather than hard-coding a kind's name.

  [flag keyword] -> set-of-keyword"
  [flag]
  (set (map :kind (filter flag treaty-kinds))))

;;; The fraction of a defence ally's soldiers, transports, generals, fighters, carriers, and
;;; admirals that join the fight when the defender (or another of their defence allies) is
;;; invaded or raided — see combat/ally-contribution. Cmd-ships, stations, and agents are
;;; never contributed.
(def defence-treaty-contribution-rate 0.25)

;;; Same as defence-treaty-contribution-rate, but for an offence ally's forces joining the
;;; attacker's side when the attacker (or another of their offence allies) invades or raids.
(def offence-treaty-contribution-rate 0.25)

;;;;
;;;; Combat Modes
;;;; Raid is a limited engagement that targets a fraction of the defender's empire.
;;;; Invade is a full-scale assault. The engagement multiplier governs both the
;;;; defender's power participation (roll scaling) and loss exposure (fraction of
;;;; forces at risk) per phase.

(def raid-defense-multiplier    0.1)  ; defender engages 10% of forces in both space and ground phases
(def invade-defense-multiplier  1.0)  ; defender engages full forces during an invasion

;; Superseded by combat-loss and capture-cap constants below; kept for reference.
(def raid-reward-multiplier     0.1)
(def invade-reward-multiplier   1.0)

;;;;
;;;; Combat Power
;;;; Power contribution of each unit type per unit.

(def soldier-power   1)
(def fighter-power   3)
(def cmd-ship-power  10)  ; also grants a capped space-power multiplier — see cmd-ship-mult-rate/cap
(def station-power   5)  ; defender only
(def general-power   5)
(def admiral-power   10)
(def combat-variance 0.15) ; ±15% random factor

;;;;
;;;; Combat Losses & Capture
;;;; The loser's loss rate rises with margin (close fight → floor, blowout → cap).
;;;; The winner's loss rate falls with margin — a decisive victory is cheap for the
;;;; winner. At margin 0 both curves meet at loss-floor ≈ winner-max: an even fight
;;;; is a meat grinder for both sides.
;;;;

(def combat-loss-floor  0.30)  ; both sides lose this fraction in an even fight
(def combat-loser-cap   0.70)  ; loser's maximum loss rate at a blowout
(def combat-winner-max  0.30)  ; winner's loss rate at margin 0, falling to ~0 at a blowout

;; Command ships cost far more than any other unit (see cmd-ship-cost) and are held in
;; small numbers, so the flat combat-loss-floor/loser-cap rates above would be
;; disproportionately punishing. This multiplier scales their loss rate down relative
;; to the rest of the space-phase force.
(def cmd-ship-loss-mult 0.35)  ; cmd-ship loss rate = phase rate x this multiplier

;; Capture caps — per-mode maximum fraction of defender's planets/resources captured.
;; Actual capture = cap × ground-margin × defender-total, so narrow wins yield little.
(def invade-planet-capture-cap    0.25)
(def invade-resource-capture-cap  0.50)
(def raid-planet-capture-cap      0.05)  ; renamed from raid-planet-capture-rate
(def raid-resource-capture-cap    0.10)

;;;;
;;;; Combat Multipliers
;;;; Generals, admirals, and agents act as capped additive bonuses on top of a 1.0 base
;;;; multiplier. Each term is individually capped via min so it plateaus rather than
;;;; snowballing with empire size. The space-carryover constant controls how much a
;;;; decisive space victory tilts the subsequent ground fight.
;;;;

(def general-mult-rate  0.01)  ; +1% ground power per general
(def general-mult-cap   0.15)  ; max +15% (reached at 15 generals)
(def admiral-mult-rate  0.01)  ; +1% space power per admiral
(def admiral-mult-cap   0.15)  ; max +15% (reached at 15 admirals)
(def agent-mult-rate    0.005) ; +0.5% ground power per agent
(def agent-mult-cap     0.10)  ; max +10% (reached at 20 agents)
(def cmd-ship-mult-rate 0.02)  ; +2% space power per cmd-ship
(def cmd-ship-mult-cap  0.30)  ; max +30% (reached at 15 cmd-ships)
(def space-carryover    0.15)  ; winning space decisively adds up to +15% to ground power

;;;;
;;;; Command / Transport Capacity
;;;;

(def soldiers-per-general   1000)
(def soldiers-per-transport 100)
(def fighters-per-admiral   1000)
(def fighters-per-carrier   100)

;;;;
;;;; Population Growth
;;;; Applied at the end of each round in outcomes.

(def pop-growth-rate         0.02)  ; 2% of current population per round
(def pop-growth-per-planet   0.02)  ; +20,000 per planet per round (in millions)
(def pop-capacity-per-planet 10.0)  ; max 10 million population per planet
(def pop-random-min          0.9)
(def pop-random-max          1.1)

;;;;
;;;; Starting Empire Defaults
;;;; Resources and units a new player begins with.

(def starting-credits     70000)
(def starting-food        50000)
(def starting-fuel        50000)
(def starting-galaxars    0)

(def starting-mil-planets 0)
(def starting-erg-planets 1)
(def starting-ore-planets 1)

(def starting-population  6)    ; stored in millions
(def starting-stability   100)  ; stored as %

(def starting-soldiers    100)
(def starting-transports  1)
(def starting-generals    1)
(def starting-fighters    1)
(def starting-carriers    1)
(def starting-admirals    1)
(def starting-stations    1)
(def starting-cmd-ships   1)
(def starting-agents      2)

;;;;
;;;; Income Generation
;;;; Resources generated per planet type per turn.

(def ore-planet-credits 10000)
(def erg-planet-food    3000)
(def erg-planet-fuel    2000)

;;; Planet Synergy Bonus — rewards keeping ore/erg/mil planet counts proportionally close to
;;; one another, so maximizing ore income means giving up this bonus rather than being a free
;;; win. Graduated, not a cliff: full bonus at perfect balance, tapering linearly to zero once
;;; the smallest planet type falls more than threshold below the largest.
(def planet-synergy-threshold  0.10)  ; max allowed (hi-lo)/hi spread to get any bonus at all
(def planet-synergy-bonus-rate 0.25)  ; ore-credits bonus multiplier at perfect balance (spread 0)

;; Military planets provide modest ongoing military support.
;; They should not out-compete ore planets as a source of sell value.
(def mil-planet-soldiers 5)
(def mil-planet-fighters 2)
(def mil-planet-stations 1)

;;;;
;;;; Population Tax
;;;; Population is stored in millions, so these are per-population-unit.

(def population-tax-credits  2000)  ; credits per million population per round
(def population-upkeep-food  1000)
(def population-upkeep-fuel  1000)

;; Above this population, food/fuel upkeep bends from linear to logarithmic growth (tax
;; income stays linear), so a huge population stays feedable instead of draining the empire.
(def population-upkeep-saturation 10000)

;;;;
;;;; Stability
;;;; Breakaway: if roll (1–100) > stability + threshold, the empire fractures — the same
;;;;   loss fraction is applied to planets, population, credits/food/fuel, and military
;;;;   units/leaders (agents and galaxars are untouched).
;;;; Recovery:  if roll < max(stability, floor), stability recovers.

;;;;
;;;; Acquisition Penalty
;;;; Conquered worlds are restive; annexing territory faster than you can pacify
;;;; it costs stability. At 1 point/planet this only outpaces the +5 recovery
;;;; roll for captures of ~6+ planets; smaller conquests are clawed back.
;;;;

(def capture-stability-penalty-per-planet  1)  ; stability points lost per captured planet
(def capture-stability-penalty-cap         10) ; max stability points lost per attack

(def stability-breakaway-threshold 25)
(def stability-breakaway-cap       20) ; stored as %, i.e. 20 = 20%
(def stability-recovery-amount     5)  ; flat stability points gained on recovery
(def stability-recovery-floor      50) ; minimum effective stability for recovery rolls
(def expense-stability-penalty     3)  ; stability points lost per underpaid expense fraction

;;;;
;;;; Player Status
;;;;

(def player-status-active     0)
(def player-status-eliminated 1)

;;;;
;;;; Game Status
;;;; game-status-ended is not yet used by any enforcement logic (game-over state is derived
;;;; from :game/scheduled-end-at). It exists so create-game stops using a bare 0 and the
;;;; vocabulary is in place for a future admin "end game" feature.
;;;;

(def game-status-active       0)
(def game-status-ended        1)

;;;;
;;;; Upkeep / Expenses
;;;; Cost to maintain units and infrastructure per round. Every unit type has both a food and a
;;;; fuel constant, even when its default is 0 — this keeps every unit admin-tunable via
;;;; game-config without special-casing which units pay what (see expenses.clj/unit-upkeep-rates,
;;;; the single table that reads all of them).
;;;;
;;;; Defaults follow one rule: organic units (soldiers, agents) cost food; mechanical units
;;;; (fighters, stations, transports, carriers, cmd-ships) cost fuel; population costs both,
;;;; since it represents the whole empire. Every unit type also draws credits upkeep.
;;;;

(def planet-upkeep-credits  1000)
(def planet-upkeep-food     300)

(def soldier-upkeep-credits 25)
(def soldier-upkeep-food    20)
(def soldier-upkeep-fuel    0)

(def general-upkeep-credits 1000)
(def general-upkeep-food    0)
(def general-upkeep-fuel    0)

(def admiral-upkeep-credits 1000)
(def admiral-upkeep-food    0)
(def admiral-upkeep-fuel    0)

(def fighter-upkeep-credits 100)
(def fighter-upkeep-food    0)
(def fighter-upkeep-fuel    20)

(def station-upkeep-credits 100)
(def station-upkeep-food    0)
(def station-upkeep-fuel    20)

;; About 1% of purchase cost (see transport-cost/carrier-cost/cmd-ship-cost below) — the same
;; ratio fighters and stations already pay. Costlier capital ships burn more fuel.
(def transport-upkeep-credits 500)
(def transport-upkeep-food    0)
(def transport-upkeep-fuel    50)

(def carrier-upkeep-credits 500)
(def carrier-upkeep-food    0)
(def carrier-upkeep-fuel    70)

(def cmd-ship-upkeep-credits 1000)
(def cmd-ship-upkeep-food    0)
(def cmd-ship-upkeep-fuel    600)

(def agent-upkeep-credits 25)
(def agent-upkeep-food    20)
(def agent-upkeep-fuel    0) ; agents are organic — food only

;;;;
;;;; Building Costs
;;;; Cost to purchase new units, ships, and planets.

(def soldier-cost    1000)
(def transport-cost  5000)
(def general-cost    11000)

(def fighter-cost    1500)
(def carrier-cost    7000)
(def admiral-cost    15000)

(def station-cost    2000)
(def cmd-ship-cost   60000)

(def mil-planet-cost 17000)
(def erg-planet-cost 20000)
(def ore-planet-cost 22000)

;;; Planet Cost Ramp — each planet type's purchase cost rises with the player's own holdings
;;; of that type, so credit reinvestment can't compound into unbounded planet counts forever.
;;; Below x, cost is flat (1x base). From x to y it rises linearly to 2x base; beyond y it keeps
;;; climbing at the same slope (no plateau — this slows runaway growth, it doesn't cap it).
;;; Stored as plain thresholds (not derived from utils/max-unit-quantity) so they stay put
;;; regardless of that ceiling constant.
(def planet-cost-ramp-min 1000000000)   ; 1.0B — ramp begins here (holdings of one planet type)
(def planet-cost-ramp-max 10000000000)  ; 10.0B — cost reaches 2x base here

(def agent-cost      5000)

;;;;
;;;; Espionage
;;;; Agent defection on a failed covert mission.

;;;; Per-op failure rates — supersede the old flat espionage-defection-rate.
;;;; Each op risks a different fraction of the attacker's agent pool on failure.
;;;; Spy is light recon (low exposure); bomb is a physical operation (high exposure).
(def spy-defection-rate    0.05)
(def incite-defection-rate 0.10)
(def bomb-defection-rate   0.15)
(def defect-defection-rate 0.12)

(def espionage-defection-min  1)     ; minimum agents lost on any failed mission

;;;; Diminishing returns on defensive agent massing.
;;;; Agents defend at full value up to the threshold T. Beyond T, the surplus
;;;; contributes with diminishing returns: effective = T + (surplus)^exp.
;;;; This is a concave power curve — the first agents past T still help, but each
;;;; successive agent adds less than the one before. At exp = 0.75 and T = 100,
;;;; a 1000-agent defender has ~264 effective agents, not 1000.
(def espionage-defense-threshold 100)
(def espionage-defense-exponent  0.75)

(def incite-stability-damage  8)     ; base stability damage for a successful incite (diminished by target's current stability)
(def incite-stability-floor   70)    ; incite cannot reduce stability below this; keeps victims out of breakaway-danger zone
;; On a successful bomb, the damage rate is drawn uniformly from [lo, hi] rather than fixed,
;; so a successful run deals somewhere between 5% and 10% instead of always exactly 10%.
(def bomb-damage-rate-lo      0.05)  ; low end of the drawn fraction destroyed on a successful bomb
(def bomb-damage-rate-hi      0.10)  ; high end of the drawn fraction destroyed on a successful bomb

;;;;
;;;; Strike Operation
;;;; Standoff attack using command ships to damage the defender's military. No planet capture.

(def strike-damage-rate       0.01)  ; fraction of each unit type destroyed per dispatched cmd-ship
(def strike-max-dispatch      15)    ; max cmd-ships dispatched per strike; rest stay in reserve
(def strike-interception-rate 0.001) ; per-station contribution to interception chance per cmd-ship
(def strike-interception-cap  0.20)  ; maximum per-cmd-ship interception chance regardless of stations
;; Agents are dug in and dispersed, unlike massed soldiers/fighters, so a strike destroys
;; them at only a fraction of the rate it destroys other unit types.
(def strike-agent-mult        0.35)  ; agent loss rate = damage-rate x this multiplier

;;;;
;;;; Defect Operation
;;;; Targets the defender's agent pool — success flips a fraction of their agents to the attacker.

(def defect-defense-multiplier 0.10) ; only 10% of defender's agents defend against defection
(def defect-transfer-rate      0.10) ; fraction of defender's and attacker's agents used to compute transfer

;;;;
;;;; Exchange Rates
;;;; Rates for buying and selling assets in the exchange.

(def soldier-sell     250)
(def transport-sell   2500)
(def general-sell     5500)

(def fighter-sell     375)
(def carrier-sell     7500)
(def admiral-sell     7500)

(def station-sell     500)
(def cmd-ship-sell    30000)

;; 90% markdown from purchase cost. Selling a planet is only ever useful as a way to dodge
;; the cost ramp's rising price (sell down, rebuy cheaper), so the loss on resale is steep.
(def mil-planet-sell  1700)  ; 10% of mil-planet-cost (17000)
(def erg-planet-sell  2000)  ; 10% of erg-planet-cost (20000)
(def ore-planet-sell  2200)  ; 10% of ore-planet-cost (22000)

(def agent-sell 1000)

(def food-buy  6)
(def food-sell 1)
(def fuel-buy  6)
(def fuel-sell 1)

;;;;
;;;; Fate
;;;; Probability and rank-tilt for disaster/boon events resolved at outcomes.
;;;; lo/hi are multipliers applied to a basis (holdings or one turn's production).

(def fate-probability         0.15)  ; chance of a fate event each turn
(def fate-rank-tilt           0.4)   ; how much rank shifts disaster probability
(def fate-drought-lo          0.75)  ; drought: fraction of one turn's food production lost
(def fate-drought-hi          1.25)
(def fate-pirate-raid-lo      0.25)  ; pirate raid: fraction of one turn's credit production lost
(def fate-pirate-raid-hi      0.50)
(def fate-solar-flare-lo      0.08)  ; solar flare: fraction of each unit type destroyed
(def fate-solar-flare-hi      0.15)
(def fate-plague-lo           0.05)  ; plague: fraction of population lost
(def fate-plague-hi           0.12)
(def fate-reactor-breach-lo   0.25)  ; reactor breach: fraction of one turn's fuel production lost
(def fate-reactor-breach-hi   0.50)
(def fate-bumper-harvest-lo   0.75)  ; bumper harvest: fraction of one turn's food production gained
(def fate-bumper-harvest-hi   1.25)
(def fate-gold-rush-lo        0.50)  ; gold rush: fraction of one turn's credit production gained
(def fate-gold-rush-hi        1.00)
(def fate-lottery-win-lo      0.40)  ; lottery win: fraction of one turn's credit production gained
(def fate-lottery-win-hi      0.80)
(def fate-migration-wave-lo   0.05)  ; migration wave: fraction of current population gained
(def fate-migration-wave-hi   0.10)
(def fate-reactor-surge-lo    0.50)  ; reactor surge: fraction of one turn's fuel production gained
(def fate-reactor-surge-hi    1.00)

;; A credit/food/fuel disaster is sized to production, but can only collect what's currently held.
;; Whatever it couldn't collect (because the player already spent it down) spills into a
;; stability penalty instead of being forgiven — this is the max spill, at 100% uncollected.
(def fate-uncollected-stability-penalty 10)

;;;;
;;;; Score Weights
;;;; Points contributed per unit/planet/resource to a player's score.

(def score-population 700)
(def score-mil-planet 500)
(def score-erg-planet 300)
(def score-ore-planet 200)
(def score-soldier    2)
(def score-transport  10)
(def score-general    20)
(def score-fighter    3)
(def score-carrier    15)
(def score-admiral    30)
(def score-cmd-ship   20)
(def score-station    5)
(def score-agent      10)
