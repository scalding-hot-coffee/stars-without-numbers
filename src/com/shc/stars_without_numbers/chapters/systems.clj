(ns com.shc.stars-without-numbers.chapters.systems
  (:require [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource paragraphs prose table cell-value chapter-rules stat-table]]))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn))))

;;; Systems

(defn systems-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [45 59] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Systems"}
  [db]
  (resource #'systems-rules :sections/items
            (chapter-rules db #"(?ms)^(SYSTEMS\n.*?)^EQUIPMENT AND VEHICLES$" 45
                           (str "SYSTEMS|The Basic Mechanics|Using the Systems|Poison and Peril|"
                                "Scenes and Durations|Saving Throws|Skill Checks|When To Call for a Check|"
                                "Aiding a Skill Check|Opposed Skill Checks|Combat|Rounds and Initiative|"
                                "Types of Actions|Hitting an Enemy|Hit Roll Modifiers|Common Actions in Combat|"
                                "Examples of Murder|Combat Complications and Maneuvers|Forcing Enemy Movement|Disarming a Foe|"
                                "Execution Attacks|Two-Weapon Fighting|Desperate Measures|Injury, Death, and Healing|"
                                "Hacking|The Digital Environment|Executing the Hack|Line Shunts|"
                                "Data Protocols|Example Hacking Actions|Character Advancement|Gaining Experience Points|"
                                "Benefits of Gaining a Level|Roll Additional Hit Points|Improve Attack Bonus|Improve Saving Throws|"
                                "Gain and Spend Skill Points|Psychic Effort and Techniques|Purchase Improved Attributes|Choose New Foci|"
                                "Environmental Hazards|Falling|Poisons|Diseases|"
                                "Radiation|Hard Vacuum|System Quick Reference Sheet|Injury and Healing|"
                                "The Combat Sequence|Acting In Combat|Hitting in Combat|Morale in Combat"))))

(comment
  (systems-rules db))

(defn saving-throws
  "The three PC saves on page 46 and the NPC rule in the page 59 summary."
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [46 59] :query/kind :entities
   :resource/kind :collection :resource/entity :save :resource/name "Saving Throws"}
  [db]
  (let [[saves initial die fail succeed npc]
        (d/q '[:find [(distinct ?entry) ?initial ?die ?fail ?succeed ?npc]
               :in $ ?section ?clean ?base ?attributes ?roll ?natural ?monster
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(re-find ?base ?text) [_ ?score]]
               [(parse-long ?score) ?initial]
               [(re-find ?roll ?text) [_ ?die]]
               [(re-find ?natural ?text) [_ ?low ?high]]
               [(parse-long ?low) ?fail]
               [(parse-long ?high) ?succeed]
               [(re-find ?monster ?book) [_ ?npc-score]]
               [(parse-long ?npc-score) ?npc]
               [(re-seq ?attributes ?text) [[_ ?name ?left ?right]]]
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "save" ?name) ?id]
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?left) ?a]
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?right) ?b]
               [(hash-set ?a ?b) ?pair]
               [(hash-map :db/ident ?id :save/name ?name :save/best-modifier-from ?pair) ?entry]]
             db #"(?ms)^Saving Throws\n(.*?)^Skill Checks •47" prose
             #"scores start at (\d+)" #"(\w+) by the better of (\w+) or (\w+)"
             #"make a save, roll (\d+d\d+)" #"roll of (\d+) is always a failure, and a natural roll of (\d+)"
             #"NPCs have a saving throw score\s+of (\d+) minus half their\s+hit dice")]
    (resource #'saving-throws
              {:collection/items saves :save/initial initial :save/decrease-per-level 1
               :save/die die :save/meet-or-beat? true :save/automatic-failure fail
               :save/automatic-success succeed :save/default :save/mental
               :save/npc-base npc :save/npc-hit-dice-divisor 2 :save/npc-rounding :rounding/down})))

(comment
  (saving-throws db))

(defn scene-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [46 46] :query/kind :entities
   :resource/kind :rule :resource/entity :scene :resource/name "Scenes and Durations"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "once every fifteen minutes")]
               [(clojure.string/includes? ?text "intervals for rest")]
               [(clojure.string/includes? ?text "GM’s discretion")]
               [(hash-map :db/ident :swn.rule/scene
                          :scene/typical-minutes 15 :scene/gm-duration? true
                          :scene/recovery-requires-rest-intervals? true) ?rule]]
             db #"(?ms)^Scenes and Durations\n(.*?)^Saving Throws" prose)]
    (when-not rule (throw (ex-info "Missing Scenes and Durations" {:page 46})))
    (resource #'scene-rules rule)))

(comment
  (scene-rules db))

(defn skill-check-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [47 47] :query/kind :entities
   :resource/kind :rule :resource/entity :skill-check :resource/name "Skill Checks"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?roll ?penalty ?increase ?limits
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "best applicable skill")]
               [(clojure.string/includes? ?text "equal or higher")]
               [(re-find ?roll ?text) [_ ?dice]]
               [(re-find ?penalty ?text) [_ ?untrained-raw]]
               [(parse-long ?untrained-raw) ?untrained]
               [(re-find ?increase ?text) [_ ?peripheral-raw]]
               [(parse-long ?peripheral-raw) ?peripheral]
               [(re-find ?limits ?text) [_ ?high-raw ?low-raw]]
               [(parse-long ?high-raw) ?high]
               [(parse-long ?low-raw) ?low]
               [(hash-map :db/ident :swn.rule/skill-check
                          :check/dice ?dice :check/uses-skill-level? true :check/uses-modifier? true
                          :check/meet-or-beat? true :check/best-applicable-skill? true
                          :check/untrained-penalty ?untrained :check/may-require-training? true
                          :check/peripheral-difficulty-increase ?peripheral
                          :check/usual-bonus-limit ?high :check/usual-penalty-limit ?low) ?rule]]
             db #"(?ms)^Skill Checks •47[^\n]*\nSkill Checks\n(.*?)^When To Call for a Check" prose
             #"roll (\d+d\d+) and add"
             #"suffer a (-\d+) penalty"
             #"difficulty usually increases by (\d+)"
             #"more than (\+\d+) or (-\d+)")]
    (when-not rule (throw (ex-info "Missing Skill Checks" {:page 47})))
    (resource #'skill-check-rules rule)))

(comment
  (skill-check-rules db))

(defn aiding-a-skill-check
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [47 47] :query/kind :entities
   :resource/kind :rule :resource/entity :skill-check :resource/name "Aiding a Skill Check"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?amounts
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "same difficulty")]
               [(clojure.string/includes? ?text "GM agrees")]
               [(re-find ?amounts ?text) [_ ?bonus-raw ?cap-raw]]
               [(parse-long ?bonus-raw) ?bonus]
               [(parse-long ?cap-raw) ?cap]
               [(hash-map :db/ident :swn.rule/aiding-a-skill-check
                          :aid/same-difficulty? true :aid/same-skill-required? false
                          :aid/bonus ?bonus :aid/maximum ?cap :aid/gm-approval? true) ?rule]]
             db #"(?ms)^Aiding a Skill Check\n(.*?)^Opposed Skill Checks" prose
             #"gets a (\+\d+) bonus.*?more than a (\+\d+) total bonus")]
    (when-not rule (throw (ex-info "Missing Aiding a Skill Check" {:page 47})))
    (resource #'aiding-a-skill-check rule)))

(comment
  (aiding-a-skill-check db))

(defn opposed-skill-checks
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [47 47] :query/kind :entities
   :resource/kind :rule :resource/entity :skill-check :resource/name "Opposed Skill Checks"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?roll
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "highest score wins")]
               [(clojure.string/includes? ?text "ties going to the PC")]
               [(re-find ?roll ?text) [_ ?dice]]
               [(hash-map :db/ident :swn.rule/opposed-skill-checks
                          :opposed/highest-wins? true :opposed/ties :side/pc
                          :opposed/unskilled-npc-dice ?dice :opposed/unskilled-npc-bonus 0) ?rule]]
             db #"(?ms)^Opposed Skill Checks\n(.*?)^Skill Check Difficulties" prose
             #"roll (\d+d\d+) and add nothing")]
    (when-not rule (throw (ex-info "Missing Opposed Skill Checks" {:page 47})))
    (resource #'opposed-skill-checks rule)))

(comment
  (opposed-skill-checks db))

(defn initiative-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [48 48] :query/kind :entities
   :resource/kind :rule :resource/entity :initiative :resource/name "Rounds and Initiative"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?roll
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "six seconds")]
               [(clojure.string/includes? ?text "PCs winning ties")]
               [(clojure.string/includes? ?text "Initiative is not re-rolled")]
               [(clojure.string/includes? ?text "defender winning ties")]
               [(clojure.string/includes? ?text "only Instant actions")]
               [(re-find ?roll ?text) [_ ?die ?attribute]]
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?attribute) ?attribute-id]
               [(hash-map :db/ident :swn.rule/initiative
                          :initiative/die ?die :initiative/attribute ?attribute-id
                          :initiative/round-seconds 6 :initiative/pc-wins-ties? true
                          :initiative/reroll-each-round? false :initiative/group-best-modifier? true
                          :ambush/attacker-skill :skill/sneak :ambush/attacker-attribute :attribute/dexterity
                          :ambush/defender-skill :skill/notice :ambush/defender-attribute :attribute/wisdom
                          :ambush/defender-wins-ties? true :ambush/first-initiative-round 2
                          :ambush/surprised-actions #{:action/instant}) ?rule]]
             db #"(?ms)^Rounds and Initiative\n(.*?)^Types of Actions" prose
             #"Each rolls (\d+d\d+) and adds their (\w+) modifier")]
    (when-not rule (throw (ex-info "Missing Rounds and Initiative" {:page 48})))
    (resource #'initiative-rules rule)))

(comment
  (initiative-rules db))

(defn attack-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [49 49] :query/kind :entities
   :resource/kind :rule :resource/entity :attack :resource/name "Hitting an Enemy"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?roll ?untrained
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "equal or higher")]
               [(clojure.string/includes? ?text "use the best")]
               [(clojure.string/includes? ?text "unless it is a Punch attack")]
               [(clojure.string/includes? ?text "Shock damage always adds")]
               [(re-find ?roll ?text) [_ ?die]]
               [(re-find ?untrained ?text) [_ ?penalty-raw]]
               [(parse-long ?penalty-raw) ?penalty]
               [(hash-map :db/ident :swn.rule/attack
                          :attack/die ?die :attack/action :action/main :attack/meet-or-beat-ac? true
                          :attack/untrained-penalty ?penalty :attack/best-weapon-attribute? true
                          :attack/add-attack-bonus? true :attack/add-skill? true :attack/add-modifier? true
                          :attack/npc-bonus-includes-modifiers? true :damage/add-modifier? true
                          :damage/default-bonus-skills #{:skill/punch} :shock/inclusive-ac? true
                          :shock/add-modifier? true :shock/minimum-hit-damage? true) ?rule]]
             db #"(?ms)^Hitting an Enemy\n(.*?)^Hit Roll Modifiers" prose
             #"assailant rolls (\d+d\d+)"
             #"suffer a (-\d+) penalty")]
    (when-not rule (throw (ex-info "Missing Hitting an Enemy" {:page 49})))
    (resource #'attack-rules rule)))

(comment
  (attack-rules db))

(defn forced-movement-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [52 52] :query/kind :entities
   :resource/kind :rule :resource/entity :maneuver :resource/name "Forcing Enemy Movement"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?roll
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "three meters")]
               [(clojure.string/includes? ?text "opposed Punch or Exert")]
               [(re-find ?roll ?text) [_ ?die]]
               [(hash-map :db/ident :swn.rule/forced-movement
                          :shove/hit-skill :skill/punch :shove/hit-damage 0
                          :shove/opposed-skills #{:skill/punch :skill/exert} :shove/gm-alternative :skill/stab
                          :shove/meters 3 :shove/prone-instead? true :shove/suggested-hazard-die ?die) ?rule]]
             db #"(?ms)^Forcing Enemy Movement\n(.*?)^Disarming a Foe" prose
             #"(\d+d\d+) is usually")]
    (when-not rule (throw (ex-info "Missing Forcing Enemy Movement" {:page 52})))
    (resource #'forced-movement-rules rule)))

(comment
  (forced-movement-rules db))

(defn disarm-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [52 52] :query/kind :entities
   :resource/kind :rule :resource/entity :maneuver :resource/name "Disarming a Foe"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?defense ?scatter ?capture
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "On a tie, both are disarmed")]
               [(clojure.string/includes? ?text "free hand")]
               [(re-find ?defense ?text) [_ ?bonus-raw]]
               [(parse-long ?bonus-raw) ?bonus]
               [(re-find ?scatter ?text) [_ ?die]]
               [(re-find ?capture ?text) [_ ?margin-raw]]
               [(parse-long ?margin-raw) ?margin]
               [(hash-map :db/ident :swn.rule/disarm
                          :disarm/action :action/main :disarm/hit-required? true :disarm/damage 0
                          :disarm/attributes #{:attribute/strength :attribute/dexterity}
                          :disarm/defender-bonus ?bonus :disarm/both-on-tie? true
                          :disarm/scatter-meters-die ?die :disarm/capture-margin ?margin
                          :disarm/capture-requires-free-hand? true) ?rule]]
             db #"(?ms)^Disarming a Foe\n(.*?)^Execution Attacks" prose
             #"defender gaining a (\+\d+) bonus"
             #"skitter (\d+d\d+) meters"
             #"won by (\d+) or more")]
    (when-not rule (throw (ex-info "Missing Disarming a Foe" {:page 52})))
    (resource #'disarm-rules rule)))

(comment
  (disarm-rules db))

(defn execution-attack-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [52 52] :query/kind :entities
   :resource/kind :rule :resource/entity :maneuver :resource/name "Execution Attacks"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?ranges
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "full minute")]
               [(clojure.string/includes? ?text "Physical saving throw")]
               [(clojure.string/includes? ?text "maximum damage")]
               [(re-find ?ranges ?text) [_ ?close-raw ?normal-raw ?extreme-raw]]
               [(parse-long ?close-raw) ?close]
               [(parse-long ?normal-raw) ?normal]
               [(parse-long ?extreme-raw) ?extreme]
               [(hash-map :db/ident :swn.rule/execution-attack
                          :execution/preparation-minutes 1 :execution/unsuspecting? true
                          :execution/ignores-ac? true :execution/armor-penetration-required? true
                          :execution/attribute :attribute/dexterity :execution/skill :skill/shoot
                          :execution/point-blank-difficulty ?close :execution/normal-difficulty ?normal
                          :execution/extreme-difficulty ?extreme :execution/melee-start-adjacent? true
                          :execution/maximum-damage? true :execution/save :save/physical
                          :execution/penalty-equals-combat-skill? true :execution/failed-save :injury/mortal) ?rule]]
             db #"(?ms)^Execution Attacks\n(.*?)^Two-Weapon Fighting" prose
             #"difficulty of (\d+) for a point-blank shot, (\d+) for one at .*? and (\d+) for a shot")]
    (when-not rule (throw (ex-info "Missing Execution Attacks" {:page 52})))
    (resource #'execution-attack-rules rule)))

(comment
  (execution-attack-rules db))

(defn two-weapon-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [52 52] :query/kind :entities
   :resource/kind :rule :resource/entity :maneuver :resource/name "Two-Weapon Fighting"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?limits
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "doesn’t add to Shock")]
               [(clojure.string/includes? ?text "Only one weapon")]
               [(re-find ?limits ?text) [_ ?minimum-raw ?hit-raw ?damage-raw]]
               [(parse-long ?minimum-raw) ?minimum]
               [(parse-long ?hit-raw) ?hit]
               [(parse-long ?damage-raw) ?damage]
               [(hash-map :db/ident :swn.rule/two-weapon
                          :dual-wield/skills #{:skill/shoot :skill/stab} :dual-wield/minimum-level ?minimum
                          :dual-wield/hit-modifier ?hit :dual-wield/damage-bonus ?damage
                          :dual-wield/shock-bonus 0 :dual-wield/weapons-per-round 1) ?rule]]
             db #"(?ms)^Two-Weapon Fighting\n(.*?)^Desperate Measures" prose
             #"(?s)at least level-(\d+).*?suffers a (-\d+) penalty.*?gains a (\+\d+) bonus")]
    (when-not rule (throw (ex-info "Missing Two-Weapon Fighting" {:page 52})))
    (resource #'two-weapon-rules rule)))

(comment
  (two-weapon-rules db))

(defn injury-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [53 53] :query/kind :entities
   :resource/kind :rule :resource/entity :injury :resource/name "Injury, Death, and Healing"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?checks ?rest
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "six rounds")]
               [(clojure.string/includes? ?text "patches are expended even on a failure")]
               [(clojure.string/includes? ?text "one hit point after ten minutes")]
               [(re-find ?checks ?text) [_ ?none-raw ?kit-raw ?patch-raw]]
               [(parse-long ?none-raw) ?none]
               [(parse-long ?kit-raw) ?kit]
               [(parse-long ?patch-raw) ?patch]
               [(re-find ?rest ?text) [_ ?weeks]]
               [(hash-map :db/ident :swn.rule/injury
                          :injury/mortal-rounds 6 :injury/further-damage-fatal? true
                          :stabilize/action :action/main :stabilize/skill :skill/heal
                          :stabilize/best-modifier-from #{:attribute/intelligence :attribute/dexterity}
                          :stabilize/no-tools ?none :stabilize/medkit ?kit :stabilize/lazarus-patch ?patch
                          :stabilize/difficulty-per-elapsed-round 1 :stabilize/retry-next-round? true
                          :stabilize/patch-spent-on-failure? true :stabilize/automatic :technique/psychic-succor
                          :recovery/stabilized-minutes 10 :recovery/stabilized-hp 1
                          :recovery/advanced-healing-ends-fragility? true :recovery/tl4-weeks 1
                          :recovery/tl3-months 1 :recovery/tl2-or-lower-save :save/physical
                          :recovery/low-tech-extra-weeks ?weeks :recovery/nightly-hp :character/level) ?rule]]
             db #"(?ms)^Injury, Death, and Healing\n(.*?)^54• Hacking" prose
             #"difficulty of the check is (\d+) plus .*?difficulty is (\d+) plus .*?difficulty is (\d+) plus"
             #"within (\d+d\d+) more weeks")]
    (when-not rule (throw (ex-info "Missing Injury, Death, and Healing" {:page 53})))
    (resource #'injury-rules rule)))

(comment
  (injury-rules db))

(defn program-check-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [54 54] :query/kind :entities
   :resource/kind :rule :resource/entity :hacking :resource/name "Executing the Hack"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?duration ?repeat
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "ten minutes")]
               [(clojure.string/includes? ?text "at least an hour")]
               [(clojure.string/includes? ?text "second skill check")]
               [(re-find ?duration ?text) [_ ?die]]
               [(re-find ?repeat ?text) [_ ?penalty-raw ?hours-raw]]
               [(parse-long ?penalty-raw) ?penalty]
               [(parse-long ?hours-raw) ?hours]
               [(hash-map :db/ident :swn.rule/program-check
                          :check/skill :skill/program :check/attribute :attribute/intelligence
                          :hacking/preparation-hours 1 :hacking/prepared-action :action/main
                          :hacking/usual-minutes 10 :hacking/control-rounds-die ?die
                          :hacking/control-bonus-skill :skill/program :hacking/repeat-penalty ?penalty
                          :hacking/repeat-window-hours ?hours :hacking/failure-second-check? true) ?rule]]
             db #"(?ms)^Executing the Hack\n(.*?)^Line Shunts" prose
             #"control for (\d+d\d+) rounds"
             #"additional (\+\d+) difficulty penalty.*?within (\d+) hours")]
    (when-not rule (throw (ex-info "Missing Executing the Hack" {:page 54})))
    (resource #'program-check-rules rule)))

(comment
  (program-check-rules db))

(defn attribute-improvement-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [57 57] :query/kind :entities
   :resource/kind :rule :resource/entity :attribute :resource/name "Purchase Improved Attributes"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?increase
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "No more than five attribute boosts")]
               [(re-find ?increase ?text) [_ ?points-raw]]
               [(parse-long ?points-raw) ?points]
               [(hash-map :db/ident :swn.rule/attribute-improvement
                          :improvement/attribute-points ?points :improvement/maximum-purchases 5) ?rule]]
             db #"(?ms)^Purchase Improved Attributes\n(.*?)^Choose New Foci" prose
             #"Each improvement adds (\+\d+)")]
    (when-not rule (throw (ex-info "Missing Purchase Improved Attributes" {:page 57})))
    (resource #'attribute-improvement-rules rule)))

(comment
  (attribute-improvement-rules db))

(defn morale-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [59 59] :query/kind :entities
   :resource/kind :rule :resource/entity :morale :resource/name "Morale in Combat"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?roll
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "PCs never check morale")]
               [(clojure.string/includes? ?text "first casualty and after half")]
               [(re-find ?roll ?text) [_ ?dice]]
               [(hash-map :db/ident :swn.rule/morale
                          :morale/dice ?dice :morale/at-or-below? true :morale/npc-only? true
                          :morale/check-on-first-casualty? true :morale/check-at-half-down? true) ?rule]]
             db #"(?ms)^Morale in Combat\n(.*?)^Skill Check Difficulties" prose
             #"NPCs roll (\d+d\d+)")]
    (when-not rule (throw (ex-info "Missing Morale in Combat" {:page 59})))
    (resource #'morale-rules rule)))

(comment
  (morale-rules db))

(defn falling-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [58 58] :query/kind :entities
   :resource/kind :rule :resource/entity :hazard :resource/name "Falling"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?roll
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "three full meters")]
               [(re-find ?roll ?text) [_ ?die]]
               [(hash-map :db/ident :swn.rule/falling
                          :falling/damage-die ?die :falling/full-meters-per-die 3
                          :falling/standard-gravity? true) ?rule]]
             db #"(?ms)^Falling\n(.*?)^Poisons" prose
             #"suffer (\d+d\d+) damage")]
    (when-not rule (throw (ex-info "Missing Falling" {:page 58})))
    (resource #'falling-rules rule)))

(comment
  (falling-rules db))

(defn poison-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [58 58] :query/kind :entities
   :resource/kind :rule :resource/entity :hazard :resource/name "Poisons"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?delay ?care
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "Only one attempt")]
               [(clojure.string/includes? ?text "within six rounds")]
               [(re-find ?delay ?text) [_ ?die]]
               [(re-find ?care ?text) [_ ?tl-raw ?ordinary-raw ?severe-raw]]
               [(parse-long ?tl-raw) ?tl]
               [(parse-long ?ordinary-raw) ?ordinary]
               [(parse-long ?severe-raw) ?severe]
               [(hash-map :db/ident :swn.rule/poison
                          :hazard/save :save/physical :poison/natural-delay-rounds ?die
                          :poison/engineered-instant? true :hazard/skill :skill/heal
                          :hazard/attribute :attribute/intelligence :hazard/medkit-tech-level ?tl
                          :hazard/typical-difficulty ?ordinary :hazard/severe-minimum ?severe
                          :poison/attempts 1 :poison/specific-antivenin-succeeds? true
                          :poison/revival-rounds 6 :poison/revival-hp 1) ?rule]]
             db #"(?ms)^Poisons\n(.*?)^Diseases" prose
             #"require (\d+d\d+) rounds"
             #"TL(\d+) medkit.*?difficulty (\d+).*?difficulty (\d+)")]
    (when-not rule (throw (ex-info "Missing Poisons" {:page 58})))
    (resource #'poison-rules rule)))

(comment
  (poison-rules db))

(defn disease-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [58 58] :query/kind :entities
   :resource/kind :rule :resource/entity :hazard :resource/name "Diseases"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?care
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "One attempt")]
               [(re-find ?care ?text) [_ ?tl-raw ?ordinary-raw ?severe-raw]]
               [(parse-long ?tl-raw) ?tl]
               [(parse-long ?ordinary-raw) ?ordinary]
               [(parse-long ?severe-raw) ?severe]
               [(hash-map :db/ident :swn.rule/disease
                          :hazard/save :save/physical :hazard/skill :skill/heal
                          :hazard/attribute :attribute/intelligence :hazard/medkit-tech-level ?tl
                          :hazard/typical-difficulty ?ordinary :hazard/severe-minimum ?severe
                          :disease/attempts-per-week 1) ?rule]]
             db #"(?ms)^Diseases\n(.*?)^Radiation" prose
             #"TL(\d+) medical supplies.*?difficulty (\d+).*?difficulty (\d+)")]
    (when-not rule (throw (ex-info "Missing Diseases" {:page 58})))
    (resource #'disease-rules rule)))

(comment
  (disease-rules db))

(defn radiation-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [58 58] :query/kind :entities
   :resource/kind :rule :resource/entity :hazard :resource/name "Radiation"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?death ?care
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "once per day")]
               [(clojure.string/includes? ?text "below half their original")]
               [(re-find ?death ?text) [_ ?die ?threshold-raw]]
               [(parse-long ?threshold-raw) ?threshold]
               [(re-find ?care ?text) [_ ?difficulty-raw]]
               [(parse-long ?difficulty-raw) ?difficulty]
               [(hash-map :db/ident :swn.rule/radiation
                          :hazard/save :save/physical :radiation/attribute :attribute/constitution
                          :radiation/loss-per-failed-save 1 :radiation/instant-death-below ?threshold
                          :radiation/delayed-death-below-half? true :radiation/weeks-to-death ?die
                          :radiation/stabilization? false :radiation/fatal-care-level 4
                          :radiation/hospital-recovery-per-week 1 :radiation/medkit-difficulty ?difficulty
                          :radiation/medkit-attempts-per-day 1 :radiation/recovery-per-success 1) ?rule]]
             db #"(?ms)^Radiation\n(.*?)^Hard Vacuum" prose
             #"die in (\d+d\d+) weeks.*?Constitution score of (\d+)"
             #"check at difficulty (\d+)")]
    (when-not rule (throw (ex-info "Missing Radiation" {:page 58})))
    (resource #'radiation-rules rule)))

(comment
  (radiation-rules db))

(defn vacuum-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [58 58] :query/kind :entities
   :resource/kind :rule :resource/entity :hazard :resource/name "Hard Vacuum"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?damage
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "one plus their Constitution modifier")]
               [(re-find ?damage ?text) [_ ?die]]
               [(hash-map :db/ident :swn.rule/vacuum
                          :hazard/save :save/physical :vacuum/base-rounds 1
                          :vacuum/rounds-modifier :attribute/constitution :vacuum/damage-per-round ?die
                          :vacuum/save-for-consciousness? true) ?rule]]
             db #"(?ms)^Hard Vacuum\n(.*?)^System Quick Reference Sheet" prose
             #"suffer (\d+d\d+) damage")]
    (when-not rule (throw (ex-info "Missing Hard Vacuum" {:page 58})))
    (resource #'vacuum-rules rule)))

(comment
  (vacuum-rules db))

(defn action-types
  "The four action types. The summary and the full rules disagree about dropping an item."
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [48 48] :query/kind :entities
   :resource/kind :collection :resource/entity :action-type :resource/name "Types of Actions"}
  [db]
  (resource #'action-types :collection/items
    (d/q '[:find (distinct ?entry) .
           :in $ ?section ?heading ?clean
           :where
           [_ :PDFTextStripper/getText ?book]
           [(re-find ?section ?book) [_ ?body]]
           [(re-seq ?heading ?body) [[_ ?title ?limit ?raw]]]
           [(?clean ?raw) ?text]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "action" ?title) ?id]
           (or-join [?id ?limit ?facts]
             (and [(= ?id :action/main)]
                  [(hash-map :action/per-turn 1 :action/exchange-for :action/move) ?facts])
             (and [(= ?id :action/move)]
                  [(hash-map :action/per-turn 1 :movement/meters 10 :movement/split? false
                             :movement/rough-terrain-divisor 2) ?facts])
             (and [(clojure.string/starts-with? ?limit "Any Amount")]
                  [(= ?id :action/instant) ?any-time]
                  [(hash-map :action/unlimited? true :action/out-of-turn? ?any-time) ?facts]))
           [(assoc ?facts :db/ident ?id :action/name ?title :action/limit ?limit
                   :action/description ?text) ?entry]]
         db #"(?ms)^Types of Actions\n(.*?)^Combat •49"
         #"(?ms)^(Main|Move|On Turn|Instant) Action (One per Turn|Any Amount[^\n]*)\n(.*?)(?=^(?:Main|Move|On Turn|Instant) Action (?:One per Turn|Any Amount)|\z)"
         prose)))

(comment
  (action-types db))

(def ^:private total-defense-pattern
  #"^(.*already employed their Main Action\.) (They become immune to Shock damage for the round from melee weapons, regardless of their Armor Class,) (and gain a ([+-]\d+) bonus to their Armor Class until their next turn\.)$")

(defn- combat-action-entries [db]
  (d/q '[:find ?id ?name ?type ?text
         :in $ ?section ?heading ?clean
         :where
         [_ :PDFTextStripper/getText ?book]
         [(re-find ?section ?book) [_ ?body]]
         [(re-seq ?heading ?body) [[_ ?name ?timing ?raw]]]
         [(?clean ?raw) ?text]
         [(com.shc.stars-without-numbers.chapters.shared/label-ident "combat-action" ?name) ?id]
         [(com.shc.stars-without-numbers.chapters.shared/label-ident "action" ?timing) ?type]]
       db #"(?ms)^Common Actions in Combat\n(.*?)^Examples of Murder"
       #"(?ms)^([A-Z][A-Za-z ]+?) (Main|Instant|Move) Action\h*\n(.*?)(?=^[A-Z][A-Za-z ]+? (?:Main|Instant|Move) Action\h*$|\z)"
       prose))

(comment
  (combat-action-entries db))

(defn combat-action-abilities
  "One grant per effect. The owning action supplies its timing, prerequisites and cost."
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [50 50] :query/kind :entities
   :resource/kind :collection :resource/entity :ability :resource/name "Common Actions in Combat"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in [[?id _ _ ?text]] ?ranged ?snap ?speed ?defense
               :where
               (or-join [?id ?text ?grants]
                 (and [(= ?id :combat-action/make-a-melee-attack)]
                      [(vector (hash-map :ability/type :ability/melee-attack :ability/description ?text
                                         :shock/minimum-hit-damage? true)) ?grants])
                 (and [(= ?id :combat-action/make-a-ranged-attack)]
                      [(re-find ?ranged ?text) [_ ?digits]]
                      [(parse-long ?digits) ?penalty]
                      ;; Both restrictions apply only in reach of an enemy armed for melee.
                      [(vector (hash-map :ability/type :ability/ranged-attack :ability/description ?text
                                         :melee/trigger :melee/armed-enemy-in-range
                                         :melee/two-handed-ranged? false
                                         :melee/one-handed-or-thrown-penalty ?penalty)) ?grants])
                 (and [(= ?id :combat-action/make-a-snap-attack)]
                      [(re-find ?snap ?text) [_ ?close ?far ?digits]]
                      [(com.shc.stars-without-numbers.chapters.shared/label-ident "combat-action" ?close) ?melee]
                      [(com.shc.stars-without-numbers.chapters.shared/label-ident "combat-action" ?far) ?ranged-id]
                      [(hash-set ?melee ?ranged-id) ?options]
                      [(parse-long ?digits) ?penalty]
                      [(vector (hash-map :ability/type :ability/snap-attack :ability/description ?text
                                         :attack/options ?options :attack/count 1 :attack/modifier ?penalty
                                         :attack/simultaneous-snap-attacks? true)) ?grants])
                 (and [(= ?id :combat-action/total-defense)]
                      [(re-matches ?defense ?text) [_ _ ?shock ?armor ?digits]]
                      [(parse-long ?digits) ?bonus]
                      [(vector (hash-map :ability/type :ability/shock-immunity :ability/description ?shock
                                         :ability/duration :duration/current-round
                                         :melee/shock-immunity? true)
                               (hash-map :ability/type :ability/armor :ability/description ?armor
                                         :ability/duration :duration/until-next-turn
                                         :armor/ac-bonus ?bonus)) ?grants])
                 (and [(= ?id :combat-action/club-up-a-weapon)]
                      [(vector (hash-map :ability/type :ability/club-up :ability/description ?text
                                         :club-up/shock? false :club-up/breaks-on-maximum-damage? true
                                         :club-up/pistol-size :weapon/small :club-up/rifle-size :weapon/medium)) ?grants])
                 (and [(= ?id :combat-action/run)]
                      [(re-find ?speed ?text) [_ ?digits]]
                      [(parse-long ?digits) ?meters]
                      [(vector (hash-map :ability/type :ability/movement :ability/description ?text
                                         :movement/meters ?meters :movement/prone-divisor 2
                                         :movement/rough-terrain-divisor 2 :movement/possible-check :skill/exert)) ?grants])
                 (and [(= ?id :combat-action/fighting-withdrawal)]
                      [(vector (hash-map :ability/type :ability/withdrawal :ability/description ?text
                                         :withdrawal/includes-movement? false :withdrawal/prevents-free-attack? true)) ?grants])
                 (and [(= ?id :combat-action/use-a-skill)]
                      [(vector (hash-map :ability/type :ability/skill-check :ability/description ?text
                                         :combat-action/skill-check? true)) ?grants])
                 (and [(= ?id :combat-action/ready-or-stow-an-item)]
                      [(vector (hash-map :ability/type :ability/ready-or-stow :ability/description ?text
                                         :combat-action/items 1)) ?grants])
                 (and [(= ?id :combat-action/reload-a-weapon)]
                      [(vector (hash-map :ability/type :ability/reload :ability/description ?text
                                         :reload/readied-ammunition? true :reload/arrow-action :action/move)) ?grants])
                 (and [(= ?id :combat-action/drop-an-item)]
                      [(vector (hash-map :ability/type :ability/drop :ability/description ?text
                                         :combat-action/items 1)) ?grants]))
               [(count ?grants) ?n]
               [(range ?n) [?i ...]]
               [(nth ?grants ?i) ?grant]
               [(inc ?i) ?order]
               [(get ?grant :ability/type) ?type]
               [(name ?type) ?label]
               [(name ?id) ?owner]
               [(str ?owner "-" ?label) ?slug]
               [(keyword "ability" ?slug) ?ident]
               [(assoc ?grant :db/ident ?ident :ability/combat-action ?id :ability/order ?order) ?entry]]
             (combat-action-entries db)
             #"enemy armed with a melee weapon within melee range.*?One-handed ranged weapons and thrown weapons.*?([+-]\d+) penalty"
             #"sacrifice it to (Make a Melee Attack) or (Make a Ranged Attack) against a foe in range.*?([+-]\d+) penalty"
             #"(\d+) meters" total-defense-pattern)]
    (when-not (= 12 (count items) (count (set (map :db/ident items))))
      (throw (ex-info "Incomplete or duplicate combat action abilities" {:ids (mapv :db/ident items)})))
    (resource #'combat-action-abilities :collection/items items)))

(comment
  (combat-action-abilities db))

(defn combat-actions
  "Use the individual page 50 entries. Preserve the page 59 timing for dropping an item separately."
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [50 50] :query/kind :entities
   :resource/kind :collection :resource/entity :combat-action :resource/name "Common Actions in Combat"}
  [db]
  (resource #'combat-actions :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [[?id ?name ?type ?text]] ?definitions ?defense
           :where
           [(q [:find ?owner (distinct ?ref)
                :in [?ability ...]
                :where
                [(get ?ability :ability/combat-action) ?owner]
                [(get ?ability :db/ident) ?ref]]
               ?definitions) ?links]
           [(into {} ?links) ?index]
           [(get ?index ?id) ?refs]
           (or-join [?id ?text ?facts]
             (and [(contains? #{:combat-action/make-a-melee-attack :combat-action/make-a-ranged-attack
                                :combat-action/club-up-a-weapon} ?id)]
                  [(hash-map :combat-action/readied? true) ?facts])
             (and [(= ?id :combat-action/make-a-snap-attack)]
                  [(clojure.string/includes? ?text "Main Action impending or available") ?pending]
                  [(hash-map :combat-action/spends-main? true :combat-action/readied? true
                             :combat-action/accepts-pending-main? ?pending) ?facts])
             (and [(= ?id :combat-action/total-defense)]
                  [(re-matches ?defense ?text) [_ ?activation _ _ _]]
                  [(hash-map :combat-action/spends-main? true :combat-action/activation ?activation) ?facts])
             (and [(= ?id :combat-action/drop-an-item)]
                  [(hash-map :combat-action/summary-action :action/on-turn :source/summary-page 59) ?facts])
             (and [(contains? #{:combat-action/run :combat-action/fighting-withdrawal :combat-action/use-a-skill
                                :combat-action/ready-or-stow-an-item :combat-action/reload-a-weapon} ?id)]
                  [(hash-map) ?facts]))
           [(assoc ?facts :db/ident ?id :combat-action/name ?name :combat-action/abilities ?refs
                   :combat-action/type ?type :combat-action/description ?text) ?entry]]
         (combat-action-entries db) (:collection/items (combat-action-abilities db)) total-defense-pattern)))

(comment
  (combat-actions db))

(defn class-advancement-rules
  "Common level gains. Class-specific additions are in class-abilities."
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [56 57] :query/kind :entities
   :resource/kind :rule :resource/entity :class :resource/name "Benefits of Gaining a Level"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?minimum ?maximum ?save
               :where
               [_ :PDFTextStripper/getText ?raw]
               [(re-find ?section ?raw) [_ ?body]]
               [(?clean ?body) ?text]
               [(clojure.string/includes? ?text "six-sided dice equal to their new level")]
               [(clojure.string/includes? ?text "Constitution modifier to each one")]
               [(re-find ?minimum ?text) [_ ?floor]]
               [(parse-long ?floor) ?die-min]
               [(clojure.string/includes? ?text "current maximum hit points increase by one")]
               [(clojure.string/includes? ?text "three skill points they can spend")]
               [(clojure.string/includes? ?text "at least one of these points")]
               [(re-find ?maximum ?text) [_ ?cap]]
               [(parse-long ?cap) ?skill-max]
               [(re-find ?save ?text) [_ ?initial]]
               [(parse-long ?initial) ?base-save]
               [(clojure.string/includes? ?text "must be purchased in order") ?sequential]
               [(clojure.string/includes? ?text "They can’t save this pick") ?immediate]
               [(hash-map :db/ident :swn.rule/class-advancement
                          :advancement/hit-die "d6" :advancement/hit-dice-per-level 1
                          :advancement/modifier-per-die :attribute/constitution
                          :advancement/minimum-per-die ?die-min :advancement/minimum-hp-gain 1
                          :advancement/starting-save ?base-save :advancement/save-decrease-per-level 1
                          :advancement/skill-points 3 :advancement/skill-maximum ?skill-max
                          :advancement/skill-levels-in-order? ?sequential
                          :advancement/skill-points-bankable? true
                          :advancement/psychic-classes #{:class/psychic :class/partial-psychic}
                          :advancement/reserved-psychic-points 1
                          :advancement/psychic-uses #{:psychic/skill :psychic/technique}
                          :advancement/technique-picks-per-skill-level 1
                          :advancement/technique-pick-immediate? ?immediate
                          :advancement/technique-same-discipline? true
                          :advancement/technique-maximum :skill/level
                          :advancement/technique-cost :technique/level) ?rule]]
             db #"(?ms)^Benefits of Gaining a Level\n(.*?)^Purchase Improved Attributes$" prose
             #"lower a die’s result below (\d+)" #"cannot develop skills beyond level-(\d+)"
             #"saving throw scores of (\d+)")]
    (when-not rule (throw (ex-info "Missing advancement rules" {:pages [56 57]})))
    (resource #'class-advancement-rules rule)))

(comment
  (class-advancement-rules db))

(defn focus-advancement-rules
  "Focus levels and the value of a first-level skill bonus during advancement."
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [57 57] :query/kind :entities
   :resource/kind :rule :resource/entity :focus :resource/name "Choose New Foci"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?paragraphs ?levels ?digits ?points ?maximum ?numbers ?parse
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?section ?text) [_ ?body]]
               [(?paragraphs ?body) [?when ?bonus ?credit]]
               [(re-find ?levels ?when) [_ ?list]]
               [(re-seq ?digits ?list) ?values]
               [(?parse ?values) ?eligible]
               [(re-find ?points ?bonus) [_ ?word]]
               [(get ?numbers ?word) ?amount]
               [(re-find ?maximum ?credit) [_ ?level]]
               [(parse-long ?level) ?cap]
               [(clojure.string/includes? ?bonus "even if they aren’t high-enough level") ?exception]
               [(clojure.string/includes? ?credit "remain as credit") ?carry]
               [(hash-map :db/ident :swn.rule/focus-advancement
                          :focus-advancement/character-levels ?eligible
                          :focus-advancement/skill-points ?amount
                          :focus-advancement/waives-minimum-level? ?exception
                          :focus-advancement/carries-credit? ?carry
                          :focus-advancement/other-skill-at-level ?cap) ?rule]]
             db #"(?ms)^Choose New Foci\n(.*?)^New Skill$" paragraphs
             #"At levels ([\d, and]+) a PC" #"\d+"
             #"counts as (\w+) skill points"
             #"already at level-(\d+), .* on any other skill"
             {"three" 3} #(mapv parse-long %))]
    (when-not (:focus-advancement/skill-points rule)
      (throw (ex-info "Missing focus advancement rules" {:page 57})))
    (resource #'focus-advancement-rules rule)))

(comment
  (focus-advancement-rules db))

(defn skill-check-difficulties
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [47 47] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :skill-check}
  [db]
  (resource #'skill-check-difficulties
      (table :lookup ["Skill Check Difficulties"]
        (d/q '[:find (distinct ?entry) .
               :in $ ?scope ?row ?clean ?value
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?scope ?text) [_ ?body]]
               [(re-seq ?row ?body) [[_ ?label ?raw]]]
               [(?value ?label) ?difficulty]
               [(?clean ?raw) ?description]
               [(hash-map :skill-check/difficulty ?difficulty :skill-check/description ?description) ?entry]]
             db #"(?ms)^Skill Check Difficulties\n(.*?)^48• Combat$"
             #"(?ms)^(\d+\+?) (.*?)(?=^\d+\+? |\z)" prose cell-value))))

(comment
  (skill-check-difficulties db))

(defn hit-roll-modifiers
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [49 49] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :hit-roll}
  [db]
  (resource #'hit-roll-modifiers
      (stat-table db :lookup ["Circumstance" "Mod"]
                  #"(?m)^(.+) ([+-]\d+)\h*$"
                  [:hit-roll/circumstance :hit-roll/modifier])))

(comment
  (hit-roll-modifiers db))

(defn hacking-actions
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [55 55] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :hacking}
  [db]
  (resource #'hacking-actions
      (stat-table db :lookup ["Common Hacking Actions" "Difficulty"]
                  #"(?m)^(.+) (\d+)\h*$"
                  [:hacking/action :hacking/difficulty])))

(comment
  (hacking-actions db))

(defn hacking-modifiers
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [55 55] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :hacking
   :resource/name "Hacking"}
  [db]
  (resource #'hacking-modifiers :table/tables
      (into #{}
            (map (fn [[title rows]] (table :lookup [title "Modifier"] rows)))
            (d/q '[:find ?title (distinct ?entry)
                   :in $ ?table ?row
                   :where
                   [_ :PDFTextStripper/getText ?text]
                   [(re-seq ?table ?text) [[_ ?title ?body]]]
                   [(re-seq ?row ?body) [[_ ?description ?number]]]
                   [(parse-long ?number) ?modifier]
                   [(hash-map :table/name ?title :hacking/description ?description
                              :hacking/modifier ?modifier) ?entry]]
                 db #"(?m)^(Hacking Circumstances|Types of Systems) Modifier\n((?:.+ [+-]\d+\n)+)"
                 #"(?m)^(.+) ([+-]\d+)$"))))

(comment
  (hacking-modifiers db))

(defn experience-table
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [56 56] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :character}
  [db]
  (resource #'experience-table
      (stat-table db :lookup ["Character Level" "Total Experience Required"]
                  #"(?m)^(\d+\+?) (.+)\h*$"
                  [:character/level :character/total-experience-required])))

(comment
  (experience-table db))

(defn skill-point-costs
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [57 57] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :skill}
  [db]
  (resource #'skill-point-costs
      (stat-table db :lookup ["New Skill Level" "Skill Point Cost" "Minimum Character Level"]
                  #"(?m)^(\d+) (\d+) (\d+)\h*$"
                  [:skill/level :skill/point-cost :skill/minimum-character-level])))

(comment
  (skill-point-costs db))

(defn attribute-boost-costs
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [57 57] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :attribute}
  [db]
  (resource #'attribute-boost-costs
      (stat-table db :lookup ["Attribute Boost" "Skill Point Cost" "Minimum Character Level"]
                  #"(?m)^(\w+) (\d+) (\d+)\h*$"
                  [:attribute/boost :attribute/skill-point-cost :attribute/minimum-character-level])))

(comment
  (attribute-boost-costs db))

(comment
  (d/close conn))
