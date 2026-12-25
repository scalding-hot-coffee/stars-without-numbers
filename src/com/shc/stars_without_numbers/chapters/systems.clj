(ns com.shc.stars-without-numbers.chapters.systems
  (:require [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource paragraphs prose table label-ident chapter-rules stat-table index-table]]))

;;; Systems

(defn- systems-sections [db]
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
                    "The Combat Sequence|Acting In Combat|Hitting in Combat|Morale in Combat")))

(defn- rule-prose [db page title]
  (or (d/q '[:find ?prose .
              :in [?section ...] ?page ?title ?boundary
              :where
              [(= (get ?section :section/page) ?page)]
              [(= (get ?section :section/title) ?title)]
              [(get ?section :section/paragraphs) ?paragraphs]
              [(clojure.string/join "\n\n" ?paragraphs) ?text]
              [(clojure.string/split ?text ?boundary 2) [?body]]
              [(clojure.string/replace ?body "/\n\n" "/") ?description]
              [(hash-map :rule/name ?title :rule/description ?description :section/page ?page) ?prose]]
            (systems-sections db) page title
            #"\n\n(?:Skill Check Difficulties|New Skill)\n")
      (throw (ex-info "Missing Systems rule prose" {:page page :title title}))))

;; The p. 59 quick reference repeats headings from earlier pages.
(def ^:private rule-headings
  {[46 "Saving Throws"] :swn.rule/saving-throws
   [46 "Scenes and Durations"] :swn.rule/scene
   [47 "Skill Checks"] :swn.rule/skill-check
   [47 "Aiding a Skill Check"] :swn.rule/aiding-a-skill-check
   [47 "Opposed Skill Checks"] :swn.rule/opposed-skill-checks
   [48 "Rounds and Initiative"] :swn.rule/initiative
   [49 "Hitting an Enemy"] :swn.rule/attack
   [52 "Forcing Enemy Movement"] :swn.rule/forced-movement
   [52 "Disarming a Foe"] :swn.rule/disarm
   [52 "Execution Attacks"] :swn.rule/execution-attack
   [52 "Two-Weapon Fighting"] :swn.rule/two-weapon
   [53 "Injury, Death, and Healing"] :swn.rule/injury
   [54 "The Digital Environment"] :swn.rule/digital-environment
   [54 "Executing the Hack"] :swn.rule/program-check
   [54 "Line Shunts"] :swn.rule/line-shunts
   [55 "Data Protocols"] :swn.rule/data-protocols
   [56 "Benefits of Gaining a Level"] :swn.rule/class-advancement
   [57 "Purchase Improved Attributes"] :swn.rule/attribute-improvement
   [57 "Choose New Foci"] :swn.rule/focus-advancement
   [58 "Falling"] :swn.rule/falling
   [58 "Poisons"] :swn.rule/poison
   [58 "Diseases"] :swn.rule/disease
   [58 "Radiation"] :swn.rule/radiation
   [58 "Hard Vacuum"] :swn.rule/vacuum
   [59 "Morale in Combat"] :swn.rule/morale})

(defn systems-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [45 59] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Systems"}
  [db]
  (resource #'systems-rules :sections/items
    (d/q '[:find (distinct ?entry) .
           :in [?section ...] ?rules ?placements ?boundary ?action-head ?action-entry
           :where
           [(get ?section :section/page) ?page]
           [(get ?section :section/index) ?index]
           [(get ?section :section/title) ?title]
           [(vector ?page ?title) ?key]
           (or-join [?section ?title ?key ?rules ?boundary ?primary]
             (and [(get ?rules ?key) ?rule]
                  [(hash-map :section/rule ?rule) ?primary])
             (and [(not (contains? ?rules ?key))]
                  [(get ?section :section/paragraphs) ?paragraphs]
                  [(clojure.string/join "\n\n" ?paragraphs) ?text]
                  [(clojure.string/split ?text ?boundary 2) [?body]]
                  [(clojure.string/split ?body (re-pattern "\n\n")) ?parts]
                  [(hash-map :section/title ?title :section/paragraphs ?parts) ?primary]))
           [(get ?placements ?page {}) ?layout]
           [(select-keys ?layout (range ?index)) ?earlier]
           [(count (apply concat (vals ?earlier))) ?shift]
           (or-join [?page ?section ?index ?layout ?action-head ?action-entry ?entries ?primary]
             (and [(<= 50 ?page 51)]
                  [(get ?section :section/paragraphs) ?parts]
                  [(clojure.string/join "\n" ?parts) ?body]
                  [(re-seq ?action-head ?body) ?actions]
                  [(mapv ?action-entry ?actions) ?refs]
                  (or-join [?page ?refs ?primary ?entries]
                    (and [(= 50 ?page)] [(into (vector ?primary) ?refs) ?entries])
                    (and [(= 51 ?page)] [(conj ?refs ?primary) ?entries])))
             (and [(not (<= 50 ?page 51))]
                  [(get ?layout ?index []) ?following]
                  [(into (vector ?primary) ?following) ?entries]))
           [(range (count ?entries)) [?offset ...]]
           [(nth ?entries ?offset) ?item]
           [(+ ?index ?shift ?offset) ?order]
           [(assoc ?item :section/page ?page :section/index ?order) ?entry]]
         (systems-sections db) rule-headings
         ;; Page → original section index → items following that section in print.
         {47 {0 [{:section/table :swn.table/skill-check-difficulties}]}
          48 {2 (mapv #(hash-map :section/action %) [:action/main :action/move :action/on-turn :action/instant])}
          49 {1 [{:section/table :swn.table/hit-roll-modifiers}]}
          55 {0 [{:section/table :swn.table/hacking-actions}
                 {:section/table :swn.table/hacking-circumstances}
                 {:section/table :swn.table/types-of-systems}]}
          56 {1 [{:section/table :swn.table/experience}]}
          57 {0 [{:section/table :swn.table/skill-point-costs}]
              2 [{:section/table :swn.table/attribute-boost-costs}]}
          59 {1 [{:section/table :swn.table/skill-check-difficulties}]}}
         #"\n\n(?:Main Action One per Turn|Circumstance Mod|Make a Melee Attack Main Action|Pick up an Item Move Action|Answer a Specific Question \(Difficulty|Character Level Total Experience Required)"
         #"(?m)(?:^|\. )([A-Z][a-zA-Z ]+?) (?:Main|Instant|Move|On Turn) Action$"
         (fn [[_ title]] {:section/combat-action (label-ident "combat-action" title)}))))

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
              (assoc (rule-prose db 46 "Saving Throws")
                     :db/ident :swn.rule/saving-throws :collection/items saves
                     :save/initial initial :save/initial-level 1 :save/decrease-per-level 1
                     :save/subtract-best-modifier? true
                     :save/die die :save/meet-or-beat? true :save/automatic-failure fail
                     :save/automatic-success succeed :save/default :save/mental
                     :save/npc-base npc :save/npc-hit-dice-divisor 2 :save/npc-rounding :rounding/down))))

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
                          :scene/loose-time-recovery-requires-rest? true) ?rule]]
             db #"(?ms)^Scenes and Durations\n(.*?)^Saving Throws" prose)]
    (when-not rule (throw (ex-info "Missing Scenes and Durations" {:page 46})))
    (resource #'scene-rules (merge (rule-prose db 46 "Scenes and Durations") rule))))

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
                          :check/difficulties :swn.table/skill-check-difficulties
                          :check/failure-may-complicate? true :check/meet-or-beat? true :check/best-applicable-skill? true
                          :check/untrained-penalty ?untrained :check/may-require-training? true
                          :check/peripheral-difficulty-increase ?peripheral
                          :check/usual-bonus-limit ?high :check/usual-penalty-limit ?low) ?rule]]
             db #"(?ms)^Skill Checks •47[^\n]*\nSkill Checks\n(.*?)^When To Call for a Check" prose
             #"roll (\d+d\d+) and add"
             #"suffer a (-\d+) penalty"
             #"difficulty usually increases by (\d+)"
             #"more than (\+\d+) or (-\d+)")]
    (when-not rule (throw (ex-info "Missing Skill Checks" {:page 47})))
    (resource #'skill-check-rules (merge (rule-prose db 47 "Skill Checks") rule))))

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
                          :check/rule :swn.rule/skill-check :aid/multiple-helpers? true
                          :aid/bonus-requires-success? true :aid/same-difficulty? true :aid/same-skill-required? false
                          :aid/bonus ?bonus :aid/maximum ?cap :aid/gm-approval? true) ?rule]]
             db #"(?ms)^Aiding a Skill Check\n(.*?)^Opposed Skill Checks" prose
             #"gets a (\+\d+) bonus.*?more than a (\+\d+) total bonus")]
    (when-not rule (throw (ex-info "Missing Aiding a Skill Check" {:page 47})))
    (resource #'aiding-a-skill-check (merge (rule-prose db 47 "Aiding a Skill Check") rule))))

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
                          :check/rule :swn.rule/skill-check :opposed/npc-role-bonus? true
                          :opposed/highest-wins? true :opposed/ties :side/pc
                          :opposed/unskilled-npc-dice ?dice :opposed/unskilled-npc-bonus 0) ?rule]]
             db #"(?ms)^Opposed Skill Checks\n(.*?)^Skill Check Difficulties" prose
             #"roll (\d+d\d+) and add nothing")]
    (when-not rule (throw (ex-info "Missing Opposed Skill Checks" {:page 47})))
    (resource #'opposed-skill-checks (merge (rule-prose db 47 "Opposed Skill Checks") rule))))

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
                          :initiative/reroll-each-round? false :initiative/highest-first? true
                          :initiative/default-npc-modifier 0 :initiative/group-optional? true
                          :initiative/group-best-pc-modifier? true :initiative/group-free-order? true
                          :check/rule :swn.rule/opposed-skill-checks
                          :ambush/pc-normally-requires-guard-down? true
                          :ambush/npc-skill-bonus-requires-relevant-role? true
                          :ambush/attacker-skill :skill/sneak :ambush/attacker-attribute :attribute/dexterity
                          :ambush/defender-skill :skill/notice :ambush/defender-attribute :attribute/wisdom
                          :ambush/defender-wins-ties? true :ambush/first-initiative-round 2
                          :ambush/surprised-actions #{:action/instant}) ?rule]]
             db #"(?ms)^Rounds and Initiative\n(.*?)^Types of Actions" prose
             #"Each rolls (\d+d\d+) and adds their (\w+) modifier")]
    (when-not rule (throw (ex-info "Missing Rounds and Initiative" {:page 48})))
    (resource #'initiative-rules (merge (rule-prose db 48 "Rounds and Initiative") rule))))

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
                          :attack/add-attack-bonus? true :attack/pc-add-skill? true :attack/pc-add-modifier? true
                          :attack/summary-allows-either-attribute? true :source/summary-page 59
                          :attack/npc-bonus-includes-modifiers? true :damage/pc-add-modifier? true
                          :damage/npc-add-modifier? false
                          :damage/default-bonus-skills #{:skill/punch} :shock/rule :swn.rule/shock
                          :attack/modifiers :swn.table/hit-roll-modifiers) ?rule]]
             db #"(?ms)^Hitting an Enemy\n(.*?)^Hit Roll Modifiers" prose
             #"assailant rolls (\d+d\d+)"
             #"suffer a (-\d+) penalty")]
    (when-not rule (throw (ex-info "Missing Hitting an Enemy" {:page 49})))
    (resource #'attack-rules (merge (rule-prose db 49 "Hitting an Enemy") rule))))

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
                          :attack/rule :swn.rule/attack :check/rule :swn.rule/opposed-skill-checks
                          :shove/hit-skill :skill/punch :shove/hit-damage 0
                          :shove/opposed-skills #{:skill/punch :skill/exert} :shove/gm-alternative :skill/stab
                          :shove/meters 3 :shove/prone-instead? true :shove/suggested-hazard-die ?die) ?rule]]
             db #"(?ms)^Forcing Enemy Movement\n(.*?)^Disarming a Foe" prose
             #"(\d+d\d+) is usually")]
    (when-not rule (throw (ex-info "Missing Forcing Enemy Movement" {:page 52})))
    (resource #'forced-movement-rules (merge (rule-prose db 52 "Forcing Enemy Movement") rule))))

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
                          :attack/rule :swn.rule/attack :check/rule :swn.rule/opposed-skill-checks
                          :disarm/normally-melee-only? true :disarm/check-uses-wielded-weapon? true
                          :disarm/scatter-random-direction? true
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
    (resource #'disarm-rules (merge (rule-prose db 52 "Disarming a Foe") rule))))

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
               [(clojure.string/includes? ?text "A melee attack always hits")]
               [(clojure.string/includes? ?text "completely helpless adjacent opponent")]
               [(hash-map :check/rule :swn.rule/skill-check
                          :execution/attribute :attribute/dexterity :execution/skill :skill/shoot
                          :execution/point-blank-difficulty ?close :execution/normal-difficulty ?normal
                          :execution/extreme-difficulty ?extreme) ?sniper]
               [(hash-map :execution/start-adjacent? true :execution/automatic-hit? true
                          :execution/may-close-this-round? false :execution/lethal-weapon-required? true
                          :execution/gm-may-exempt-specialists? true) ?melee]
               [(hash-map :execution/preparation-minutes 1 :execution/unsuspecting? true
                          :execution/attention-or-alarm-spoils? true :execution/ignores-ac? true
                          :execution/armor-penetration-required? true :execution/maximum-damage? true
                          :execution/save :save/physical :execution/penalty-equals-combat-skill? true
                          :execution/failed-save :injury/mortal :execution/incapacitation-possible? true
                          :execution/sniper ?sniper :execution/melee ?melee) ?prepared]
               [(hash-map :execution/adjacent? true :execution/automatic-hit? true
                          :execution/outcome :injury/mortal) ?helpless]
               [(hash-map :db/ident :swn.rule/execution-attack :injury/rule :swn.rule/injury
                          :execution/prepared ?prepared :execution/helpless ?helpless) ?rule]]
             db #"(?ms)^Execution Attacks\n(.*?)^Two-Weapon Fighting" prose
             #"difficulty of (\d+) for a point-blank shot, (\d+) for one at .*? and (\d+) for a shot")]
    (when-not rule (throw (ex-info "Missing Execution Attacks" {:page 52})))
    (resource #'execution-attack-rules (merge (rule-prose db 52 "Execution Attacks") rule))))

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
                          :attack/rule :swn.rule/attack :dual-wield/unarmed? false
                          :dual-wield/skills #{:skill/shoot :skill/stab} :dual-wield/minimum-level ?minimum
                          :dual-wield/hit-modifier ?hit :dual-wield/damage-bonus ?damage
                          :dual-wield/shock-bonus 0 :dual-wield/weapons-per-round 1) ?rule]]
             db #"(?ms)^Two-Weapon Fighting\n(.*?)^Desperate Measures" prose
             #"(?s)at least level-(\d+).*?suffers a (-\d+) penalty.*?gains a (\+\d+) bonus")]
    (when-not rule (throw (ex-info "Missing Two-Weapon Fighting" {:page 52})))
    (resource #'two-weapon-rules (merge (rule-prose db 52 "Two-Weapon Fighting") rule))))

(defn injury-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [53 53] :query/kind :entities
   :resource/kind :rule :resource/entity :injury :resource/name "Injury, Death, and Healing"}
  [db]
  (let [section (rule-prose db 53 "Injury, Death, and Healing")
        rule
        (d/q '[:find ?rule .
               :in ?text ?checks ?rest
               :where
               [(clojure.string/includes? ?text "six rounds")]
               [(clojure.string/includes? ?text "patches are expended even on a failure")]
               [(clojure.string/includes? ?text "non-lethally recover one hit point after ten minutes")]
               [(clojure.string/includes? ?text "no chance for stabilization")]
               [(clojure.string/includes? ?text "TL2 or lower medical care")]
               [(clojure.string/includes? ?text "bonus equal to the Heal skill")]
               [(clojure.string/includes? ?text "hit dice or character level")]
               [(re-find ?checks ?text) [_ ?none-raw ?kit-raw ?patch-raw]]
               [(parse-long ?none-raw) ?none]
               [(parse-long ?kit-raw) ?kit]
               [(parse-long ?patch-raw) ?patch]
               [(re-find ?rest ?text) [_ ?weeks]]
               [(vector (hash-map :stabilize/difficulty ?none)
                          (hash-map :stabilize/difficulty ?kit :stabilize/equipment :equipment/medkit
                                    :stabilize/equivalent-trauma-tools? true)
                          (hash-map :stabilize/difficulty ?patch :stabilize/equipment :equipment/lazarus-patch
                                    :stabilize/spent-on-failure? true)) ?options]
               [(hash-map :db/ident :swn.rule/injury
                          :injury/defeated-at-hp 0 :injury/mortal-rounds 6
                          :injury/mortal-can-act? false :injury/mortal-further-damage-fatal? true
                          :injury/dramatic-instant-death-gm-discretion? true
                          :recovery/nonlethal-minutes 10 :recovery/nonlethal-hp 1
                          :recovery/nonlethal-fragile? false
                          :stabilize/action :action/main :stabilize/skill :skill/heal
                          :stabilize/best-modifier-from #{:attribute/intelligence :attribute/dexterity}
                          :stabilize/options ?options
                          :stabilize/difficulty-per-elapsed-round 1 :stabilize/retry-next-round? true
                          :stabilize/automatic :technique/psychic-succor
                          :recovery/stabilized-minutes 10 :recovery/stabilized-hp 1
                          :recovery/stabilized-fragile? true :recovery/fragile-damage-fatal? true
                          :recovery/advanced-healing-ends-fragility? true
                          :recovery/tl4-weeks 1 :recovery/tl3-months 1
                          :recovery/tl2-or-lower-months-before-save 1 :recovery/tl2-or-lower-save :save/physical
                          :recovery/low-tech-bonus-skill :skill/heal :recovery/low-tech-uses-caregiver-skill? true
                          :recovery/low-tech-success-extra-weeks ?weeks :recovery/low-tech-failure-fatal? true
                          :recovery/nightly-hp :character/level :recovery/creature-nightly-hp :npc/hd
                          :recovery/nightly-requires-rest? true :recovery/nightly-while-fragile? false) ?rule]]
             (:rule/description section)
             #"difficulty of the check is (\d+) plus .*?difficulty is (\d+) plus .*?difficulty is (\d+) plus"
             #"within (\d+d\d+) more weeks")]
    (when-not rule (throw (ex-info "Missing Injury, Death, and Healing" {:page 53})))
    (resource #'injury-rules (merge section rule))))

(defn digital-environment-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [54 54] :query/kind :entities
   :resource/kind :rule :resource/entity :hacking :resource/name "The Digital Environment"}
  [db]
  (resource #'digital-environment-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "at least a minute")]
           [(clojure.string/includes? ?text "plugging into a terminal is a Main Action")]
           [(assoc ?base :db/ident :swn.rule/digital-environment
                   :hacking/terminal-action :action/main :hacking/ordinary-tap-minimum-minutes 1
                   :hacking/physical-interface-usual? true :hacking/scope-gm-decides? true) ?rule]]
         (rule-prose db 54 "The Digital Environment"))))

(defn line-shunt-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [54 54] :query/kind :entities
   :resource/kind :rule :resource/entity :hacking :resource/name "Line Shunts"}
  [db]
  (resource #'line-shunt-rules
    (d/q '[:find ?rule .
           :in ?base ?probe
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "usually require one line shunt")]
           [(clojure.string/includes? ?text "usually need two")]
           [(clojure.string/includes? ?text "need three")]
           [(clojure.string/includes? ?text "until the shunts are disturbed")]
           [(re-find ?probe ?text) [_ ?name]]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "hacking-action" ?name) ?id]
           [(assoc ?base :db/ident :swn.rule/line-shunts :hacking/shunt-item :equipment/line-shunt
                   :hacking/usual-professional-shunts 1 :hacking/usual-government-shunts 2
                   :hacking/usual-infotech-corporation-shunts 2 :hacking/high-security-shunts 3
                   :hacking/lasts-until-shunts-disturbed? true :hacking/probe ?id
                   :hacking/site-probe-exempt? true) ?rule]]
         (rule-prose db 54 "Line Shunts") #"necessary sites with the (.+?) hack")))

(defn data-protocol-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [55 55] :query/kind :entities
   :resource/kind :rule :resource/entity :hacking :resource/name "Data Protocols"}
  [db]
  (resource #'data-protocol-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "a month minus one week per level of Program")]
           [(clojure.string/includes? ?text "one-day minimum")]
           [(assoc ?base :db/ident :swn.rule/data-protocols
                   :hacking/foreign-requires-protocols? true :hacking/protocol-skill :skill/program
                   :hacking/manual-study-months 1 :hacking/study-weeks-off-per-level 1
                   :hacking/minimum-study-days 1) ?rule]]
         (rule-prose db 55 "Data Protocols"))))

(defn program-check-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [54 54] :query/kind :entities
   :resource/kind :rule :resource/entity :hacking :resource/name "Executing the Hack"}
  [db]
  (resource #'program-check-rules
    (d/q '[:find ?rule .
           :in ?base ?duration
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "ten minutes")]
           [(clojure.string/includes? ?text "at least an hour")]
           [(clojure.string/includes? ?text "second skill check at the same difficulty")]
           [(re-find ?duration ?text) [_ ?die]]
           [(assoc ?base :db/ident :swn.rule/program-check
                   :check/rule :swn.rule/skill-check :check/skill :skill/program :check/attribute :attribute/intelligence
                   :hacking/environment :swn.rule/digital-environment :hacking/line-shunts :swn.rule/line-shunts
                   :hacking/protocols :swn.rule/data-protocols
                   :hacking/preparation-hours 1 :hacking/prepared-action :action/main
                   :hacking/usual-minutes 10 :hacking/duration-die ?die :hacking/rounds-per-unit 1
                   :hacking/control-bonus-skill :skill/program :hacking/rushed-action :action/main
                   :hacking/repeat-modifier :hacking-modifier/repeated-attempt
                   :hacking/rush-modifier :hacking-modifier/rushed
                   :hacking/failure-second-check? true :hacking/second-check-immediate? true
                   :hacking/second-check-same-difficulty? true :hacking/second-success-avoids-alert-and-trace? true
                   :hacking/second-failure-alert-and-trace? true) ?rule]]
         (rule-prose db 54 "Executing the Hack") #"control for (\d+d\d+) rounds")))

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
                          :improvement/attribute-points ?points :improvement/maximum-purchases 5
                          :improvement/shared-across-attributes? true) ?rule]]
             db #"(?ms)^Purchase Improved Attributes\n(.*?)^Choose New Foci" prose
             #"Each improvement adds (\+\d+)")]
    (when-not rule (throw (ex-info "Missing Purchase Improved Attributes" {:page 57})))
    (resource #'attribute-improvement-rules (merge (rule-prose db 57 "Purchase Improved Attributes") rule))))

(defn morale-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [59 59] :query/kind :entities
   :resource/kind :rule :resource/entity :morale :resource/name "Morale in Combat"}
  [db]
  (let [section (rule-prose db 59 "Morale in Combat")
        rule
        (d/q '[:find ?rule .
               :in ?text ?roll
               :where
               [(clojure.string/includes? ?text "PCs never check morale")]
               [(clojure.string/includes? ?text "flee, withdraw, or surrender")]
               [(clojure.string/includes? ?text "first casualty and after half")]
               [(re-find ?roll ?text) [_ ?dice]]
               [(hash-map :db/ident :swn.rule/morale
                          :morale/dice ?dice :morale/at-or-below? true :morale/npc-only? true
                          :morale/failure-outcomes #{:morale/flee :morale/withdraw :morale/surrender}
                          :morale/check-on-first-casualty? true :morale/check-at-half-down? true) ?rule]]
             (:rule/description section)
             #"NPCs roll (\d+d\d+)")]
    (when-not rule (throw (ex-info "Missing Morale in Combat" {:page 59})))
    (resource #'morale-rules (merge section rule))))

(defn falling-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [58 58] :query/kind :entities
   :resource/kind :rule :resource/entity :hazard :resource/name "Falling"}
  [db]
  (let [section (rule-prose db 58 "Falling")
        rule
        (d/q '[:find ?rule .
               :in ?text ?roll
               :where
               [(clojure.string/includes? ?text "three full meters")]
               [(re-find ?roll ?text) [_ ?die]]
               [(hash-map :db/ident :swn.rule/falling
                          :falling/damage-die ?die :falling/full-meters-per-die 3
                          :falling/standard-gravity? true) ?rule]]
             (:rule/description section)
             #"suffer (\d+d\d+) damage")]
    (when-not rule (throw (ex-info "Missing Falling" {:page 58})))
    (resource #'falling-rules (merge section rule))))

(defn poison-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [58 58] :query/kind :entities
   :resource/kind :rule :resource/entity :hazard :resource/name "Poisons"}
  [db]
  (let [section (rule-prose db 58 "Poisons")
        rule
        (d/q '[:find ?rule .
               :in ?text ?delay ?care
               :where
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
                          :hazard/equipment :equipment/medkit
                          :poison/attempts 1 :poison/specific-antivenin-succeeds? true
                          :poison/revival-rounds 6 :poison/revival-rule :swn.rule/injury
                          :poison/revival-hp 1 :poison/living-treatment-immediate? true) ?rule]]
             (:rule/description section)
             #"require (\d+d\d+) rounds"
             #"TL(\d+) medkit.*?difficulty (\d+).*?difficulty (\d+)")]
    (when-not rule (throw (ex-info "Missing Poisons" {:page 58})))
    (resource #'poison-rules (merge section rule))))

(defn disease-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [58 58] :query/kind :entities
   :resource/kind :rule :resource/entity :hazard :resource/name "Diseases"}
  [db]
  (let [section (rule-prose db 58 "Diseases")
        rule
        (d/q '[:find ?rule .
               :in ?text ?care
               :where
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
             (:rule/description section)
             #"TL(\d+) medical supplies.*?difficulty (\d+).*?difficulty (\d+)")]
    (when-not rule (throw (ex-info "Missing Diseases" {:page 58})))
    (resource #'disease-rules (merge section rule))))

(defn radiation-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [58 58] :query/kind :entities
   :resource/kind :rule :resource/entity :hazard :resource/name "Radiation"}
  [db]
  (let [section (rule-prose db 58 "Radiation")
        rule
        (d/q '[:find ?rule .
               :in ?text ?death ?care
               :where
               [(clojure.string/includes? ?text "once per day")]
               [(clojure.string/includes? ?text "below half their original")]
               [(re-find ?death ?text) [_ ?die ?threshold-raw]]
               [(parse-long ?threshold-raw) ?threshold]
               [(clojure.string/includes? ?text "lose any excess maximum hit points")]
               [(clojure.string/includes? ?text "cannot be revived by Psychic Succor")]
               [(clojure.string/includes? ?text "hospital or ship’s sick bay")]
               [(re-find ?care ?text) [_ ?tl-raw ?difficulty-raw]]
               [(parse-long ?tl-raw) ?tl]
               [(parse-long ?difficulty-raw) ?difficulty]
               [(hash-map :hazard/attribute :attribute/intelligence :hazard/skill :skill/heal
                          :hazard/equipment :equipment/medkit :hazard/medkit-tech-level ?tl
                          :hazard/typical-difficulty ?difficulty
                          :radiation/medkit-attempts-per-day 1 :radiation/recovery-per-success 1) ?nonfatal]
               [(hash-map :db/ident :swn.rule/radiation
                          :hazard/save :save/physical :radiation/attribute :attribute/constitution
                          :radiation/loss-per-failed-save 1 :radiation/instant-death-below ?threshold
                          :radiation/delayed-death-below-half? true :radiation/weeks-to-death ?die
                          :radiation/weak-source-protection :equipment/vacc-suit
                          :radiation/reduce-max-hp-on-modifier-loss? true
                          :radiation/revival-after-death? false :radiation/nonfatal-care ?nonfatal
                          :radiation/fatal-care-level 4 :radiation/fatal-care-sites #{:care/hospital :care/ship-sick-bay}
                          :radiation/hospital-recovery-per-week 1) ?rule]]
             (:rule/description section)
             #"die in (\d+d\d+) weeks.*?Constitution score of (\d+)"
             #"Non-fatal doses can be treated by a TL(\d+) medkit and an Int/Heal check at difficulty (\d+)")]
    (when-not rule (throw (ex-info "Missing Radiation" {:page 58})))
    (resource #'radiation-rules (merge section rule))))

(defn vacuum-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [58 58] :query/kind :entities
   :resource/kind :rule :resource/entity :hazard :resource/name "Hard Vacuum"}
  [db]
  (let [section (rule-prose db 58 "Hard Vacuum")
        rule
        (d/q '[:find ?rule .
               :in ?text ?damage
               :where
               [(clojure.string/includes? ?text "one plus their Constitution modifier")]
               [(clojure.string/includes? ?text "assuming the damage hasn’t felled them")]
               [(re-find ?damage ?text) [_ ?die]]
               [(hash-map :db/ident :swn.rule/vacuum
                          :hazard/save :save/physical :vacuum/base-rounds 1
                          :vacuum/rounds-modifier :attribute/constitution :vacuum/damage-per-round ?die
                          :vacuum/save-for-consciousness? true :vacuum/save-only-if-standing-after-damage? true) ?rule]]
             (:rule/description section)
             #"suffer (\d+d\d+) damage")]
    (when-not rule (throw (ex-info "Missing Hard Vacuum" {:page 58})))
    (resource #'vacuum-rules (merge section rule))))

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
                             :movement/rough-terrain-divisor 2
                             :movement/withdrawal :combat-action/fighting-withdrawal
                             :movement/free-attack-per-engaged-melee-foe? true
                             :movement/ranged-only-foe-exempt? true) ?facts])
             (and [(clojure.string/starts-with? ?limit "Any Amount")]
                  [(= ?id :action/instant) ?any-time]
                  [(hash-map :action/unlimited? true :action/out-of-turn? ?any-time) ?facts]))
           [(assoc ?facts :db/ident ?id :action/name ?title :action/limit ?limit
                   :action/description ?text) ?entry]]
         db #"(?ms)^Types of Actions\n(.*?)^Combat •49"
         #"(?ms)^(Main|Move|On Turn|Instant) Action (One per Turn|Any Amount[^\n]*)\n(.*?)(?=^(?:Main|Move|On Turn|Instant) Action (?:One per Turn|Any Amount)|\z)"
         prose)))

(def ^:private total-defense-pattern
  #"^(.*already employed their Main Action\.) (They become immune to Shock damage for the round from melee weapons, regardless of their Armor Class,) (and gain a ([+-]\d+) bonus to their Armor Class until their next turn\.)$")

(defn- combat-action-entries [db]
  (d/q '[:find ?id ?name ?type ?text ?page
         :in $ [[?page ?section]] ?heading ?clean
         :where
         [_ :PDFTextStripper/getText ?book]
         [(re-find ?section ?book) [_ ?body]]
         [(re-seq ?heading ?body) [[_ ?name ?timing ?raw]]]
         [(?clean ?raw) ?text]
         [(com.shc.stars-without-numbers.chapters.shared/label-ident "combat-action" ?name) ?id]
         [(com.shc.stars-without-numbers.chapters.shared/label-ident "action" ?timing) ?type]]
       db [[50 #"(?ms)^Common Actions in Combat\n(.*?)^Examples of Murder"]
           [51 #"(?ms)^(Pick up an Item Move Action\h*\n.*?)^52• Combat"]]
       #"(?ms)^([A-Z][A-Za-z ]+?) (Main|Instant|Move|On Turn) Action\h*\n(.*?)(?=^[A-Z][A-Za-z ]+? (?:Main|Instant|Move|On Turn) Action\h*$|\z)"
       prose))

(defn combat-action-abilities
  "One grant per effect. The owning action supplies its timing, prerequisites and cost."
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [50 51] :query/kind :entities
   :resource/kind :collection :resource/entity :ability :resource/name "Common Actions in Combat"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in [[?id _ _ ?text _]] ?ranged ?snap ?defense
               :where
               (or-join [?id ?text ?grants]
                 (and [(= ?id :combat-action/make-a-melee-attack)]
                      [(vector (hash-map :ability/type :ability/melee-attack
                                         :attack/rule :swn.rule/attack)) ?grants])
                 (and [(= ?id :combat-action/make-a-ranged-attack)]
                      [(re-find ?ranged ?text) [_ ?digits]]
                      [(parse-long ?digits) ?penalty]
                      ;; Both restrictions apply only in reach of an enemy armed for melee.
                      [(vector (hash-map :ability/type :ability/ranged-attack
                                         :attack/rule :swn.rule/attack
                                         :melee/trigger :melee/armed-enemy-in-range
                                         :melee/two-handed-ranged? false
                                         :melee/one-handed-or-thrown-penalty ?penalty)) ?grants])
                 (and [(= ?id :combat-action/make-a-snap-attack)]
                      [(re-find ?snap ?text) [_ ?close ?far ?digits]]
                      [(com.shc.stars-without-numbers.chapters.shared/label-ident "combat-action" ?close) ?melee]
                      [(com.shc.stars-without-numbers.chapters.shared/label-ident "combat-action" ?far) ?ranged-id]
                      [(hash-set ?melee ?ranged-id) ?options]
                      [(parse-long ?digits) ?penalty]
                      [(vector (hash-map :ability/type :ability/snap-attack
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
                      [(vector (hash-map :ability/type :ability/club-up
                                         :club-up/shock? false :club-up/breaks-on-maximum-damage? true
                                         :club-up/pistol-weapon :weapon/small-primitive-weapon
                                         :club-up/rifle-weapon :weapon/medium-primitive-weapon
                                         :club-up/reversible? true)) ?grants])
                 (and [(= ?id :combat-action/run)]
                      [(vector (hash-map :ability/type :ability/movement
                                         :movement/prone-divisor 2 :movement/possible-check :skill/exert)) ?grants])
                 (and [(= ?id :combat-action/fighting-withdrawal)]
                      [(vector (hash-map :ability/type :ability/withdrawal
                                         :withdrawal/includes-movement? false :withdrawal/prevents-free-attack? true)) ?grants])
                 (and [(= ?id :combat-action/use-a-skill)]
                      [(vector (hash-map :ability/type :ability/skill-check
                                         :check/rule :swn.rule/skill-check)) ?grants])
                 (and [(= ?id :combat-action/ready-or-stow-an-item)]
                      [(vector (hash-map :ability/type :ability/ready-or-stow
                                         :ability/items 1)) ?grants])
                 (and [(= ?id :combat-action/reload-a-weapon)]
                      [(vector (hash-map :ability/type :ability/reload
                                         :reload/readied-ammunition? true :reload/arrow-action :action/move)) ?grants])
                 (and [(= ?id :combat-action/drop-an-item)]
                      [(vector (hash-map :ability/type :ability/drop :ability/items 1)) ?grants])
                 (and [(= ?id :combat-action/pick-up-an-item)]
                      [(vector (hash-map :ability/type :ability/pick-up :ability/items 1
                                         :pickup/leaves-readied? true)) ?grants])
                 (and [(= ?id :combat-action/stand-up)]
                      [(vector (hash-map :ability/type :ability/stand-up :prone/ends? true)) ?grants])
                 (and [(= ?id :combat-action/go-prone)]
                      [(vector (hash-map :ability/type :ability/go-prone :prone/starts? true
                                         :prone/modifiers :swn.table/hit-roll-modifiers)) ?grants])
                 (and [(= ?id :combat-action/hold-an-action)]
                      [(clojure.string/includes? ?text "as an Instant action")]
                      [(vector (hash-map :ability/type :ability/hold :hold/release-action :action/instant
                                         :hold/remaining-actions? true :ability/duration :duration/current-round
                                         :hold/resolves-before-trigger? true)) ?grants]))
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
             total-defense-pattern)]
    (when-not (= 16 (count items) (count (set (map :db/ident items))))
      (throw (ex-info "Incomplete or duplicate combat action abilities" {:ids (mapv :db/ident items)})))
    (resource #'combat-action-abilities :collection/items items)))

(defn combat-actions
  "Use the individual entries on pages 50–51. Preserve the page 59 timing for dropping an item separately."
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [50 51] :query/kind :entities
   :resource/kind :collection :resource/entity :combat-action :resource/name "Common Actions in Combat"}
  [db]
  (resource #'combat-actions :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [[?id ?name ?type ?text ?page]] ?definitions ?defense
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
                  [(hash-map :combat-action/cost :action/main :combat-action/readied? true
                             :combat-action/accepts-pending-main? ?pending) ?facts])
             (and [(= ?id :combat-action/total-defense)]
                  [(re-matches ?defense ?text) [_ ?activation _ _ _]]
                  [(hash-map :combat-action/cost :action/main :combat-action/activation ?activation) ?facts])
             (and [(= ?id :combat-action/pick-up-an-item)]
                  [(hash-map :combat-action/requires-free-hand? true) ?facts])
             (and [(= ?id :combat-action/drop-an-item)]
                  [(hash-map :combat-action/summary-action :action/on-turn :source/summary-page 59) ?facts])
             (and [(contains? #{:combat-action/run :combat-action/fighting-withdrawal :combat-action/use-a-skill
                                :combat-action/ready-or-stow-an-item :combat-action/reload-a-weapon
                                :combat-action/go-prone :combat-action/stand-up :combat-action/hold-an-action} ?id)]
                  [(hash-map) ?facts]))
           [(assoc ?facts :db/ident ?id :combat-action/name ?name :combat-action/abilities ?refs
                   :section/page ?page :combat-action/timing ?type :combat-action/description ?text) ?entry]]
         (combat-action-entries db) (:collection/items (combat-action-abilities db)) total-defense-pattern)))

(defn class-advancement-rules
  "Common level gains. Class-specific additions are in class-abilities."
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [56 57] :query/kind :entities
   :resource/kind :rule :resource/entity :class :resource/name "Benefits of Gaining a Level"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?minimum ?maximum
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
               [(clojure.string/includes? ?text "must be purchased in order") ?sequential]
               [(clojure.string/includes? ?text "They can’t save this pick") ?immediate]
               [(hash-map :db/ident :swn.rule/class-advancement
                          :advancement/hit-die "d6" :advancement/hit-dice-per-level 1
                          :advancement/modifier-per-die :attribute/constitution
                          :advancement/minimum-per-die ?die-min :advancement/minimum-hp-gain 1
                          :advancement/save-rule :swn.rule/saving-throws
                          :advancement/skill-points 3 :advancement/skill-maximum ?skill-max
                          :advancement/skill-levels-in-order? ?sequential
                          :advancement/skill-points-bankable? true
                          :advancement/immediate-training-required? false
                          :advancement/banked-needs-teacher-or-explanation? true
                          :advancement/banked-training-maximum-days 7
                          :advancement/banked-usually-mid-scene? false
                          :advancement/psychic-classes #{:class/psychic :class/partial-psychic}
                          :advancement/reserved-psychic-points 1
                          :advancement/psychic-uses #{:psychic/skill :psychic/technique}
                          :advancement/technique-picks-per-skill-level 1
                          :advancement/technique-pick-immediate? ?immediate
                          :advancement/technique-same-discipline? true
                          :advancement/technique-maximum :skill/level
                          :advancement/technique-cost :technique/level
                          :advancement/technique-points-per-level 1) ?rule]]
             db #"(?ms)^Benefits of Gaining a Level\n(.*?)^Purchase Improved Attributes$" prose
             #"lower a die’s result below (\d+)" #"cannot develop skills beyond level-(\d+)")]
    (when-not rule (throw (ex-info "Missing advancement rules" {:pages [56 57]})))
    (resource #'class-advancement-rules (merge (rule-prose db 56 "Benefits of Gaining a Level") rule))))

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
                          :focus-advancement/first-level-bonus-skill-only? true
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
    (resource #'focus-advancement-rules (merge (rule-prose db 57 "Choose New Foci") rule))))

(defn skill-check-difficulties
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [47 47] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :skill-check}
  [db]
  (resource #'skill-check-difficulties
      (assoc (table :lookup ["Skill Check Difficulties"]
        (d/q '[:find (distinct ?entry) .
               :in $ ?scope ?row ?clean
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?scope ?text) [_ ?body]]
               [(re-seq ?row ?body) [[_ ?digits ?suffix ?raw]]]
               [(parse-long ?digits) ?difficulty]
               [(= ?suffix "+") ?open]
               [(?clean ?raw) ?description]
               [(hash-map :check/difficulty ?difficulty :check/open-ended? ?open
                          :check/description ?description) ?entry]]
             db #"(?ms)^Skill Check Difficulties\n(.*?)^48• Combat$"
             #"(?ms)^(\d+)(\+?) (.*?)(?=^\d+\+? |\z)" prose))
             :db/ident :swn.table/skill-check-difficulties)))

(defn hit-roll-modifiers
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [49 49] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :hit-roll}
  [db]
  (let [table (stat-table db :lookup ["Circumstance" "Mod"]
                          #"(?m)^(.+) ([+-]\d+)\h*$"
                          [:hit-roll/circumstance :hit-roll/modifier])
        rows (d/q '[:find (distinct ?entry) .
                    :in [?row ...]
                    :where
                    [(get ?row :hit-roll/circumstance) ?label]
                    (or-join [?label ?condition]
                      (and [(= ?label "Shooting at a distant prone foe")]
                           [(hash-map :hit-roll/target-prone? true :hit-roll/adjacent? false
                                      :hit-roll/ranged-only? true) ?condition])
                      (and [(= ?label "Shooting or meleeing an adjacent prone foe")]
                           [(hash-map :hit-roll/target-prone? true :hit-roll/adjacent? true) ?condition])
                      (and [(= ?label "Melee attacking while prone")]
                           [(hash-map :hit-roll/attacker-prone? true :hit-roll/melee-only? true) ?condition])
                      (and [(= ?label "The target is at least half behind cover")]
                           [(hash-map :hit-roll/cover :cover/half) ?condition])
                      (and [(= ?label "The target is almost completely in cover")]
                           [(hash-map :hit-roll/cover :cover/full) ?condition])
                      (and [(= ?label "Shooting from a prepared firing position")]
                           [(hash-map :hit-roll/ranged-only? true :hit-roll/usual-setup-minutes 5) ?condition]))
                    [(merge ?row ?condition) ?entry]]
                  (:table/rows table))]
    (when-not (= 6 (count rows) (count (:table/rows table)))
      (throw (ex-info "Unrecognized hit roll circumstance" {:page 49})))
    (resource #'hit-roll-modifiers
              (assoc table :db/ident :swn.table/hit-roll-modifiers
                     :table/name "Hit Roll Modifiers" :table/rows rows
                     :hit-roll/prone-stacks-with-hard-cover? false
                     :hit-roll/melee-usually-ignores-cover? true))))

(defn- hacking-action-rows [db]
  (stat-table db :lookup ["Common Hacking Actions" "Difficulty"]
              #"(?m)^(.+) (\d+)\h*$" [:hacking/action :hacking/difficulty]
              :stop "Hacking Circumstances" :reference [:row/hacking-action "hacking-action"]))

(defn hacking-actions
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [55 55] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :hacking}
  [db]
  (resource #'hacking-actions
    (assoc (index-table (hacking-action-rows db) :row/hacking-action)
           :db/ident :swn.table/hacking-actions)))

(defn example-hacking-actions
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [55 55] :query/kind :entities
   :resource/kind :collection :resource/entity :hacking-action :resource/name "Example Hacking Actions"}
  [db]
  (let [rows (:table/rows (hacking-action-rows db))
        actions
        (d/q '[:find (distinct ?entry) .
               :in $ [?row ...] ?section ?example ?clean
               :where
               [_ :PDFTextStripper/getText ?book]
               [(re-find ?section ?book) [_ ?body]]
               [(re-seq ?example ?body) [[_ ?name ?digits ?raw]]]
               [(get ?row :hacking/action) ?name]
               [(parse-long ?digits) ?difficulty]
               [(get ?row :hacking/difficulty) ?difficulty]
               [(get ?row :row/hacking-action) ?id]
               [(?clean ?raw) ?description]
               (or-join [?id ?facts]
                 (and [(= ?id :hacking-action/answer-a-specific-question)]
                      [(hash-map :hacking/single-fact? true) ?facts])
                 (and [(= ?id :hacking-action/get-general-information)]
                      [(hash-map :hacking/single-topic? true) ?facts])
                 (and [(= ?id :hacking-action/complete-database-acquisition)]
                      [(hash-map :hacking/entire-database-local? true :hacking/significant-minimum-hours 1
                                 :hacking/significant-minimum-shunts 1 :hacking/storage-required? true) ?facts])
                 (and [(= ?id :hacking-action/suppress-a-system)]
                      [(hash-map :hacking/same-type-only? true :hacking/resumes-without-record? true) ?facts])
                 (and [(= ?id :hacking-action/subvert-a-system)]
                      [(hash-map :hacking/control-action :action/main :hacking/control-each-round? true
                                 :hacking/uncontrolled-maintains-state? true) ?facts])
                 (and [(= ?id :hacking-action/sabotage-a-system)]
                      [(hash-map :hacking/until-repaired? true :hacking/alerts-overseers? true) ?facts]))
               [(assoc ?facts :db/ident ?id :hacking/action ?name :hacking/difficulty ?difficulty
                       :hacking/description ?description :hacking/rule :swn.rule/program-check) ?entry]]
             db rows #"(?ms)^Example Hacking Actions\n(.*?)^Common Hacking Actions Difficulty"
             #"(?ms)^([^\n]+?) \(Difficulty (\d+)\): (.*?)(?=^[^\n]+? \(Difficulty \d+\):|\z)" prose)]
    (when-not (= (count rows) (count actions) 6)
      (throw (ex-info "Hacking examples and difficulty table disagree" {:page 55})))
    (resource #'example-hacking-actions :collection/items actions)))

(defn hacking-modifiers
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [55 55] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :hacking
   :resource/name "Hacking"}
  [db]
  (resource #'hacking-modifiers :table/tables
    (into #{}
          (map (fn [[title id rows]] (assoc (table :lookup [title "Modifier"] rows) :db/ident id)))
          (d/q '[:find ?title ?id (distinct ?entry)
                 :in $ ?table ?row ?repeat
                 :where
                 [_ :PDFTextStripper/getText ?text]
                 [(re-seq ?table ?text) [[_ ?title ?body]]]
                 [(com.shc.stars-without-numbers.chapters.shared/label-ident "swn.table" ?title) ?id]
                 [(re-seq ?row ?body) [[_ ?description ?number]]]
                 [(parse-long ?number) ?modifier]
                 (or-join [?description ?repeat ?facts]
                   (and [(re-matches ?repeat ?description) [_ ?digits]]
                        [(parse-long ?digits) ?hours]
                        [(hash-map :db/ident :hacking-modifier/repeated-attempt
                                   :hacking/repeat-window-hours ?hours :hacking/same-system? true
                                   :hacking/per-prior-attempt? true :hacking/counts-failed-attempts? true) ?facts])
                   (and [(= ?description "Rushed work for an unplanned hack")]
                        [(hash-map :db/ident :hacking-modifier/rushed) ?facts])
                   (and [(not (re-matches ?repeat ?description))]
                        [(not= ?description "Rushed work for an unplanned hack")]
                        [(hash-map) ?facts]))
                 [(assoc ?facts :hacking/description ?description :hacking/modifier ?modifier) ?entry]]
               db #"(?m)^(Hacking Circumstances|Types of Systems) Modifier\n((?:.+ [+-]\d+\n)+)"
               #"(?m)^(.+) ([+-]\d+)$" #"Each hack after the first per (\d+) hours"))))

(defn experience-table
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [56 56] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :character}
  [db]
  (let [rows (d/q '[:find (distinct ?entry) .
                    :in $ ?section ?row ?extension
                    :where
                    [_ :PDFTextStripper/getText ?text]
                    [(re-find ?section ?text) [_ ?body]]
                    [(re-seq ?row ?body) [[_ ?level ?cost]]]
                    (or-join [?level ?cost ?extension ?entry]
                      (and [(parse-long ?level) ?n] [(parse-long ?cost) ?xp]
                           [(hash-map :experience/level ?n :experience/total-required ?xp) ?entry])
                      (and [(clojure.string/ends-with? ?level "+")]
                           [(parse-long (subs ?level 0 (dec (count ?level)))) ?start]
                           [(re-matches ?extension ?cost) [_ ?digits]]
                           [(parse-long ?digits) ?step]
                           [(hash-map :table/fields [:experience/level-label :experience/description]
                                      :experience/level-label ?level :experience/description ?cost
                                      :experience/from-level ?start :experience/points-per-level ?step
                                      :experience/gm-discretion? true) ?entry]))]
                  db #"(?ms)^Character Level Total Experience Required\n(.*?)^Advancement •57"
                  #"(?m)^(\d+\+?) (.+)$" #"\+(\d+) points for each level more")]
    (resource #'experience-table
      (assoc (table :lookup ["Character Level" "Total Experience Required"] rows)
             :db/ident :swn.table/experience :table/fields [:experience/level :experience/total-required]))))

(defn skill-point-costs
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [57 57] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :skill}
  [db]
  (resource #'skill-point-costs
    (assoc (stat-table db :lookup ["New Skill Level" "Skill Point Cost" "Minimum Character Level"]
                       #"(?m)^(\d+) (\d+) (\d+)\h*$"
                       [:skill/level :skill/point-cost :skill/minimum-character-level])
           :db/ident :swn.table/skill-point-costs :advancement/rule :swn.rule/class-advancement)))

(defn attribute-boost-costs
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [57 57] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :attribute}
  [db]
  (let [rows (d/q '[:find (distinct ?entry) .
                    :in $ ?section ?row
                    :where
                    [_ :PDFTextStripper/getText ?text]
                    [(re-find ?section ?text) [_ ?body]]
                    [(re-seq ?row ?body) ?matches]
                    [(range (count ?matches)) [?i ...]]
                    [(nth ?matches ?i) [_ ?label ?price ?level]]
                    [(inc ?i) ?ordinal]
                    [(parse-long ?price) ?points]
                    [(parse-long ?level) ?minimum]
                    [(hash-map :attribute/boost ?label :attribute/purchase-number ?ordinal
                               :attribute/skill-point-cost ?points :attribute/minimum-character-level ?minimum) ?entry]]
                  db #"(?ms)^Attribute\nBoost\nSkill Point\nCost\nMinimum\nCharacter Level\n(.*?)^58•"
                  #"(?m)^(\w+) (\d+) (\d+)\h*$")]
    (resource #'attribute-boost-costs
      (assoc (table :lookup ["Attribute Boost" "Skill Point Cost" "Minimum Character Level"] rows)
             :db/ident :swn.table/attribute-boost-costs :improvement/rule :swn.rule/attribute-improvement
             :table/fields [:attribute/boost :attribute/skill-point-cost :attribute/minimum-character-level]))))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (systems-sections db)

  (rule-prose db 47 "Skill Checks")

  (systems-rules db)

  (saving-throws db)

  (scene-rules db)

  (skill-check-rules db)

  (aiding-a-skill-check db)

  (opposed-skill-checks db)

  (initiative-rules db)

  (attack-rules db)

  (forced-movement-rules db)

  (disarm-rules db)

  (execution-attack-rules db)

  (two-weapon-rules db)

  (injury-rules db)

  (digital-environment-rules db)

  (line-shunt-rules db)

  (data-protocol-rules db)

  (program-check-rules db)

  (attribute-improvement-rules db)

  (morale-rules db)

  (falling-rules db)

  (poison-rules db)

  (disease-rules db)

  (radiation-rules db)

  (vacuum-rules db)

  (action-types db)

  (combat-action-entries db)

  (combat-action-abilities db)

  (combat-actions db)

  (class-advancement-rules db)

  (focus-advancement-rules db)

  (skill-check-difficulties db)

  (hit-roll-modifiers db)

  (hacking-action-rows db)

  (hacking-actions db)

  (example-hacking-actions db)

  (hacking-modifiers db)

  (experience-table db)

  (skill-point-costs db)

  (attribute-boost-costs db)

  (d/close conn))
