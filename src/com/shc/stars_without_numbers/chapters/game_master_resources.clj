(ns com.shc.stars-without-numbers.chapters.game-master-resources
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource paragraphs dice-table chapter-rules]]))

(comment
  ;; Evaluate these forms once, then reuse db in the examples below.
  (require '[com.shc.stars-without-numbers.db :as rulebook])
  (def conn (rulebook/connect))
  (def db (d/db conn)))

(comment
  ;; Close the connection when you're done.
  (d/close conn))

;;; Game Master Resources

(defn game-master-resources-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [231 247] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Game Master Resources"}
  [db]
  (resource #'game-master-resources-rules :sections/items
            (chapter-rules db #"(?ms)^(GAME MASTER RESOURCES\n.*?)^Na\nm\ne\nXP$" 231
                           (str "GAME MASTER RESOURCES|Your Game and Your Group|Common Game Master Complications|Death|"
                                "Skill Checks|Combat|Negotiation and Diplomacy|Searching and Investigation|"
                                "Salvage|Interstellar Trade|Quick Trade Rules|Converting First Edition Stars Without Number|"
                                "Converting Characters|Converting Psionics|Converting Creatures|Converting Ships|"
                                "Converting Equipment|Using Existing Sourcebooks|House Rules and the Game|Name Generators|"
                                "Making Names Memorable|Creating Alien Names|One-Roll NPCs|One-Roll Patrons|"
                                "One-Roll Urban Encounters|One-Roll Wilderness Encounters"))))

(comment
  (game-master-resources-rules db))

(defn quick-trade-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [235 235] :query/kind :entities
   :resource/kind :rule :resource/entity :trade :resource/name "Quick Trade Rules"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?buy ?sale ?discount
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 235)]
               [(get ?section :section/title) ?title]
               [(= ?title "Quick Trade Rules")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?buy ?text) [_ ?dice ?bulk ?finished ?expensive]]
               [(parse-long ?bulk) ?a]
               [(parse-long ?finished) ?b]
               [(com.shc.stars-without-numbers.chapters.shared/cell-value ?expensive) ?c]
               [(re-find ?sale ?text) [_ ?sell]]
               [(re-find ?discount ?text) [_ ?pct]]
               [(parse-long ?pct) ?rate]
               [(clojure.string/includes? ?text "10% price increase per Trade skill level")]
               [(clojure.string/includes? ?text "Cha/Trade skill check opposed by the seller’s Wis/ Trade")]
               [(clojure.string/includes? ?text "new deal with a week’s wait")]
               [(clojure.string/includes? ?text "roll 1d6")]
               [(clojure.string/includes? ?text "1 or less")]
               [(clojure.string/includes? ?text "-1 penalty if a better price was sought")]
               [(hash-map :db/ident :swn.rule/quick-trade
                          :trade/purchase-dice ?dice :trade/sale-dice ?sell
                          :trade/bulk-multiplier ?a :trade/finished-multiplier ?b :trade/expensive-multiplier ?c
                          :trade/deal-wait-weeks 1 :trade/skill :skill/trade
                          :trade/bargainer :attribute/charisma :trade/opponent :attribute/wisdom
                          :trade/discount-percent-per-level ?rate :trade/premium-percent-per-level ?rate
                          :trade/risk-die "1d6" :trade/bargaining-risk-modifier -1 :trade/loss-at-or-below 1) ?rule]]
             (:sections/items (game-master-resources-rules db))
             #"(\dd\d+) x (\d+) credits per ton.*?2d6 x (\d+) credits per ton.*?2d6 x ([\d,]+) credits per ton"
             #"roll (\dd\d+\+\d+) and multiply"
             #"price decreases by (\d+)%")]
    (when-not rule (throw (ex-info "Missing Quick Trade Rules" {:page 235})))
    (resource #'quick-trade-rules rule)))

(comment
  (quick-trade-rules db))

(defn name-generators
  "Each name row spans four percentiles. Each place spans two."
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [239 243] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Name Generators"}
  [db]
  (resource #'name-generators :table/tables
      (into #{}
            (map (fn [[die language title rows]]
                   (assoc (dice-table title [die rows]) :name/language language
                          :table/columns (if (= title "Place")
                                           [die "Place"]
                                           [die "Male" "Female" "Surname"]))))
            (d/q '[:find ?die ?language ?title (distinct ?entry)
                   :in $ ?die ?scope ?group ?row
                   :where
                   [_ :PDFTextStripper/getText ?text]
                   [(re-find ?scope ?text) [_ ?body]]
                   [(re-seq ?group ?body) [[_ ?letters ?rows]]]
                   [(clojure.string/replace ?letters "\n" "") ?language]
                   [(re-seq ?row ?rows) [[_ ?faces ?male ?female ?surname ?low ?a ?high ?b]]]
                   (or-join [?language ?faces ?male ?female ?surname ?low ?a ?high ?b ?title ?entry]
                     (and [(identity "Male Female Surname") ?title]
                          [(com.shc.stars-without-numbers.chapters.character-creation/attribute-score-range ?faces) [?roll ...]]
                          [(hash-map :name/language ?language :table/name ?title :table/roll ?roll
                                     :name/male ?male :name/female ?female :name/surname ?surname) ?entry])
                     (and [(identity "Place") ?title]
                          [(hash-map ?low ?a ?high ?b) [[?range ?place]]]
                          [(com.shc.stars-without-numbers.chapters.character-creation/attribute-score-range ?range) [?roll ...]]
                          [(hash-map :name/language ?language :table/name ?title :table/roll ?roll
                                     :name/place ?place) ?entry]))]
                 db "d100" #"(?ms)^Name Generators •239\h*\n(.*?)^244•"
                 #"(?m)^((?:[a-zA-Z]\n)+)((?:\d.+\n)+)"
                 #"(?m)^([\d-]+) (\S+) (\S+) (\S+) ([\d-]+) (\S+) ([\d-]+) (\S+)$"))))

(comment
  (name-generators db))

(defn one-roll-tables
  "All six dice per NPC, patron, urban encounter and wilderness encounter."
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [244 247] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Game Master Resources"}
  [db]
  (resource #'one-roll-tables :table/tables
      (into #{}
            (map (fn [[die group title rows]]
                   (assoc (dice-table title [die rows]) :table/group group)))
            (d/q '[:find ?die ?group ?name (distinct ?entry)
                   :in $ ?pages ?tables ?row
                   :where
                   [_ :PDFTextStripper/getText ?text]
                   [(re-seq ?pages ?text) [[_ ?group ?body]]]
                   [(re-seq ?tables ?body) [[_ ?die ?name ?rows]]]
                   [(re-seq ?row ?rows) [[_ ?digits ?result]]]
                   [(parse-long ?digits) ?roll]
                   [(hash-map :table/group ?group :table/name ?name
                              :table/roll ?roll :table/result ?result) ?entry]]
                 db #"(?ms)^(One-Roll [^\n•]+?)\n(.*?)(?=^One-Roll [^\n]+?$|^246•|^Na$)"
                 #"(?m)^(d\d+) (.+)\n((?:\d.+\n)+)" #"(?m)^(\d+) (.+)$"))))

(comment
  (one-roll-tables db))

(defn salvage-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [234 234] :query/kind :entities
   :resource/kind :rule :resource/entity :salvage :resource/name "Salvage"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 234)]
               [(get ?section :section/title) ?title]
               [(= ?title "Salvage")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "around half its purchase value")]
               [(clojure.string/includes? ?text "ten or twenty percent")]
               [(hash-map :db/ident :swn.rule/salvage
                          :salvage/typical-quick-sale-percent 50 :salvage/typical-fence-percent #{10 20}) ?rule]]
             (:sections/items (game-master-resources-rules db)))]
    (when-not rule (throw (ex-info "Missing Salvage" {:page 234})))
    (resource #'salvage-rules rule)))

(comment
  (salvage-rules db))

(defn character-conversion-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [236 236] :query/kind :entities
   :resource/kind :rule :resource/entity :conversion :resource/name "Converting Characters"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 236)]
               [(get ?section :section/title) ?title]
               [(= ?title "Converting Characters")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "highest skill is converted")]
               [(clojure.string/includes? ?text "other skills of the same level")]
               [(clojure.string/includes? ?text "keep their existing hit point totals if the new roll is lower")]
               [(clojure.string/includes? ?text "3 additional skill points")]
               [(hash-map :db/ident :swn.rule/character-conversion
                          :conversion/retain-class? true :conversion/keep-higher-hp? true
                          :conversion/merge-highest-skill? true :conversion/reassign-lower-at-same-level? true
                          :conversion/bonus-skill-points 3) ?rule]]
             (:sections/items (game-master-resources-rules db)))]
    (when-not rule (throw (ex-info "Missing Converting Characters" {:page 236})))
    (resource #'character-conversion-rules rule)))

(comment
  (character-conversion-rules db))

(defn psionic-conversion-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [236 236] :query/kind :entities
   :resource/kind :rule :resource/entity :conversion :resource/name "Converting Psionics"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 236)]
               [(get ?section :section/title) ?title]
               [(= ?title "Converting Psionics")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "halve it, and round it up")]
               [(clojure.string/includes? ?text "halve them, and round down")]
               [(clojure.string/includes? ?text "above level-0")]
               [(clojure.string/includes? ?text "one additional technique for each discipline")]
               [(hash-map :db/ident :swn.rule/psionic-conversion
                          :conversion/discipline-divisor 2 :conversion/primary-rounding :rounding/up
                          :conversion/secondary-rounding :rounding/down :conversion/minimum-technique-level 1
                          :conversion/free-per-level 1 :conversion/extra-per-discipline 1) ?rule]]
             (:sections/items (game-master-resources-rules db)))]
    (when-not rule (throw (ex-info "Missing Converting Psionics" {:page 236})))
    (resource #'psionic-conversion-rules rule)))

(comment
  (psionic-conversion-rules db))

(defn creature-conversion-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [236 236] :query/kind :entities
   :resource/kind :rule :resource/entity :conversion :resource/name "Converting Creatures"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?ac
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 236)]
               [(get ?section :section/title) ?title]
               [(= ?title "Converting Creatures")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?ac ?text) [_ ?n]]
               [(parse-long ?n) ?base]
               [(hash-map :db/ident :swn.rule/creature-conversion
                          :conversion/subtract-old-ac-from ?base) ?rule]]
             (:sections/items (game-master-resources-rules db))
             #"subtracting the creature’s AC from (\d+)")]
    (when-not rule (throw (ex-info "Missing Converting Creatures" {:page 236})))
    (resource #'creature-conversion-rules rule)))

(comment
  (creature-conversion-rules db))

(defn ship-conversion-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [236 236] :query/kind :entities
   :resource/kind :rule :resource/entity :conversion :resource/name "Converting Ships"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?cp
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 236)]
               [(get ?section :section/title) ?title]
               [(= ?title "Converting Ships")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?cp ?text) [_ ?low ?high]]
               [(parse-long ?low) ?ordinary]
               [(parse-long ?high) ?trained]
               [(hash-map :db/ident :swn.rule/ship-conversion
                          :conversion/civilian-and-fighter-cp ?ordinary
                          :conversion/military-and-experienced-pirate-cp ?trained) ?rule]]
             (:sections/items (game-master-resources-rules db))
             #"fighters should have (\d+) CP.*?pirates should have (\d+) CP")]
    (when-not rule (throw (ex-info "Missing Converting Ships" {:page 236})))
    (resource #'ship-conversion-rules rule)))

(comment
  (ship-conversion-rules db))

(defn equipment-conversion-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [236 236] :query/kind :entities
   :resource/kind :rule :resource/entity :conversion :resource/name "Converting Equipment"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 236)]
               [(get ?section :section/title) ?title]
               [(= ?title "Converting Equipment")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "monoblade as a medium advanced weapon")]
               [(clojure.string/includes? ?text "substitute Mental saves or a pure blind chance of 50%")]
               [(hash-map :db/ident :swn.rule/equipment-conversion
                          :conversion/monoblade :weapon/medium-advanced-weapon
                          :conversion/luck-save :save/mental :conversion/luck-alternative-percent 50) ?rule]]
             (:sections/items (game-master-resources-rules db)))]
    (when-not rule (throw (ex-info "Missing Converting Equipment" {:page 236})))
    (resource #'equipment-conversion-rules rule)))

(comment
  (equipment-conversion-rules db))
