(ns com.shc.stars-without-numbers.chapters.game-master-resources
  (:require [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource dice-table chapter-rules]]))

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

(defn quick-trade-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [235 235] :query/kind :entities
   :resource/kind :rule :resource/entity :trade :resource/name "Quick Trade Rules"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?parts ?buy ?sale ?discount ?premium ?loading ?finalized
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 235)]
               [(get ?section :section/title) ?title]
               [(= ?title "Quick Trade Rules")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/split ?text ?parts)
                [_ ?purchase ?haggle ?before ?offer ?negotiate ?after]]
               [(re-find ?buy ?purchase) [_ ?dice ?bulk ?finished ?expensive]]
               [(parse-long ?bulk) ?a]
               [(parse-long ?finished) ?b]
               [(com.shc.stars-without-numbers.chapters.shared/cell-value ?expensive) ?c]
               [(clojure.string/includes? ?purchase "new deal with a week’s wait")]
               [(re-find ?sale ?offer) [_ ?sell]]
               [(clojure.string/includes? ?haggle "Cha/Trade skill check opposed by the seller’s Wis/ Trade")]
               [(clojure.string/includes? ?negotiate "same opposed check as before")]
               [(hash-map :trade/skill :skill/trade :trade/bargainer :attribute/charisma
                          :trade/opponent :attribute/wisdom) ?check]
               [(re-find ?discount ?haggle) [_ ?pct]]
               [(parse-long ?pct) ?rate]
               [(re-find ?premium ?negotiate) [_ ?increase]]
               [(parse-long ?increase) ?markup]
               [(assoc ?check :trade/description ?haggle :trade/discount-percent-per-level ?rate
                       :trade/on-failure :trade/firm-price) ?purchase-check]
               [(assoc ?check :trade/description ?negotiate :trade/premium-percent-per-level ?markup
                       :trade/on-failure :trade/must-accept-offer) ?sale-check]

               ;; A bargaining attempt affects only the roll for that deal, even if the check failed.
               [(re-find ?loading ?before) [_ ?load-die ?subtract ?load-limit]]
               [(parse-long ?subtract) ?penalty]
               [(- 0 ?penalty) ?load-modifier]
               [(parse-long ?load-limit) ?load-threshold]
               [(hash-map :trade/trigger :trade/before-loading :trade/description ?before
                          :trade/risk-die ?load-die :trade/loss-at-or-below ?load-threshold
                          :trade/bargaining-risk-modifier ?load-modifier
                          :trade/losses #{:trade/goods}) ?load-risk]
               [(re-find ?finalized ?after) [_ ?sale-die ?minus ?sale-limit]]
               [(parse-long ?minus) ?sale-modifier]
               [(parse-long ?sale-limit) ?sale-threshold]
               [(hash-map :trade/trigger :trade/after-sale :trade/description ?after
                          :trade/risk-die ?sale-die :trade/loss-at-or-below ?sale-threshold
                          :trade/bargaining-risk-modifier ?sale-modifier
                          :trade/losses #{:trade/money :trade/goods}) ?sale-risk]
               [(hash-map :trade/type :trade/purchase :trade/description ?purchase
                          :trade/price-dice ?dice :trade/bargaining ?purchase-check
                          :trade/risk ?load-risk) ?buying]
               [(hash-map :trade/type :trade/sale :trade/description ?offer
                          :trade/price-dice ?sell :trade/bargaining ?sale-check
                          :trade/risk ?sale-risk) ?selling]
               [(hash-set ?buying ?selling) ?deals]
               [(hash-map :db/ident :swn.rule/quick-trade :trade/deals ?deals
                          :trade/bulk-multiplier ?a :trade/finished-multiplier ?b
                          :trade/expensive-multiplier ?c :trade/deal-wait-weeks 1) ?rule]]
             (:sections/items (game-master-resources-rules db))
             #" (?=First, let|PCs can try|Before the goods|When the PCs try|They can bargain|After the sale)"
             #"(\dd\d+) x (\d+) credits per ton.*?2d6 x (\d+) credits per ton.*?2d6 x ([\d,]+) credits per ton"
             #"roll (\dd\d+\+\d+) and multiply"
             #"price decreases by (\d+)%.*?On a failure, the price remains firm"
             #"(\d+)% price increase per Trade skill level.*?On a failure, the PCs have to accept"
             #"Before the goods are loaded, roll (\d+d\d+).*?tried to get a better price, subtract (\d+).*?result is (\d+) or less.*?goods are lost"
             #"After the sale is finalized, the (\d+d\d+).*?(-\d+) penalty if a better price was sought.*?result of (\d+) or less.*?out both money and goods")]
    (when-not rule (throw (ex-info "Missing Quick Trade Rules" {:page 235})))
    (resource #'quick-trade-rules rule)))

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
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn))))

(comment
  (game-master-resources-rules db))

(comment
  (quick-trade-rules db))

(comment
  (name-generators db))

(comment
  (one-roll-tables db))

(comment
  (salvage-rules db))

(comment
  (character-conversion-rules db))

(comment
  (psionic-conversion-rules db))

(comment
  (creature-conversion-rules db))

(comment
  (ship-conversion-rules db))

(comment
  (equipment-conversion-rules db))

(comment
  (d/close conn))
