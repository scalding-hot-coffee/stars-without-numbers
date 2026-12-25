(ns com.shc.stars-without-numbers.chapters.game-master-resources
  (:require [clojure.string]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource dice-table chapter-rules label-ident]]))

;;; Game Master Resources

(defn- gm-sections [db]
  (let [sections
        (chapter-rules db #"(?ms)^(GAME MASTER RESOURCES\n.*?)^Na\nm\ne\nXP$" 231
                       (str "GAME MASTER RESOURCES|Your Game and Your Group|Common Game Master Complications|Death|"
                            "Skill Checks|Combat|Negotiation and Diplomacy|Searching and Investigation|"
                            "Salvage|Interstellar Trade|Quick Trade Rules|Converting First Edition Stars Without Number|"
                            "Converting Characters|Converting Psionics|Converting Creatures|Converting Ships|"
                            "Converting Equipment|Using Existing Sourcebooks|House Rules and the Game|Name Generators|"
                            "Making Names Memorable|Creating Alien Names|One-Roll NPCs|One-Roll Patrons|"
                            "One-Roll Urban Encounters|One-Roll Wilderness Encounters"))]
    ;; Keep the second page's continuation, moving the split word there intact.
    (into #{}
          (map (fn [{:section/keys [page index paragraphs] :as section}]
                 (case [page index]
                   [232 2] (update-in section [:section/paragraphs (dec (count paragraphs))]
                                      clojure.string/replace #" ex-$" "")
                   [233 0] (-> section
                               (assoc :section/title "Skill Checks")
                               (update-in [:section/paragraphs 0]
                                          clojure.string/replace #"^travaganza " "extravaganza "))
                   section)))
          sections)))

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
               [(clojure.string/join "\n\n" ?paragraphs) ?raw]
               [(clojure.string/replace ?raw "/\n\n" "/") ?description]
               [(clojure.string/replace ?description "\n\n" " ") ?text]
               [(clojure.string/split ?text ?parts)
                [_ ?purchase ?haggle ?before ?offer ?negotiate ?after]]
               [(re-find ?buy ?purchase) [_ ?dice ?bulk ?finished ?expensive]]
               [(parse-long ?bulk) ?a]
               [(parse-long ?finished) ?b]
               [(com.shc.stars-without-numbers.chapters.shared/cell-value ?expensive) ?c]
               [(clojure.string/includes? ?purchase "new deal with a week’s wait")]
               [(re-find ?sale ?offer) [_ ?sell]]
               [(clojure.string/includes? ?haggle "Cha/Trade skill check opposed by the seller’s Wis/Trade")]
               [(clojure.string/includes? ?negotiate "same opposed check as before")]
               [(hash-map :check/rule :swn.rule/opposed-skill-checks :trade/skill :skill/trade :trade/bargainer :attribute/charisma
                          :trade/opponent :attribute/wisdom) ?check]
               [(re-find ?discount ?haggle) [_ ?pct]]
               [(parse-long ?pct) ?rate]
               [(re-find ?premium ?negotiate) [_ ?increase]]
               [(parse-long ?increase) ?markup]
               [(assoc ?check :trade/discount-percent-per-level ?rate
                       :trade/on-failure :trade/firm-price) ?purchase-check]
               [(assoc ?check :trade/premium-percent-per-level ?markup
                       :trade/on-failure :trade/must-accept-offer) ?sale-check]

               ;; A bargaining attempt affects only the roll for that deal, even if the check failed.
               [(re-find ?loading ?before) [_ ?load-die ?subtract ?load-limit]]
               [(parse-long ?subtract) ?penalty]
               [(- 0 ?penalty) ?load-modifier]
               [(parse-long ?load-limit) ?load-threshold]
               [(hash-map :trade/trigger :trade/before-loading
                          :trade/risk-die ?load-die :trade/loss-at-or-below ?load-threshold
                          :trade/bargaining-risk-modifier ?load-modifier
                          :trade/losses #{:trade/goods}) ?load-risk]
               [(re-find ?finalized ?after) [_ ?sale-die ?minus ?sale-limit]]
               [(parse-long ?minus) ?sale-modifier]
               [(parse-long ?sale-limit) ?sale-threshold]
               [(hash-map :trade/trigger :trade/after-sale
                          :trade/risk-die ?sale-die :trade/loss-at-or-below ?sale-threshold
                          :trade/bargaining-risk-modifier ?sale-modifier
                          :trade/losses #{:trade/money :trade/goods}) ?sale-risk]
               [(hash-map :trade/type :trade/purchase
                          :trade/price-dice ?dice :trade/bargaining ?purchase-check
                          :trade/risk ?load-risk) ?buying]
               [(hash-map :trade/type :trade/sale
                          :trade/price-dice ?sell :trade/bargaining ?sale-check
                          :trade/risk ?sale-risk) ?selling]
               [(hash-set ?buying ?selling) ?deals]
               [(hash-map :rule/name ?title :section/page ?page :rule/description ?description
                          :db/ident :swn.rule/quick-trade :trade/deals ?deals :trade/price-unit :credits/ton
                          :trade/bulk-multiplier ?a :trade/finished-multiplier ?b
                          :trade/expensive-multiplier ?c :trade/deal-wait-weeks 1) ?rule]]
             (gm-sections db)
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
          (map (fn [[page language title rows]]
                 (assoc (dice-table title ["d100" rows])
                        :db/ident (label-ident "swn.table" (str language " " title))
                        :name/language language :section/page page
                        :table/columns (if (= title "Place")
                                         ["d100" "Place"]
                                         ["d100" "Male" "Female" "Surname"]))))
          (d/q '[:find ?page ?language ?title (distinct ?entry)
                 :in $ ?scope ?header ?group ?row
                 :where
                 [_ :PDFTextStripper/getText ?text]
                 [(re-find ?scope ?text) [_ ?body]]
                 [(clojure.string/split ?body ?header) ?parts]
                 [(range 1 (count ?parts)) [?n ...]]
                 [(+ 238 ?n) ?page]
                 [(nth ?parts ?n) ?block]
                 [(re-seq ?group ?block) [[_ ?letters ?rows]]]
                 [(clojure.string/replace ?letters "\n" "") ?language]
                 [(re-seq ?row ?rows) [[_ ?faces ?male ?female ?surname ?low ?a ?high ?b]]]
                 (or-join [?faces ?male ?female ?surname ?low ?a ?high ?b ?title ?entry]
                   (and [(identity "Male Female Surname") ?title]
                        [(com.shc.stars-without-numbers.chapters.shared/inclusive-range ?faces) [?roll ...]]
                        [(hash-map :table/roll ?roll :name/male ?male :name/female ?female :name/surname ?surname) ?entry])
                   (and [(identity "Place") ?title]
                        [(hash-map ?low ?a ?high ?b) [[?range ?place]]]
                        [(com.shc.stars-without-numbers.chapters.shared/inclusive-range ?range) [?roll ...]]
                        [(hash-map :table/roll ?roll :name/place ?place) ?entry]))]
               db #"(?ms)^Name Generators •239\h*\n(.*?)^244•"
               #"(?m)^d100 Male Female Surname d100 Place d100 Place\n"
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
          (map (fn [[page die group title rows]]
                 (assoc (dice-table title [die rows])
                        :db/ident (label-ident "swn.table" (str group " " title))
                        :section/page page :table/group group)))
          (d/q '[:find ?page ?die ?group ?title (distinct ?entry)
                 :in [?section ...] ?table ?row ?mechanics
                 :where
                 [(get ?section :section/page) ?page]
                 [(<= 244 ?page 247)]
                 [(get ?section :section/title) ?group]
                 [(get ?section :section/paragraphs) ?paragraphs]
                 [(clojure.string/join "\n" ?paragraphs) ?body]
                 [(re-seq ?table ?body) [[_ ?die ?title ?rows]]]
                 [(re-seq ?row ?rows) [[_ ?digits ?result]]]
                 [(parse-long ?digits) ?roll]
                 [(get ?mechanics ?result {}) ?facts]
                 [(assoc ?facts :table/roll ?roll :table/result ?result) ?entry]]
               (gm-sections db)
               #"(?m)^(d\d+) (.+)\n((?:\d.+(?:\n|$))+)" #"(?m)^(\d+) (.+)$"
               {"A loved one is in trouble; reroll for it" {:reroll/for-loved-one? true}
                "Minority or foreigners; reroll on 1d4" {:reroll/dice "1d4"}
                "Offworlders or exotics; reroll on 1d4" {:reroll/dice "1d4"}
                "Noticed 1d4 hundred meters away" {:distance/dice "1d4" :distance/meters-per-point 100}
                "Noticed only within 1d6 x 10 meters" {:distance/dice "1d6" :distance/meters-per-point 10}}))))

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
               [(clojure.string/join "\n\n" ?paragraphs) ?description]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "around half its purchase value")]
               [(clojure.string/includes? ?text "ten or twenty percent")]
               [(hash-map :rule/name ?title :section/page ?page :rule/description ?description
                          :db/ident :swn.rule/salvage
                          :salvage/typical-quick-sale-percent 50 :salvage/typical-fence-percent #{10 20}) ?rule]]
             (gm-sections db))]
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
               [(clojure.string/join "\n\n" ?paragraphs) ?raw]
               [(clojure.string/replace ?raw "/\n\n" "/") ?description]
               [(clojure.string/replace ?description "\n\n" " ") ?text]
               [(clojure.string/includes? ?text "highest skill is converted")]
               [(clojure.string/includes? ?text "other skills of the same level")]
               [(clojure.string/includes? ?text "keep their existing hit point totals if the new roll is lower")]
               [(clojure.string/includes? ?text "3 additional skill points")]
               [(hash-map :rule/name ?title :section/page ?page :rule/description ?description
                          :db/ident :swn.rule/character-conversion
                          :conversion/retain-attributes? true :conversion/retain-level? true
                          :conversion/old-skills #{"Combat/Projectile" "Combat/Energy"} :conversion/skill :skill/shoot
                          :conversion/prorate-xp? true :conversion/focus-rule :swn.rule/focus-advancement
                          :conversion/retain-class? true :conversion/keep-higher-hp? true
                          :conversion/merge-highest-skill? true :conversion/reassign-lower-at-same-level? true
                          :conversion/recalculate #{:attack-bonus :armor-class :saving-throws}) ?rule]]
             (gm-sections db))]
    (when-not rule (throw (ex-info "Missing Converting Characters" {:page 236})))
    (resource #'character-conversion-rules rule)))

(defn psionic-conversion-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [236 236] :query/kind :entities
   :resource/kind :rule :resource/entity :conversion :resource/name "Converting Psionics"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?pair ?original ?converted
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 236)]
               [(get ?section :section/title) ?title]
               [(= ?title "Converting Psionics")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join "\n\n" ?paragraphs) ?description]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "halve it, and round it up")]
               [(clojure.string/includes? ?text "halve them, and round down")]
               [(clojure.string/includes? ?text "above level-0")]
               [(clojure.string/includes? ?text "one additional technique for each discipline")]
               [(re-find ?pair ?text) [_ ?old ?primary ?new]]
               [(re-seq ?original ?old) ?ratings]
               [(re-seq ?converted ?new) ?levels]
               [(q [:find (distinct ?example) .
                    :in [?before ...] [?after ...] ?primary
                    :where
                    [(identity ?before) [_ ?name ?prior]]
                    [(identity ?after) [_ ?name ?current]]
                    [(com.shc.stars-without-numbers.chapters.shared/label-ident "skill" ?name) ?skill]
                    [(= ?name ?primary) ?main]
                    [(parse-long ?prior) ?rating]
                    [(parse-long ?current) ?level]
                    [(hash-map :conversion/skill ?skill :conversion/primary? ?main
                               :conversion/old-rating ?rating :skill/level ?level) ?example]]
                   ?ratings ?levels ?primary) ?examples]
               [(hash-map :conversion/examples ?examples
                          :rule/name ?title :section/page ?page :rule/description ?description
                          :db/ident :swn.rule/psionic-conversion
                          :conversion/effort-rule :swn.rule/effort
                          :conversion/discipline-divisor 2 :conversion/primary-rounding :rounding/up
                          :conversion/secondary-rounding :rounding/down :conversion/minimum-technique-level 1
                          :conversion/free-per-level 1 :conversion/extra-per-discipline 1) ?rule]]
             (gm-sections db)
             #"a primary ((\w+) [^0-9]+\d+.*?) would be converted to ([^.]+)"
             #"([A-Z]\w+) (?:disc\w+ of )?(\d+)" #"(\w+)-(\d+)")]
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
               [(clojure.string/join "\n\n" ?paragraphs) ?description]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?ac ?text) [_ ?n]]
               [(parse-long ?n) ?base]
               [(hash-map :rule/name ?title :section/page ?page :rule/description ?description
                          :db/ident :swn.rule/creature-conversion
                          :conversion/subtract-old-ac-from ?base) ?rule]]
             (gm-sections db)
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
               [(clojure.string/join "\n\n" ?paragraphs) ?description]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?cp ?text) [_ ?low ?high]]
               [(parse-long ?low) ?ordinary]
               [(parse-long ?high) ?trained]
               [(hash-map :rule/name ?title :section/page ?page :rule/description ?description
                          :db/ident :swn.rule/ship-conversion
                          :conversion/maintenance-rule :swn.rule/ship-maintenance
                          :conversion/civilian-and-fighter-cp ?ordinary
                          :conversion/military-and-experienced-pirate-cp ?trained) ?rule]]
             (gm-sections db)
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
               [(clojure.string/join "\n\n" ?paragraphs) ?description]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "1/AC 15, medium weapons have scores of 2/13 AC, and large weapons have scores of 2/15 AC")]
               [(clojure.string/includes? ?text "monoblade as a medium advanced weapon")]
               [(clojure.string/includes? ?text "substitute Mental saves or a pure blind chance of 50%")]
               [(hash-map :rule/name ?title :section/page ?page :rule/description ?description
                          :db/ident :swn.rule/equipment-conversion
                          :shock/rule :swn.rule/shock
                          :conversion/melee-shock
                          #{{:weapon/size :size/small :shock/damage 1 :shock/maximum-ac 15}
                            {:weapon/size :size/medium :shock/damage 2 :shock/maximum-ac 13}
                            {:weapon/size :size/large :shock/damage 2 :shock/maximum-ac 15}}
                          :conversion/monoblade :weapon/medium-advanced-weapon
                          :conversion/luck-save :save/mental :conversion/luck-alternative-percent 50) ?rule]]
             (gm-sections db))]
    (when-not rule (throw (ex-info "Missing Converting Equipment" {:page 236})))
    (resource #'equipment-conversion-rules rule)))

(defn sourcebook-conversion-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [236 236] :query/kind :entities
   :resource/kind :rule :resource/entity :conversion :resource/name "Using Existing Sourcebooks"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/title) ?title]
               [(= ?title "Using Existing Sourcebooks")]
               [(get ?section :section/page) ?page]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join "\n\n" ?paragraphs) ?description]
               [(clojure.string/includes? ?description "Business score to some total, just add their Trade score instead")]
               [(hash-map :db/ident :swn.rule/sourcebook-conversion
                          :conversion/old-skills #{"Business"} :conversion/skill :skill/trade
                          :rule/name ?title :section/page ?page :rule/description ?description) ?rule]]
             (gm-sections db))]
    (when-not rule (throw (ex-info "Missing Using Existing Sourcebooks" {:page 236})))
    (resource #'sourcebook-conversion-rules rule)))

(defn game-master-resources-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [231 247] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Game Master Resources"}
  [db]
  (let [sections (gm-sections db)
        headings (into {} (map (juxt :section/page :section/paragraphs)) sections)
        tables (concat (:table/tables (name-generators db)) (:table/tables (one-roll-tables db)))]
    (resource #'game-master-resources-rules :sections/items
      (d/q '[:find (distinct ?entry) .
             :in [?s ...] ?rules ?tables ?header
             :where
             [(get ?s :section/page) ?page]
             [(get ?s :section/title) ?title]
             [(get ?s :section/index) ?index]
             (or-join [?s ?page ?title ?index ?rules ?tables ?header ?entry]
               (and [(contains? ?rules ?title)]
                    [(get ?rules ?title) ?rule]
                    [(hash-map :section/page ?page :section/index ?index :section/rule ?rule) ?entry])
               (and [(< ?page 239)] [(not (contains? ?rules ?title))]
                    [(identity ?s) ?entry])
               (and [(>= ?page 244)]
                    [(get ?s :section/paragraphs) ?ps]
                    [(take-while ?header ?ps) ?intro]
                    [(assoc ?s :section/paragraphs (vec ?intro)) ?entry])
               (and [(get ?tables ?page) ?pairs]
                    [(seq ?pairs) [[?position ?id]]]
                    [(hash-map :section/page ?page :section/index ?position :section/table ?id) ?entry]))]
           sections
           {"Salvage" :swn.rule/salvage
            "Quick Trade Rules" :swn.rule/quick-trade
            "Converting Characters" :swn.rule/character-conversion
            "Converting Psionics" :swn.rule/psionic-conversion
            "Converting Creatures" :swn.rule/creature-conversion
            "Converting Ships" :swn.rule/ship-conversion
            "Converting Equipment" :swn.rule/equipment-conversion
            "Using Existing Sourcebooks" :swn.rule/sourcebook-conversion}
           ;; Name tables run alphabetically. One-Roll pages start with prose
           ;; and present their dice in a different order on the final page.
           (into {}
                 (for [[page ts] (group-by :section/page tables)
                       :let [ordered (if (< page 244)
                                       (sort-by (juxt :name/language :table/name) ts)
                                       (sort-by #(.indexOf ^java.util.List (headings page)
                                                           (str (:table/die %) " " (:table/name %))) ts))]]
                   [page (mapv vector (iterate inc (if (< page 244) 0 1)) (map :db/ident ordered))]))
           #(not (re-find #"^d\d+ " %))))))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (gm-sections db)

  (quick-trade-rules db)

  (name-generators db)

  (one-roll-tables db)

  (salvage-rules db)

  (character-conversion-rules db)

  (psionic-conversion-rules db)

  (creature-conversion-rules db)

  (ship-conversion-rules db)

  (equipment-conversion-rules db)

  (sourcebook-conversion-rules db)

  (game-master-resources-rules db)

  (d/close conn))
