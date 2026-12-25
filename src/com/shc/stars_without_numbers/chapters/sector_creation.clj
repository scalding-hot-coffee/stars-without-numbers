(ns com.shc.stars-without-numbers.chapters.sector-creation
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource index-table prose dice-table label-ident chapter-rules
                     column-rolls linked-rolls]]))

;;; Sector Creation

(defn- sector-sections [db]
  (chapter-rules db #"(?ms)^(SECTOR CREATION\n.*?)^ADVENTURE CREATION$" 129
                 (str "SECTOR CREATION|The Nature of Sectors|Sectors In Your Game|Creating a Stellar Sector|"
                      "Place the Stars|Lay Down the Primary Worlds|Mark Polities and Trade Routes|Build Out the Important Worlds|"
                      "Choose Factions and Relations|Assigning World Tags|Atmosphere|Types of Atmospheres|"
                      "Temperature|Types of Climates|Climate and Adventure|Biosphere|"
                      "Types of Biosphere|Population|Population Sizes|Population Growth|"
                      "Tech Level|Planetary Tech Levels|Additional System Points of Interest|Adding Other Worlds|"
                      "Other Points of Interest")))
(defn star-placement-rules
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [130 130] :query/kind :entities
   :resource/kind :rule :resource/entity :sector :resource/name "Place the Stars"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?grid ?hex
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 130)]
               [(get ?section :section/title) ?title]
               [(= ?title "Place the Stars")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?grid ?text) [_ ?w ?h ?roll ?base]]
               [(parse-long ?w) ?width]
               [(parse-long ?h) ?height]
               [(parse-long ?base) ?extra]
               [(re-find ?hex ?text) [_ ?col ?row]]
               [(clojure.string/includes? ?text "either reroll or place it at the bottom-most full hex")]
               [(re-find (re-pattern "reach more than (\\d+) hexes") ?text) [_ ?limit]]
               [(parse-long ?limit) ?maximum]
               [(clojure.string/includes? ?text "direction of the nearest edge")]
               [(clojure.string/includes? ?text "first twenty or so stars")]
               [(assoc ?section :db/ident :swn.rule/star-placement
                          :sector/initial-random-stars-approx 20 :sector/connect-clusters-with-remainder? true
                          :sector/occupied-hex :hex/adjacent-toward-nearest-edge
                          :sector/postech-maximum-hexes ?maximum :sector/half-hex-full-rows 9
                          :sector/columns ?width :sector/rows ?height :sector/stars-dice ?roll
                          :sector/stars-bonus ?extra :sector/column-die ?col :sector/row-die ?row
                          :sector/star-count-optional? true :sector/half-hex-options #{:hex/reroll :hex/bottom-full}) ?rule]]
             (sector-sections db)
             #"(\d+) wide by (\d+) high.*?Roll (\dd\d+) and add (\d+)"
             #"roll (\dd\d+) and (\dd\d+) together")]
    (when-not rule (throw (ex-info "Missing Place the Stars" {:page 130})))
    (resource #'star-placement-rules (-> rule
        (assoc :rule/name (:section/title rule) :rule/description (str/join "\n\n" (:section/paragraphs rule)))
        (dissoc :section/title :section/index :section/paragraphs)))))

(defn world-tag-rules
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [132 132] :query/kind :entities
   :resource/kind :rule :resource/entity :world :resource/name "Assigning World Tags"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 132)]
               [(get ?section :section/title) ?title]
               [(= ?title "Assigning World Tags")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "pick or roll two tags")]
               [(clojure.string/includes? ?text "roll percentile dice")]
               [(assoc ?section :db/ident :swn.rule/world-tag
                          :world/recommended-tags 2 :world/choose-tags? true :world/tag-table :swn.table/world-tags) ?rule]]
             (sector-sections db))]
    (when-not rule (throw (ex-info "Missing Assigning World Tags" {:page 132})))
    (resource #'world-tag-rules (-> rule
        (assoc :rule/name (:section/title rule) :rule/description (str/join "\n\n" (:section/paragraphs rule)))
        (dissoc :section/title :section/index :section/paragraphs)))))

(defn- world-tag-index-source [db]
  (dice-table "Tag"
          (d/q '[:find [?die (distinct ?entry)]
                 :in $ ?table ?row
                 :where
                 [_ :PDFTextStripper/getText ?text]
                 [(re-find ?table ?text) [_ ?die ?rows]]
                 [(re-seq ?row ?rows) [?line ...]]
                 [(rest ?line) ?cells]
                 [(partition 2 ?cells) [[?number ?name]]]
                 [(parse-long ?number) ?face]
                 [(get {0 100} ?face ?face) ?roll]
                 [(com.shc.stars-without-numbers.chapters.shared/label-ident "world-tag" ?name) ?id]
                 [(hash-map :table/roll ?roll :world-tag/name ?name :row/world-tag ?id) ?entry]]
               db #"(?ms)^(d100) Tag d100 Tag d100 Tag d100 Tag\n(.*?)^Assigning World Tags"
               #"(?m)^(\d+) (.+?) (2[6-9]|[34]\d|50) (.+?) (5[1-9]|6\d|7[0-5]) (.+?) (\d+) (.+)$")))

(defn world-tag-index
  "Read down the four d100 columns. Area 51 contains a number and 00 means 100."
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [132 132] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :world-tag}
  [db]
  (resource #'world-tag-index (assoc (index-table (world-tag-index-source db) :row/world-tag)
                                    :db/ident :swn.table/world-tags)))

(defn world-tags
  "Join the headings to the percentile index. Keep the five printed prompts
   and number their suggestions independently within each category."
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [132 159] :query/kind :entities
   :resource/kind :collection :resource/entity :world-tag
   :resource/name "World Tags"}
  [db]
  (resource #'world-tags :collection/items
      (let [index (:table/rows (world-tag-index-source db))
            titles (str/join "|" (map #(java.util.regex.Pattern/quote (:world-tag/name %)) index))]
        (d/q '[:find (distinct ?entry) .
               :in $ [?tag ...] ?scope ?page-pattern ?pattern ?clean ?boundary
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?scope ?text) [_ ?pages]]
               [(re-seq ?page-pattern ?pages) [[_ ?body]]]
               [(re-find (re-pattern "1[345][0-9]") ?body) ?digits]
               [(parse-long ?digits) ?page]
               [(re-seq ?pattern ?body) [[_ ?title ?intro ?e ?f ?c ?t ?p]]]
               [(get ?tag :world-tag/name) ?name]
               [(= ?name ?title)]
               [(?clean ?intro) ?description]
               [(?clean ?e) ?enemies]
               [(?clean ?f) ?friends]
               [(?clean ?c) ?complications]
               [(?clean ?t) ?things]
               [(?clean ?p) ?places]
               [(hash-map :world-tag/enemies ?enemies :world-tag/friends ?friends
                          :world-tag/complications ?complications :world-tag/things ?things
                          :world-tag/places ?places) ?prompts]
               [(q [:find (distinct ?suggestion) .
                    :in [[?category ?prompt]] ?separator
                    :where
                    [(clojure.string/split ?prompt ?separator) ?options]
                    [(count ?options) ?n]
                    [(range ?n) [?i ...]]
                    [(nth ?options ?i) ?option]
                    [(inc ?i) ?order]
                    [(and (= ?order ?n) (clojure.string/ends-with? ?prompt ",")) ?comma]
                    [(hash-map :suggestion/category ?category :suggestion/order ?order
                               :suggestion/trailing-comma? ?comma :suggestion/text ?option) ?suggestion]]
                   ?prompts ?boundary) ?suggestions]
               [(get ?tag :row/world-tag) ?id]
               [(hash-map :db/ident ?id :section/page ?page :world-tag/name ?name
                       :world-tag/description ?description :world-tag/suggestions ?suggestions) ?entry]]
             db index #"(?ms)^(World Tags •133\h*\n.*?)^160•"
             #"(?ms)^((?:World Tags •\d+|\d+• World Tags)\h*\n.*?)(?=^(?:World Tags •\d+|\d+• World Tags)|\z)"
             (re-pattern (str "(?ms)^(" titles ")\\h*\\n(.*?)^E (.*?)^F (.*?)^C (.*?)^T (.*?)^P (.*?)(?=^(?:" titles ")\\h*$|\\z)"))
             prose
             ;; Three suggestions start lowercase. Preserve commas inside clauses,
             ;; adjectives and quotations. Two lists end in a stray comma.
             #",(?: (?=[A-Z“]|extremely cursory cemetery|secret military plans|the Consulate)|$)"))))

(defn- generation-rows [db]
  (d/q '[:find ?page ?die ?title ?id ?label ?type ?range
         :in $ ?table ?row
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-seq ?table ?text) [[_ ?number ?title ?die ?rows]]]
         [(parse-long ?number) ?page]
         [(re-seq ?row ?rows) [[_ ?range ?label]]]
         [(com.shc.stars-without-numbers.chapters.shared/label-ident "swn.table" ?title) ?id]
         [(com.shc.stars-without-numbers.chapters.shared/normalize-label ?title) ?domain]
         [(com.shc.stars-without-numbers.chapters.shared/label-ident ?domain ?label) ?type]]
       db #"(?ms)^(16[02468])• ([^\n]+)\n.*?^(2d6) Type\n((?:\d[^\n]*\n)+)"
       #"(?m)^([\d-]+) (.+)$"))

(defn world-generation-tables
  "The five 2d6 tables resolve each total to its printed type."
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [160 168] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Sector Creation"}
  [db]
  (resource #'world-generation-tables :table/tables
    (into #{}
          (map (fn [[page die title id rows]]
                 (assoc (dice-table "Type" [die rows]) :table/name title :db/ident id :section/page page)))
          (d/q '[:find ?page ?die ?title ?id (distinct ?entry)
                 :in [[?page ?die ?title ?id _ ?type ?range]]
                 :where
                 [(com.shc.stars-without-numbers.chapters.shared/inclusive-range ?range) [?roll ...]]
                 [(hash-map :table/roll ?roll :row/world-type ?type) ?entry]]
               (generation-rows db)))))

;; Each layout pairs a printed range with the paragraph that introduces it.
;; The split on page 162 is inside a paragraph. Keep the following page
;; attached to the interrupted sentence rather than embedding the dice table.
(def ^:private type-query
  '[:find (distinct ?entry) .
    :in [[?page _ _ _ ?name ?type ?span]] ?start ?text ?boundary ?layout
    :where
    [(= ?page ?start)]
    [(get ?layout ?span) [?i ?source ?facts]]
    [(clojure.string/split ?text ?boundary) ?descriptions]
    [(nth ?descriptions ?i) ?description]
    [(clojure.string/trim ?description) ?clean]
    (or-join [?facts ?clean ?data]
      (and [(contains? ?facts :world-type/shared-description)] [(identity ?facts) ?data])
      (and [(not (contains? ?facts :world-type/shared-description))]
           [(assoc ?facts :world-type/description ?clean) ?data]))
    [(assoc ?data :db/ident ?type :world-type/name ?name :section/page ?source) ?entry]])

(defn- type-prose [db page]
  (let [sections (sector-sections db)]
    (d/q '[:find ?text .
           :in [?a ...] [?b ...] ?start ?separator ?table
           :where
           [(= (get ?a :section/page) ?start)]
           [(= (get ?a :section/index) 1)]
           [(= (get ?b :section/page) (inc ?start))]
           [(= (get ?b :section/index) 0)]
           [(get ?a :section/paragraphs) ?left]
           [(get ?b :section/paragraphs) ?right]
           [(clojure.string/join "\n\n" ?left) ?raw]
           [(clojure.string/split ?raw ?table 2) [?before]]
           [(clojure.string/join "\n\n" ?right) ?after]
           [(str ?before ?separator ?after) ?text]]
         ;; Both inputs are raw PDF sections from a single snapshot.
         sections sections page (if (= 164 page) "\n\n" " ") #"\s*2d6 Type")))

(defn atmosphere-types
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [160 161] :query/kind :entities
   :resource/kind :collection :resource/entity :atmosphere :resource/name "Types of Atmospheres"}
  [db]
  (resource #'atmosphere-types
    {:db/ident :swn.catalog/atmospheres
     :collection/items
     (d/q type-query (generation-rows db) 160 (type-prose db 160)
          #"(?=Inert gas atmospheres aren’t|Airless or thin atmospheres are|Breathable mix atmospheres can|Thick atmospheres can|Invasive toxic atmospheres are|Corrosive and invasive atmospheres exist)"
          {"2" [0 160 {:atmosphere/corrosive? true :atmosphere/strong-suit-hours 1 :atmosphere/weak-suit-hours 24}]
           "3" [1 160 {:atmosphere/breathable? false}]
           "4" [2 160 {:atmosphere/breathable? false}]
           "5-9" [3 160 {:atmosphere/breathable? true}]
           "10" [4 161 {:atmosphere/pressure-mask? true}]
           "11" [5 161 {:atmosphere/invasive? true}]
           "12" [6 161 {:atmosphere/corrosive? true :atmosphere/invasive? true}]})}))

(defn climate-types
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [162 163] :query/kind :entities
   :resource/kind :collection :resource/entity :temperature :resource/name "Types of Climates"}
  [db]
  (let [text (type-prose db 162)
        boundary #"(?=Cold worlds are uncomfortable|Temperate worlds were|Warm worlds come|Variable temperature worlds tend to show|Burning worlds are too hot)"]
    (resource #'climate-types
      {:db/ident :swn.catalog/climates
       :climate/variable {:db/ident :climate/variable-temperature :section/page 162
                          :world-type/description (str/trim (nth (str/split text boundary) 4))}
       :collection/items
       (d/q type-query (generation-rows db) 162 text boundary
            {"2" [0 162 {:climate/sealed-habitat? true}]
             "3" [1 162 {}]
             "4-5" [4 162 {:world-type/shared-description :climate/variable-temperature}]
             "6-8" [2 162 {}]
             "9-10" [4 162 {:world-type/shared-description :climate/variable-temperature}]
             "11" [3 162 {}]
             "12" [5 163 {:climate/sealed-habitat? true}]})})))

(defn biosphere-types
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [164 165] :query/kind :entities
   :resource/kind :collection :resource/entity :biosphere :resource/name "Types of Biosphere"}
  [db]
  (resource #'biosphere-types
    {:db/ident :swn.catalog/biospheres
     :collection/items
     (d/q type-query (generation-rows db) 164 (type-prose db 164)
          #"(?=Microbial life is often|No native biosphere is|Human-miscible biospheres are|Immiscible biospheres are|Hybrid biospheres are|Engineered biospheres are)"
          {"2" [0 164 {}] "3" [1 164 {}] "4-5" [2 164 {}] "6-8" [3 164 {}]
           "9-10" [4 164 {}] "11" [5 165 {}] "12" [6 165 {}]})}))

(defn population-sizes
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [166 167] :query/kind :entities
   :resource/kind :collection :resource/entity :population :resource/name "Population Sizes"}
  [db]
  (let [text (type-prose db 166)
        boundary #"(?=Outposts are rarely|Fewer than a million inhabitants are|Millions of inhabitants are found|Billions of inhabitants on a world|Alien civilizations are even rarer)"]
    (resource #'population-sizes
      {:db/ident :swn.catalog/population-sizes
       :population/millions {:db/ident :population/millions :section/page 167
                             :world-type/description (str/trim (nth (str/split text boundary) 3))}
       :collection/items
       (d/q type-query (generation-rows db) 166 text boundary
            {"2" [0 166 {}] "3" [1 166 {}] "4-5" [2 166 {:population/below 1000000}]
             "6-8" [3 167 {:world-type/shared-description :population/millions}]
             "9-10" [3 167 {:world-type/shared-description :population/millions}]
             "11" [4 167 {}] "12" [5 167 {:population/alien? true}]})})))

(defn planetary-tech-levels
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [168 169] :query/kind :entities
   :resource/kind :collection :resource/entity :technology :resource/name "Planetary Tech Levels"}
  [db]
  (resource #'planetary-tech-levels
    {:db/ident :swn.catalog/planetary-tech-levels
     :collection/items
     (d/q type-query (generation-rows db) 168 (type-prose db 168)
          #"(?=Tech level 1 worlds have|Tech level 2 worlds are|Tech level 3 worlds are|Tech level 4 worlds are|Tech level 4 with specialties|Tech level 5 is the highest)"
          {"2" [0 168 {:world-type/technology :technology/tl0}]
           "3" [1 168 {:world-type/technology :technology/tl1}]
           "4-5" [2 168 {:world-type/technology :technology/tl2}]
           "6-8" [4 169 {:world-type/technology :technology/tl4}]
           "9-10" [3 169 {:world-type/technology :technology/tl3}]
           "11" [5 169 {:world-type/technology :technology/tl4 :world-type/specialties? true}]
           "12" [6 169 {:world-type/technology :technology/tl5}]})}))

(defn other-world-tables
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [170 170] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Adding Other Worlds"}
  [db]
  (resource #'other-world-tables :table/tables
      (into #{} (map #(assoc % :db/ident (label-ident "swn.table" (:table/name %))))
            (column-rolls db 170 "world" #{"Origin of the World"}))))

(defn system-points-of-interest
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [171 171] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'system-points-of-interest
      (assoc (linked-rolls db 171) :db/ident :swn.table/system-points-of-interest)))

(defn primary-world-rules
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [130 130] :query/kind :entities
   :resource/kind :rule :resource/entity :world :resource/name "Lay Down the Primary Worlds"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 130)]
               [(get ?section :section/title) ?title]
               [(= ?title "Lay Down the Primary Worlds")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "single primary world")]
               [(clojure.string/includes? ?text "rolling two world tags")]
               [(clojure.string/includes? ?text "roll atmospheres for each planet")]
               [(clojure.string/includes? ?text "temperature, biosphere, population, and tech level")]
               [(clojure.string/includes? ?text "reroll results")]
               [(clojure.string/includes? ?text "pick a result that fits")]
               [(assoc ?section :db/ident :swn.rule/primary-world
                          :world/initial-count-per-system 1 :world/tag-rule :swn.rule/world-tag
                          :world/table-order [{:world/table :swn.table/atmosphere}
                                              {:world/table :swn.table/temperature}
                                              {:world/table :swn.table/biosphere}
                                              {:world/table :swn.table/population}
                                              {:world/table :swn.table/tech-level}]
                          :world/conflict-options #{:world/reroll :world/choose :world/reconcile}) ?rule]]
             (sector-sections db))]
    (when-not rule (throw (ex-info "Missing Lay Down the Primary Worlds" {:page 130})))
    (resource #'primary-world-rules (-> rule
        (assoc :rule/name (:section/title rule) :rule/description (str/join "\n\n" (:section/paragraphs rule)))
        (dissoc :section/title :section/index :section/paragraphs)))))

(def ^:private rule-query
  '[:find ?rule .
    :in [?s ...] ?page ?title ?id ?table
    :where
    [(= (get ?s :section/page) ?page)]
    [(= (get ?s :section/title) ?title)]
    [(get ?s :section/paragraphs) ?paragraphs]
    [(clojure.string/join "\n\n" ?paragraphs) ?raw]
    [(clojure.string/split ?raw ?table 2) [?text]]
    [(hash-map :db/ident ?id :rule/name ?title :section/page ?page :rule/description ?text) ?rule]])

(defn- sector-rule [db page title id]
  (d/q rule-query (sector-sections db) page title id #"\n\nd8 Origin of the World"))

(defn trade-route-rules
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [131 131] :query/kind :entities
   :resource/kind :rule :resource/entity :sector :resource/name "Mark Polities and Trade Routes"}
  [db]
  (resource #'trade-route-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "through an intermediate world")]
           [(clojure.string/includes? ?text "two or more planets")]
           [(assoc ?base :sector/placement-rule :swn.rule/star-placement
                   :sector/distant-contact-via-intermediate? true
                   :sector/polity-minimum-worlds 2 :sector/polities-optional? true) ?rule]]
         (sector-rule db 131 "Mark Polities and Trade Routes" :swn.rule/trade-routes))))

(defn important-world-rules
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [131 131] :query/kind :entities
   :resource/kind :rule :resource/entity :world :resource/name "Build Out the Important Worlds"}
  [db]
  (resource #'important-world-rules
    (d/q '[:find ?rule .
           :in ?base ?questions
           :where
           [(get ?base :rule/description) ?text]
           [(re-seq ?questions ?text) ?prompts]
           [(vec ?prompts) ?ordered]
           [(= 5 (count ?ordered))]
           [(clojure.string/includes? ?text "at least one item in each category")]
           [(assoc ?base :world/questions ?ordered :world/tag-rule :swn.rule/world-tag
                   :world/minimum-per-category 1 :world/obvious-conflicts-minimum 1) ?rule]]
         (sector-rule db 131 "Build Out the Important Worlds" :swn.rule/important-world)
         #"(?m)^(?:What |Where )[^?]+\?")))

(defn sector-faction-rules
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [131 131] :query/kind :entities
   :resource/kind :rule :resource/entity :sector :resource/name "Choose Factions and Relations"}
  [db]
  (resource #'sector-faction-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "Two or three Factions")]
           [(assoc ?base :sector/faction-creation-rule :swn.rule/faction-creation
                   :sector/factions-optional? true :sector/suggested-starting-factions #{2 3}) ?rule]]
         (sector-rule db 131 "Choose Factions and Relations" :swn.rule/sector-factions))))

(defn other-world-rules
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [170 170] :query/kind :entities
   :resource/kind :rule :resource/entity :world :resource/name "Adding Other Worlds"}
  [db]
  (resource #'other-world-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "may not necessarily be reciprocal")]
           [(assoc ?base :world/relationship-may-be-asymmetric? true
                   :world/other-tables [{:world/table :swn.table/origin-of-the-world}
                                        {:world/table :swn.table/current-relationship}
                                        {:world/table :swn.table/contact-point}]) ?rule]]
         (sector-rule db 170 "Adding Other Worlds" :swn.rule/other-worlds))))

(defn points-of-interest-rules
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [170 170] :query/kind :entities
   :resource/kind :rule :resource/entity :world :resource/name "Other Points of Interest"}
  [db]
  (resource #'points-of-interest-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "roll or choose from")]
           [(assoc ?base :world/points-table :swn.table/system-points-of-interest
                   :world/choose-points? true) ?rule]]
         (sector-rule db 170 "Other Points of Interest" :swn.rule/points-of-interest))))

;; Integers select the original prose blocks. Printed tag headings supply
;; the per-page sequence directly, including the nonalphabetic order on 146.
(def ^:private sector-layout
  {129 [0 1 2]
   130 [0 :swn.rule/star-placement :swn.rule/primary-world]
   131 [:swn.rule/trade-routes :swn.rule/important-world :swn.rule/sector-factions]
   132 [:swn.rule/world-tag :swn.table/world-tags]
   160 [0 :swn.catalog/atmospheres :swn.table/atmosphere]
   161 [:swn.catalog/atmospheres]
   162 [0 :swn.catalog/climates :swn.table/temperature]
   163 [:swn.catalog/climates 1]
   164 [0 :swn.catalog/biospheres :swn.table/biosphere]
   165 [:swn.catalog/biospheres]
   166 [0 :swn.catalog/population-sizes :swn.table/population]
   167 [:swn.catalog/population-sizes 1]
   168 [0 :swn.catalog/planetary-tech-levels :swn.table/tech-level]
   169 [:swn.catalog/planetary-tech-levels]
   170 [0 :swn.rule/other-worlds :swn.rule/points-of-interest :swn.table/origin-of-the-world
        :swn.table/current-relationship :swn.table/contact-point]
   171 [:swn.table/system-points-of-interest]})

(defn sector-creation-rules
  "Chapter prose and links to the rules, world tags, tables and two-page catalogs."
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [129 171] :query/kind :rules
   :resource/kind :sections :resource/entity :section :resource/name "Sector Creation"}
  [db]
  (resource #'sector-creation-rules :sections/items
    (d/q '[:find (distinct ?entry) .
           :in [?s ...] ?layout ?names ?links
           :where
           [(get ?s :section/page) ?page]
           (or-join [?s ?page ?layout ?names ?links ?entry]
             (and [(<= 133 ?page 159)]
                  [(get ?s :section/paragraphs) ?ps]
                  [(filterv ?names ?ps) ?headings]
                  [(range (count ?headings)) [?i ...]]
                  [(nth ?headings ?i) ?title]
                  [(get ?names ?title) ?id]
                  [(hash-map :section/page ?page :section/index ?i :section/world-tag ?id) ?entry])
             (and [(get ?layout ?page) ?parts]
                  [(range (count ?parts)) [?idx ...]]
                  [(nth ?parts ?idx) ?part]
                  (or-join [?s ?part ?links ?content]
                    (and [(integer? ?part)]
                         [(= (get ?s :section/index) ?part)]
                         [(select-keys ?s [:section/title :section/paragraphs]) ?content])
                    (and [(keyword? ?part)]
                         [(namespace ?part) ?domain]
                         [(get ?links ?domain) ?field]
                         [(hash-map ?field ?part) ?content]))
                  [(assoc ?content :section/page ?page :section/index ?idx) ?entry]))]
         (sector-sections db) sector-layout
         (into {} (map (juxt :world-tag/name :row/world-tag)) (:table/rows (world-tag-index-source db)))
         {"swn.rule" :section/rule "swn.table" :section/table "swn.catalog" :section/catalog})))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (sector-sections db)

  (star-placement-rules db)

  (world-tag-rules db)

  (world-tag-index-source db)

  (world-tag-index db)

  (world-tags db)

  (generation-rows db)

  (world-generation-tables db)

  (type-prose db 160)

  (atmosphere-types db)

  (climate-types db)

  (biosphere-types db)

  (population-sizes db)

  (planetary-tech-levels db)

  (other-world-tables db)

  (system-points-of-interest db)

  (primary-world-rules db)

  (sector-rule db 131 "Choose Factions and Relations" :swn.rule/sector-factions)

  (trade-route-rules db)

  (important-world-rules db)

  (sector-faction-rules db)

  (other-world-rules db)

  (points-of-interest-rules db)

  (sector-creation-rules db)

  (d/close conn))
