(ns com.shc.stars-without-numbers.chapters.sector-creation
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource prose dice-table running-head chapter-rules
                     column-rolls linked-rolls]]))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn))))

;;; Sector Creation

(defn sector-creation-rules
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [129 171] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Sector Creation"}
  [db]
  (resource #'sector-creation-rules :sections/items
            (chapter-rules db #"(?ms)^(SECTOR CREATION\n.*?)^ADVENTURE CREATION$" 129
                           (str "SECTOR CREATION|The Nature of Sectors|Sectors In Your Game|Creating a Stellar Sector|"
                                "Place the Stars|Lay Down the Primary Worlds|Mark Polities and Trade Routes|Build Out the Important Worlds|"
                                "Choose Factions and Relations|Assigning World Tags|Atmosphere|Types of Atmospheres|"
                                "Temperature|Types of Climates|Climate and Adventure|Biosphere|"
                                "Types of Biosphere|Population|Population Sizes|Population Growth|"
                                "Tech Level|Planetary Tech Levels|Additional System Points of Interest|Adding Other Worlds|"
                                "Other Points of Interest"))))

(comment
  (sector-creation-rules db))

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
               [(hash-map :db/ident :swn.rule/star-placement
                          :sector/columns ?width :sector/rows ?height :sector/stars-dice ?roll
                          :sector/stars-bonus ?extra :sector/column-die ?col :sector/row-die ?row
                          :sector/star-count-optional? true :sector/half-hex-options #{:hex/reroll :hex/bottom-full}) ?rule]]
             (:sections/items (sector-creation-rules db))
             #"(\d+) wide by (\d+) high.*?Roll (\dd\d+) and add (\d+)"
             #"roll (\dd\d+) and (\dd\d+) together")]
    (when-not rule (throw (ex-info "Missing Place the Stars" {:page 130})))
    (resource #'star-placement-rules rule)))

(comment
  (star-placement-rules db))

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
               [(hash-map :db/ident :swn.rule/world-tag
                          :world/recommended-tags 2 :world/choose-tags? true :world/tag-die "1d100") ?rule]]
             (:sections/items (sector-creation-rules db)))]
    (when-not rule (throw (ex-info "Missing Assigning World Tags" {:page 132})))
    (resource #'world-tag-rules rule)))

(comment
  (world-tag-rules db))

(defn world-tag-index
  "Read down the four d100 columns. Area 51 contains a number and 00 means 100."
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [132 132] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :world-tag}
  [db]
  (resource #'world-tag-index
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
                     [(hash-map :table/roll ?roll :world-tag/name ?name :world-tag/ref ?id) ?entry]]
                   db #"(?ms)^(d100) Tag d100 Tag d100 Tag d100 Tag\n(.*?)^Assigning World Tags"
                   #"(?m)^(\d+) (.+?) (2[6-9]|[34]\d|50) (.+?) (5[1-9]|6\d|7[0-5]) (.+?) (\d+) (.+)$"))))

(comment
  (world-tag-index db))

(defn world-tags
  "Join the headings to the percentile index. Keep the five printed prompts
   and number their suggestions independently within each category."
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [132 159] :query/kind :entities
   :resource/kind :collection :resource/entity :world-tag
   :resource/name "World Tags"}
  [db]
  (resource #'world-tags :collection/items
      (let [index (:table/rows (world-tag-index db))
            titles (str/join "|" (map #(java.util.regex.Pattern/quote (:world-tag/name %)) index))]
        (d/q '[:find (distinct ?entry) .
               :in $ [?tag ...] ?scope ?headers ?pattern ?clean ?boundary
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?scope ?text) [_ ?pages]]
               [(clojure.string/replace ?pages ?headers "") ?body]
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
                    [(hash-map :suggestion/category ?category :suggestion/order ?order
                               :suggestion/text ?option) ?suggestion]]
                   ?prompts ?boundary) ?suggestions]
               [(get ?tag :world-tag/ref) ?id]
               [(get ?tag :table/roll) ?roll]
               [(assoc ?prompts :db/ident ?id :table/roll ?roll :world-tag/name ?name
                       :world-tag/description ?description :world-tag/suggestions ?suggestions) ?entry]]
             db index #"(?ms)^World Tags •133\h*\n(.*?)^160•" running-head
             (re-pattern (str "(?ms)^(" titles ")\\h*\\n(.*?)^E (.*?)^F (.*?)^C (.*?)^T (.*?)^P (.*?)(?=^(?:" titles ")\\h*$|\\z)"))
             prose
             ;; Three suggestions start lowercase. Preserve commas inside clauses,
             ;; adjectives and quotations. Two lists end in a stray comma.
             #",(?: (?=[A-Z“]|extremely cursory cemetery|secret military plans|the Consulate)|$)"))))

(comment
  (world-tags db))

(defn world-generation-tables
  "Atmosphere, temperature, biosphere, population and tech level."
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [160 168] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Sector Creation"}
  [db]
  (resource #'world-generation-tables :table/tables
      (into #{}
            (map (fn [[die title rows]]
                   (assoc (dice-table "Type" [die rows]) :table/name title)))
            (d/q '[:find ?die ?title (distinct ?entry)
                   :in $ ?table ?row
                   :where
                   [_ :PDFTextStripper/getText ?text]
                   [(re-seq ?table ?text) [[_ ?title ?die ?rows]]]
                   [(re-seq ?row ?rows) [[_ ?range ?result]]]
                   [(com.shc.stars-without-numbers.chapters.character-creation/attribute-score-range ?range) [?roll ...]]
                   [(hash-map :table/name ?title :table/roll ?roll
                              :table/result ?result) ?entry]]
                 db #"(?ms)^16[02468]• ([^\n]+)\n.*?^(2d6) Type\n((?:\d[^\n]*\n)+)"
                 #"(?m)^([\d-]+) (.+)$"))))

(comment
  (world-generation-tables db))

(defn other-world-tables
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [170 170] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Adding Other Worlds"}
  [db]
  (resource #'other-world-tables :table/tables
      (column-rolls db 170 "world" #{"Origin of the World"})))

(comment
  (other-world-tables db))

(defn system-points-of-interest
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [171 171] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'system-points-of-interest
      (linked-rolls db 171)))

(comment
  (system-points-of-interest db))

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
               [(hash-map :db/ident :swn.rule/primary-world
                          :world/initial-count-per-system 1 :world/initial-tags 2
                          :world/table-order ["Atmosphere" "Temperature" "Biosphere" "Population" "Tech Level"]
                          :world/conflict-options #{:world/reroll :world/choose :world/reconcile}) ?rule]]
             (:sections/items (sector-creation-rules db)))]
    (when-not rule (throw (ex-info "Missing Lay Down the Primary Worlds" {:page 130})))
    (resource #'primary-world-rules rule)))

(comment
  (primary-world-rules db))

(comment
  (d/close conn))
