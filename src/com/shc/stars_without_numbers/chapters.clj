(ns com.shc.stars-without-numbers.chapters
  "Public rulebook queries tagged with :query/book accept a Datalevin db
   and return one self-describing resource map.
   Metadata uses inclusive printed page ranges. Navigation helpers use zero-based
   PDF indices and preserve the source outline order."
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared :as shared]
            [com.shc.stars-without-numbers.chapters.character-creation :as character]
            [com.shc.stars-without-numbers.chapters.psionics :as psionics]
            [com.shc.stars-without-numbers.chapters.into-the-waiting-night :as intro]
            [com.shc.stars-without-numbers.chapters.systems :as systems]
            [com.shc.stars-without-numbers.chapters.equipment-and-vehicles :as gear]
            [com.shc.stars-without-numbers.chapters.starships :as ships]
            [com.shc.stars-without-numbers.chapters.the-history-of-space :as history]
            [com.shc.stars-without-numbers.chapters.sector-creation :as sector]
            [com.shc.stars-without-numbers.chapters.adventure-creation :as adventure]
            [com.shc.stars-without-numbers.chapters.xenobestiary :as creatures]
            [com.shc.stars-without-numbers.chapters.factions :as factions]
            [com.shc.stars-without-numbers.chapters.game-master-resources :as gm]))

;; Navigation uses the PDF's outline. Its Prev links preserve reading order
;; even when several bookmarks point to the same page.
(defn- outline [db]
  (let [rows
        (d/q '[:find ?node ?parent ?title ?page ?prev
               :where
               [?node :COSDictionary/Title ?t]
               [?t :COSString/getString ?title]
               [?node :COSDictionary/Parent ?ref]
               [?ref :COSObject/getObject ?parent]
               [?node :COSDictionary/A ?a]
               [?a :COSObject/getObject ?action]
               [?action :COSDictionary/D ?dest]
               [?dest :COSString/getString ?name]
               [?cell :COSString/getString ?name]
               [?names :COSDictionary/Names ?cell]
               [?cell :schema/index ?index]
               [(inc ?index) ?next]
               [?names :COSDictionary/Names ?target]
               [?target :schema/index ?next]
               [?target :schema/items ?first]
               [?first :schema/index 0]
               [?first :schema/items ?page-ref]
               [?page-ref :COSObject/getObject ?dict]
               [?p :PDPage/getCOSObject ?dict]
               [?p :schema/index ?page]
               [(get-else $ ?node :COSDictionary/Prev 0) ?pr]
               [(get-else $ ?pr :COSObject/getObject 0) ?prev]]
             db)
        root (d/q '[:find ?root . :where
                    [_ :COSDictionary/Outlines ?ref]
                    [?ref :COSObject/getObject ?root]] db)
        end (d/q '[:find (count ?p) . :where [_ :PDDocument/getPages ?p]] db)
        links (into {} (map (fn [[id parent title page prev]]
                              [[parent prev] [id title page]])) rows)]
    (letfn [(children [parent path limit]
              (loop [prev 0 order 0 result []]
                (if-let [[id title start] (links [parent prev])]
                  (let [stop (or (nth (links [parent id]) 2 nil) limit)
                        key (str/join "/" (conj path title))
                        item (if (empty? path)
                               {:db/id id :chapter/title title :chapter/order order
                                :chapter/start-page start :chapter/end-page stop}
                               {:db/id id :section/title title :section/key key
                                :section/order order :section/depth (dec (count path))
                                :section/parent (str/join "/" path) :section/chapter (first path)
                                :section/start-page start :section/end-page stop})]
                    (recur id (inc order)
                           (into (conj result item) (children id (conj path title) stop))))
                  result)))]
      (children root [] end))))

(defn all-chapters
  "Top-level bookmarks in book order. Page ranges are zero-based and end-exclusive."
  [db]
  (filterv :chapter/title (outline db)))

(defn titles [db]
  (into {} (map (fn [{:chapter/keys [title]}]
                  [(keyword (str/replace (str/lower-case title) #"[^a-z0-9]+" "-")) title]))
        (all-chapters db)))

(defn chapter [db title]
  (first (filter #(= title (:chapter/title %)) (all-chapters db))))

(defn sections [db title]
  (filterv #(= title (:section/chapter %)) (outline db)))

(defn subsections [db key]
  (filterv #(= key (:section/parent %)) (outline db)))

(defn chapter-subsections [db title]
  (subsections db title))

(defn section [db key]
  (first (filter #(= key (:section/key %)) (outline db))))

(defn page-numbers [db title]
  (when-let [{:chapter/keys [start-page end-page]} (chapter db title)]
    (range start-page end-page)))

(defn page
  "PDFBox page entity at a zero-based PDF index. Printed page 6 is index 9."
  [db n]
  (when-let [id (d/q '[:find ?p . :in $ ?n :where
                       [_ :PDDocument/getPages ?p]
                       [?p :schema/index ?n]] db n)]
    (d/entity db id)))

(defn pages [db title]
  (mapv #(page db %) (page-numbers db title)))

(defn section-pages [db key]
  (when-let [{:section/keys [start-page end-page]} (section db key)]
    ;; Sibling bookmarks can share a page.
    (mapv #(page db %) (range start-page (max (inc start-page) end-page)))))

(defn page-layout
  "Crop box in PDF coordinates, ordered lower-left then upper-right."
  [db n]
  (when-let [p (page db n)]
    (->> (d/q '[:find ?i ?value :in $ ?p :where
                [?p :PDPage/getCOSObject ?dict]
                [?dict :COSDictionary/CropBox ?cell]
                [?cell :schema/index ?i]
                [?cell :schema/value ?value]] db (:db/id p))
         (sort-by first)
         (mapv second))))

(defn page-text
  "Read text in drawing order, separating PDF text objects with newlines.
   This edition's printed page numbers are three below the PDF index."
  [db n]
  (when (page db n)
    (let [runs (d/q shared/page-runs db (- n 3))
          text (str/join (map (fn [[_ run]] (if (= :ET run) "\n" run))
                              (sort-by first runs)))]
      (str/escape text {\™ "’" \ﬁ "“" \ﬂ "”" \– "…" \Ł "•"}))))

(defn chapter-text [db title]
  (str/join "\n\n" (map #(page-text db %) (page-numbers db title))))

(def ^:private chapter-namespaces
  '(com.shc.stars-without-numbers.chapters.character-creation
    com.shc.stars-without-numbers.chapters.psionics
    com.shc.stars-without-numbers.chapters.into-the-waiting-night
    com.shc.stars-without-numbers.chapters.systems
    com.shc.stars-without-numbers.chapters.equipment-and-vehicles
    com.shc.stars-without-numbers.chapters.starships
    com.shc.stars-without-numbers.chapters.the-history-of-space
    com.shc.stars-without-numbers.chapters.sector-creation
    com.shc.stars-without-numbers.chapters.adventure-creation
    com.shc.stars-without-numbers.chapters.xenobestiary
    com.shc.stars-without-numbers.chapters.factions
    com.shc.stars-without-numbers.chapters.game-master-resources))

;; CIDER can evaluate a chapter's ns form alone. Clojure then considers
;; it loaded even though the query Vars below do not exist yet.
(doseq [chapter-ns chapter-namespaces
        :when (not-any? (comp :query/book meta val) (ns-publics chapter-ns))]
  (require chapter-ns :reload))

(defn query-vars
  "Discover callable query vars by any subset of their metadata.
   Pass {} for published queries, {:query/chapter :psionics} for a chapter,
   or {:query/intermediate? true} for the inputs used to build them."
  [criteria]
  (let [intermediate? (boolean (:query/intermediate? criteria))
        fields (dissoc criteria :query/intermediate?)]
    (->> chapter-namespaces
         (mapcat (comp vals ns-publics))
         (filter (fn [v]
                   (let [m (meta v)]
                     (and (:query/book m)
                          (= intermediate? (boolean (:query/intermediate? m)))
                          (= fields (select-keys m (keys fields)))))))
         (sort-by (juxt (comp :query/pages meta) (comp :name meta))))))

(defn query-symbols
  "Qualified, resolvable symbols carrying the metadata of the defining Vars."
  [criteria]
  (mapv #(with-meta (symbol %) (meta %)) (query-vars criteria)))

;; Compatibility for existing REPL calls. Discovery reads the original Vars.

(def normalize-label #'shared/normalize-label)
(def label-ident #'shared/label-ident)

(def character-creation-steps #'character/character-creation-steps)

(def attribute-effects-table #'character/attribute-effects-table)
(def attribute-score-range #'character/attribute-score-range)
(def attribute-modifier-table #'character/attribute-modifier-table)
(def skill-level-table #'character/skill-level-table)
(def skills #'character/skills)
(def psychic-skills #'character/psychic-skills)
(def background-table #'character/background-table)
(def attribute-growth-rules #'character/attribute-growth-rules)
(def quick-skill-actions #'character/quick-skill-actions)
(def background-details #'character/background-details)
(def classes #'character/classes)
(def foci #'character/foci)
(def class-abilities #'character/class-abilities)
(def focus-selection-rules #'character/focus-selection-rules)
(def focus-benefits #'character/focus-benefits)
(def equipment-packages #'character/equipment-packages)
(def class-and-style-table #'character/class-and-style-table)
(def background-skills-table #'character/background-skills-table)
(def psychic-skill-table #'character/psychic-skill-table)
(def quick-focus-table #'character/quick-focus-table)
(def bonus-skill-table #'character/bonus-skill-table)
(def training-actions #'character/training-actions)
(def character-creation-rules #'character/character-creation-rules)

(def disciplines #'psionics/disciplines)
(def core-techniques #'psionics/core-techniques)
(def techniques #'psionics/techniques)
(def core-technique-levels #'psionics/core-technique-levels)
(def technique-effects #'psionics/technique-effects)
(def torching-table #'psionics/torching-table)
(def torching-actions #'psionics/torching-actions)
(def psionics-rules #'psionics/psionics-rules)
(def psionic-training-rules #'psionics/psionic-training-rules)
(def effort-rules #'psionics/effort-rules)
(def system-strain-rules #'psionics/system-strain-rules)

(def into-the-waiting-night-rules #'intro/into-the-waiting-night-rules)

(def systems-rules #'systems/systems-rules)
(def saving-throws #'systems/saving-throws)
(def scene-rules #'systems/scene-rules)
(def skill-check-rules #'systems/skill-check-rules)
(def aiding-a-skill-check #'systems/aiding-a-skill-check)
(def opposed-skill-checks #'systems/opposed-skill-checks)
(def initiative-rules #'systems/initiative-rules)
(def attack-rules #'systems/attack-rules)
(def forced-movement-rules #'systems/forced-movement-rules)
(def disarm-rules #'systems/disarm-rules)
(def execution-attack-rules #'systems/execution-attack-rules)
(def two-weapon-rules #'systems/two-weapon-rules)
(def injury-rules #'systems/injury-rules)
(def program-check-rules #'systems/program-check-rules)
(def attribute-improvement-rules #'systems/attribute-improvement-rules)
(def morale-rules #'systems/morale-rules)
(def falling-rules #'systems/falling-rules)
(def poison-rules #'systems/poison-rules)
(def disease-rules #'systems/disease-rules)
(def radiation-rules #'systems/radiation-rules)
(def vacuum-rules #'systems/vacuum-rules)
(def action-types #'systems/action-types)
(def combat-actions #'systems/combat-actions)
(def class-advancement-rules #'systems/class-advancement-rules)
(def focus-advancement-rules #'systems/focus-advancement-rules)
(def skill-check-difficulties #'systems/skill-check-difficulties)
(def hit-roll-modifiers #'systems/hit-roll-modifiers)
(def hacking-actions #'systems/hacking-actions)
(def hacking-modifiers #'systems/hacking-modifiers)
(def experience-table #'systems/experience-table)
(def skill-point-costs #'systems/skill-point-costs)
(def attribute-boost-costs #'systems/attribute-boost-costs)

(def equipment-and-vehicles-rules #'gear/equipment-and-vehicles-rules)
(def encumbrance-rules #'gear/encumbrance-rules)
(def burst-rules #'gear/burst-rules)
(def suppression-rules #'gear/suppression-rules)
(def armor-items #'gear/armor-items)
(def ranged-weapons #'gear/ranged-weapons)
(def ranged-weapon-effects #'gear/ranged-weapon-effects)
(def melee-weapons #'gear/melee-weapons)
(def melee-weapon-effects #'gear/melee-weapon-effects)
(def heavy-weapons #'gear/heavy-weapons)
(def heavy-weapon-effects #'gear/heavy-weapon-effects)
(def general-equipment #'gear/general-equipment)
(def lifestyle-costs #'gear/lifestyle-costs)
(def employee-wages #'gear/employee-wages)
(def service-costs #'gear/service-costs)
(def vehicles #'gear/vehicles)
(def drones #'gear/drones)
(def drone-fittings #'gear/drone-fittings)
(def cyberware #'gear/cyberware)

(def starships-rules #'ships/starships-rules)
(def ship-weapon-rules #'ships/ship-weapon-rules)
(def hulls #'ships/hulls)
(def hull-crew #'ships/hull-crew)
(def ship-fittings #'ships/ship-fittings)
(def ship-defenses #'ships/ship-defenses)
(def ship-weapons #'ships/ship-weapons)
(def ship-weapon-qualities #'ships/ship-weapon-qualities)
(def example-starships #'ships/example-starships)
(def spike-drill-modifiers #'ships/spike-drill-modifiers)
(def spike-drill-mishaps #'ships/spike-drill-mishaps)
(def ship-crises #'ships/ship-crises)

(def the-history-of-space-rules #'history/the-history-of-space-rules)
(def timeline #'history/timeline)

(def sector-creation-rules #'sector/sector-creation-rules)
(def star-placement-rules #'sector/star-placement-rules)
(def world-tag-rules #'sector/world-tag-rules)
(def world-tag-index #'sector/world-tag-index)
(def world-tags #'sector/world-tags)
(def world-generation-tables #'sector/world-generation-tables)
(def other-world-tables #'sector/other-world-tables)
(def system-points-of-interest #'sector/system-points-of-interest)

(def adventure-creation-rules #'adventure/adventure-creation-rules)
(def experience-award-rules #'adventure/experience-award-rules)
(def adventure-rewards #'adventure/adventure-rewards)
(def problem-tables #'adventure/problem-tables)
(def conflict-table #'adventure/conflict-table)
(def people-tables #'adventure/people-tables)
(def place-tables #'adventure/place-tables)
(def hazard-table #'adventure/hazard-table)
(def adventure-seeds #'adventure/adventure-seeds)

(def xenobestiary-rules #'creatures/xenobestiary-rules)
(def reaction-table #'creatures/reaction-table)
(def npcs #'creatures/npcs)
(def human-combat #'creatures/human-combat)
(def expert-system-levels #'creatures/expert-system-levels)
(def robots #'creatures/robots)
(def robot-combat #'creatures/robot-combat)
(def beasts #'creatures/beasts)
(def beast-combat #'creatures/beast-combat)
(def creature-tables #'creatures/creature-tables)
(def beast-body-table #'creatures/beast-body-table)
(def poison-table #'creatures/poison-table)
(def alien-lenses #'creatures/alien-lenses)

(def factions-rules #'factions/factions-rules)
(def faction-ratings #'factions/faction-ratings)
(def faction-assets #'factions/faction-assets)
(def asset-combat #'factions/asset-combat)
(def faction-tags #'factions/faction-tags)
(def example-factions #'factions/example-factions)

(def game-master-resources-rules #'gm/game-master-resources-rules)
(def quick-trade-rules #'gm/quick-trade-rules)
(def name-generators #'gm/name-generators)
(def one-roll-tables #'gm/one-roll-tables)

(defn query-tables
  "List table parents from a tagged result, retaining the context of nested dice.
   Pass the query symbol and its already evaluated result. No database reads."
  [query result]
  (let [items (cond
                (:table/rows result) [result]
                (:table/tables result) (:table/tables result)
                :else (:collection/items result))]
    (for [item items
          parent (if (= :table (:resource/kind item))
                   [item]
                   (for [field [:background/growth :background/learning]
                         :let [embedded (field item)]
                         :when embedded]
                     (assoc embedded :background/name (:background/name item))))
          table (cons parent
                      (for [row (:table/rows parent)
                            child (:table/tables row)]
                        (assoc child :table/parent {:table/name (:table/name parent)
                                                   :table/roll (:table/roll row)})))]
      (assoc table :table/query query))))

(defn tables
  "Run table producers matching the supplied metadata. :table/kind accepts
   a keyword or set of keywords. :schema/index selects a zero-based PDF page."
  ([db] (tables db {}))
  ([db {kind :table/kind index :schema/index :as criteria}]
   (let [kinds (cond (nil? kind) #{:dice :lookup :reference}
                     (set? kind) kind
                     :else #{kind})]
     (vec
      (for [v (query-vars (dissoc criteria :table/kind :schema/index))
            :let [{:keys [name query/pages table/kind query/embedded-tables]} (meta v)]
            :when (and (kinds (or kind embedded-tables))
                       (or (nil? index) (<= (first pages) (- index 3) (last pages))))
            table (query-tables name (v db))]
        table)))))

(defn page-tables
  "Return independent and embedded tables for query ranges covering PDF index n."
  [db n]
  (when (page db n)
    (tables db {:schema/index n})))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn))))

(comment
  (count (outline db)))

(comment
  (all-chapters db))

(comment
  (titles db))

(comment
  (chapter db "Character Creation"))

(comment
  (sections db "Character Creation"))

(comment
  (subsections db "Character Creation/Character Classes"))

(comment
  (chapter-subsections db "Character Creation"))

(comment
  (section db "Character Creation/Character Classes"))

(comment
  (page-numbers db "Character Creation"))

(comment
  (page db 9))

(comment
  (pages db "Character Creation"))

(comment
  (section-pages db "Character Creation/Character Classes"))

(comment
  (page-layout db 9))

(comment
  (page-text db 9))

(comment
  (chapter-text db "Character Creation"))

(comment
  (mapv (comp :name meta) (query-vars {}))
  (mapv (comp :name meta) (query-vars {:query/intermediate? true}))
  (mapv (comp :name meta) (query-vars {:table/kind :dice}))
  (mapv (comp :name meta) (query-vars {:query/embedded-tables :dice}))
  (mapv (comp :name meta) (query-vars {:resource/entity :skill}))
  (mapv (comp :name meta) (query-vars {:query/chapter :psionics}))

  (into {} (for [v (query-vars {:query/chapter :psionics})]
             [(:name (meta v)) (v db)])))

(comment
  (query-symbols {})
  (mapv (juxt identity meta) (query-symbols {:query/chapter :psionics})))

(comment
  (character-creation-steps db))

(comment
  (query-tables 'background-details (background-details db))
  (query-tables 'conflict-table (conflict-table db)))

(comment
  (tables db)
  (tables db {:table/kind :dice})
  (tables db {:table/kind #{:lookup :reference}})
  (tables db {:query/chapter :character-creation :table/kind :lookup}))

(comment
  (page-tables db 9))

(comment
  (d/close conn))
