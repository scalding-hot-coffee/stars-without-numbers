(ns com.shc.stars-without-numbers.chapters
  "Public rulebook queries tagged with :query/book accept a Datalevin db.
   Metadata uses inclusive printed page ranges. The legacy section and
   background queries still target the earlier schema."
  (:require [clojure.string :as str]
            [datalevin.core :as d]))

(defn titles
  "Keyword -> book chapter title registry, derived from the loaded
   chapters — the registry can never drift from what is in the db."
  [db]
  (into {} (d/q '[:find ?chapter-key ?chapter
                  :in $ ?title->key
                  :where
                  [?e :chapter/title ?chapter]
                  [(?title->key ?chapter) ?chapter-key]]
                db
                #(keyword (str/replace (str/lower-case %) #"[^a-z0-9]+" "-")))))

;;; generic queries ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn all-chapters
  "All chapter entities, in book order."
  [db]
  (->> (d/q '[:find [?e ...]
              :where [?e :chapter/title _]]
            db)
       (mapv #(d/entity db %))
       (sort-by :chapter/order)))

(defn chapter
  "The chapter entity by exact title: {:chapter/title :chapter/order
   :chapter/synthetic :chapter/start-page :chapter/end-page}. Nil if the
   chapter is not loaded."
  [db title]
  (when-let [e (d/q '[:find ?e .
                     :in $ ?t
                     :where [?e :chapter/title ?t]]
                   db title)]
    (d/entity db e)))



(defn sections
  "All section entities of the chapter, in document order (by start page,
   then key). Each carries :section/key, :section/title, :section/depth,
   :section/order, :section/start-page, :section/end-page, :section/parent
   and :section/chapter."
  [db title]
  (->> (d/q '[:find ?e ?k ?sp
              :in $ ?t
              :where [?e :section/chapter ?c]
              [?c :chapter/title ?t]
              [?e :section/key ?k]
              [?e :section/start-page ?sp]]
            db title)
       (sort-by (fn [[_ k sp]] [sp k]))
       (mapv #(d/entity db (first %)))))


(defn subsections
  "Direct children of the section at `key`, in outline order."
  [db key]
  (->> (d/q '[:find ?e ?o
              :in $ ?k
              :where [?p :section/key ?k]
                     [?e :section/parent ?p]
                     [?e :section/order ?o]]
            db key)
       (sort-by second)
       (mapv #(d/entity db (first %)))))

(defn chapter-subsections
  "The chapter's direct sections (depth 0), in outline order — the chapter
   itself is not a section, so its top-level children have no parent."
  [db title]
  (->> (sections db title)
       (filterv #(zero? (:section/depth %)))))

(defn section
  "The section entity at `key`, or nil."
  [db key]
  (when-let [e (d/q '[:find ?e .
                     :in $ ?k
                     :where [?e :section/key ?k]]
                   db key)]
    (d/entity db e)))

(defn page
  "One page entity by zero-based PDF index, or nil. Text, source/chapter
   refs, extraction status, and media/crop Layout entity refs live here."
  [db n]
  (when-let [e (d/q '[:find ?e .
                     :in $ ?n
                     :where [?e :page/number ?n]]
                   db n)]
    (d/entity db e)))

(defn pages
  "All page entities owned by the chapter, in page order."
  [db title]
  (->> (d/q '[:find [?e ...]
              :in $ ?t
              :where [?e :page/chapter ?c] [?c :chapter/title ?t]]
            db title)
       (mapv #(d/entity db %))
       (sort-by :page/number)))

(defn page-numbers
  "Just the 0-based page indices owned by the chapter, in order."
  [db title]
  (d/q '[:find (sort ?n) .
         :in $ ?t
         :where [?e :page/chapter ?c] [?c :chapter/title ?t] [?e :page/number ?n]]
       db title))

(defn section-pages
  "Pages inside the stored section's [start end) range. This is a page
   range, not an exact content slice: adjacent sections can share a page,
   and equal start/end indices yield no pages. Use page for the section's
   start page when inspecting a section that shares its page."
  [db key]
  (when-let [{:keys [section/start-page section/end-page]} (section db key)]
    (->> (range start-page end-page)
         (mapv #(page db %))
         (remove nil?)
         vec)))

(defn chapter-text
  "Raw stripper text of every page in the chapter, joined in page order."
  [db title]
  (str/join "\n\n" (map :page/text (pages db title))))

(defn page-text
  "Raw stripper text of one page (0-based index)."
  [db n]
  (:page/text (page db n)))

(defn page-layout
  "The page's crop-box Layout entity, or nil. Coordinates are explicitly
   labeled on the layout; individual tables/cells have their own layouts."
  [db n]
  (:page/crop-box (page db n)))

(defn page-tables
  "Table entities in page order. Nil for an absent/incomplete page; [] when
   extraction completed and found no tables. Geometry and detector metadata
   are navigable through :table/layout and :table/detection refs."
  [db n]
  (when-let [p (page db n)]
    (when (:page/extraction-complete p)
      (->> (d/q '[:find ?table ?order
                  :in $ ?page
                  :where [?table :table/page ?page] [?table :table/order ?order]]
                db (:db/id p))
           (sort-by second)
           (mapv #(d/entity db (first %)))))))

;;; Character Creation ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Book order: Summary of Character Creation / Attributes / Skills /
;; Choosing a Background / Character Classes / Choosing a Focus /
;; Final Touches / Equipment Packages / Quick Character Creation.

(defn normalize-label
  "Lowercase kebab-case for PDF labels. Runs of punctuation/whitespace become
   separators; leading/trailing separators are removed. Returns a string so
   keyword and symbol construction stay explicit."
  [s]
  (-> s
      str/lower-case
      (str/replace #"[^\p{L}\p{N}]+" "-")
      (str/replace #"^-|-$" "")))

(defn query-vars
  "Discover callable query vars by any subset of their metadata.
   Pass {} for the whole book, or e.g. {:query/chapter :psionics}."
  [criteria]
  (->> (ns-publics 'com.shc.stars-without-numbers.chapters)
       vals
       (filter (fn [v]
                 (let [m (meta v)]
                   (and (:query/book m)
                        (= criteria (select-keys m (keys criteria)))))))
       (sort-by (juxt (comp :query/pages meta) (comp :name meta)))))

(defn character-creation-steps
  "Numbered steps and their full descriptions across printed pages 4–5."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [4 5] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?section-title ?marker?
         :where
         [(com.shc.stars-without-numbers.chapters/normalize-label ?section-title) ?namespace]
         ;; Follow the outline action to its named destination.
         [(q [:find ?name .
              :in $ ?heading
              :where
              [?chapter-title :COSString/getString "Character Creation"]
              [?chapter :COSDictionary/Title ?chapter-title]
              [?parent :COSObject/getObject ?chapter]
              [?section :COSDictionary/Parent ?parent]
              [?section :COSDictionary/Title ?title]
              [?title :COSString/getString ?heading]
              [?section :COSDictionary/A ?action-ref]
              [?action-ref :COSObject/getObject ?action]
              [?action :COSDictionary/S :GoTo]
              [?action :COSDictionary/D ?destination]
              [?destination :COSString/getString ?name]]
             $ ?section-title) ?name]

         ;; The Names array alternates names and destinations.
         [(q [:find [?names ?name-index]
              :in $ ?name
              :where
              [?name-cell :COSString/getString ?name]
              [?names :COSDictionary/Names ?name-cell]
              [?name-cell :schema/index ?name-index]]
             $ ?name) [?names ?name-index]]
         [(inc ?name-index) ?destination-index]
         [(q [:find ?page .
              :in $ ?names ?destination-index
              :where
              [?names :COSDictionary/Names ?target]
              [?target :schema/index ?destination-index]
              [?target :schema/items ?first]
              [?first :schema/index 0]
              [?first :schema/items ?page-ref]
              [?page-ref :COSObject/getObject ?page-dict]
              [?page :PDPage/getCOSObject ?page-dict]]
             $ ?names ?destination-index) ?page]

         [?page :schema/index ?first-page]
         [(keyword ?namespace "step") ?step-key]
         [(keyword ?namespace "description") ?description-key]

         ;; Printed pages 4–5. Start at the body font change before the first
         ;; number on each page, stopping at ET before the placed sheet.
         [(q [:find ?position ?text
              :in $ ?first-page ?step-label?
              :where
              [(inc ?first-page) ?next-page]
              [(vector ?first-page ?next-page) [?page-index ...]]
              [?doc :PDDocument/getPages ?body-page]
              [?body-page :schema/index ?page-index]
              [(q [:find (min ?i) .
                   :in $ ?body-page ?numbered?
                   :where
                   [?body-page :PDFStreamParser/parse ?label]
                   [?label :COSString/getString ?value]
                   [(?numbered? ?value)]
                   [?label :schema/index ?i]]
                  $ ?body-page ?step-label?) ?anchor]
              [(q [:find (max ?i) .
                   :in $ ?body-page ?anchor
                   :where
                   [?body-page :PDFStreamParser/parse ?begin]
                   [?begin :Operator/getName "Tf"]
                   [?begin :schema/index ?i]
                   [(< ?i ?anchor)]]
                  $ ?body-page ?anchor) ?start]
              [(q [:find (min ?i) .
                   :in $ ?body-page ?anchor
                   :where
                   [?body-page :PDFStreamParser/parse ?end]
                   [?end :Operator/getName "ET"]
                   [?end :schema/index ?i]
                   [(> ?i ?anchor)]]
                  $ ?body-page ?anchor) ?stop]

              [?body-page :PDFStreamParser/parse ?token]
              [?token :schema/index ?index]
              [(< ?start ?index ?stop)]
              [(vector ?page-index ?index) ?position]
              ;; Tj stores a string. TJ interleaves fragments and spacing.
              (or-join [?token ?text]
                [?token :COSString/getString ?text]
                (and [?token :schema/vector :schema/items]
                     [(q [:find ?offset ?fragment
                          :in $ ?token
                          :where
                          [?token :schema/items ?part]
                          [?part :schema/index ?offset]
                          [?part :COSString/getString ?fragment]]
                         $ ?token) ?parts]
                     [(into (sorted-map) ?parts) ?ordered]
                     [(vals ?ordered) ?fragments]
                     [(clojure.string/join ?fragments) ?text]))
              ;; Discretionary line-break hyphens are separate text runs.
              [(not= ?text "-")]]
             $ ?first-page ?marker?) ?runs]
         [(into (sorted-map) ?runs) ?ordered]
         [(vals ?ordered) ?strings]
         ;; Group after joining the pages so step 11 keeps its continuation.
         [(partition-by ?marker? ?strings) ?groups]
         [(rest ?groups) ?numbered]
         [(partition 2 ?numbered) [[?label ?body]]]
         [(first ?label) ?number]
         [(clojure.string/replace ?number "." "") ?digits]
         [(parse-long ?digits) ?step]
         [(clojure.string/join ?body) ?raw]
         [(clojure.string/trim ?raw) ?trimmed]
         ;; Decode punctuation from the book's font encoding.
         [(clojure.string/escape ?trimmed {\™ "’" \Š "—" \ﬁ "“" \ﬂ "”"}) ?description]
         [(hash-map ?step-key ?step ?description-key ?description) ?entry]]
       db "Summary of Character Creation" #(boolean (re-matches #"\d+\." %))))

(defn attribute-effects-table
  "Attribute effect rows, keyed by normalized section title and column header."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [6 6] :query/kind :table}
  [db]
  (d/q '[:find [?entry ...]
         :in $ ?section-title ?left-label ?right-label
         :where
         [(com.shc.stars-without-numbers.chapters/normalize-label ?section-title) ?namespace]
         ;; Follow the outline action to its named destination.
         [(q [:find ?name .
              :in $ ?heading
              :where
              [?chapter-title :COSString/getString "Character Creation"]
              [?chapter :COSDictionary/Title ?chapter-title]
              [?parent :COSObject/getObject ?chapter]
              [?section :COSDictionary/Parent ?parent]
              [?section :COSDictionary/Title ?title]
              [?title :COSString/getString ?heading]
              [?section :COSDictionary/A ?action-ref]
              [?action-ref :COSObject/getObject ?action]
              [?action :COSDictionary/S :GoTo]
              [?action :COSDictionary/D ?destination]
              [?destination :COSString/getString ?name]]
             $ ?section-title) ?name]

         ;; The Names array alternates names and destinations.
         [(q [:find [?names ?name-index]
              :in $ ?name
              :where
              [?name-cell :COSString/getString ?name]
              [?names :COSDictionary/Names ?name-cell]
              [?name-cell :schema/index ?name-index]]
             $ ?name) [?names ?name-index]]
         [(inc ?name-index) ?destination-index]
         [(q [:find ?page .
              :in $ ?names ?destination-index
              :where
              [?names :COSDictionary/Names ?target]
              [?target :schema/index ?destination-index]
              [?target :schema/items ?first]
              [?first :schema/index 0]
              [?first :schema/items ?page-ref]
              [?page-ref :COSObject/getObject ?page-dict]
              [?page :PDPage/getCOSObject ?page-dict]]
             $ ?names ?destination-index) ?page]

         ;; The next ET operator closes this table's text object.
         [?page :PDFStreamParser/parse ?left]
         [?left :COSString/getString ?left-label]
         [?left :schema/index ?left-index]
         [?page :PDFStreamParser/parse ?right]
         [?right :COSString/getString ?right-label]
         [?right :schema/index ?start]
         [(< ?left-index ?start)]
         [(com.shc.stars-without-numbers.chapters/normalize-label ?left-label) ?left-field]
         [(com.shc.stars-without-numbers.chapters/normalize-label ?right-label) ?right-field]
         [(keyword ?namespace ?left-field) ?attribute-key]
         [(keyword ?namespace ?right-field) ?affects-key]
         [(q [:find (min ?index) .
              :in $ ?page ?start
              :where
              [?page :PDFStreamParser/parse ?end]
              [?end :Operator/getName "ET"]
              [?end :schema/index ?index]
              [(> ?index ?start)]]
             $ ?page ?start) ?stop]

         ;; Tj takes a string. TJ takes an array of strings and spacing adjustments.
         [(q [:find ?index ?text
              :in $ ?page ?start ?stop
              :where
              [?page :PDFStreamParser/parse ?token]
              [?token :schema/index ?index]
              [(< ?start ?index ?stop)]
              (or-join [?token ?text]
                [?token :COSString/getString ?text]
                (and [?token :schema/vector :schema/items]
                     [(q [:find ?offset ?fragment
                          :in $ ?token
                          :where
                          [?token :schema/items ?part]
                          [?part :schema/index ?offset]
                          [?part :COSString/getString ?fragment]]
                         $ ?token) ?parts]
                     [(into (sorted-map) ?parts) ?ordered]
                     [(vals ?ordered) ?fragments]
                     [(clojure.string/join ?fragments) ?text]))]
             $ ?page ?start ?stop) ?runs]
         [(into (sorted-map) ?runs) ?by-index]
         [(vals ?by-index) ?lines]
         ;; Each row draws the name followed by two lines of effects.
         [(partition 3 ?lines) [[?attribute ?line-1 ?line-2]]]
         [(str ?line-1 ?line-2) ?affects]
         [(hash-map ?attribute-key ?attribute ?affects-key ?affects) ?entry]]
       db "Attributes" "Attribute" "Affects...."))

(defn attribute-score-range
  "Inclusive score values for a single score or range. Accepts hyphen,
   en dash and em dash; returns a vector even for a single score."
  [text]
  (let [[_ lower upper] (when (string? text)
                          (re-matches #"\s*(\d+)(?:\s*[-–—]\s*(\d+))?\s*" text))
        lower (when lower (parse-long lower))
        upper (if upper (parse-long upper) lower)]
    (when-not (and lower upper (<= lower upper))
      (throw (ex-info "Invalid attribute score range" {:text text})))
    (vec (range lower (inc upper)))))

(defn attribute-modifier-table
  "Expanded integer score/modifier rows, keyed by section title and headers."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [6 6] :query/kind :table}
  [db]
  (d/q '[:find [?entry ...]
         :in $ ?section-title ?left-label ?right-label ?signed?
         :where
         [(com.shc.stars-without-numbers.chapters/normalize-label ?section-title) ?namespace]
         ;; Follow the outline action to its named destination.
         [(q [:find ?name .
              :in $ ?heading
              :where
              [?chapter-title :COSString/getString "Character Creation"]
              [?chapter :COSDictionary/Title ?chapter-title]
              [?parent :COSObject/getObject ?chapter]
              [?section :COSDictionary/Parent ?parent]
              [?section :COSDictionary/Title ?title]
              [?title :COSString/getString ?heading]
              [?section :COSDictionary/A ?action-ref]
              [?action-ref :COSObject/getObject ?action]
              [?action :COSDictionary/S :GoTo]
              [?action :COSDictionary/D ?destination]
              [?destination :COSString/getString ?name]]
             $ ?section-title) ?name]

         ;; The Names array alternates names and destinations.
         [(q [:find [?names ?name-index]
              :in $ ?name
              :where
              [?name-cell :COSString/getString ?name]
              [?names :COSDictionary/Names ?name-cell]
              [?name-cell :schema/index ?name-index]]
             $ ?name) [?names ?name-index]]
         [(inc ?name-index) ?destination-index]
         [(q [:find ?page .
              :in $ ?names ?destination-index
              :where
              [?names :COSDictionary/Names ?target]
              [?target :schema/index ?destination-index]
              [?target :schema/items ?first]
              [?first :schema/index 0]
              [?first :schema/items ?page-ref]
              [?page-ref :COSObject/getObject ?page-dict]
              [?page :PDPage/getCOSObject ?page-dict]]
             $ ?names ?destination-index) ?page]

         ;; The next ET operator closes this table's text object.
         [?page :PDFStreamParser/parse ?left]
         [?left :COSString/getString ?left-label]
         [?left :schema/index ?left-index]
         [?page :PDFStreamParser/parse ?right]
         [?right :COSString/getString ?right-label]
         [?right :schema/index ?start]
         [(< ?left-index ?start)]
         [(com.shc.stars-without-numbers.chapters/normalize-label ?left-label) ?left-field]
         [(com.shc.stars-without-numbers.chapters/normalize-label ?right-label) ?right-field]
         [(keyword ?namespace ?left-field) ?score-key]
         [(keyword ?namespace ?right-field) ?modifier-key]
         [(q [:find (min ?index) .
              :in $ ?page ?start
              :where
              [?page :PDFStreamParser/parse ?end]
              [?end :Operator/getName "ET"]
              [?end :schema/index ?index]
              [(> ?index ?start)]]
             $ ?page ?start) ?stop]

         ;; Only the modifier is signed. A score may span several runs.
         [(q [:find ?index ?text
              :in $ ?page ?start ?stop
              :where
              [?page :PDFStreamParser/parse ?token]
              [?token :schema/index ?index]
              [(< ?start ?index ?stop)]
              [?token :COSString/getString ?text]]
             $ ?page ?start ?stop) ?runs]
         [(into (sorted-map) ?runs) ?by-index]
         [(vals ?by-index) ?strings]
         [(partition-by ?signed? ?strings) ?cells]
         [(partition 2 ?cells) [[?score-parts ?modifier-parts]]]
         [(first ?modifier-parts) ?modifier-text]
         [(parse-long ?modifier-text) ?modifier]
         ;; This font's em dash reads as Š in the raw COS strings.
         [(clojure.string/join ?score-parts) ?raw-score]
         [(clojure.string/replace ?raw-score "Š" "—") ?score-text]
         [(com.shc.stars-without-numbers.chapters/attribute-score-range ?score-text)
          [?score ...]]
         [(hash-map ?score-key ?score ?modifier-key ?modifier) ?entry]]
       db "Attributes" "Attribute Score" "Modifier" #(boolean (re-matches #"[+-]\d+" %))))

(defn skill-level-table
  "Skill levels as integers with their descriptions from printed page 7."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [7 7] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?section-title ?header ?level-pattern
         :where
         [(com.shc.stars-without-numbers.chapters/normalize-label ?section-title) ?namespace]
         ;; Follow the outline action to its named destination.
         [(q [:find ?name .
              :in $ ?heading
              :where
              [?chapter-title :COSString/getString "Character Creation"]
              [?chapter :COSDictionary/Title ?chapter-title]
              [?parent :COSObject/getObject ?chapter]
              [?section :COSDictionary/Parent ?parent]
              [?section :COSDictionary/Title ?title]
              [?title :COSString/getString ?heading]
              [?section :COSDictionary/A ?action-ref]
              [?action-ref :COSObject/getObject ?action]
              [?action :COSDictionary/S :GoTo]
              [?action :COSDictionary/D ?destination]
              [?destination :COSString/getString ?name]]
             $ ?section-title) ?name]

         ;; The Names array alternates names and destinations.
         [(q [:find [?names ?name-index]
              :in $ ?name
              :where
              [?name-cell :COSString/getString ?name]
              [?names :COSDictionary/Names ?name-cell]
              [?name-cell :schema/index ?name-index]]
             $ ?name) [?names ?name-index]]
         [(inc ?name-index) ?destination-index]
         [(q [:find ?page .
              :in $ ?names ?destination-index
              :where
              [?names :COSDictionary/Names ?target]
              [?target :schema/index ?destination-index]
              [?target :schema/items ?first]
              [?first :schema/index 0]
              [?first :schema/items ?page-ref]
              [?page-ref :COSObject/getObject ?page-dict]
              [?page :PDPage/getCOSObject ?page-dict]]
             $ ?names ?destination-index) ?page]

         [?page :PDFStreamParser/parse ?header-token]
         [?header-token :COSString/getString ?header]
         [?header-token :schema/index ?start]
         [(com.shc.stars-without-numbers.chapters/normalize-label ?header) ?field]
         [(keyword ?namespace ?field) ?level-key]
         [(keyword ?namespace "description") ?description-key]
         [(q [:find (min ?index) .
              :in $ ?page ?start
              :where
              [?page :PDFStreamParser/parse ?end]
              [?end :Operator/getName "ET"]
              [?end :schema/index ?index]
              [(> ?index ?start)]]
             $ ?page ?start) ?stop]

         ;; Tj takes a string. TJ takes an array of strings and spacing adjustments.
         [(q [:find ?index ?text
              :in $ ?page ?start ?stop
              :where
              [?page :PDFStreamParser/parse ?token]
              [?token :schema/index ?index]
              [(< ?start ?index ?stop)]
              (or-join [?token ?text]
                [?token :COSString/getString ?text]
                (and [?token :schema/vector :schema/items]
                     [(q [:find ?offset ?fragment
                          :in $ ?token
                          :where
                          [?token :schema/items ?part]
                          [?part :schema/index ?offset]
                          [?part :COSString/getString ?fragment]]
                         $ ?token) ?parts]
                     [(into (sorted-map) ?parts) ?ordered]
                     [(vals ?ordered) ?fragments]
                     [(clojure.string/join ?fragments) ?text]))]
             $ ?page ?start ?stop) ?runs]
         [(into (sorted-map) ?runs) ?by-index]
         [(vals ?by-index) ?lines]
         ;; Each printed level is followed by two description lines.
         [(partition 3 ?lines) [[?label ?first-line ?second-line]]]
         [(re-matches ?level-pattern ?label) [_ ?digits]]
         [(parse-long ?digits) ?level]
         [(str ?first-line ?second-line) ?raw]
         [(clojure.string/trim ?raw) ?description]
         [(hash-map ?level-key ?level ?description-key ?description) ?entry]]
       db "Skills" "Skill Level" #"Level-(\d+)"))

(def ^:private skill-list-query
  '[:find [?parent (distinct ?skill)]
    :in $ ?side? ?label?
    :where
    [?heading :COSString/getString "Skill List"]
    [?chapter :COSDictionary/Title ?chapter-title]
    [?chapter-title :COSString/getString ?chapter-name]
    [(= ?chapter-name "Character Creation")]
    [(com.shc.stars-without-numbers.chapters/normalize-label ?chapter-name) ?namespace]
    [?heading :COSString/getString ?main-title]
    [?page :PDFStreamParser/parse ?heading]
    [?doc :PDDocument/getPages ?page]
    [?heading :schema/index ?start]
    [(q [:find (min ?i) .
         :in $ ?page ?start
         :where
         [?page :PDFStreamParser/parse ?end]
         [?end :Operator/getName "ET"]
         [?end :schema/index ?i]
         [(> ?i ?start)]]
        $ ?page ?start) ?stop]

    ;; Both names and descriptions use plain strings (Tj) and
    ;; arrays of fragments interleaved with spacing adjustments (TJ).
    [(q [:find ?index ?text
         :in $ ?page ?start ?stop
         :where
         [?page :PDFStreamParser/parse ?token]
         [?token :schema/index ?index]
         [(< ?start ?index ?stop)]
         (or-join [?token ?text]
           [?token :COSString/getString ?text]
           (and [?token :schema/vector :schema/items]
                [(q [:find ?offset ?fragment
                     :in $ ?token
                     :where
                     [?token :schema/items ?part]
                     [?part :schema/index ?offset]
                     [?part :COSString/getString ?fragment]]
                    $ ?token) ?parts]
                [(into (sorted-map) ?parts) ?ordered]
                [(vals ?ordered) ?fragments]
                [(clojure.string/join ?fragments) ?text]))
         ;; Line-break hyphens are isolated. Keep those inside words.
         [(not= ?text "-")]]
        $ ?page ?start ?stop) ?runs]

    [(q [:find [?i ?s]
         :in [[?i ?s]]
         :where [(= ?s "Psychic Skills")]]
        ?runs) [?divider ?psychic-title]]
    [(?side? ?start ?divider) ?standard?]
    [(hash-map true ?main-title false ?psychic-title) ?titles]
    [(get ?titles ?standard?) ?list-title]
    [(com.shc.stars-without-numbers.chapters/normalize-label ?list-title) ?field]
    [(keyword ?namespace ?field) ?parent]
    [(q [:find ?i ?s
         :in [[?i ?s]] ?divider ?on-side?
         :where [(?on-side? ?i ?divider)]]
        ?runs ?divider ?side?) ?section]
    [(into (sorted-map) ?section) ?by-index]
    [(vals ?by-index) ?strings]

    ;; Skip each introduction, then pair each colon-terminated label
    ;; with all the text up to the next label.
    [(partition-by ?label? ?strings) ?groups]
    [(rest ?groups) ?entries]
    [(partition 2 ?entries) [[?label ?body]]]
    [(first ?label) ?title]
    [(clojure.string/replace ?title ":" "") ?name]
    [(clojure.string/join ?body) ?raw]
    [(clojure.string/trim ?raw) ?trimmed]
    [(clojure.string/replace ?trimmed "™" "’") ?description]
    [(hash-map :skill/name ?name :skill/description ?description) ?skill]])

(defn skills
  "Standard skills listed before the Psychic Skills heading on printed page 8."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [8 8] :query/kind :entities}
  [db]
  (apply hash-map (d/q skill-list-query db < #(str/ends-with? % ":"))))

(defn psychic-skills
  "Psychic skills listed after the Psychic Skills heading on printed page 8."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [8 8] :query/kind :entities}
  [db]
  (apply hash-map (d/q skill-list-query db > #(str/ends-with? % ":"))))

(defn background-table
  "The d20 background table on printed page 9, with integer rolls."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [9 9] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?section-title ?die ?header ?separator
         :where
         [(com.shc.stars-without-numbers.chapters/normalize-label ?header) ?namespace]
         ;; Follow the outline action to its named destination.
         [(q [:find ?name .
              :in $ ?heading
              :where
              [?chapter-title :COSString/getString "Character Creation"]
              [?chapter :COSDictionary/Title ?chapter-title]
              [?parent :COSObject/getObject ?chapter]
              [?section :COSDictionary/Parent ?parent]
              [?section :COSDictionary/Title ?title]
              [?title :COSString/getString ?heading]
              [?section :COSDictionary/A ?action-ref]
              [?action-ref :COSObject/getObject ?action]
              [?action :COSDictionary/S :GoTo]
              [?action :COSDictionary/D ?destination]
              [?destination :COSString/getString ?name]]
             $ ?section-title) ?name]

         ;; The Names array alternates names and destinations.
         [(q [:find [?names ?name-index]
              :in $ ?name
              :where
              [?name-cell :COSString/getString ?name]
              [?names :COSDictionary/Names ?name-cell]
              [?name-cell :schema/index ?name-index]]
             $ ?name) [?names ?name-index]]
         [(inc ?name-index) ?destination-index]
         [(q [:find ?page .
              :in $ ?names ?destination-index
              :where
              [?names :COSDictionary/Names ?target]
              [?target :schema/index ?destination-index]
              [?target :schema/items ?first]
              [?first :schema/index 0]
              [?first :schema/items ?page-ref]
              [?page-ref :COSObject/getObject ?page-dict]
              [?page :PDPage/getCOSObject ?page-dict]]
             $ ?names ?destination-index) ?page]

         ;; The next ET operator closes this table's text object.
         [?page :PDFStreamParser/parse ?die-token]
         [?die-token :COSString/getString ?die]
         [?die-token :schema/index ?die-index]
         [?page :PDFStreamParser/parse ?header-token]
         [?header-token :COSString/getString ?header]
         [?header-token :schema/index ?start]
         [(< ?die-index ?start)]
         [(keyword ?namespace "name") ?name-key]
         [(keyword ?namespace "description") ?description-key]
         [(q [:find (min ?index) .
              :in $ ?page ?start
              :where
              [?page :PDFStreamParser/parse ?end]
              [?end :Operator/getName "ET"]
              [?end :schema/index ?index]
              [(> ?index ?start)]]
             $ ?page ?start) ?stop]

         ;; Tj takes a string. TJ takes an array of strings and spacing adjustments.
         [(q [:find ?index ?text
              :in $ ?page ?start ?stop
              :where
              [?page :PDFStreamParser/parse ?token]
              [?token :schema/index ?index]
              [(< ?start ?index ?stop)]
              (or-join [?token ?text]
                [?token :COSString/getString ?text]
                (and [?token :schema/vector :schema/items]
                     [(q [:find ?offset ?fragment
                          :in $ ?token
                          :where
                          [?token :schema/items ?part]
                          [?part :schema/index ?offset]
                          [?part :COSString/getString ?fragment]]
                         $ ?token) ?parts]
                     [(into (sorted-map) ?parts) ?ordered]
                     [(vals ?ordered) ?fragments]
                     [(clojure.string/join ?fragments) ?text]))]
             $ ?page ?start ?stop) ?runs]
         [(into (sorted-map) ?runs) ?by-index]
         [(vals ?by-index) ?cells]
         ;; The name and its blurb are separate runs in the same column.
         ;; The book uses a period after Criminal and commas elsewhere.
         [(partition 3 ?cells) [[?number ?background ?blurb]]]
         [(parse-long ?number) ?roll]
         [(clojure.string/replace-first ?blurb ?separator "") ?description]
         [(hash-map :table/die ?die :table/roll ?roll
                    ?name-key ?background
                    ?description-key ?description) ?entry]]
       db "Choosing a Background" "d20" "Background" #"^[.,]\s+"))

(defn attribute-growth-rules
  "Page 9 Growth rules. The split bonus may go to two distinct eligible
   attributes or entirely to one, subject to the maximum."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [9 9] :query/kind :entities}
  [db]
  (d/q '[:find ?rules .
         :in $ ?group-pattern ?separator ?any-pattern ?cap-pattern ?split-pattern
         :where
         [?heading :COSString/getString "Training Skills and Attributes"]
         [?page :PDFStreamParser/parse ?heading]
         [?heading :schema/index ?start]
         [(q [:find (min ?i) .
              :in $ ?page ?start
              :where
              [?page :PDFStreamParser/parse ?end]
              [?end :Operator/getName "ET"]
              [?end :schema/index ?i]
              [(> ?i ?start)]]
             $ ?page ?start) ?stop]

         ;; Read the text in drawing order, dropping standalone line-break
         ;; hyphens so "Dex-" and "terity" become a single attribute.
         [(q [:find ?i ?text
              :in $ ?page ?start ?stop
              :where
              [?page :PDFStreamParser/parse ?token]
              [?token :schema/index ?i]
              [(< ?start ?i ?stop)]
              (or-join [?token ?text]
                [?token :COSString/getString ?text]
                (and [?token :schema/vector :schema/items]
                     [(q [:find ?offset ?fragment
                          :in $ ?token
                          :where
                          [?token :schema/items ?part]
                          [?part :schema/index ?offset]
                          [?part :COSString/getString ?fragment]]
                         $ ?token) ?parts]
                     [(into (sorted-map) ?parts) ?ordered]
                     [(vals ?ordered) ?fragments]
                     [(clojure.string/join ?fragments) ?text]))
              [(not= ?text "-")]]
             $ ?page ?start ?stop) ?runs]
         [(into (sorted-map) ?runs) ?by-index]
         [(vals ?by-index) ?lines]
         [(clojure.string/join ?lines) ?raw]
         [(clojure.string/escape ?raw {\ﬁ "“" \ﬂ "”"}) ?text]

         ;; Keep the book's spelling for joins to Growth rolls and Attributes.
         [(q [:find ?group ?eligible
              :in ?text ?pattern ?delimiter
              :where
              [(re-seq ?pattern ?text) [[_ ?group ?list]]]
              [(clojure.string/split ?list ?delimiter) ?names]
              [(set ?names) ?eligible]]
             ?text ?group-pattern ?separator) ?pairs]
         [(into {} ?pairs) ?groups]
         [(re-find ?any-pattern ?text) [_ ?any]]
         [(q [:find (distinct ?attribute) .
              :in [[_ ?members]]
              :where [(seq ?members) [?attribute ...]]]
             ?pairs) ?all]
         [(assoc ?groups ?any ?all) ?attributes]
         [(re-find ?cap-pattern ?text) [_ ?cap]]
         [(parse-long ?cap) ?maximum]
         [(re-find ?split-pattern ?text) [_ ?bonus]]
         [(parse-long ?bonus) ?split-bonus]
         [(hash-map :growth/attributes ?attributes
                    :growth/maximum ?maximum
                    :growth/split-bonus ?split-bonus) ?rules]]
       db
       #"([A-Z][a-z]+) attributes, [^.]*?either ([^.]+)\."
       #", (?:or )?"
       #"bonus that applies to “([^”]+)” can be applied to any attribute"
       #"maximum of (\d+)"
       #"If the bonus is \+(\d+), you may split the points between two different attributes"))

(defn background-details
  "Backgrounds on printed pages 10–15. Join to background-table by :background/name."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [10 15] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?background) .
         :in $ ?roll-pattern ?skill-pattern
         :where
         ;; Each block is drawn table first, then name and prose. Page order
         ;; differs from both visual order and the d20 table.
         [?header :COSString/getString "Free Skill"]
         [?page :PDFStreamParser/parse ?header]
         [?doc :PDDocument/getPages ?page]
         [?header :schema/index ?start]
         [(q [:find (min ?i) .
              :in $ ?page ?start
              :where
              [?page :PDFStreamParser/parse ?end]
              [?end :schema/index ?i]
              [(> ?i ?start)]
              (or [?end :COSString/getString "Free Skill"]
                  [?end :Operator/getName "ET"])]
             $ ?page ?start) ?stop]

         ;; Preserve token order and the spaces between fragments.
         [(q [:find ?i ?text
              :in $ ?page ?start ?stop
              :where
              [?page :PDFStreamParser/parse ?token]
              [?token :schema/index ?i]
              [(<= ?start ?i)]
              [(< ?i ?stop)]
              (or-join [?token ?text]
                [?token :COSString/getString ?text]
                (and [?token :schema/vector :schema/items]
                     [(q [:find ?offset ?fragment
                          :in $ ?token
                          :where
                          [?token :schema/items ?part]
                          [?part :schema/index ?offset]
                          [?part :COSString/getString ?fragment]]
                         $ ?token) ?parts]
                     [(into (sorted-map) ?parts) ?ordered]
                     [(vals ?ordered) ?fragments]
                     [(clojure.string/join ?fragments) ?text]))
              [(not= ?text "-")]]
             $ ?page ?start ?stop) ?runs]
         [(into (sorted-map) ?runs) ?ordered-runs]
         [(vals ?ordered-runs) ?strings]
         [(vec ?strings) ?cells]
         [(take 6 ?cells) [?free-label ?growth-die ?growth-label ?learning-die ?learning-label ?free]]
         [(= ?growth-label "Growth")]
         [(= ?learning-label "Learning")]

         ;; Each die face precedes its result. Where both dice have that
         ;; face, Growth appears first and Learning appears last.
         [(count ?cells) ?size]
         [(dec ?size) ?last-index]
         [(range 6 ?last-index) ?indices]
         [(q [:find ?roll (min ?i) (max ?i)
              :in [?i ...] ?cells ?digits
              :where
              [(nth ?cells ?i) ?value]
              [(re-matches ?digits ?value)]
              [(parse-long ?value) ?roll]]
             ?indices ?cells ?roll-pattern) ?faces]
         [(q [:find ?roll ?entry
              :in [[?roll ?first ?last]] ?cells ?die
              :where
              [(< ?first ?last)]
              [(inc ?first) ?i]
              [(nth ?cells ?i) ?raw]
              [(clojure.string/trim ?raw) ?result]
              [(hash-map :table/die ?die :table/roll ?roll :table/result ?result) ?entry]]
             ?faces ?cells ?growth-die) ?growth-pairs]
         [(q [:find ?roll ?entry
              :in [[?roll _ ?last]] ?cells ?die
              :where
              [(inc ?last) ?i]
              [(nth ?cells ?i) ?raw]
              [(clojure.string/trim ?raw) ?result]
              [(hash-map :table/die ?die :table/roll ?roll :table/result ?result) ?entry]]
             ?faces ?cells ?learning-die) ?learning-pairs]
         [(into (sorted-map) ?growth-pairs) ?growth]
         [(into (sorted-map) ?learning-pairs) ?learning]

         ;; The title follows the final Learning result. Quick Skills
         ;; remain ordered and preserve choices such as Shoot or Trade-0.
         [(q [:find (max ?last) . :in [[_ _ ?last]]] ?faces) ?last-face]
         [(+ ?last-face 2) ?title-index]
         [(nth ?cells ?title-index) ?name]
         [(range 6 ?title-index) ?table-indices]
         [(q [:find ?i ?skill
              :in [?i ...] ?cells ?pattern
              :where
              [(nth ?cells ?i) ?skill]
              [(re-matches ?pattern ?skill)]]
             ?table-indices ?cells ?skill-pattern) ?quick-pairs]
         [(into (sorted-map) ?quick-pairs) ?ordered-skills]
         [(vals ?ordered-skills) ?skills]
         [(vec ?skills) ?quick]

         [(inc ?title-index) ?body-index]
         [(subvec ?cells ?body-index) ?lines]
         [(clojure.string/join ?lines) ?raw-description]
         [(clojure.string/escape ?raw-description {\™ "’" \ﬁ "“" \ﬂ "”" \– "…"}) ?description]
         [(hash-map :table/die ?growth-die :table/rolls ?growth) ?growth-table]
         [(hash-map :table/die ?learning-die :table/rolls ?learning) ?learning-table]
         [(hash-map :background/name ?name
                    :background/description ?description
                    :background/free-skill ?free
                    :background/quick-skills ?quick
                    :background/growth ?growth-table
                    :background/learning ?learning-table) ?background]]
       db #"\d+" #".+-\d+"))

(defn- paragraphs [s]
  ;; PDFTextStripper leaves a space at most soft wraps. A bare newline
  ;; starts a paragraph. Keep the hyphen in e.g. "level-0".
  (-> s
      (str/replace #"(?<!\bnon)-\n(?=\p{Ll})" "")
      (str/replace #"(?<=-)\n" "")
      (str/replace #"\h+\n(?!•)" " ")
      (str/replace #"\h+" " ")
      str/trim
      (str/split #"\n+")))

(defn- prose [s]
  (str/join "\n\n" (paragraphs s)))

(defn classes
  "Class descriptions, abilities (including partial classes) and advancement."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [17 18] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?section ?class-pattern ?ability-pattern ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?section ?text) [_ ?pages]]
         [(re-seq ?class-pattern ?pages) [[_ ?name ?intro ?abilities ?hp]]]
         [(?clean ?intro) ?description]
         [(?clean ?hp) ?advancement]
         [(q [:find ?heading ?body
              :in ?source ?pattern ?format
              :where
              [(re-seq ?pattern ?source) [[_ ?heading ?raw]]]
              [(?format ?raw) ?body]]
             ?abilities ?ability-pattern ?clean) ?pairs]
         [(into {} ?pairs) ?features]
         [(hash-map :class/name ?name :class/description ?description
                    :class/abilities ?features :class/hit-points-and-attack-bonus ?advancement) ?entry]]
       db
       #"(?ms)^Character Classes •17\h*\n(.*?)^Choosing A Class and Focus$"
       #"(?ms)^(Expert|Warrior|Psychic|Adventurer)\n(.*?)^((?:Class Abilities|Partial Expert)\n.*?)^Hit Points and Attack Bonus\n(.*?)(?=^(?:Psychic|Adventurer|18• Character Classes)$|\z)"
       #"(?ms)^(Class Abilities|Partial \w+)\n(.*?)(?=^Partial \w+$|\z)"
       prose))

(def ^:private level-query
  '[:find ?level ?description
    :in ?source ?pattern ?format
    :where
    [(re-seq ?pattern ?source) [[_ ?digits ?body]]]
    [(parse-long ?digits) ?level]
    [(?format ?body) ?description]])

(def ^:private level-pattern
  #"(?ms)^Level[ -](\d+): (.*?)(?=^Level[ -]\d+:|\z)")

(defn foci
  "Focus descriptions and integer levels. Unique Gift has no level entries."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [20 23] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?section ?heading ?level-start ?levels-query ?levels-pattern ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?section ?text) [_ ?list]]
         [(re-seq ?heading ?list) [[_ ?name ?body]]]
         [(clojure.string/split ?body ?level-start 2) [?intro]]
         [(?clean ?intro) ?description]
         [(q ?levels-query ?body ?levels-pattern ?clean) ?pairs]
         [(into (sorted-map) ?pairs) ?levels]
         [(hash-map :focus/name ?name :focus/description ?description :focus/levels ?levels) ?entry]]
       db #"(?ms)^The Focus List\n(.*?)^PCs and Languages$"
       #"(?ms)^([A-Z]\w*(?: [A-Z]\w+)*)\h*\n(.*?)(?=^(?:[A-Z]\w*(?: [A-Z]\w+)*\h*$|Foci •|22•)|\z)"
       #"(?m)^Level \d+: " level-query level-pattern prose))

;; PDFTextStripper interleaves the columns on p. 25 and concatenates
;; multiple cells on p. 27. Read strings and text boundaries in draw order.
(def ^:private page-runs
  '[:find ?i ?text
    :in $ ?printed
    :where
    [(+ ?printed 3) ?index]
    [?doc :PDDocument/getPages ?page]
    [?page :schema/index ?index]
    [?page :PDFStreamParser/parse ?token]
    [?token :schema/index ?i]
    (or-join [?token ?text]
      [?token :COSString/getString ?text]
      (and [?token :Operator/getName ?op]
           [(= ?op "ET")]
           [(identity :ET) ?text])
      (and [?token :schema/vector :schema/items]
           [(q [:find ?offset ?fragment
                :in $ ?token
                :where
                [?token :schema/items ?part]
                [?part :schema/index ?offset]
                [?part :COSString/getString ?fragment]]
               $ ?token) ?parts]
           [(into (sorted-map) ?parts) ?ordered]
           [(vals ?ordered) ?fragments]
           [(clojure.string/join ?fragments) ?text]))])

(defn equipment-packages
  "Each starting package occupies its own PDF text object."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [25 25] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?package) .
         :in $ ?runs ?boundary? ?name-pattern
         :where
         [(q ?runs $ 25) ?pairs]
         [(into (sorted-map) ?pairs) ?ordered]
         [(vals ?ordered) ?strings]
         [(partition-by ?boundary? ?strings) [?group ...]]
         [(first ?group) ?name]
         [(string? ?name)]
         [(re-matches ?name-pattern ?name)]
         [(rest ?group) ?rest]
         [(vec ?rest) ?items]
         [(hash-map :equipment-package/name ?name :equipment-package/items ?items) ?package]]
       db page-runs keyword? #"[A-Z][a-z]+"))

(defn class-and-style-table
  "Quick creation d8, including the six scores and signed modifiers."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [26 26] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?table ?row ?stat ?space ?normalize
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?table ?text) [_ ?die ?labels ?rows]]
         [(clojure.string/split ?labels ?space) ?headers]
         [(re-seq ?row ?rows) [[_ ?face ?class ?style ?scores ?hp ?bonus]]]
         [(parse-long ?face) ?roll]
         [(parse-long ?bonus) ?attack]
         [(re-seq ?stat ?scores) ?stats]
         [(zipmap ?headers ?stats) ?columns]
         [(q [:find ?key ?value
              :in [[?label [_ ?number ?modifier]]] ?slug
              :where
              [(?slug ?label) ?field]
              [(keyword "attributes" ?field) ?key]
              [(parse-long ?number) ?score]
              [(parse-long ?modifier) ?mod]
              [(hash-map :attributes/attribute-score ?score :attributes/modifier ?mod) ?value]]
             ?columns ?normalize) ?pairs]
         [(into {} ?pairs) ?attributes]
         [(hash-map :table/die ?die :table/roll ?roll :class/name ?class :class/style ?style
                    :class/attributes ?attributes :class/hp ?hp :class/attack-bonus ?attack) ?entry]]
       db #"(?m)^(d\d+) Class and Style (.+) HP Atk. Bon.\n((?:\d .+\n)+)"
       #"(?m)^(\d) (\w+) \((\w+)\) (.+) (\S+) ([+-]\d+)$"
       #"(\d+) \(([+-]\d+)\)" #" " normalize-label))

(defn background-skills-table
  "Quick creation d20. Keep choices such as Shoot or Trade-0 intact."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [26 26] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?table ?row ?separator
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?table ?text) [_ ?die ?rows]]
         [(re-seq ?row ?rows) [[_ ?face ?name ?raw]]]
         [(parse-long ?face) ?roll]
         [(clojure.string/split ?raw ?separator) ?skills]
         [(hash-map :table/die ?die :table/roll ?roll
                    :background/name ?name :background/quick-skills ?skills) ?entry]]
       db #"(?m)^(d\d+) Background Skills\n((?:\d.+\n)+)" #"(?m)^(\d+) (\w+) (.+)$" #"[,.] "))

(defn psychic-skill-table
  "Quick creation d6."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [26 26] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?table ?row
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?table ?text) [_ ?die ?rows]]
         [(re-seq ?row ?rows) [[_ ?face ?name ?digits ?description]]]
         [(parse-long ?face) ?roll]
         [(parse-long ?digits) ?level]
         [(hash-map :table/die ?die :table/roll ?roll :skill/name ?name
                    :skill/level ?level :skill/description ?description) ?entry]]
       db #"(?m)^(d\d+) Psychic Skill\n((?:\d.+\n)+)" #"(?m)^(\d) (\w+)-(\d+), (.+)$"))

(defn quick-focus-table
  "The d6 for each style. Psychics receive one focus per roll, others two."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [27 27] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?runs ?start? ?end? ?style?
         :where
         [(q ?runs $ 27) ?pairs]
         [(into (sorted-map) ?pairs) ?ordered]
         [(vals ?ordered) ?strings]
         [(drop-while ?start? ?strings) ?table]
         [(rest ?table) ?cells]
         [(take 6 ?cells) ?faces]
         [(last ?faces) ?sides]
         [(str "d" ?sides) ?die]
         [(drop 6 ?cells) ?data]
         [(take-while ?end? ?data) ?rows]
         [(partition-by ?style? ?rows) ?groups]
         [(partition 2 ?groups) [[[?label] ?choices]]]
         [(?style? ?label) [_ ?class ?style]]
         [(count ?choices) ?size]
         [(quot ?size 6) ?width]
         [(partition ?width ?choices) ?outcomes]
         [(zipmap ?faces ?outcomes) [[?face ?picks]]]
         [(parse-long ?face) ?roll]
         [(vec ?picks) ?foci]
         [(hash-map :table/die ?die :table/roll ?roll :class/name ?class
                    :class/style ?style :class/foci ?foci) ?entry]]
       db page-runs #(not= % "Class") #(and (string? %) (not (str/starts-with? % "Now roll")))
       #(re-matches #"(\w+) \((\w+)\)" %)))

(defn bonus-skill-table
  "The last d20 outcome is an upgrade instead of a named skill."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [27 27] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?table ?row ?skill
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?table ?text) [_ ?die ?rows]]
         [(re-seq ?row ?rows) [[_ ?face ?result]]]
         [(parse-long ?face) ?roll]
         (or-join [?die ?roll ?result ?entry]
           (and [(re-matches ?skill ?result) [_ ?name ?description]]
                [(hash-map :table/die ?die :table/roll ?roll :skill/name ?name
                           :skill/description ?description) ?entry])
           (and [(not (clojure.string/includes? ?result ":"))]
                [(hash-map :table/die ?die :table/roll ?roll :table/result ?result) ?entry]))]
       db #"(?m)^(d\d+) Bonus Skill\n((?:\d.+\n)+)" #"(?m)^(\d+) (.+)$" #"(\w+): (.+)"))

;;; Psionics

(def ^:private discipline-pattern
  #"(?ms)^(3[2468]|4[02])• (\w+)\n\2\n(.*?)^Core Technique- ([^\n]+)\n(.*?)(?=^[^\n]+ Level-[1-4]\h*$)")

(defn disciplines
  "The six disciplines with their introductions and core technique names."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?pattern ?subheading ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-seq ?pattern ?text) [[_ ?number ?name ?intro ?core _]]]
         [(parse-long ?number) ?page]
         [(clojure.string/split ?intro ?subheading 2) [?body]]
         [(?clean ?body) ?description]
         [(hash-map :discipline/name ?name :discipline/description ?description
                    :discipline/core-technique ?core :section/page ?page) ?entry]]
       db discipline-pattern
       #"(?m)^(?:System Strain|Bending the Future|Using and Detecting Telepathy)$" prose))

(defn core-techniques
  "Each discipline's core technique with integer levels 0 through 4."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?pattern ?level-start ?levels-query ?levels-pattern ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-seq ?pattern ?text) [[_ ?number ?discipline _ ?name ?body]]]
         [(parse-long ?number) ?page]
         [(clojure.string/split ?body ?level-start 2) [?intro]]
         [(?clean ?intro) ?description]
         [(q ?levels-query ?body ?levels-pattern ?clean) ?pairs]
         [(into (sorted-map) ?pairs) ?levels]
         [(hash-map :technique/name ?name :technique/discipline ?discipline
                    :technique/description ?description :technique/levels ?levels
                    :section/page ?page) ?entry]]
       db discipline-pattern #"(?m)^Level-0:" level-query level-pattern prose))

(defn techniques
  "Optional techniques by discipline, printed page and required level."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?section ?odd-header ?pages ?technique ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?section ?text) [_ ?chapter]]
         ;; Recto and verso pages reverse the running head.
         [(clojure.string/replace ?chapter ?odd-header "$2• $1") ?normalized]
         [(re-seq ?pages ?normalized) [[_ ?number ?discipline ?body]]]
         [(parse-long ?number) ?page]
         [(re-seq ?technique ?body) [[_ ?name ?digits ?raw]]]
         [(parse-long ?digits) ?level]
         [(?clean ?raw) ?description]
         [(hash-map :technique/name ?name :technique/discipline ?discipline
                    :technique/level ?level :technique/description ?description
                    :section/page ?page) ?entry]]
       db #"(?ms)^(32• Biopsionics\n.*?)^SYSTEMS$"
       #"(?m)^(\w+) •(\d+)\h*$"
       #"(?ms)^(\d+)• (\w+)\n(.*?)(?=^\d+•|\z)"
       #"(?ms)^([^\n]+) Level-([1-4])\h*\n(.*?)(?=^(?:[^\n]+ Level-[1-4]\h*|Biopsionics and Hospitals|Bot Scrapping|Telepathic Control)$|\z)"
       prose))

(defn torching-table
  "One result for every face, including the two printed ranges."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [31 31] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?table ?row
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?table ?text) [_ ?die ?rows]]
         [(re-seq ?row ?rows) [[_ ?range ?result]]]
         [(com.shc.stars-without-numbers.chapters/attribute-score-range ?range) [?roll ...]]
         [(hash-map :table/die ?die :table/roll ?roll :table/result ?result) ?entry]]
       db #"(?m)^(d\d+) Torching Result\n((?:\d[^\n]+\n)+)" #"(?m)^([\d-]+) (.+)$"))

;;; Prose in reading order. Sidebar positions refer to printed pages.

(def ^:private section-query
  '[:find (distinct ?section) .
    :in $ [[?page ?index ?pattern]] ?format
    :where
    [_ :PDFTextStripper/getText ?text]
    [(re-find ?pattern ?text) [_ ?title ?raw]]
    [(?format ?raw) ?paragraphs]
    [(hash-map :section/page ?page :section/index ?index :section/title ?title
               :section/paragraphs ?paragraphs) ?section]])

(defn character-creation-rules
  "Explanations, examples and sidebars, excluding the separate game tables."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [3 27] :query/kind :rules}
  [db]
  (d/q section-query db
       [[3 0 #"(?ms)^(Rolling a Character)\n(.*?)^CHARACTER CREATION$"]
        [3 1 #"(?ms)^(CHARACTER CREATION)\n(.*?)^What Players Need To Know$"]
        [3 2 #"(?ms)^(What Players Need To Know)\n(.*?)^4•"]
        [4 0 #"(?ms)^(A Summary of Character Creation)\n(.*?)^1\.\t"]
        [6 0 #"(?ms)^(Rolling a PC’s Attributes)\n(.*?)^6•"]
        [6 1 #"(?ms)^(Attributes)\n(The first step.*?)^Attribute Score Modifier"]
        [7 0 #"(?ms)^(Skills)\n(Your hero’s learned.*?)^Skill Checks$"]
        [7 1 #"(?ms)^(Skill Checks)\n(.*?)^8•"]
        [8 0 #"(?ms)^(The Skill List)\n(.*?)^Administer:"]
        [8 1 #"(?ms)^(Psychic Skills)\n(.*?)^Biopsionics:"]
        [9 0 #"(?ms)^(Choosing a Background)\n(.*?)^Training Skills and Attributes$"]
        [9 1 #"(?ms)^(Training Skills and Attributes)\n(.*?)^d20 Background$"]
        [10 0 #"(?ms)^(Building a Background for a PC)\n(.*?)^10•"]
        [16 0 #"(?ms)^(Character Classes)\n(.*?)^Character Classes •17"]
        [19 0 #"(?ms)^(Choosing A Class and Focus)\n(.*?)^Foci •19"]
        [19 1 #"(?ms)^(Choosing a Focus)\n(.*?)^Origin Foci$"]
        [19 2 #"(?ms)^(Origin Foci)\n(.*?)^20•"]
        [24 0 #"(?ms)^(PCs and Languages)\n(.*?)^24•"]
        [24 1 #"(?ms)^(Final Touches)\n(.*?)^Final Touches •25"]
        [25 0 #"(?ms)^(Equipment Packages)\n(.*?)^Gunslinger$"]
        ;; The right column precedes the left on both quick creation pages.
        [26 0 #"(?ms)^26• (Quick Character Creation)\n(.*?)^d8 Class and Style"]
        [27 0 #"(?ms)^(Quick Character Creation) •27\h*\n(.*?)^d20 Bonus Skill"]]
       (fn [s]
         (cond
           (str/includes? s "\nQuick Character Creation\n")
           (let [[right left] (str/split s #"\nQuick Character Creation\n")]
             (into (paragraphs left) (paragraphs right)))

           (str/includes? s "\nClass 1 2 3 4 5 6\n")
           (let [[right left] (str/split s #"(?ms)^Class 1 2 3 4 5 6\n.*?(?=^Now roll 1d6)")]
             (into (paragraphs left) (paragraphs right)))

           :else (paragraphs s)))))

(defn psionics-rules
  "Psionics rules and sidebars, including the continuation after the torching table."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [29 43] :query/kind :rules}
  [db]
  (d/q section-query db
       [[29 0 #"(?ms)^(PSIONICS)\n(.*?)^Psychic Characters and Training$"]
        [29 1 #"(?ms)^(Psychic Characters and Training)\n(.*?)^Psionic Skills$"]
        [30 0 #"(?ms)^(Psionic Skills)\n(.*?)^Psionic Powers and Techniques$"]
        [30 1 #"(?ms)^(Psionic Powers and Techniques)\n(.*?)^Psionics •31"]
        [31 0 #"(?ms)^(Effort and Psychic Abilities)\n(.*?)^Torching$"]
        [31 1 #"(?ms)^(Torching)\n(.*?)^Attitudes Toward Psychics$"]
        [31 2 #"(?ms)^(Attitudes Toward Psychics)\n(.*?)^32•"]
        [32 0 #"(?ms)^(System Strain)\n(Many curative.*?)^Core Technique-"]
        [33 0 #"(?ms)^(Biopsionics and Hospitals)\n(.*?)^Biopsionics •33"]
        [36 0 #"(?ms)^(Bending the Future)\n(.*?)^Core Technique-"]
        [39 0 #"(?ms)^(Bot Scrapping)\n(.*?)^Telekinesis •39"]
        [40 0 #"(?ms)^(Using and Detecting Telepathy)\n(.*?)^Core Technique-"]
        [41 0 #"(?ms)^(Telepathic Control)\n(.*?)^Telepathy •41"]]
       #(paragraphs (str/replace % #"(?m)^(?:30• Psionics\n|d6 Torching Result\n(?:\d.+\n)+)" ""))))

;;; Shared page and table queries. The PDF stores the text of the entire book in one
;;; string. Most pages begin with a running head. On a few, the sidebar
;;; is drawn before that head. Use the sidebar as the boundary in those cases.

(def ^:private sidebar-head
  #"(?m)^(?:(?:46|72|74|76|116)• .+|[^\n•]+ •(?:51|53|103|107|113|119|195|221)\h*)\n")

(def ^:private page-boundary
  #"(?m)(?=^(?:\d+• |[^\n•]{1,60} •\d+\h*|Poison and Peril$|Examples of Murder$|Desperate Measures$|System Quick Reference Sheet$|Foreign Protocols$|Building New Tech$|Local Brands$|Ground Weapons vs\. Ships$|Building a Ship$|Sneaking In$|Running a Crisis$|The Thunder of the Guns$|Psychics and Special Traits$|Eliminating Force Assets$))")

(def ^:private running-head
  #"(?m)^(?:\d+• .+|[^\n•]{1,60} •\d+.*)\n")

(defn- chapter-rules [db scope start headings]
  ;; Keep continuations with the page on which they appear. Where there's
  ;; no new heading, use the running head as the page's title.
  (let [heading (re-pattern (str "(?m)(?=^(?:" headings ")$)"))]
    (d/q '[:find (distinct ?section) .
          :in $ ?scope ?first-page ?duplicate ?boundary ?header ?heading ?format
          :where
          [_ :PDFTextStripper/getText ?text]
          [(re-find ?scope ?text) [_ ?chapter]]
          [(clojure.string/replace ?chapter ?duplicate "") ?without-duplicates]
          [(clojure.string/split ?without-duplicates ?boundary) ?parts]
          [(count ?parts) ?page-count]
          [(range ?page-count) [?i ...]]
          [(+ ?first-page ?i) ?page]
          [(nth ?parts ?i) ?raw]
          [(clojure.string/replace ?raw ?header "") ?body]
          [(clojure.string/split ?body ?heading) ?sections]
          [(count ?sections) ?size]
          [(range ?size) [?index ...]]
          [(nth ?sections ?index) ?block]
          [(?format ?block ?raw) [?title ?paragraphs]]
          [(seq ?paragraphs)]
          [(hash-map :section/page ?page :section/index ?index
                     :section/title ?title :section/paragraphs ?paragraphs) ?section]]
         db scope start sidebar-head page-boundary running-head heading
         (fn [block raw]
           (if (re-find heading block)
             (let [[title body] (str/split block #"\n" 2)]
               [title (if (str/blank? body) [] (paragraphs body))])
             [(-> (first (str/split-lines raw))
                  (str/replace #"^\d+• | •\d+.*$" ""))
              (paragraphs block)])))))

;;; Stat tables. A capture corresponds to one printed column. Convert
;;; whole numbers only, keeping dice, alternatives, footnotes and units.

(defn- cell-value [s]
  (if (re-matches #"[+-]?\d{1,3}(?:,\d{3})+" s)
    (parse-long (str/replace s "," ""))
    (or (parse-long s) s)))

(defn- stat-table [db header row columns]
  (d/q '[:find (distinct ?entry) .
         :in $ ?header ?row ?columns ?value
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?header ?text) [_ ?body]]
         [(re-seq ?row ?body) [?match ...]]
         [(rest ?match) ?cells]
         [(mapv ?value ?cells) ?values]
         [(zipmap ?columns ?values) ?entry]]
       db (re-pattern (str "(?ms)^" (java.util.regex.Pattern/quote header)
                           "\\n(.*?)(?=^\\d+• |^[^\\n•]{1,60} •\\d+|\\z)"))
       row columns cell-value))

;;; Tables with a printed die and a result for each face or range.

(defn- roll-table [db tables]
  (d/q '[:find (distinct ?entry) .
         :in $ ?tables ?row ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-seq ?tables ?text) [[_ ?die ?title ?body]]]
         [(re-seq ?row ?body) [[_ ?range ?raw]]]
         [(com.shc.stars-without-numbers.chapters/attribute-score-range ?range) [?roll ...]]
         [(?clean ?raw) ?result]
         [(hash-map :table/name ?title :table/die ?die
                    :table/roll ?roll :table/result ?result) ?entry]]
       db tables #"(?ms)^(\d+(?:-\d+)?) (.*?)(?=^\d+(?:-\d+)? |\z)" prose))

;; Each independent column has its own result for the same die. Derive
;; the column names from the header cells, before the first printed 1.
(defn- column-rolls [db page table-ns headings]
  (d/q '[:find (distinct ?entry) .
         :in $ ?runs ?page-number ?namespace ?headings ?end? ?skip-label? ?before-first? ?slug ?decode
         :where
         [(q ?runs $ ?page-number) ?pairs]
         [(into (sorted-map) ?pairs) ?ordered]
         [(vals ?ordered) ?strings]
         [(partition-by ?end? ?strings) [?group ...]]
         [(drop-while ?skip-label? ?group) ?table]
         [(second ?table) ?label0]
         [(contains? ?headings ?label0)]
         [(take-while ?before-first? ?table) ?head]
         [(count ?head) ?width]
         [(first ?head) ?die]
         [(rest ?head) ?labels]
         [(drop ?width ?table) ?data]
         [(partition ?width ?data) [?row ...]]
         [(first ?row) ?face]
         [(parse-long ?face) ?roll]
         [(rest ?row) ?cells]
         [(zipmap ?labels ?cells) [[?label ?cell]]]
         [(?slug ?label) ?field]
         [(keyword ?namespace ?field) ?key]
         [(?decode ?cell) ?result]
         [(hash-map :table/die ?die :table/roll ?roll :table/name ?key
                    :table/result ?result) ?entry]]
       db page-runs page table-ns headings keyword? #(= "Behavioral Traits" %) #(not= "1" %) normalize-label
       #(str/escape % {\™ "’" \ﬁ "“" \ﬂ "”" \– "…"})))

(defn- linked-rolls [db page]
  ;; The first d8 determines which two independent d10 columns to roll on.
  ;; One row group contains a face and label, then five pairs of ranges.
  (d/q '[:find (distinct ?entry) .
         :in $ ?runs ?number ?end? ?decode
         :where
         [(q ?runs $ ?number) ?pairs]
         [(into (sorted-map) ?pairs) ?ordered]
         [(vals ?ordered) ?strings]
         [(partition-by ?end? ?strings) [?group ...]]
         [(first ?group) ?die]
         [(= "d8" ?die)]
         [(take 6 ?group) [_ ?title ?left-die ?left ?right-die ?right]]
         [(drop 6 ?group) ?data]
         [(partition 22 ?data) [?block ...]]
         [(first ?block) ?face]
         [(parse-long ?face) ?roll]
         [(second ?block) ?label]
         [(?decode ?label) ?result]
         [(?decode ?title) ?name]
         [(drop 2 ?block) ?cells]
         [(partition 4 ?cells) ?rows]
         [(q [:find (distinct ?child) .
              :in [[?a ?b ?c ?d]] ?die1 ?key1 ?die2 ?key2 ?format
              :where
              [(vector ?die1 ?key1 ?a ?b) ?first]
              [(vector ?die2 ?key2 ?c ?d) ?second]
              [(vector ?first ?second) [[?d10 ?header ?range ?value]]]
              [(clojure.string/replace ?range "9-0" "9-10") ?span]
              [(com.shc.stars-without-numbers.chapters/attribute-score-range ?span) [?i ...]]
              [(?format ?value) ?outcome]
              [(?format ?header) ?column]
              [(hash-map :table/name ?column :table/die ?d10 :table/roll ?i
                         :table/result ?outcome) ?child]]
             ?rows ?left-die ?left ?right-die ?right ?decode) ?children]
         [(hash-map :table/name ?name :table/die ?die :table/roll ?roll
                    :table/result ?result :table/rolls ?children) ?entry]]
       db page-runs page keyword? #(str/escape % {\™ "’" \ﬁ "“" \ﬂ "”" \– "…"})))

;;; Into the Waiting Night

(defn into-the-waiting-night-rules
  {:query/book :stars-without-number :query/chapter :into-the-waiting-night
   :query/pages [1 1] :query/kind :rules}
  [db]
  (chapter-rules db #"(?ms)^(A Word to Newbies\n.*?)^Rolling a Character$" 1
                 "A Word to Newbies|INTO THE WAITING NIGHT"))

;;; Systems

(defn systems-rules
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [45 59] :query/kind :rules}
  [db]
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

(defn skill-check-difficulties
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [47 47] :query/kind :table}
  [db]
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
       #"(?ms)^(\d+\+?) (.*?)(?=^\d+\+? |\z)" prose cell-value))

(defn hit-roll-modifiers
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [49 49] :query/kind :table}
  [db]
  (stat-table db "Circumstance Mod"
              #"(?m)^(.+) ([+-]\d+)\h*$"
              [:hit-roll/circumstance :hit-roll/modifier]))

(defn hacking-actions
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [55 55] :query/kind :table}
  [db]
  (stat-table db "Common Hacking Actions Difficulty"
              #"(?m)^(.+) (\d+)\h*$"
              [:hacking/action :hacking/difficulty]))

(defn hacking-modifiers
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [55 55] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?table ?row
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-seq ?table ?text) [[_ ?title ?body]]]
         [(re-seq ?row ?body) [[_ ?description ?number]]]
         [(parse-long ?number) ?modifier]
         [(hash-map :table/name ?title :hacking/description ?description
                    :hacking/modifier ?modifier) ?entry]]
       db #"(?m)^(Hacking Circumstances|Types of Systems) Modifier\n((?:.+ [+-]\d+\n)+)"
       #"(?m)^(.+) ([+-]\d+)$"))

(defn experience-table
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [56 56] :query/kind :table}
  [db]
  (stat-table db "Character Level Total Experience Required"
              #"(?m)^(\d+\+?) (.+)\h*$"
              [:character/level :character/total-experience-required]))

(defn skill-point-costs
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [57 57] :query/kind :table}
  [db]
  (stat-table db "New Skill\nLevel\nSkill Point\nCost\nMinimum\nCharacter Level"
              #"(?m)^(\d+) (\d+) (\d+)\h*$"
              [:skill/level :skill/point-cost :skill/minimum-character-level]))

(defn attribute-boost-costs
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [57 57] :query/kind :table}
  [db]
  (stat-table db "Attribute\nBoost\nSkill Point\nCost\nMinimum\nCharacter Level"
              #"(?m)^(\w+) (\d+) (\d+)\h*$"
              [:attribute/boost :attribute/skill-point-cost :attribute/minimum-character-level]))

;;; Equipment and Vehicles

(defn equipment-and-vehicles-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [61 91] :query/kind :rules}
  [db]
  (chapter-rules db #"(?ms)^(EQUIPMENT AND VEHICLES\n.*?)^STARSHIPS$" 61
                 (str "EQUIPMENT AND VEHICLES|Encumbrance|Credits and Money|Equipment Legality|"
                      "Forbidden Science|Technology Levels|Armor|Types of Armor|"
                      "Common Armor Varieties|Ranged Weapons|Burst Mode|Projectile Weaponry|"
                      "Energy Weaponry|Melee Weapons|Types of Common Weapons|Other Melee Weapons|"
                      "Shock|Heavy Weapons|General Equipment|Ammo and Power|"
                      "Communications|Foreign Protocols|Computing Gear|Pharmaceuticals|"
                      "Building New Tech|Tools and Medical Gear|Field Equipment|Local Brands|"
                      "Lifestyles, Employees, and Services|Vehicles|Vehicle Statistics and Combat|Vehicle Weaponry|"
                      "Types of Vehicles|Drones|Piloting a Drone|Drone Combat|"
                      "Drone Types and Statistics|Drone Fittings and Repair|Cyberware|Artifacts|"
                      "Artifact Armor|Artifact Weaponry|Artifact Equipment|Modding and Building Equipment|"
                      "Installing Mods|Mods and Maintenance|Building Conventional Gear|Sample Mods")))

(defn armor-items
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [65 65] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?header ?category ?row ?value
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?header ?text) [_ ?table]]
         [(re-seq ?category ?table) [[_ ?type ?body]]]
         [(re-seq ?row ?body) [[_ ?name ?armor ?price ?weight ?tech]]]
         [(?value ?armor) ?ac]
         [(?value ?price) ?cost]
         [(parse-long ?weight) ?enc]
         [(parse-long ?tech) ?tl]
         [(hash-map :armor/name ?name :armor/category ?type :armor/ac ?ac
                    :armor/cost ?cost :armor/enc ?enc :armor/tl ?tl) ?entry]]
       db #"(?ms)^Armor Type Armor Class Cost Enc. Tech Level\n(.*?)^66•"
       #"(?ms)^(\w+ Armor)\n(.*?)(?=^\w+ Armor$|\z)"
       #"(?m)^(.+?) (\d+(?:/\+1 bonus)?) ([\d,]+) (\d+) (\d+)$" cell-value))

(defn ranged-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [67 67] :query/kind :table}
  [db]
  (stat-table db "Ranged Weapon Dmg. Range Cost Magazine Attr. Enc TL"
              #"(?m)^(.+?) (\dd\S+) ([\d,]+/[\d,]+) ([\d,]+) (\S+) (\w+) (\d+) (\d+)\h*$"
              [:weapon/name :weapon/damage :weapon/range :weapon/cost :weapon/magazine :weapon/attribute :weapon/enc :weapon/tl]))

(defn melee-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [68 68] :query/kind :table}
  [db]
  (stat-table db "Weapon Damage Shock Attribute Cost Enc. TL"
              #"(?m)^(.+?) (\dd\S+) (.+) (Str(?:/Dex)?) (\S+) (\S+) (\S+)\h*$"
              [:weapon/name :weapon/damage :weapon/shock :weapon/attribute :weapon/cost :weapon/enc :weapon/tl]))

(defn heavy-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [69 69] :query/kind :table}
  [db]
  (stat-table db "Heavy Weapon Dmg. Range Cost Mag Enc. Attr. TL"
              #"(?m)^(.+?) (\dd\S+) ([\d,]+/[\d,]+) ([\d,]+) (\S+) (\S+) (\S+) (\d+)\h*$"
              [:weapon/name :weapon/damage :weapon/range :weapon/cost :weapon/magazine :weapon/enc :weapon/attribute :weapon/tl]))

(defn general-equipment
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [70 70] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?scope ?tables ?row ?value
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?scope ?text) [_ ?page]]
         [(re-seq ?tables ?page) [[_ ?category ?body]]]
         [(re-seq ?row ?body) [[_ ?name ?price ?weight ?tech]]]
         [(?value ?price) ?cost]
         [(?value ?weight) ?enc]
         [(?value ?tech) ?tl]
         [(hash-map :equipment/category ?category :equipment/name ?name
                    :equipment/cost ?cost :equipment/enc ?enc :equipment/tl ?tl) ?entry]]
       db #"(?ms)^70• General Equipment(.*?)^General Equipment •71"
       #"(?m)^([A-Za-z ]+) Cost(?:/Dose)? Enc\. TL\n((?:.+ [\d/]+\n)+)"
       #"(?m)^(.+) (\S+) (\S+) (\S+)$" cell-value))

(defn lifestyle-costs
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table}
  [db]
  (stat-table db "Lifestyle Cost/day" #"(?m)^(\w+) ([\d,]+)$"
              [:lifestyle/name :lifestyle/cost-per-day]))

(defn employee-wages
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table}
  [db]
  (stat-table db "Employee Wage/day" #"(?m)^([\w ]+) (\d+/\d+/\d+|Special)$"
              [:employee/name :employee/wage-per-day]))

(defn service-costs
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table}
  [db]
  (stat-table db "Service Cost" #"(?m)^(.+) ([\d,]+(?:/\w+)?)$"
              [:service/name :service/cost]))

(defn vehicles
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [78 78] :query/kind :table}
  [db]
  (stat-table db "Vehicle Cost Speed Armor HP Crew Tonnage TL"
              #"(?m)^(.+) ([\d,]+) (\d+) (\S+) (\d+) (\d+) (\d+) (\d+)\h*$"
              [:vehicle/name :vehicle/cost :vehicle/speed :vehicle/armor :vehicle/hp :vehicle/crew :vehicle/tonnage :vehicle/tl]))

(defn drones
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [80 80] :query/kind :table}
  [db]
  (stat-table db "Drone Model Cost Fittings AC Enc HP Range TL"
              #"(?m)^(.+) ([\d,]+) (\d+) (\d+) (\d+) (\d+) (\d+ k?m) (\d+)\h*$"
              [:drone/model :drone/cost :drone/fittings :drone/ac :drone/enc :drone/hp :drone/range :drone/tl]))

(defn drone-fittings
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [81 81] :query/kind :table}
  [db]
  (stat-table db "Drone Fittings Cost TL"
              #"(?m)^(.+) ([\d,]+) (\d+)\h*$"
              [:drone-fitting/name :drone-fitting/cost :drone-fitting/tl]))

(defn cyberware
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [83 83] :query/kind :table}
  [db]
  (stat-table db "Cyberware Cost Strain TL"
              #"(?m)^(.+?) ([\d,]+) (\S+) (\d+) (.+)\h*$"
              [:cyberware/name :cyberware/cost :cyberware/strain :cyberware/tl :cyberware/effect]))

;;; Starships

(defn starships-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [93 119] :query/kind :rules}
  [db]
  (chapter-rules db #"(?ms)^(STARSHIPS\n.*?)^THE HISTORY OF SPACE$" 93
                 (str "STARSHIPS|Acquiring Starships|Navies and Piracy|Starship Hulls|"
                      "Building a Starship|Hull Types|Starship Fittings|Starship Defenses|"
                      "Starship Weaponry|Weapon Qualities|Weapon Descriptions|Ground Weapons vs[.] Ships|"
                      "Example Starships|Building a Ship|Modifying and Tuning Starships|Mods and Maintenance|"
                      "Installing Mods|Redesigning Ships|Example Starship Mods|Space Travel|"
                      "Making Spike Drills|Intra-System Travel|Sensors and Detection|Hiding and Seeking|"
                      "Pursuit and Escape|Sneaking In|Scanning Planets and Ships|Maintenance and Repair|"
                      "Spares, Repairs and Refueling|Six-Month Maintenance|Repairing Hulls and Systems|Space Combat|"
                      "The Combat Round|Ship Departments|Actions and Command Points|Attacks and Damage|"
                      "Running a Crisis|Ship Crises|Handling Crises|Ship Combat Actions|"
                      "Bridge Actions|Captain Actions|Comms Actions|Engineering Actions|"
                      "Gunnery Actions|General Actions|Dealing With a Crisis|Crises|"
                      "The Thunder of the Guns")))

(defn hulls
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [95 95] :query/kind :table}
  [db]
  (stat-table db "Hull Type Cost Speed Armor HP Crew AC Power Mass Hard. Class"
              #"(?m)^(.+) ([\d.]+[km]) (\S+) (\d+) (\d+) ([\d,/]+) (\d+) (\d+) (\d+) (\d+) (\w+)\h*$"
              [:hull/type :hull/cost :hull/speed :hull/armor :hull/hp :hull/crew :hull/ac :hull/power :hull/mass :hull/hardpoints :hull/class]))

(defn ship-fittings
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [97 97] :query/kind :table}
  [db]
  (stat-table db "Ship Fitting Cost Power Mass Class Effect"
              #"(?m)^(.+?) ([\d.*km/]+|No cost|Special) (\S+) (\S+) (Fighter|Frigate|Cruiser|Capital) +(.+)\h*$"
              [:ship-fitting/name :ship-fitting/cost :ship-fitting/power :ship-fitting/mass :ship-fitting/class :ship-fitting/effect]))

(defn ship-defenses
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [101 101] :query/kind :table}
  [db]
  (stat-table db "Ship Defense Cost Power Mass Class Effect"
              #"(?m)^(.+?) ([\d.*km/]+|No cost|Special) (\S+) (\S+) (Fighter|Frigate|Cruiser|Capital) +(.+)\h*$"
              [:ship-defense/name :ship-defense/cost :ship-defense/power :ship-defense/mass :ship-defense/class :ship-defense/effect]))

(defn ship-weapons
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [103 103] :query/kind :table}
  [db]
  (stat-table db "Ship Weapon Cost Dmg Power Mass Hard. Class TL Qualities"
              #"(?m)^(.+?) (\S+) (\S+) (\d+) (\d+) (\d+) (\w+) (\d+) (.+)\h*$"
              [:ship-weapon/name :ship-weapon/cost :ship-weapon/damage :ship-weapon/power :ship-weapon/mass :ship-weapon/hardpoints :ship-weapon/class :ship-weapon/tl :ship-weapon/qualities]))

(defn example-starships
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [104 107] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?ship ?columns ?value ?scope ?header ?details ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?scope ?text) [_ ?pages]]
         [(clojure.string/replace ?pages ?header "") ?body]
         [(re-seq ?ship ?body) [?match ...]]
         [(rest ?match) ?cells]
         [(butlast ?cells) ?numbers]
         [(mapv ?value ?numbers) ?stats]
         [(zipmap ?columns ?stats) ?ship-map]
         [(last ?cells) ?raw]
         [(re-find ?details ?raw) [_ ?weapons ?defenses ?fittings ?cost ?intro]]
         [(?clean ?intro) ?description]
         [(?clean ?cost) ?price]
         [(clojure.string/split-lines ?weapons) ?arms]
         [(clojure.string/split-lines ?defenses) ?armor]
         [(clojure.string/split-lines ?fittings) ?gear]
         [(assoc ?ship-map :ship/weapons ?arms :ship/defenses ?armor
                           :ship/fittings ?gear :ship/cost ?price :ship/description ?description) ?entry]]
       db #"(?ms)^([^\n]+)\nHP: (\d+) Power: (\d+)/(\d+) free\nAC: (\d+) Mass: (\d+)/(\d+) free\nArmor: (\d+) Crew: ([\d,/]+)\nSpeed: (\d+) Hull Class: (\w+)\nCrew Skill: ([+-]\d+) NPC CP: (\d+)\n(.*?)(?=^[^\n]+\nHP:|^Building a Ship$|\z)"
       [:ship/name :ship/hp :ship/power :ship/free-power :ship/ac :ship/mass :ship/free-mass
        :ship/armor :ship/crew :ship/speed :ship/hull-class :ship/crew-skill :ship/npc-cp]
       cell-value #"(?ms)^104• Example Starships\n(.*?)^108•" running-head
       #"(?ms)^Weapons:\s*(.*?)\nDefenses:\s*(.*?)\nFittings:\s*(.*?)\nCost:\s*(.*?yearly crew cost[^\n]*)\n(.*)" prose))

(defn spike-drill-modifiers
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [111 111] :query/kind :table}
  [db]
  (stat-table db "Spike Drills"
              #"(?m)^(.+) ([+-]?\d+)\h*$"
              [:spike-drill/circumstance :spike-drill/modifier]))

(defn spike-drill-mishaps
  "Page 111 prints both 13–16 and 16–17. A roll of 16 has two outcomes."
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [111 111] :query/kind :table}
  [db]
  (roll-table db #"(?ms)^(3d6) (Spike Drill Mishap)\n(.*?)^112•"))

(defn ship-crises
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [118 118] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?table ?row
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?table ?text) [_ ?die ?body]]
         [(re-seq ?row ?body) [[_ ?face ?name ?type]]]
         [(parse-long ?face) ?roll]
         [(hash-map :table/die ?die :table/roll ?roll
                    :ship-crisis/name ?name :ship-crisis/type ?type) ?entry]]
       db #"(?m)^(d10) Ship Crisis Type\n((?:\d.+\n)+)" #"(?m)^(\d+) (.+) (\w+)$"))

;;; The History of Space

(defn the-history-of-space-rules
  {:query/book :stars-without-number :query/chapter :the-history-of-space
   :query/pages [121 127] :query/kind :rules}
  [db]
  (chapter-rules db #"(?ms)^(THE HISTORY OF SPACE\n.*?)^SECTOR CREATION$" 121
                 (str "THE HISTORY OF SPACE|In the Beginning|The First Wave of Colonization|Retrenchment and the Mandate|"
                      "MES and the Psionic Authority|First Contacts|Pretech, Psitech, and the Gates|The Second Wave|"
                      "The Scream and the Silence|The Silence Ends|A Timeline of the Future")))

(defn timeline
  {:query/book :stars-without-number :query/chapter :the-history-of-space
   :query/pages [126 127] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?scope ?header ?event ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?scope ?text) [_ ?pages]]
         [(clojure.string/replace ?pages ?header "") ?body]
         [(re-seq ?event ?body) [[_ ?digits ?raw]]]
         [(parse-long ?digits) ?year]
         [(?clean ?raw) ?description]
         [(hash-map :event/year ?year :event/description ?description) ?entry]]
       db #"(?ms)^A Timeline of the Future\n(.*?)^SECTOR CREATION$" running-head
       #"(?ms)^(\d{4}): (.*?)(?=^\d{4}: |\z)" prose))

;;; Sector Creation

(defn sector-creation-rules
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [129 171] :query/kind :rules}
  [db]
  (chapter-rules db #"(?ms)^(SECTOR CREATION\n.*?)^ADVENTURE CREATION$" 129
                 (str "SECTOR CREATION|The Nature of Sectors|Sectors In Your Game|Creating a Stellar Sector|"
                      "Place the Stars|Lay Down the Primary Worlds|Mark Polities and Trade Routes|Build Out the Important Worlds|"
                      "Choose Factions and Relations|Assigning World Tags|Atmosphere|Types of Atmospheres|"
                      "Temperature|Types of Climates|Climate and Adventure|Biosphere|"
                      "Types of Biosphere|Population|Population Sizes|Population Growth|"
                      "Tech Level|Planetary Tech Levels|Additional System Points of Interest|Adding Other Worlds|"
                      "Other Points of Interest")))

(defn world-tag-index
  "Read down the four d100 columns. Area 51 contains a number and 00 means 100."
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [132 132] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?table ?row
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?table ?text) [_ ?die ?rows]]
         [(re-seq ?row ?rows) [?line ...]]
         [(rest ?line) ?cells]
         [(partition 2 ?cells) [[?number ?name]]]
         [(parse-long ?number) ?face]
         [(get {0 100} ?face ?face) ?roll]
         [(hash-map :table/die ?die :table/roll ?roll :world-tag/name ?name) ?entry]]
       db #"(?ms)^(d100) Tag d100 Tag d100 Tag d100 Tag\n(.*?)^Assigning World Tags"
       #"(?m)^(\d+) (.+?) (2[6-9]|[34]\d|50) (.+?) (5[1-9]|6\d|7[0-5]) (.+?) (\d+) (.+)$"))

(defn world-tags
  "Join the tag headings to the percentile index, preserving all five prompt fields."
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [132 159] :query/kind :entities}
  [db]
  (let [index (world-tag-index db)
        titles (str/join "|" (map #(java.util.regex.Pattern/quote (:world-tag/name %)) index))]
    (d/q '[:find (distinct ?entry) .
           :in $ [?tag ...] ?scope ?headers ?pattern ?clean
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
           [(assoc ?tag :world-tag/description ?description
                        :world-tag/enemies ?enemies :world-tag/friends ?friends
                        :world-tag/complications ?complications :world-tag/things ?things
                        :world-tag/places ?places) ?entry]]
         db index #"(?ms)^World Tags •133\h*\n(.*?)^160•" running-head
         (re-pattern (str "(?ms)^(" titles ")\\h*\\n(.*?)^E (.*?)^F (.*?)^C (.*?)^T (.*?)^P (.*?)(?=^(?:" titles ")\\h*$|\\z)"))
         prose)))

(defn world-generation-tables
  "Atmosphere, temperature, biosphere, population and tech level."
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [160 168] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?table ?row
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-seq ?table ?text) [[_ ?title ?die ?rows]]]
         [(re-seq ?row ?rows) [[_ ?range ?result]]]
         [(com.shc.stars-without-numbers.chapters/attribute-score-range ?range) [?roll ...]]
         [(hash-map :table/name ?title :table/die ?die :table/roll ?roll
                    :table/result ?result) ?entry]]
       db #"(?ms)^16[02468]• ([^\n]+)\n.*?^(2d6) Type\n((?:\d[^\n]*\n)+)"
       #"(?m)^([\d-]+) (.+)$"))

(defn other-world-tables
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [170 170] :query/kind :table}
  [db]
  (column-rolls db 170 "world" #{"Origin of the World"}))

(defn system-points-of-interest
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [171 171] :query/kind :table}
  [db]
  (linked-rolls db 171))

;;; Adventure Creation

(defn adventure-creation-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [173 191] :query/kind :rules}
  [db]
  (chapter-rules db #"(?ms)^(ADVENTURE CREATION\n.*?)^XENOBESTIARY$" 173
                 (str "ADVENTURE CREATION|Identify Your Needs|Choose Ingredients|Assemble the Outline|"
                      "Fleshing It Out|Polish It Up|Creating Filler Adventures|Adventure Rewards|"
                      "Rewarding Credits|Rewarding Ships and Major Items|Rewarding Experience Points|Creating Problems|"
                      "Creating People|Creating Places|Adventure Seeds|An Example of Adventure Creation")))

(defn adventure-rewards
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [178 178] :query/kind :table}
  [db]
  (stat-table db "Reward Type Amount" #"(?m)^(.+?) ([\d,]+(?: million| / day)?)$"
              [:reward/type :reward/amount]))

(defn problem-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [180 180] :query/kind :table}
  [db]
  (column-rolls db 180 "problem" #{"The Restraint"}))

(defn conflict-table
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [181 181] :query/kind :table}
  [db]
  (linked-rolls db 181))

(defn people-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [182 183] :query/kind :table}
  [db]
  (into (column-rolls db 182 "person" #{"Initial Manner"})
        (column-rolls db 183 "person" #{"Their Motivation" "Their Power"})))

(defn place-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [184 184] :query/kind :table}
  [db]
  (column-rolls db 184 "place" #{"Reward"}))

(defn hazard-table
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [185 185] :query/kind :table}
  [db]
  (linked-rolls db 185))

(defn adventure-seeds
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [186 190] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?scope ?header ?row ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?scope ?text) [_ ?pages]]
         [(clojure.string/replace ?pages ?header "") ?body]
         [(re-seq ?row ?body) [[_ ?digits ?raw]]]
         [(parse-long ?digits) ?roll]
         [(?clean ?raw) ?description]
         [(hash-map :table/die "d100" :table/roll ?roll :adventure-seed/description ?description) ?entry]]
       db #"(?ms)^186• Adventure Seeds\n(.*?)^An Example of Adventure Creation •191" running-head
       #"(?ms)^(\d+)\.\t\h*(.*?)(?=^\d+\.\t|\z)" prose))

;;; Xenobestiary

(defn xenobestiary-rules
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [193 209] :query/kind :rules}
  [db]
  (chapter-rules db #"(?ms)^(XENOBESTIARY\n.*?)^FACTIONS$" 193
                 (str "XENOBESTIARY|Handling Potential Combat|The Reaction Roll|Humanity|"
                      "Degrees of Danger|Using the Table|Psychics and Special Traits|Robots and VIs|"
                      "Expert Systems and VIs|Expert System Bots|Virtual Intelligences|Types of Bots|"
                      "Robots In Your Campaign|VI Player Characters|Special VI Rules|Android|"
                      "VI Worker Bot|VI Vehicle Bot|Beasts|Creating Beasts|"
                      "Swarms|Beast Behavior|Importing Creatures|Styling the Beast|"
                      "Aliens|The Use of Aliens in the Game|The Like and the Others|Alien Biology|"
                      "Alien Psychology and Lenses|Alien Social Structure|Alien Technology|Aliens in the Sector|"
                      "Alien Motivation|Alien Player Characters")))

(defn reaction-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [193 193] :query/kind :table}
  [db]
  (roll-table db #"(?m)^(2d6) (Reaction Result)\n((?:\d.+\n)+)"))

(defn npcs
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [195 195] :query/kind :table}
  [db]
  (stat-table db "General NPC Type HD AC Atk. Dmg. Move ML Skills Saves"
              #"(?m)^(.+?) (\d+(?: HP)?) (\d+(?: \(\w+\))?) (\+\d+(?: x \d+)?|N/A) (.+) (\d+m) (\d+) (\+\d+) (\d+\+)\h*$"
              [:npc/name :npc/hd :npc/ac :npc/attack :npc/damage :npc/move :npc/morale :npc/skills :npc/saves]))

(defn expert-system-levels
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [196 196] :query/kind :table}
  [db]
  (stat-table db "Level HD Atk. Skill Save Cost"
              #"(?m)^(\d+) (\S+) (\S+) (\S+) (.+) (\S+)\h*$"
              [:expert-system/level :expert-system/hd :expert-system/attack :expert-system/skill :expert-system/save :expert-system/cost]))

(defn robots
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [197 197] :query/kind :table}
  [db]
  (stat-table db "Robot Type HD AC Atk. Dmg. Move ML Skills Saves Cost"
              #"(?m)^(.+?) (\d+(?: HP)?) (\d+(?: \(\w+\))?) (\+\d+(?: x \d+)?|N/A) (.+) (\d+m) (\d+) (\+\d+) (\d+\+) ([\d,]+)\h*$"
              [:npc/name :npc/hd :npc/ac :npc/attack :npc/damage :npc/move :npc/morale :npc/skills :npc/saves :npc/cost]))

(defn beasts
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [200 200] :query/kind :table}
  [db]
  (stat-table db "Beast Type HD AC Atk. Dmg. Move ML Skills Saves"
              #"(?m)^(.+?) (\d+(?: HP)?) (\d+(?: \(\w+\))?) (\+\d+(?: x \d+)?|N/A) (.+) (\d+m) (\d+) (\+\d+) (\d+\+)\h*$"
              [:npc/name :npc/hd :npc/ac :npc/attack :npc/damage :npc/move :npc/morale :npc/skills :npc/saves]))

(defn creature-tables
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 207] :query/kind :table}
  [db]
  (roll-table db #"(?m)^(d\d+) (Basic Animal Features|Harmful Discharges|Alien Body Traits|Social Structure)\n((?:\d.+\n)+)"))

(defn beast-body-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 201] :query/kind :table}
  [db]
  (column-rolls db 201 "beast" #{"Body Plan" "Predator"}))

(defn poison-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 201] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?table ?row ?wrap
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?table ?text) [_ ?die ?body]]
         [(re-seq ?row ?body) [[_ ?digits ?effect ?onset ?duration]]]
         [(parse-long ?digits) ?roll]
         [(clojure.string/replace ?effect ?wrap " ") ?poison]
         [(hash-map :table/die ?die :table/roll ?roll :poison/effect ?poison
                    :poison/onset ?onset :poison/duration ?duration) ?entry]]
       db #"(?ms)^(d6) Poison Onset Duration\n(.*?)^You can roll"
       #"(?ms)^(\d) (.*?)\s(Instant|1(?:d6)? \w+) (1(?:0|d6)? \w+)$" #"\s+"))

(defn alien-lenses
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [204 206] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?scope ?row ?header ?lens ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?scope ?text) [_ ?die ?rows ?pages]]
         [(clojure.string/replace ?pages ?header "") ?body]
         [(re-seq ?lens ?body) [[_ ?title ?raw]]]
         [(re-seq ?row ?rows) [[_ ?digits ?name]]]
         [(= ?title ?name)]
         [(parse-long ?digits) ?roll]
         [(?clean ?raw) ?description]
         [(hash-map :table/die ?die :table/roll ?roll :lens/name ?name
                    :lens/description ?description) ?entry]]
       db #"(?ms)^(d20) Lens d20 Lens\n((?:\d[^\n]+\n)+)(.*?)^Aliens •207"
       #"(\d+) (\w+)" running-head #"(?ms)^([A-Z]\w+)\n(.*?)(?=^[A-Z]\w+$|\z)" prose))

;;; Factions

(defn factions-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [211 229] :query/kind :rules}
  [db]
  (chapter-rules db #"(?ms)^(FACTIONS\n.*?)^GAME MASTER RESOURCES$" 211
                 (str "FACTIONS|Using Factions in Your Game|Factions, Assets, and Turns|Defining a Faction|"
                      "Faction Assets|The Faction Turn|Acting During A Turn|Faction Actions|"
                      "Handling Special Cases|Buying and Using Assets|Using Faction Assets|Bases of Influence|"
                      "Faction Goals|Raising Faction Stats|Cunning Assets|Force Assets|"
                      "Eliminating Force Assets|Wealth Assets|Faction Tags|Factions In Your Campaign|"
                      "Creating PC Factions|Adventures and Factions|Example Factions|An Example of Faction Play|"
                      "Turn One|Turn Two|Turn Three")))

(defn faction-ratings
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [217 217] :query/kind :table}
  [db]
  (stat-table db "Rating XP Cost Hit Point Value"
              #"(?m)^(\d+) (\S+) (\d+)\h*$"
              [:faction/rating :faction/xp-cost :faction/hit-point-value]))

(defn faction-assets
  "All three asset categories. Keep unpriced and exceptional assets."
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [219 223] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?group ?row ?value
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-seq ?group ?text) [[_ ?category ?level ?body]]]
         [(parse-long ?level) ?rating]
         [(re-seq ?row ?body) [[_ ?name ?health ?price ?tech ?type ?attack ?counter ?note]]]
         [(?value ?health) ?hp]
         [(?value ?price) ?cost]
         [(parse-long ?tech) ?tl]
         [(clojure.string/trim ?note) ?code]
         [(hash-map :asset/category ?category :asset/rating ?rating :asset/name ?name
                    :asset/hp ?hp :asset/cost ?cost :asset/tl ?tl :asset/type ?type
                    :asset/attack ?attack :asset/counter ?counter :asset/note ?code) ?entry]]
       db #"(?m)^(Cunning|Force|Wealth) (\d)\n((?:.+ [\d*-]+ [\d*]+ \d .+\n)+)"
       #"(?m)^(.+?) ([\d*-]+) ([\d*]+) (\d) (Special Forces|Logistics Facility|Special|Facility|Starship|Spaceship|Military Unit|Tactic|Vehicle|Extended Theater) (.+?) (None|Special|\dd\d+(?:[+-]\d)?(?: damage\.?)?(?: \*)?)([ ASP,-]*)$"
       cell-value))

(defn faction-tags
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [224 225] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?scope ?header ?tag ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?scope ?text) [_ ?pages]]
         [(clojure.string/replace ?pages ?header "") ?body]
         [(re-seq ?tag ?body) [[_ ?name ?intro ?raw]]]
         [(?clean ?intro) ?description]
         [(?clean ?raw) ?effect]
         [(hash-map :faction-tag/name ?name :faction-tag/description ?description
                    :faction-tag/effect ?effect) ?entry]]
       db #"(?ms)^Faction Tags\n(.*?)^226•" running-head
       #"(?ms)^([A-Z]\w*(?: [A-Z]\w+)*)\n(.*?)^Effect: (.*?)(?=^[A-Z]\w*(?: [A-Z]\w+)*$|\z)" prose))

(defn example-factions
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [227 227] :query/kind :entities}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?scope ?faction ?clean
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?scope ?text) [_ ?body]]
         [(re-seq ?faction ?body) [[_ ?name ?intro ?a ?b ?c ?hp ?raw ?tags]]]
         [(?clean ?intro) ?description]
         [(?clean ?raw) ?assets]
         [(parse-long ?a) ?force]
         [(parse-long ?b) ?cunning]
         [(parse-long ?c) ?wealth]
         [(parse-long ?hp) ?health]
         [(hash-map :faction/name ?name :faction/description ?description
                    :faction/force ?force :faction/cunning ?cunning :faction/wealth ?wealth
                    :faction/hit-points ?health :faction/assets ?assets :faction/tags ?tags) ?entry]]
       db #"(?ms)^Example Factions\n(.*?)^228•"
       #"(?ms)^([A-Z][A-Za-z ]+)\n(.*?)^Attributes: Force (\d+), Cunning (\d+), Wealth (\d+)\nHit Points: (\d+)\nAssets: (.*?)^Tags: ([^\n]+)" prose))

;;; Game Master Resources

(defn game-master-resources-rules
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [231 247] :query/kind :rules}
  [db]
  (chapter-rules db #"(?ms)^(GAME MASTER RESOURCES\n.*?)^Na\nm\ne\nXP$" 231
                 (str "GAME MASTER RESOURCES|Your Game and Your Group|Common Game Master Complications|Death|"
                      "Skill Checks|Combat|Negotiation and Diplomacy|Searching and Investigation|"
                      "Salvage|Interstellar Trade|Quick Trade Rules|Converting First Edition Stars Without Number|"
                      "Converting Characters|Converting Psionics|Converting Creatures|Converting Ships|"
                      "Converting Equipment|Using Existing Sourcebooks|House Rules and the Game|Name Generators|"
                      "Making Names Memorable|Creating Alien Names|One-Roll NPCs|One-Roll Patrons|"
                      "One-Roll Urban Encounters|One-Roll Wilderness Encounters")))

(defn name-generators
  "Each name row spans four percentiles. Each place spans two."
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [239 243] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?scope ?group ?row
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-find ?scope ?text) [_ ?body]]
         [(re-seq ?group ?body) [[_ ?letters ?rows]]]
         [(clojure.string/replace ?letters "\n" "") ?language]
         [(re-seq ?row ?rows) [[_ ?faces ?male ?female ?surname ?low ?a ?high ?b]]]
         (or-join [?language ?faces ?male ?female ?surname ?low ?a ?high ?b ?entry]
           (and [(com.shc.stars-without-numbers.chapters/attribute-score-range ?faces) [?roll ...]]
                [(hash-map :name/language ?language :table/die "d100" :table/roll ?roll
                           :name/male ?male :name/female ?female :name/surname ?surname) ?entry])
           (and [(hash-map ?low ?a ?high ?b) [[?range ?place]]]
                [(com.shc.stars-without-numbers.chapters/attribute-score-range ?range) [?roll ...]]
                [(hash-map :name/language ?language :table/die "d100" :table/roll ?roll
                           :name/place ?place) ?entry]))]
       db #"(?ms)^Name Generators •239\h*\n(.*?)^244•"
       #"(?m)^((?:[a-zA-Z]\n)+)((?:\d.+\n)+)"
       #"(?m)^([\d-]+) (\S+) (\S+) (\S+) ([\d-]+) (\S+) ([\d-]+) (\S+)$"))

(defn one-roll-tables
  "All six dice per NPC, patron, urban encounter and wilderness encounter."
  {:query/book :stars-without-number :query/chapter :game-master-resources
   :query/pages [244 247] :query/kind :table}
  [db]
  (d/q '[:find (distinct ?entry) .
         :in $ ?pages ?tables ?row
         :where
         [_ :PDFTextStripper/getText ?text]
         [(re-seq ?pages ?text) [[_ ?group ?body]]]
         [(re-seq ?tables ?body) [[_ ?die ?name ?rows]]]
         [(re-seq ?row ?rows) [[_ ?digits ?result]]]
         [(parse-long ?digits) ?roll]
         [(hash-map :table/group ?group :table/name ?name :table/die ?die
                    :table/roll ?roll :table/result ?result) ?entry]]
       db #"(?ms)^(One-Roll [^\n•]+?)\n(.*?)(?=^One-Roll [^\n]+?$|^246•|^Na$)"
       #"(?m)^(d\d+) (.+)\n((?:\d.+\n)+)" #"(?m)^(\d+) (.+)$"))

(comment
  ;; After the initial db/connect import, reuse the connection on reevaluation.
  (def conn (d/get-conn "data/rulebook/db"))

  (map (comp :name meta) (query-vars {}))
  (map (comp :name meta) (query-vars {:query/chapter :psionics}))
  (character-creation-steps (d/db conn))
  (attribute-effects-table (d/db conn))
  (attribute-modifier-table (d/db conn))
  (skill-level-table (d/db conn))
  (skills (d/db conn))
  (psychic-skills (d/db conn))
  (background-table (d/db conn))
  (attribute-growth-rules (d/db conn))
  (background-details (d/db conn))
  (classes (d/db conn))
  (foci (d/db conn))
  (equipment-packages (d/db conn))
  (class-and-style-table (d/db conn))
  (background-skills-table (d/db conn))
  (psychic-skill-table (d/db conn))
  (quick-focus-table (d/db conn))
  (bonus-skill-table (d/db conn))
  (disciplines (d/db conn))
  (core-techniques (d/db conn))
  (techniques (d/db conn))
  (torching-table (d/db conn))
  (character-creation-rules (d/db conn))
  (psionics-rules (d/db conn))
  (let [snapshot (d/db conn)]
    (into {} (for [v (query-vars {:query/chapter :psionics})]
               [(:name (meta v)) (v snapshot)])))

  (d/close conn))

;;; Legacy background queries for the previous section schema.

(def ^:private background-list-key "Character Creation/Choosing a Background")

(def ^:private skill-token-re
  "A background skill entry like \"Talk-0\", \"Any Combat-0\" or the
   compound \"Shoot or Trade-0\"."
  #"[A-Z][A-Za-z]*(?: (?:or )?[A-Z][A-Za-z]*)*-[01]")

(def ^:private swn-skills
  "The game's skill vocabulary (Skills chapter), used to resolve learning
   values that tabula fuses into the neighboring prose mid-word — e.g.
   \"Connectderstanding...\" -> Connect, \"Any Combatperhaps...\" -> Any
   Combat. Constant because the book is constant."
  #{"Administer" "Any Combat" "Any Skill" "Connect" "Exert" "Fix" "Heal"
    "Know" "Lead" "Notice" "Perform" "Pilot" "Program" "Punch" "Shoot"
    "Sneak" "Stab" "Survive" "Talk" "Trade" "Work"})

(defn- leading-skill
  "The known skill name prefixing `s`, longest first, or nil."
  [s]
  (some #(when (str/starts-with? (str s) %) %)
        (sort-by count > swn-skills)))

(def ^:private list-blurb-fixups
  "Tabula fuses the adjacent prose column into two of the d20 list rows
   (\"...or worseskills that fit that past.\"); the printed blurbs for
   those rolls are restored here. Fixed artifact, fixed repair."
  {"Criminal" "thief, rogue, liar, or worse"
   "Worker" "a cube drone or day laborer"})

(defn- background-d20-list
  "The d20 background table (Choosing a Background, first page):
   [{:roll 1 :title \"Barbarian\" :blurb \"born of a primitive world\"}]."
  [db]
  (->> (take 1 (section-pages db background-list-key))
       (mapcat :page/basic-tables)
       (mapcat identity)
       (keep (fn [[c0 entry]]
               (or (when-let [[_ roll title blurb]
                             (re-matches #"(\d+)\s+([A-Za-z]+)[.,]\s+(.*)\s*$"
                                         (str/trim (str entry)))]
                     {:roll (parse-long roll) :title title
                      :blurb (or (list-blurb-fixups title) blurb)})
                   ;; two rows invert: title+blurb fused into the prose
                   ;; cell, the roll bare in the entry cell
                   (when-let [[_ roll] (re-matches #"(\d+)$" (str/trim (str entry)))]
                     (when-let [[_ title blurb]
                                (re-matches #"([A-Za-z]+)[.,]\s+(.*)"
                                            (str/trim (str c0)))]
                       {:roll (parse-long roll) :title title
                        :blurb (or (list-blurb-fixups title) blurb)})))))
       vec))

(def ^:private block-cues
  "Header/label cells that are neither numbers nor values."
  #{"Free Skill" "Quick Skills" "Growth" "Learning"})

(defn- block-cells
  "Split a detail-block row's cells (beyond the prose cell) into
   number/value pairs and orphan values. A bare number pairs with the
   next non-cue cell — or stays valueless when the value fused into the
   prose cell; a fused \"N Value\" cell pairs internally; cues and skill
   tokens are neither pair data nor orphans."
  [row]
  (let [cue? (fn [c] (or (contains? block-cues c)
                          (re-matches #"d\d.*" c)
                          ;; page running headers ("backgrounds •11")
                          (re-matches #".*backgrounds\s+•\d+.*" c)))]
    (loop [cells (rest row) pairs [] orphans [] pending nil]
      (if (empty? cells)
        [(if pending (conj pairs [pending nil]) pairs) orphans]
        (let [c (str/trim (str (first cells)))]
          (cond
            (re-matches #"\d+" c)
            (recur (rest cells)
                   (if pending (conj pairs [pending nil]) pairs)
                   orphans
                   (parse-long c))

            (and pending (seq c) (not (cue? c)))
            (recur (rest cells) (conj pairs [pending c]) orphans nil)

            (and (seq c) (not pending) (not (cue? c))
                 (re-find #"^(\d+)\s+(.+)$" c))
            (recur (rest cells)
                   (conj pairs [(parse-long (nth (re-find #"^(\d+)\s+(.+)$" c) 1))
                                (nth (re-find #"^(\d+)\s+(.+)$" c) 2)])
                   orphans nil)

            (and (seq c) (not (cue? c)) (not (re-matches skill-token-re c)))
            (recur (rest cells) pairs (conj orphans c) pending)

            :else (recur (rest cells) pairs orphans pending)))))))

(defn- background-block
  "Parse one background's detail block from its pages' basic tables:
   {:free-skill :quick-skills :growth :learning}. Growth is d8,
   Learning d6 — verified against the data (the printed header fuses
   ambiguously, but the growth column runs 1-8 and learning 1-6, with
   growth rows 7-8 spilling into the learning column slot after
   learning ends at 6, distinguishable by row number alone)."
  [sec]
  (let [db  (d/entity-db sec)
        title (:section/title sec)
        ;; the background's own section is [start end] with end shared
        ;; with the next background's page (two per page), so read the
        ;; pages inclusively
        rows (->> (range (:section/start-page sec) (inc (:section/end-page sec)))
                  (map #(page db %))
                  (mapcat :page/basic-tables)
                  (mapcat identity))
        title-row? (fn [[c0]] (= title (str/trim (str c0))))
        ;; a block boundary is a solo short capitalized cell with no
        ;; sentence punctuation — the next background's title, or prose
        ;; headings like "Building a Background for a PC". Plain prose
        ;; rows also often have only the prose cell, but they are long
        ;; and/or punctuated.
        heading-row? (fn [row]
                       (let [c0 (str/trim (str (first row)))]
                         (and (= 1 (count (filter seq row)))
                              (<= (count c0) 40)
                              (re-matches #"[A-Z][^.!?,;:]*" c0))))
        block (->> rows
                   (drop-while (complement title-row?))
                   (take-while (fn [row]
                                 (or (title-row? row)
                                     (not (heading-row? row)))))
                   (rest))
        ;; skill tokens: standalone in c1 or trailing the prose cell
        row-tokens (fn [row]
                     (let [c0 (str (first row))
                           c1 (str/trim (or (second row) ""))]
                       (keep identity
                             [(when (re-matches skill-token-re c1) c1)
                              (some-> (re-find (re-pattern (str "(" skill-token-re ")\\s*$")) c0)
                                      second)])))
        cue-row? (fn [row] (some #(str/includes? (str %) "Quick Skills") row))
        cue-idx (some (fn [[i row]] (when (cue-row? row) i))
                      (map-indexed vector block))
        tokens (mapcat row-tokens block)
        tokens-before (mapcat row-tokens (take (or cue-idx (count block)) block))
        tokens-after (mapcat row-tokens (drop (or cue-idx (count block)) block))
        ;; sequence-driven growth/learning: growth rows arrive 1-8,
        ;; learning 1-6, each row contributing at most one of each.
        ;; A learning value missing from its column fused into the prose
        ;; cell as a leading skill name.
        step (fn [rows g l growth learning]
              (if (empty? rows)
                [(into (sorted-map) growth) (into (sorted-map) learning)]
                (let [row (first rows)
                      c0 (str (first row))
                      [pairs orphans] (block-cells row)
                      [gpair lpair] (if (>= (count pairs) 2)
                                      [(first pairs) (second pairs)]
                                      [(first pairs) nil])
                      growth' (if (and gpair (= g (gpair 0)) (gpair 1))
                                (conj growth [g (gpair 1)])
                                growth)
                      g' (if (and gpair (= g (gpair 0))) (inc g) g)
                      lval (cond
                             (and lpair (lpair 1)) (lpair 1)
                             lpair (leading-skill c0)
                             (seq orphans) (first orphans)
                             :else nil)
                      ;; once learning is complete (6), nothing is a
                      ;; learning value anymore
                      lval (if (<= l 6) lval nil)
                      learning' (if lval (conj learning [l lval]) learning)
                      l' (if lval (inc l) l)]
                  (recur (rest rows) g' l' growth' learning'))))
        [growth learning] (step block 1 1 [] [])
        free-skill (first tokens-before)
        quick-skills (vec tokens-after)]
    (when (or (not= 8 (count growth)) (not= 6 (count learning))
              (nil? free-skill) (not= 3 (count quick-skills)))
      (throw (ex-info "Background block did not parse completely"
                      {:title title
                       :growth-count (count growth)
                       :learning-count (count learning)
                       :free-skill free-skill
                       :quick-skills (count quick-skills)})))
    {:free-skill free-skill
     :quick-skills quick-skills
     :growth growth
     :learning learning}))

(defn backgrounds
  "The full d20 background table, joined with each background's detail
   section: [{:roll 1 :die \"d20\" :title \"Barbarian\"
              :blurb \"born of a primitive world\"
              :free-skill \"Survive-0\"
              :quick-skills [\"Survive-0\" \"Notice-0\" \"Any Combat-0\"]
              :growth {1 \"+1 Any Stat\" ...} ; d8, 8 entries
              :learning {1 \"Any Combat\" ...}}]   ; d6, 6 entries
   Ordered by roll. Growth is d8 and Learning d6 — the printed header
   fuses ambiguously but the data doesn't. Throws if any block fails
   to parse completely (the PDF is a fixed artifact; partial data is a
   bug, not a variant). Pure content — rolling is the dice roller's job."
  [db]
  (mapv (fn [{:keys [title] :as entry}]
          (merge entry {:die "d20"}
                 (background-block (section db (str background-list-key "/" title)))))
        (background-d20-list db)))
