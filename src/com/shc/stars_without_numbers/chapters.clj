(ns com.shc.stars-without-numbers.chapters
  "Query layer over the loaded rulebook (see db.clj for the ELT picture).

   All fns take a db value first (d/db of an open conn) and return
   entities or plain data.
   Pages are 0-based PDF page indices, exactly as loaded. Sections are
   identified by their slash-joined :section/key path, e.g.
   \"Equipment and Vehicles/Armor\".

   This ns reads the raw loaded tree only — no interpretation of content
   beyond what the per-chapter domain queries below document."
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.db :as db]))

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

(defn character-creation-steps
  "Numbered steps and their full descriptions across printed pages 4–5."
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
  '[:find (distinct ?skill) .
    :in $ ?side? ?label?
    :where
    [?heading :COSString/getString "Skill List"]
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

    [(q [:find ?i .
         :in [[?i ?s]]
         :where [(= ?s "Psychic Skills")]]
        ?runs) ?divider]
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
  [db]
  (d/q skill-list-query db < #(str/ends-with? % ":")))

(defn psychic-skills
  "Psychic skills listed after the Psychic Skills heading on printed page 8."
  [db]
  (d/q skill-list-query db > #(str/ends-with? % ":")))

(defn background-table
  "The d20 background table on printed page 9, with integer rolls."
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
         [(keyword ?namespace "roll") ?roll-key]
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
         [(hash-map ?roll-key ?roll
                    ?name-key ?background
                    ?description-key ?description) ?entry]]
       db "Choosing a Background" "d20" "Background" #"^[.,]\s+"))

(defn attribute-growth-rules
  "Page 9 Growth rules. The split bonus may go to two distinct eligible
   attributes or entirely to one, subject to the maximum."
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
         [(q [:find ?roll ?result
              :in [[?roll ?first ?last]] ?cells
              :where
              [(< ?first ?last)]
              [(inc ?first) ?i]
              [(nth ?cells ?i) ?raw]
              [(clojure.string/trim ?raw) ?result]]
             ?faces ?cells) ?growth-pairs]
         [(q [:find ?roll ?result
              :in [[?roll _ ?last]] ?cells
              :where
              [(inc ?last) ?i]
              [(nth ?cells ?i) ?raw]
              [(clojure.string/trim ?raw) ?result]]
             ?faces ?cells) ?learning-pairs]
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

(comment
  ;; From the project root, reuse the open connection on reevaluation.
  (def conn (d/get-conn "data/rulebook/db"))

  (character-creation-steps (d/db conn))
  (attribute-effects-table (d/db conn))
  (attribute-modifier-table (d/db conn))
  (skill-level-table (d/db conn))
  (skills (d/db conn))
  (psychic-skills (d/db conn))
  (background-table (d/db conn))
  (attribute-growth-rules (d/db conn))
  (background-details (d/db conn))

  (d/close conn))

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

(defn classes
  "The character class names (Expert, Psychic, Warrior, Adventurer)."
  [db]
  (mapv :section/title
        (subsections db "Character Creation/Character Classes")))

(defn foci
  "The focus names, in book order (Alert ... Wild Psychic Talent)."
  [db]
  (mapv :section/title
        (subsections db "Character Creation/Choosing a Focus/The Focus List")))

(comment
  ;; Scratchpad — evaluate forms here. The conn is only needed to open
  ;; the persisted db; all queries below take the db value. ensure-loaded!
  ;; only runs the pdf extract/load pipeline when data/ is empty.
  (def conn (db/ensure-loaded!))
  (def db (d/db conn))

  (count (all-chapters db))
  (titles db)
  (mapv :section/title (sections db (:character-creation (titles db))))
  (take 5 (backgrounds db))
  (classes db)
  (count (foci db))

  (first (ranged-weapons db))
  (first (melee-weapons db))
  (first (heavy-weapons db))
  (first (vehicles db))
  (first (hulls db))
  (first (armor-items db))
  (count (world-tag-index db))
  (count (faction-assets db :cunning))

  (mapv :section/title (chapter-subsections db (:psionics (titles db))))
  (chapter-text db (:front-matter (titles db)))

  (db/close conn)
  )

;;; Psionics ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn disciplines
  "The seven psionic disciplines, in book order: the chapter's direct
   sections after the two introductory ones (Psionic Skills; Psionic
   Powers and Techniques)."
  [db]
  (->> (chapter-subsections db (:psionics (titles db)))
       (drop 2)
       (mapv :section/title)))

;;; Equipment and Vehicles ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- item-row?
  "A real stat row: numeric cost and tech level, and an AC that starts with
  a digit (shields: \"13/+1 bonus\"). Prose rows under the table have text
  bleeding into the AC column and fail this."
  [[_name ac1 ac2 cost _enc tl]]
  (and (re-matches #"[\d,]+" (str cost))
       (re-matches #"\d+" (str tl))
       (or (re-matches #"\d+.*" (str ac1))
           (re-matches #"\d+.*" (str ac2)))))

(defn armor-items
  "Parsed rows of the Armor stat table (basic extraction, pdf pages 67-68):
   {:name :category :ac :cost :enc :tl} maps. Values are raw strings —
   shields keep their textual AC (\"13/+1 bonus\"), costs keep their commas
   (\"30,000\"). Categories come from the group rows (Primitive/Street/
   Combat/Powered Armor)."
  [db]
  (let [rows (->> (section-pages db "Equipment and Vehicles/Armor")
                  (mapcat :page/basic-tables)
                  (filter #(some (fn [row] (some #{"Armor Type"} row)) %))
                  first
                  ;; drop page-header and column-header rows
                  (filter (fn [[name]] (and (seq name)
                                            (not= name "Armor Type")))))]
    (:items
      (reduce (fn [{:keys [category] :as acc} [name ac1 ac2 cost enc tl :as row]]
                (cond
                  ;; a bare name is a category group row
                  (and (seq name) (not-any? seq [ac1 ac2 cost enc tl]))
                  (assoc acc :category name)

                  (item-row? row)
                  (update acc :items conj
                          {:name     name
                           :category category
                           ;; shields put their AC/bonus in the first class
                           ;; column, items in the second
                           :ac       (if (seq ac1) ac1 ac2)
                           :cost     cost
                           :enc      enc
                           :tl       tl})

                  :else acc))
              {:category nil :items []}
              rows))))

;;; Starships ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The basic extraction fuses the hull table's columns into two cells per
;; row: "Name Cost Speed Armor HP" and "Crew AC Power Mass Hardpoints Class".
(def ^:private hull-left
  #"^(.+?)\s+([\d.,]+[km]?)\s+(\S+)\s+(\d+)\s+(\d+)$")

(def ^:private hull-right
  #"^\s*(\S+)\s+(\d+)\s+(\d+)\s+(\d+)\s+(\d+)(?:\s+(.+))?$")

(defn hulls
  "Parsed hull stat rows from the Starship Hulls section (basic extraction,
   pdf pages 97-98): {:name :cost :speed :armor :hp :crew :ac :power :mass
   :hardpoints :class} maps. Values are raw strings (cost \"200k\", crew
   \"1/1\", speed \"N/A\" for stations); :class is nil for stations."
  [db]
  (->> (section-pages db "Starships/Building a Starship/Starship Hulls")
       (mapcat :page/basic-tables)
       (mapcat identity)
       (keep (fn [[a b :as row]]
               (when (and (= 2 (count row)) (seq a) (seq b))
                 (when-let [[_ name cost speed armor hp] (re-matches hull-left a)]
                   (when-let [[_ crew ac power mass hard class]
                              (re-matches hull-right b)]
                     {:name name :cost cost :speed speed :armor armor :hp hp
                      :crew crew :ac ac :power power :mass mass
                      :hardpoints hard :class class})))))
       vec))

;;; Equipment and Vehicles: weapons and vehicles ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- table-rows
  "All basic-extraction rows of a section, concatenated across its pages
  and tables. For row filtering/parsing by callers."
  [db key]
  (->> (section-pages db key)
       (mapcat :page/basic-tables)
       (mapcat identity)
       vec))

(defn- parse-dmg-cell
  "Split a fused \"Name Dmg Range\" cell like \"Rifle 1d10+2 200/400\"
  into [name dmg range]."
  [cell]
  (when-let [[_ name dmg range]
             (re-matches #"(.+?)\s+(\d+d\d+[+*#]?\d*)\s+([\d,]+/[\d,]+)\s*$"
                         (str cell))]
    [name dmg range]))

(defn- parse-attr-tail
  "Split a fused \"Attr Enc TL\" tail like \"Dex 2 1\" or \"Dex 2 4\" into
  [attr enc tl]."
  [cell]
  (when-let [[_ attr enc tl]
             (re-matches #"(\S+)\s+(\d+)\s+(\d+)\s*$" (str cell))]
    [attr enc tl]))

(defn ranged-weapons
  "Parsed rows of the Ranged Weapons stat table (basic extraction,
   pdf pages 69-70): {:name :dmg :range :cost :magazine :attr :enc :tl}
   maps. Values are raw strings; magazine can be \"N/A\" or \"1@\"."
  [db]
  (keep (fn [[head _ _ cost magazine tail]]
          (when-let [[name dmg range] (parse-dmg-cell head)]
            (when-let [[attr enc tl] (parse-attr-tail tail)]
              {:name name :dmg dmg :range range
               :cost cost :magazine magazine
               :attr attr :enc enc :tl tl})))
        (table-rows db "Equipment and Vehicles/Ranged Weapons")))

(defn melee-weapons
  "Parsed rows of the Melee Weapons stat table (basic extraction,
   pdf page 71): {:name :dmg :shock :attr :cost :enc :tl} maps. The
  generic rows (Small primitive weapon ...) are included; the Unarmed
  attack row has \"-\" cost/enc/tl."
  [db]
  (keep (fn [[head tail]]
          (when-let [[_ name dmg shock]
                     (re-matches #"(.+?)\s+(1d\d+(?:\+\d+)?)\s+(.+?)\s*$"
                                 (str head))]
            (when-let [[_ attr cost enc tl]
                       (re-matches #"(\S+)\s+([\d,-]+)\s+([\d,-]+)\s+([\d,-]+)\s*$"
                                   (str tail))]
              {:name name :dmg dmg :shock shock
               :attr attr :cost cost :enc enc :tl tl})))
        (table-rows db "Equipment and Vehicles/Melee Weapons")))

(defn heavy-weapons
  "Parsed rows of the Heavy Weapons stat table (basic extraction,
   pdf page 72): {:name :dmg :range :cost :magazine :enc :attr :tl}
  maps. Magazine/attr can be \"-\"; dmg can carry a \"#\" (auto-hit cone)."
  [db]
  (keep (fn [[head tail]]
          (when-let [[name dmg range] (parse-dmg-cell head)]
            (when-let [[_ cost magazine enc attr tl]
                       (re-matches #"([\d,-]+)\s+([\d,-]+)\s+([\d,*-]+)\s+(\S+)\s+(\d+)\s*$"
                                   (str tail))]
              {:name name :dmg dmg :range range
               :cost cost :magazine magazine :enc enc
               :attr attr :tl tl})))
        (table-rows db "Equipment and Vehicles/Heavy Weapons")))

(defn vehicles
  "Parsed rows of the Types of Vehicles stat table (basic extraction,
   pdf page 81): {:name :cost :speed :armor :hp :crew :tonnage :tl}
  maps. Values are raw strings; the gravtank's speed is \"Special\"."
  [db]
  (keep (fn [[left right]]
          (when-let [[_ name cost speed]
                     (re-matches #"(.+?)\s+([\d,]+)\s+(\S+)\s*$" (str left))]
            (when-let [[_ armor hp crew tonnage tl]
                       (re-matches #"(\S+)\s+(\S+)\s+(\S+)\s+(\S+)\s+(\S+)\s*$"
                                   (str right))]
              {:name name :cost cost :speed speed :armor armor
               :hp hp :crew crew :tonnage tonnage :tl tl})))
        (table-rows db "Equipment and Vehicles/Vehicles")))

;;; Factions ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def faction-asset-categories
  "Keyword -> asset table section key."
  {:cunning "Factions/Cunning Assets"
   :force   "Factions/Force Assets"
   :wealth  "Factions/Wealth Assets"})

(defn faction-assets
  "Parsed rows of a faction asset stat table (basic extraction):
   {:name :hp :cost :tl :type :attack :counter :note} maps. `category`
   is :cunning, :force or :wealth (see faction-asset-categories).
   The tabula layout fuses Type+Attack into one cell and Counter+Note
   into another; both are split on their natural boundary. The Base
   of Influence row's hp/cost are \"*\" (pay FacCreds for base HP)."
  [db category]
  (keep (fn [[name hp cost tl type-attack _ counter-note]]
          (when (and (seq name)
                     (re-matches #"\d+" (str hp))
                     (re-matches #"\d+" (str cost))
                     (re-matches #"\d+" (str tl)))
            (let [[type attack] (str/split (str type-attack) #"\s+" 2)
                  [counter note] (str/split (str counter-note) #"\s+" 2)]
              {:name name :hp hp :cost cost :tl tl
               :type type :attack attack
               :counter counter
               :note (some-> note str/trim)})))
        (table-rows db (get faction-asset-categories category))))

;;; Sector Creation ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The d100 tag index is four columns of 25: index row k holds tags k,
;; k+25, k+50 and k+75. Basic extraction fuses each row into two cells,
;; each holding two number/name pairs as one string. The expected numbers
;; let us split cells unambiguously — tag names can contain digits
;; ("Area 51") — and repair the final "100", which the extraction clips
;; to "00".

(defn- tag-cell-pairs
  "Split \"<num> <name> <num2> <name2>\" into two [num name] pairs, given
  the expected `num2` (the leading number is read from the cell)."
  [cell num2]
  (let [[_ n1 rest] (re-matches #"\s*(\d+)\s+(.*)$" (str cell))
        sep         (some #(when (str/includes? rest (str " " % " ")) %)
                          (distinct [(str num2)
                                     (format "%02d" (mod num2 100))]))
        i           (when sep (str/index-of rest (str " " sep " ")))]
    (when (and n1 sep i)
      [[(parse-long n1) (str/trim (subs rest 0 i))]
       [num2 (str/trim (subs rest (+ i (count sep) 2)))]])))

(defn world-tag-index
  "The numbered world tag index from the World Tags section's first page
  (basic extraction): 100 [number tag-name] pairs in book order,
  [1 \"Abandoned Colony\"] ... [100 \"Zombies\"]."
  [db]
  (->> (take 1 (section-pages db "Sector Creation/World Tags"))
       (mapcat :page/basic-tables)
       (mapcat identity)
       (mapcat (fn [[c1 c2 :as row]]
               (when (and (= 2 (count row))
                          (re-matches #"\s*\d+\s+.*" (str c1))
                          (re-matches #"\s*\d+\s+.*" (str c2)))
                 (let [k (some-> (re-matches #"\s*(\d+)\s+.*" (str c1))
                                 second
                                 parse-long)]
                   (when (and k (<= 1 k 25))
                     (when-let [p1 (tag-cell-pairs c1 (+ k 25))]
                       (when-let [p2 (tag-cell-pairs c2 (+ k 75))]
                         (into p1 p2))))))))
       vec))
