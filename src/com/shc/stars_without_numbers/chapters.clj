(ns com.shc.stars-without-numbers.chapters
  "Public rulebook queries tagged with :query/book accept a Datalevin db
   and return one self-describing resource map.
   Metadata uses inclusive printed page ranges. Navigation helpers use zero-based
   PDF indices and preserve the source outline order."
  (:require [clojure.set]
            [clojure.string :as str]
            [datalevin.core :as d]))

(comment
  ;; Evaluate these forms once, then reuse db in the examples below.
  (require '[com.shc.stars-without-numbers.db :as rulebook])
  (def conn (rulebook/connect))
  (def db (d/db conn)))

(comment
  ;; Close the connection when you're done.
  (d/close conn))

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

(comment
  (count (outline db)))

(defn all-chapters
  "Top-level bookmarks in book order. Page ranges are zero-based and end-exclusive."
  [db]
  (filterv :chapter/title (outline db)))

(comment
  (all-chapters db))

(defn titles [db]
  (into {} (map (fn [{:chapter/keys [title]}]
                  [(keyword (str/replace (str/lower-case title) #"[^a-z0-9]+" "-")) title]))
        (all-chapters db)))

(comment
  (titles db))

(defn chapter [db title]
  (first (filter #(= title (:chapter/title %)) (all-chapters db))))

(comment
  (chapter db "Character Creation"))

(defn sections [db title]
  (filterv #(= title (:section/chapter %)) (outline db)))

(comment
  (sections db "Character Creation"))

(defn subsections [db key]
  (filterv #(= key (:section/parent %)) (outline db)))

(comment
  (subsections db "Character Creation/Character Classes"))

(defn chapter-subsections [db title]
  (subsections db title))

(comment
  (chapter-subsections db "Character Creation"))

(defn section [db key]
  (first (filter #(= key (:section/key %)) (outline db))))

(comment
  (section db "Character Creation/Character Classes"))

(defn page-numbers [db title]
  (when-let [{:chapter/keys [start-page end-page]} (chapter db title)]
    (range start-page end-page)))

(comment
  (page-numbers db "Character Creation"))

(defn page
  "PDFBox page entity at a zero-based PDF index. Printed page 6 is index 9."
  [db n]
  (when-let [id (d/q '[:find ?p . :in $ ?n :where
                       [_ :PDDocument/getPages ?p]
                       [?p :schema/index ?n]] db n)]
    (d/entity db id)))

(comment
  (page db 9))

(defn pages [db title]
  (mapv #(page db %) (page-numbers db title)))

(comment
  (pages db "Character Creation"))

(defn section-pages [db key]
  (when-let [{:section/keys [start-page end-page]} (section db key)]
    ;; Sibling bookmarks can share a page.
    (mapv #(page db %) (range start-page (max (inc start-page) end-page)))))

(comment
  (section-pages db "Character Creation/Character Classes"))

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

(comment
  (page-layout db 9))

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

(defn page-text
  "Read text in drawing order, separating PDF text objects with newlines.
   This edition's printed page numbers are three below the PDF index."
  [db n]
  (when (page db n)
    (let [runs (d/q page-runs db (- n 3))
          text (str/join (map (fn [[_ run]] (if (= :ET run) "\n" run))
                              (sort-by first runs)))]
      (str/escape text {\™ "’" \ﬁ "“" \ﬂ "”" \– "…" \Ł "•"}))))

(comment
  (page-text db 9))

(defn chapter-text [db title]
  (str/join "\n\n" (map #(page-text db %) (page-numbers db title))))

(comment
  (chapter-text db "Character Creation"))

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

(comment
  (normalize-label "Skill Level"))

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

(comment
  (mapv (comp :name meta) (query-vars {}))
  (mapv (comp :name meta) (query-vars {:table/kind :dice}))
  (mapv (comp :name meta) (query-vars {:query/embedded-tables :dice}))
  (mapv (comp :name meta) (query-vars {:resource/entity :skill}))
  (mapv (comp :name meta) (query-vars {:query/chapter :psionics}))

  (into {} (for [v (query-vars {:query/chapter :psionics})]
             [(:name (meta v)) (v db)])))

;; Returned resources carry the same discriminators as their discoverable vars.
(defn- resource
  ([query fields]
   (let [{:keys [name query/book query/chapter query/pages] :as m} (meta query)]
     (merge {:resource/query name
             :source/book book :source/chapter chapter :source/pages pages}
            (select-keys m [:resource/kind :resource/entity :resource/name :table/kind])
            (when-let [title (:table/name fields)] {:resource/name title})
            fields)))
  ([query field items]
   (resource query {field items})))

(comment
  (resource #'character-creation-steps :sequence/steps []))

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

(comment
  (paragraphs "First para-\ngraph.\nSecond paragraph."))

(defn- prose [s]
  (str/join "\n\n" (paragraphs s)))

(comment
  (prose "A wrapped \nline.\nAnother paragraph."))

(def ^:private introductions
  {:character-creation-steps [4 0 #"(?ms)^(A Summary of Character Creation)\n(.*?)^1\.\t"]
   :skills [8 0 #"(?ms)^(The Skill List)\n(.*?)^Administer:"]
   :psychic-skills [8 1 #"(?ms)^(Psychic Skills)\n(.*?)^Biopsionics:"]
   :attribute-growth-rules [9 1 #"(?ms)^(Training Skills and Attributes)\n(.*?)^d20 Background$"]
   :equipment-packages [25 0 #"(?ms)^(Equipment Packages)\n(.*?)^Gunslinger$"]
   :classes [16 0 #"(?ms)^(Character Classes)\n(.*?)^Character Classes •17"]
   :foci [19 1 #"(?ms)^(Choosing a Focus)\n(.*?)^Origin Foci$"]
   :background-details [9 0 #"(?ms)^(Choosing a Background)\n(.*?)^Training Skills and Attributes$"]})

(defn- introduction [db [page _ pattern]]
  (let [[title description]
        (d/q '[:find [?title ?description]
               :in $ ?pattern ?clean
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?pattern ?text) [_ ?title ?body]]
               [(?clean ?body) ?description]]
             db pattern prose)]
    {:resource/name title :resource/description description :source/description-page page}))

(comment
  (introduction db (:character-creation-steps introductions)))

(defn character-creation-steps
  "Numbered steps and their full descriptions across printed pages 4–5."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [4 5] :query/kind :entities
   :resource/kind :sequence :resource/entity :step}
  [db]
  (let [steps
        (->> (d/q '[:find ?step ?entry
                    :in $ ?section-title ?marker?
                    :where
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
                    [(hash-map :step/number ?step :step/description ?description) ?entry]]
                  db "Summary of Character Creation" #(boolean (re-matches #"\d+\." %)))
             (into (sorted-map))
             vals
             vec)]
    (resource #'character-creation-steps
              (assoc (introduction db (:character-creation-steps introductions))
                     :sequence/steps steps))))

(comment
  (character-creation-steps db)
  (:sequence/steps (character-creation-steps db)))

;; Column labels are in printed order. Keep units and punctuation intact.
(defn- table [kind columns rows]
  {:resource/kind :table :table/kind kind :table/name (first columns)
   :table/columns columns :table/rows rows})

(defn- dice-table [title [die rows] & labels]
  (assoc (table :dice (into [die title] labels) rows) :table/name title :table/die die))

(defn label-ident
  "Stable reference within a domain whose printed labels have distinct meanings."
  [domain label]
  ;; EDN cannot read a digit immediately after the namespace separator.
  (let [[_ points group] (re-matches #"\+(\d+) (.+)" label)]
    (keyword domain (normalize-label (if points (str group "-" points) label)))))

(comment
  (label-ident "skill" "Shoot"))

(defn attribute-effects-table
  "Attribute effect rows, keyed by normalized section title and column header."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [6 6] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :attribute}
  [db]
  (resource #'attribute-effects-table
      (table :reference ["Attribute" "Affects...."]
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
               [(com.shc.stars-without-numbers.chapters/label-ident "attribute" ?attribute) ?id]
               [(hash-map :db/ident ?id ?attribute-key ?attribute ?affects-key ?affects) ?entry]]
             db "Attributes" "Attribute" "Affects...."))))

(comment
  (attribute-effects-table db))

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

(comment
  (attribute-score-range "4–7"))

(defn attribute-modifier-table
  "Expanded integer score/modifier rows, keyed by section title and headers."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [6 6] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :attribute}
  [db]
  (resource #'attribute-modifier-table
      (table :lookup ["Attribute Score" "Modifier"]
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
             db "Attributes" "Attribute Score" "Modifier" #(boolean (re-matches #"[+-]\d+" %))))))

(comment
  (attribute-modifier-table db))

(defn skill-level-table
  "Skill levels as integers with their descriptions from printed page 7."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [7 7] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :skill}
  [db]
  (resource #'skill-level-table
      (table :lookup ["Skill Level"]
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
             db "Skills" "Skill Level" #"Level-(\d+)"))))

(comment
  (skill-level-table db))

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
    [(com.shc.stars-without-numbers.chapters/label-ident "skill" ?name) ?id]
    [(hash-map :db/ident ?id :skill/name ?name :skill/description ?description) ?skill]])

(defn skills
  "Standard skills listed before the Psychic Skills heading on printed page 8."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [8 8] :query/kind :entities
   :resource/kind :collection :resource/entity :skill}
  [db]
  (let [[key items] (d/q skill-list-query db < #(str/ends-with? % ":"))]
    (resource #'skills
              (assoc (introduction db (:skills introductions))
                     :resource/key key :collection/items items))))

(comment
  (skills db))

(defn psychic-skills
  "Psychic skills listed after the Psychic Skills heading on printed page 8."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [8 8] :query/kind :entities
   :resource/kind :collection :resource/entity :skill}
  [db]
  (let [[key items] (d/q skill-list-query db > #(str/ends-with? % ":"))]
    (resource #'psychic-skills
              (assoc (introduction db (:psychic-skills introductions))
                     :resource/key key :collection/items items))))

(comment
  (psychic-skills db))

(defn background-table
  "The background table on printed page 9, with :table/die and a set of :table/rows."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [9 9] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :background}
  [db]
  (resource #'background-table
      (dice-table "Background"
              (d/q '[:find [?die (distinct ?entry)]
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
                     [(hash-map :table/roll ?roll
                                ?name-key ?background
                                ?description-key ?description) ?entry]]
                   db "Choosing a Background" "d20" "Background" #"^[.,]\s+"))))

(comment
  (background-table db))

(defn attribute-growth-rules
  "Page 9 Growth rules. The split bonus may go to two distinct eligible
   attributes or entirely to one, subject to the maximum."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [9 9] :query/kind :entities
   :resource/kind :rule :resource/entity :attribute}
  [db]
  (let [rule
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
               [(q [:find (distinct ?entry) .
                    :in [[?group ?members]]
                    :where
                    [(com.shc.stars-without-numbers.chapters/label-ident "attribute-group" ?group) ?id]
                    [(q [:find (distinct ?ref) .
                         :in [?name ...]
                         :where
                         [(com.shc.stars-without-numbers.chapters/label-ident "attribute" ?name) ?ref]]
                        ?members) ?refs]
                    [(hash-map :db/ident ?id :attribute-group/name ?group
                               :attribute-group/attributes ?refs) ?entry]]
                   ?attributes) ?definitions]
               [(hash-map :db/ident :swn.rule/attribute-growth
                          :growth/groups ?definitions :growth/attributes ?attributes
                          :growth/maximum ?maximum
                          :growth/split-bonus ?split-bonus) ?rules]]
             db
             #"([A-Z][a-z]+) attributes, [^.]*?either ([^.]+)\."
             #", (?:or )?"
             #"bonus that applies to “([^”]+)” can be applied to any attribute"
             #"maximum of (\d+)"
             #"If the bonus is \+(\d+), you may split the points between two different attributes")]
    (resource #'attribute-growth-rules
              (merge (introduction db (:attribute-growth-rules introductions))
                     rule))))

(comment
  (attribute-growth-rules db))

(defn quick-skill-actions [labels]
  (mapv (partial label-ident "training") labels))

(comment
  (quick-skill-actions ["Shoot or Trade-0" "Pilot-0"]))

(defn background-details
  "Backgrounds on printed pages 10–15. Join to background-table by :background/name."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [10 15] :query/kind :entities
   :resource/kind :collection :resource/entity :background :query/embedded-tables :dice}
  [db]
  (let [items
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
               [(q [:find (distinct ?entry) .
                    :in [[?roll ?first ?last]] ?cells
                    :where
                    [(< ?first ?last)]
                    [(inc ?first) ?i]
                    [(nth ?cells ?i) ?raw]
                    [(clojure.string/trim ?raw) ?result]
                    [(com.shc.stars-without-numbers.chapters/label-ident "training" ?result) ?action]
                    [(hash-map :table/roll ?roll :table/action ?action :table/result ?result) ?entry]]
                   ?faces ?cells) ?growth]
               [(q [:find (distinct ?entry) .
                    :in [[?roll _ ?last]] ?cells
                    :where
                    [(inc ?last) ?i]
                    [(nth ?cells ?i) ?raw]
                    [(clojure.string/trim ?raw) ?result]
                    [(com.shc.stars-without-numbers.chapters/label-ident "training" ?result) ?action]
                    [(hash-map :table/roll ?roll :table/action ?action :table/result ?result) ?entry]]
                   ?faces ?cells) ?learning]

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
               [(vector ?growth-die ?growth-label) ?growth-columns]
               [(hash-map :resource/kind :table :table/kind :dice :table/name ?growth-label
                          :table/columns ?growth-columns :table/die ?growth-die :table/rows ?growth) ?growth-table]
               [(vector ?learning-die ?learning-label) ?learning-columns]
               [(hash-map :resource/kind :table :table/kind :dice :table/name ?learning-label
                          :table/columns ?learning-columns :table/die ?learning-die :table/rows ?learning) ?learning-table]
               [(com.shc.stars-without-numbers.chapters/label-ident "training" ?free) ?free-action]
               [(com.shc.stars-without-numbers.chapters/quick-skill-actions ?quick) ?quick-actions]
               [(hash-map :background/name ?name
                          :background/free-action ?free-action
                          :background/quick-actions ?quick-actions
                          :background/description ?description
                          :background/free-skill ?free
                          :background/quick-skills ?quick
                          :background/growth ?growth-table
                          :background/learning ?learning-table) ?background]]
             db #"\d+" #".+-\d+")]
    (resource #'background-details
              (assoc (introduction db (:background-details introductions))
                     :collection/items items))))

(comment
  (background-details db))

(defn classes
  "Class descriptions, abilities (including partial classes) and advancement."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [17 18] :query/kind :entities
   :resource/kind :collection :resource/entity :class}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in $ ?section ?class-pattern ?ability-pattern ?clean ?start ?attack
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
               [(com.shc.stars-without-numbers.chapters/label-ident "class" ?name) ?id]
               [(re-find ?start ?advancement) [_ ?roll ?attribute ?floor]]
               [(com.shc.stars-without-numbers.chapters/label-ident "attribute" ?attribute) ?modifier]
               [(parse-long ?floor) ?minimum]
               [(re-find ?attack ?advancement) [_ ?first-bonus]]
               [(parse-long ?first-bonus) ?initial]
               (or-join [?advancement ?divisor]
                 (and [(clojure.string/includes? ?advancement "half")]
                      [(clojure.string/includes? ?advancement "rounded down")]
                      [(identity 2) ?divisor])
                 (and [(clojure.string/includes? ?advancement "equal to your character level")]
                      [(identity 1) ?divisor]))
               (or-join [?features ?description ?options]
                 (and [(contains? ?features "Class Abilities")]
                      [(hash-map) ?options])
                 (and [(clojure.string/includes? ?description "pick two of the following three partial classes")]
                      [(keys ?features) ?titles]
                      [(q [:find (distinct ?option) .
                           :in [?title ...]
                           :where
                           [(com.shc.stars-without-numbers.chapters/label-ident "class" ?title) ?ref]
                           [(hash-map :db/ident ?ref :class/name ?title) ?option]]
                          ?titles) ?partials]
                      [(hash-map :class/partial-picks 2 :class/partial-classes ?partials) ?options]))
               [(assoc ?options :db/ident ?id :class/name ?name :class/description ?description
                       :class/abilities ?features :class/hit-points-and-attack-bonus ?advancement
                       :class/starting-hp-roll ?roll :class/hp-modifier ?modifier :class/hp-minimum ?minimum
                       :class/starting-attack-bonus ?initial :class/attack-level-divisor ?divisor
                       :class/attack-rounding :rounding/down) ?entry]]
             db
             #"(?ms)^Character Classes •17\h*\n(.*?)^Choosing A Class and Focus$"
             #"(?ms)^(Expert|Warrior|Psychic|Adventurer)\n(.*?)^((?:Class Abilities|Partial Expert)\n.*?)^Hit Points and Attack Bonus\n(.*?)(?=^(?:Psychic|Adventurer|18• Character Classes)$|\z)"
             #"(?ms)^(Class Abilities|Partial \w+)\n(.*?)(?=^Partial \w+$|\z)"
             prose
             #"roll (\d+d\d+(?:\+\d+)?) and add your (\w+) modifier, to a minimum of (\d+)"
             #"\+(\d+) at first level")]
    (resource #'classes
              (assoc (introduction db (:classes introductions))
                     :collection/items items))))

(comment
  (classes db))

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
   :query/pages [20 23] :query/kind :entities
   :resource/kind :collection :resource/entity :focus}
  [db]
  (let [items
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
               [(com.shc.stars-without-numbers.chapters/label-ident "focus" ?name) ?id]
               (or-join [?id ?description ?limits]
                 (and [(= ?id :focus/psychic-training)]
                      [(clojure.string/includes? ?description "Psychic or have taken the Partial Psychic")]
                      [(clojure.string/includes? ?description "discipline you initially chose") ?restricted]
                      [(hash-map :focus/required-classes #{:class/psychic :class/partial-psychic}
                                 :focus/partial-psychic-initial-only? ?restricted) ?limits])
                 (and [(= ?id :focus/wild-psychic-talent)]
                      [(clojure.string/includes? ?description "Psychics and Partial Psychics cannot take")]
                      [(hash-map :focus/excluded-classes #{:class/psychic :class/partial-psychic}
                                 :focus/psychic? false :focus/torching? false) ?limits])
                 (and [(= ?id :focus/specialist)]
                      [(clojure.string/includes? ?description "more than once for different skills")]
                      [(hash-map :focus/repeatable-for-different-skills? true) ?limits])
                 (and [(= ?id :focus/unique-gift)]
                      [(clojure.string/includes? ?description "up to the GM")]
                      [(hash-map :focus/gm-defined? true :focus/may-require-system-strain? true) ?limits])
                 (and [(not (contains? #{:focus/psychic-training :focus/wild-psychic-talent
                                         :focus/specialist :focus/unique-gift} ?id))]
                      [(hash-map) ?limits]))
               [(assoc ?limits :db/ident ?id :focus/name ?name
                       :focus/description ?description :focus/levels ?levels) ?entry]]
             db #"(?ms)^The Focus List\n(.*?)^PCs and Languages$"
             #"(?ms)^([A-Z]\w*(?: [A-Z]\w+)*)\h*\n(.*?)(?=^(?:[A-Z]\w*(?: [A-Z]\w+)*\h*$|Foci •|22•)|\z)"
             #"(?m)^Level \d+: " level-query level-pattern prose)]
    (resource #'foci
              (assoc (introduction db (:foci introductions))
                     :collection/items items))))

(comment
  (foci db))

(defn- combat-skill-names [growth]
  (let [[_ names] (re-find #"“Any Combat” mean that you can pick either ([^.]+?) as you choose"
                           (:resource/description growth))]
    (set (str/split names #", (?:or )?"))))

(defn class-abilities
  "One record per full or partial class that grants abilities. Adventurers choose two partials."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [17 18] :query/kind :entities
   :resource/kind :collection :resource/entity :class-ability :resource/name "Class Abilities"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in [?class ...] ?focus ?attack ?hp ?effort ?skills ?combat
               :where
               [(get ?class :class/abilities) [[?heading ?text]]]
               (or-join [?class ?heading ?id]
                 (and [(= ?heading "Class Abilities")] [(get ?class :db/ident) ?id])
                 (and [(not= ?heading "Class Abilities")]
                      [(com.shc.stars-without-numbers.chapters/label-ident "class" ?heading) ?id]))

               ;; The free focus is additional to the unrestricted pick on page 19.
               (or-join [?id ?text ?facts]
                 (and [(re-find ?focus ?text) [_ ?kind]]
                      [(keyword "focus" ?kind) ?category]
                      [(hash-map :ability/extra-focus-levels 1 :ability/focus-category ?category
                                 :ability/background-related? true) ?grant]
                      (or-join [?id ?text ?kind ?extra]
                        (and [(= ?id :class/warrior)]
                             [(clojure.string/includes? ?text "Once per scene, as an Instant ability")]
                             [(clojure.string/includes? ?text "two extra maximum hit points")]
                             [(clojure.string/includes? ?text "after the dice are rolled") ?after]
                             [(clojure.string/includes? ?text "negate a successful attack roll") ?negate]
                             [(clojure.string/includes? ?text "turn a missed attack roll") ?hit]
                             [(clojure.string/includes? ?text "effects without an attack roll") ?requires-roll]
                             [(clojure.string/includes? ?text "environmental damage") ?environment]
                             [(clojure.string/includes? ?text "hits on a vehicle") ?vehicle]
                             [(hash-map :warrior/uses-per-scene 1 :warrior/action :action/instant
                                        :warrior/after-roll? ?after :warrior/negate-hit? ?negate
                                        :warrior/convert-miss? ?hit :warrior/requires-attack-roll? ?requires-roll
                                        :warrior/excludes-environmental-damage? ?environment
                                        :warrior/excludes-vehicle-hits? ?vehicle :ability/hp-per-level 2) ?extra])
                        (and [(= ?id :class/partial-warrior)]
                             [(re-find ?attack ?text) [_ ?amount]]
                             [(parse-long ?amount) ?points]
                             [(re-find ?hp ?text) [_ ?digits]]
                             [(parse-long ?digits) ?bonus]
                             [(hash-map :ability/hp-per-level ?bonus
                                        :ability/attack-bonus ?points :ability/attack-levels #{1 5}) ?extra])
                        (and [(= ?kind "non-combat")]
                             [(q [:find (distinct ?ref) .
                                  :in [?skill ...] ?excluded
                                  :where
                                  [(get ?skill :skill/name) ?name]
                                  [(not (contains? ?excluded ?name))]
                                  [(get ?skill :db/ident) ?ref]]
                                 ?skills ?combat) ?allowed]
                             [(hash-map :ability/extra-skill-points-per-level 1
                                        :ability/eligible-skills ?allowed) ?expert]
                             (or-join [?id ?text ?expert ?extra]
                               (and [(= ?id :class/expert)]
                                    [(clojure.string/includes? ?text "reroll a failed skill check")]
                                    [(clojure.string/includes? ?text "taking the new roll if it’s better") ?better]
                                    [(assoc ?expert :expert/failed-check-rerolls-per-scene 1
                                                    :expert/keep-better? ?better) ?extra])
                               (and [(= ?id :class/partial-expert)] [(identity ?expert) ?extra]))))
                      [(merge ?grant ?extra) ?facts])
                 (and [(re-find ?effort ?text) [_ ?base ?first ?second ?minimum]]
                      [(parse-long ?base) ?points]
                      [(parse-long ?minimum) ?floor]
                      [(com.shc.stars-without-numbers.chapters/label-ident "attribute" ?first) ?a]
                      [(com.shc.stars-without-numbers.chapters/label-ident "attribute" ?second) ?b]
                      [(hash-set ?a ?b) ?attributes]
                      [(hash-map :psychic/effort-base ?points :psychic/effort-minimum ?floor
                                 :psychic/best-modifier-from ?attributes :psychic/starting-level 0) ?effort-rule]
                      (or-join [?id ?text ?effort-rule ?facts]
                        (and [(= ?id :class/psychic)]
                             [(clojure.string/includes? ?text "choose any two psychic skills")]
                             [(assoc ?effort-rule :psychic/restricted? false :psychic/skill-picks 2
                                     :psychic/effort-skill :psychic/highest
                                     :psychic/repeat-level 1 :psychic/free-technique-level-on-repeat 1) ?facts])
                        (and [(= ?id :class/partial-psychic)]
                             [(clojure.string/includes? ?text "Pick one psychic discipline")]
                             [(assoc ?effort-rule :psychic/restricted? true :psychic/skill-picks 1
                                     :psychic/effort-skill :psychic/initial-discipline) ?facts]))))
               [(assoc ?facts :ability/class ?id) ?entry]]
             (:collection/items (classes db))
             #"free level in a (non-combat|combat)(?:-related)? focus"
             #"Gain \+(\d+) to your attack bonus at first and fifth levels"
             #"Gain (\d+) extra maximum hit points each level"
             #"maximum Effort (?:equals|is equal to) (\d+) plus .*?your (\w+) or (\w+) modifiers.*?(?:minimum of|lower than) (\d+)"
             (:collection/items (skills db))
             (combat-skill-names (introduction db (:attribute-growth-rules introductions))))]
    (when-not (= 6 (count items))
      (throw (ex-info "Incomplete full or partial class abilities" {:classes (mapv :ability/class items)})))
    (resource #'class-abilities :collection/items items)))

(comment
  (class-abilities db))

;; Build the shared page 8 index once per query, before expanding the outcomes.
(def ^:private skill-catalog-query
  '[:find [?ids ?groups]
    :in $ ?list ?before ?after ?label? ?combat
    :where
    [(q ?list $ ?before ?label?) [_ ?standard]]
    [(q ?list $ ?after ?label?) [_ ?psychic]]
    [(concat ?standard ?psychic) ?all]
    [(q [:find ?name ?id
         :in [?skill ...]
         :where
         [(get ?skill :skill/name) ?name]
         [(get ?skill :db/ident) ?id]]
        ?all) ?pairs]
    [(into {} ?pairs) ?ids]
    [(q [:find (distinct ?name) .
         :in [?skill ...]
         :where [(get ?skill :skill/name) ?name]]
        ?standard) ?ordinary]
    [(q [:find (distinct ?name) .
         :in [?skill ...]
         :where [(get ?skill :skill/name) ?name]]
        ?psychic) ?disciplines]
    [(clojure.set/difference ?ordinary ?combat) ?noncombat]
    [(hash-map "Any Skill" ?ordinary
               "Any Combat" ?combat
               "any combat skill" ?combat
               "any psychic skill" ?disciplines
               "a non-combat, non-psychic skill" ?noncombat) ?groups]])

(defn focus-skill-bonuses
  "One record per printed bonus, with the candidate skills before character-specific restrictions."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [20 23] :query/kind :entities
   :resource/kind :collection :resource/entity :focus-bonus :resource/name "The Focus List"}
  [db]
  (let [bonuses
        (d/q '[:find (distinct ?bonus) .
               :in $ ?foci ?pattern ?catalog ?list ?before ?after ?label? ?combat ?separator
               :where
               [(q ?catalog $ ?list ?before ?after ?label? ?combat) [?ids ?groups]]
               [(seq ?foci) [?focus ...]]
               [(get ?focus :db/ident) ?id]
               [(get ?focus :focus/levels) [[?level ?text]]]
               [(re-find ?pattern ?text) [?sentence ?choice]]
               [(clojure.string/split ?choice ?separator) ?named]
               [(get ?groups ?choice ?named) ?names]
               [(q [:find (distinct ?ref) .
                    :in [?option ...] ?index
                    :where [(get ?index ?option :skill/unknown) ?ref]]
                   ?names ?ids) ?skills]
               [(hash-map :focus-bonus/focus ?id :focus-bonus/level ?level
                          :focus-bonus/text ?sentence :focus-bonus/skills ?skills) ?bonus]]
             db (:collection/items (foci db))
             #"^Gain ([^.]+?) as a bonus(?: skill)?\."
             skill-catalog-query skill-list-query < > #(str/ends-with? % ":")
             (combat-skill-names (introduction db (:attribute-growth-rules introductions))) #" or ")]
    (doseq [{:focus-bonus/keys [skills text]} bonuses]
      (when (or (empty? skills) (contains? skills :skill/unknown))
        (throw (ex-info "Unrecognized focus bonus" {:text text}))))
    (resource #'focus-skill-bonuses
              {:collection/items bonuses
               :focus-bonus/picks 1
               :focus-bonus/creation-rule :swn.rule/skill-training
               :focus-bonus/advancement-rule :swn.rule/focus-advancement})))

(comment
  (focus-skill-bonuses db))

(defn focus-selection-rules
  "General starting allowance. Extra picks belong to the class abilities."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [19 19] :query/kind :entities
   :resource/kind :rule :resource/entity :focus :resource/name "Choosing a Focus"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in ?text
               :where
               [(clojure.string/includes? ?text "Beginning PCs can pick one level of focus")]
               [(clojure.string/includes? ?text "benefits of a focus stack") ?stack]
               [(clojure.string/includes? ?text "including level 2 in their initial choice") ?upgrade]
               [(clojure.string/includes? ?text "Unless indicated otherwise a focus can be taken only once")]
               [(hash-map :db/ident :swn.rule/focus-selection :focus/starting-levels 1
                          :focus/levels-stack? ?stack :focus/extra-pick-can-upgrade? ?upgrade
                          :focus/default-picks-per-focus 1) ?rule]]
             (:resource/description (introduction db (:foci introductions))))]
    (when-not rule (throw (ex-info "Missing focus selection rules" {:page 19})))
    (resource #'focus-selection-rules rule)))

(comment
  (focus-selection-rules db))

(defn focus-benefits
  "Level-specific facts, joined to the printed text by focus and level.
   Skill choices are in focus-skill-bonuses. Unique Gift is GM-defined."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [20 23] :query/kind :entities
   :resource/kind :collection :resource/entity :focus-benefit :resource/name "The Focus List"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in [?focus ...] ?die ?integer ?signed ?ac ?tech ?punch ?drive ?level-pattern
               :where
               [(get ?focus :db/ident) ?id]
               [(get ?focus :focus/description) ?intro]
               [(get ?focus :focus/levels) ?levels]
               [(get ?levels 1) ?one]
               [(get ?levels 2) ?two]
               (or-join [?id ?intro ?one ?two ?first ?second]
                 (and [(= ?id :focus/alert)]
                      [(clojure.string/includes? ?one "cannot be surprised") ?immune]
                      [(clojure.string/includes? ?one "roll twice and take the best result")]
                      [(clojure.string/includes? ?two "always act first") ?first-in-round]
                      [(hash-map :initiative/surprise-immunity? ?immune :initiative/execution-immunity? true
                                 :initiative/rolls 2 :initiative/keep-best? true) ?first]
                      [(hash-map :initiative/first? ?first-in-round
                                 :initiative/exception-focus :focus/alert) ?second])

                 (and [(= ?id :focus/armsman)]
                      [(re-find ?tech ?two) [_ ?tl]]
                      [(parse-long ?tl) ?rating]
                      [(re-find ?die ?two) ?damage]
                      [(hash-map :weapon/types #{:weapon/melee :weapon/thrown}
                                 :weapon/draw-action :action/instant :weapon/sheathe-action :action/instant
                                 :damage/skill :skill/stab :shock/bonus-skill :skill/stab
                                 :shock/requires-existing-shock? true
                                 :thrown/incompatible-focus :focus/gunslinger) ?first]
                      [(hash-map :armor/effective-tech-level ?rating
                                 :armor/weapon-types #{:weapon/primitive-melee :weapon/primitive-thrown}
                                 :miss/damage ?damage :miss/add-shock? true :miss/melee-only? true
                                 :miss/excluded-skill :skill/punch) ?second])

                 (and [(= ?id :focus/assassin)]
                      [(clojure.string/includes? ?one "point-blank ranged attacks") ?point-blank]
                      [(clojure.string/includes? ?two "split this Move action") ?split]
                      [(hash-map :concealment/maximum-size "knife or pistol"
                                 :concealment/draw-action :action/on-turn
                                 :concealment/defeated-by "strip search"
                                 :surprise/automatic-hit-at-point-blank? ?point-blank
                                 :surprise/requires-concealed-weapon? true) ?first]
                      [(hash-map :execution/move-same-round? true :execution/split-move? ?split
                                 :execution/bypass-bodyguards? true :execution/bypass-physical-barriers? false) ?second])

                 (and [(= ?id :focus/authority)]
                      [(clojure.string/includes? ?one "Once per day")]
                      [(re-find ?signed ?two) ?digits]
                      [(parse-long ?digits) ?bonus]
                      [(hash-map :request/uses-per-day 1 :request/attribute :attribute/charisma
                                 :request/skill :skill/lead :request/difficulty :npc/morale
                                 :request/permits-hostile-target? false :request/permits-harm? false
                                 :request/permits-extremely-uncharacteristic? false) ?first]
                      [(hash-map :follower/npc-only? true :follower/voluntary? true
                                 :follower/direct-leadership? true :follower/morale-skill :skill/lead
                                 :follower/hit-bonus-skill :skill/lead :follower/check-bonus ?bonus) ?second])

                 (and [(= ?id :focus/close-combatant)]
                      [(re-find ?ac ?two) [_ ?digits]]
                      [(parse-long ?digits) ?rating]
                      [(hash-map :melee/pistol-penalty? false :melee/shock-immunity? true) ?first]
                      [(hash-map :shock/effective-ac ?rating :shock/melee-only? true
                                 :withdrawal/action :action/on-turn :withdrawal/free? true) ?second])

                 (and [(= ?id :focus/connected)]
                      [(clojure.string/includes? ?one "at least a week")]
                      [(clojure.string/includes? ?two "Once per game session")]
                      [(hash-map :contacts/minimum-weeks 1 :contacts/entirely-hostile? false
                                 :contacts/favors-per-day 1 :contacts/gm-decides-scope? true) ?first]
                      [(hash-map :contacts/meetings-per-session 1 :contacts/requires-plausibility? true
                                 :contacts/player-chooses-time-and-place? true :contacts/gm-chooses-person? true) ?second])

                 (and [(= ?id :focus/die-hard)]
                      [(re-find ?integer ?one) ?digits]
                      [(parse-long ?digits) ?points]
                      [(clojure.string/includes? ?one "retroactively") ?retroactive]
                      [(clojure.string/includes? ?two "first time each day")]
                      [(hash-map :ability/hp-per-level ?points :hp/retroactive? ?retroactive
                                 :hp/automatic-stabilization? true :hp/excludes-heavy-weapons? true) ?first]
                      [(hash-map :hp/survivals-per-day 1 :hp/injury-threshold 0 :hp/remaining 1
                                 :hp/excludes-heavy-weapons? true :hp/excludes-similar-trauma? true) ?second])

                 (and [(= ?id :focus/diplomat)]
                      [(re-find ?integer ?one) ?digits]
                      [(parse-long ?digits) ?reroll]
                      [(clojure.string/includes? ?two "at least thirty seconds")]
                      [(hash-map :language/common-sector-languages? true :language/working-weeks 1
                                 :language/fluency-months 1 :check/reroll-face ?reroll
                                 :check/scopes #{:check/negotiation :check/diplomacy}) ?first]
                      [(hash-map :reaction/uses-per-session 1 :reaction/minimum-seconds 30
                                 :reaction/steps-toward-friendly 1 :reaction/intelligent-npc? true) ?second])

                 (and [(= ?id :focus/gunslinger)]
                      [(re-find ?die ?two) ?damage]
                      [(clojure.string/includes? ?two "Once per round")]
                      [(hash-map :weapon/types #{:weapon/ranged :weapon/thrown}
                                 :weapon/draw-action :action/on-turn :weapon/holster-action :action/on-turn
                                 :damage/skill :skill/shoot :thrown/incompatible-focus :focus/armsman) ?first]
                      [(hash-map :reload/uses-per-round 1 :reload/maximum-rounds 1
                                 :reload/action :action/on-turn :miss/skill :skill/shoot :miss/damage ?damage) ?second])

                 (and [(= ?id :focus/hacker)]
                      [(re-find ?die ?one) ?pool]
                      [(re-find ?die ?two) ?duration]
                      [(re-seq ?integer ?two) ?values]
                      [(last ?values) ?digits]
                      [(parse-long ?digits) ?minutes]
                      [(hash-map :check/scopes #{:check/hacking} :check/dice ?pool :check/drop-lowest 1) ?first]
                      [(hash-map :hack/duration-die ?duration :hack/duration-skill :skill/program
                                 :hack/minutes-per-unit ?minutes :hack/always-familiar? true
                                 :hack/requires-protocols? false) ?second])

                 (and [(= ?id :focus/healer)]
                      [(re-find ?die ?one) ?pool]
                      [(re-find ?die ?two) ?healing]
                      [(clojure.string/includes? ?two "twice as many hit points")]
                      [(hash-map :check/skill :skill/heal :check/dice ?pool :check/drop-lowest 1
                                 :stabilize/adjacent-only? true :stabilize/targets-per-round 1
                                 :stabilize/action :action/on-turn) ?first]
                      [(hash-map :healing/technology-multiplier 2 :first-aid/die ?healing
                                 :first-aid/skill :skill/heal :first-aid/minutes 10
                                 :first-aid/group? true :first-aid/uses-per-target-per-day 1) ?second])

                 (and [(= ?id :focus/henchkeeper)]
                      [(re-find ?integer ?one) ?digits]
                      [(parse-long ?digits) ?hours]
                      [(clojure.string/includes? ?one "every three character levels")]
                      [(hash-map :henchmen/recruitment-hours ?hours :henchmen/requires-availability? true
                                 :henchmen/levels-per-henchman 3 :henchmen/rounding :rounding/up
                                 :henchmen/profile "Peaceful Humans" :henchmen/self-defense-only? true) ?first]
                      [(hash-map :henchmen/profile "Martial Humans" :henchmen/fight-unless-overwhelmed? true
                                 :henchmen/skilled-recruits-require-favor? true) ?second])

                 (and [(= ?id :focus/ironhide)]
                      [(re-find ?integer ?one) ?digits]
                      [(parse-long ?digits) ?base]
                      [(clojure.string/includes? ?one "half your character level, rounded up")]
                      [(clojure.string/includes? ?intro "don’t stack with armor")]
                      [(hash-map :armor/base-ac ?base :armor/level-divisor 2 :armor/rounding :rounding/up
                                 :armor/stacks-with-armor? false :armor/dexterity-applies? true
                                 :armor/shield-applies? true) ?first]
                      [(hash-map :armor/immunities #{:weapon/unarmed :weapon/primitive}
                                 :armor/immunity-equivalent "powered armor") ?second])

                 (and [(= ?id :focus/psychic-training)]
                      [(re-seq ?level-pattern ?one) [?skill ?technique]]
                      [(second ?skill) ?required]
                      [(second ?technique) ?free]
                      [(parse-long ?required) ?skill-level]
                      [(parse-long ?free) ?technique-level]
                      [(clojure.string/includes? ?two "retroactively") ?retroactive]
                      [(hash-map :psychic/effort-bonus 1 :psychic/free-technique-at-skill-level ?skill-level
                                 :psychic/free-technique-level ?technique-level :psychic/same-discipline? true) ?first]
                      [(hash-map :psychic/points-per-level 1 :psychic/retroactive? ?retroactive
                                 :psychic/points-bankable? true :psychic/same-discipline? true
                                 :psychic/point-uses #{:psychic/skill :psychic/technique}) ?second])

                 (and [(= ?id :focus/savage-fray)]
                      [(clojure.string/includes? ?one "end of your turn")]
                      [(clojure.string/includes? ?two "first melee hit in a round")]
                      [(hash-map :shock/end-of-turn? true :shock/adjacent-enemies? true
                                 :shock/only-unattacked? true :shock/respects-ac? true) ?first]
                      [(hash-map :melee/other-attackers-miss-after-first-hit? true
                                 :melee/first-attacker-can-continue? true
                                 :melee/resets-each-round? true) ?second])

                 (and [(= ?id :focus/shocking-assault)]
                      [(re-find ?ac ?one) [_ ?digits]]
                      [(parse-long ?digits) ?rating]
                      [(re-find ?signed ?two) ?amount]
                      [(parse-long ?amount) ?bonus]
                      [(hash-map :shock/effective-ac ?rating :shock/requires-capable-weapon? true) ?first]
                      [(hash-map :shock/bonus ?bonus :shock/weapon-types #{:weapon/melee :weapon/unarmed}
                                 :shock/minimum-hit-damage? true) ?second])

                 (and [(= ?id :focus/sniper)]
                      [(re-find ?die ?one) ?pool]
                      [(re-find ?signed ?two) ?digits]
                      [(parse-long ?digits) ?penalty]
                      [(hash-map :check/scopes #{:check/execution-attack :check/target-shooting}
                                 :check/dice ?pool :check/drop-lowest 1
                                 :execution/weapon-types #{:weapon/firearm :weapon/bow}) ?first]
                      [(hash-map :execution/physical-save-modifier ?penalty
                                 :execution/successful-save-damage-multiplier 2) ?second])

                 (and [(= ?id :focus/specialist)]
                      [(re-find ?die ?one) ?low]
                      [(re-find ?die ?two) ?high]
                      [(clojure.string/includes? ?two "drop the two lowest")]
                      [(hash-map :check/chosen-skill? true :check/dice ?low :check/drop-lowest 1) ?first]
                      [(hash-map :check/chosen-skill? true :check/dice ?high :check/drop-lowest 2) ?second])

                 (and [(= ?id :focus/star-captain)]
                      [(clojure.string/includes? ?intro "must take the captain’s role")]
                      [(re-find ?integer ?one) ?points]
                      [(parse-long ?points) ?command]
                      [(re-find ?integer ?two) ?percent]
                      [(parse-long ?percent) ?hp]
                      [(hash-map :ship/requires-captain? true :ship/extra-command-points-per-turn ?command) ?first]
                      [(hash-map :ship/temporary-hp-percent ?hp :ship/temporary-hp-spent-first? true
                                 :ship/temporary-hp-per-combat? true :ship/crises-per-engagement 1
                                 :ship/crisis-action :action/instant :ship/requires-explanation? true) ?second])

                 (and [(= ?id :focus/starfarer)]
                      [(re-find ?integer ?one) ?digits]
                      [(parse-long ?digits) ?difficulty]
                      [(re-find ?drive ?two) [_ ?maximum]]
                      [(parse-long ?maximum) ?cap]
                      [(hash-map :spike-drill/automatic-success-through ?difficulty) ?first]
                      [(hash-map :spike-drill/pilot-multiplier 2 :spike-drill/drive-bonus 1
                                 :spike-drill/drive-maximum ?cap :spike-drill/time-divisor 2) ?second])

                 (and [(= ?id :focus/tinker)]
                      [(clojure.string/includes? ?one "Maintenance score is doubled")]
                      [(clojure.string/includes? ?two "one fewer pretech salvage part")]
                      [(hash-map :mods/maintenance-multiplier 2 :mods/credit-divisor 2
                                 :mods/types #{:mods/ship :mods/gear}) ?first]
                      [(hash-map :mods/fix-bonus 1 :mods/advanced-salvage-reduction 1
                                 :mods/salvage-minimum 0) ?second])

                 (and [(= ?id :focus/unarmed-combatant)]
                      [(q [:find (distinct ?row) .
                           :in ?body ?pattern
                           :where
                           [(re-seq ?pattern ?body) [[_ ?n ?damage]]]
                           [(parse-long ?n) ?level]
                           [(hash-map :skill/level ?level :unarmed/damage ?damage) ?row]]
                          ?one ?punch) ?damage-by-level]
                      [(re-find ?ac ?one) [_ ?digits]]
                      [(parse-long ?digits) ?rating]
                      [(re-find ?tech ?two) [_ ?tl]]
                      [(parse-long ?tl) ?technology]
                      [(re-find ?die ?two) ?damage]
                      [(hash-map :unarmed/damage-by-level ?damage-by-level :unarmed/free-hands-to-engage 1
                                 :shock/skill :skill/punch :shock/minimum-skill-level 1
                                 :shock/maximum-ac ?rating :shock/add-skill-twice? false) ?first]
                      [(hash-map :armor/effective-tech-level ?technology :armor/weapon-types #{:weapon/unarmed}
                                 :miss/skill :skill/punch :miss/damage ?damage) ?second])

                 (and [(= ?id :focus/wanderer)]
                      [(clojure.string/includes? ?one "no more than an hour")]
                      [(re-find ?die ?two) ?hours]
                      [(hash-map :travel/basic-common-languages? true :travel/free-group-passage? true
                                 :travel/traffic-required? true :travel/search-hours 1
                                 :travel/work-may-be-required? true) ?first]
                      [(hash-map :travel/paperwork-hours-die ?hours :travel/at-least-charter-speed? true
                                 :travel/wanted-check-attribute :attribute/intelligence
                                 :travel/wanted-check-skill :skill/administer
                                 :travel/opposing-attribute :attribute/wisdom :travel/opposing-skill :skill/notice) ?second])

                 (and [(= ?id :focus/wild-psychic-talent)]
                      [(clojure.string/includes? ?two "maximum Effort of two points")]
                      [(re-seq ?level-pattern ?one) [?core ?technique]]
                      [(second ?core) ?core-digits]
                      [(second ?technique) ?technique-digits]
                      [(parse-long ?core-digits) ?core-level]
                      [(parse-long ?technique-digits) ?technique-level]
                      [(hash-map :wild/effort 1 :wild/ability-picks 1 :wild/core-level ?core-level
                                 :wild/technique-level ?technique-level :wild/standalone-required? true) ?first]
                      [(hash-map :wild/effort 2 :wild/ability-picks 1 :wild/core-level ?core-level
                                 :wild/technique-level ?technique-level :wild/may-augment-first? true) ?second]))
               [(hash-map 1 ?first 2 ?second) ?benefits]
               [(seq ?levels) [[?level ?text]]]
               [(get ?benefits ?level) ?facts]
               [(assoc ?facts :focus-benefit/focus ?id :focus-benefit/level ?level
                       :focus-benefit/text ?text) ?entry]]
             (:collection/items (foci db))
             #"\d+d\d+(?:\+\d+)?" #"\d+" #"[+-]\d+" #"AC (\d+)" #"TL(\d+)"
             #"level-(\d+)(?:,? they do | does )(\d+d\d+(?:\+\d+)?)"
             #"maximum of drive-(\d+)" #"level-(\d+)")]
    (when-not (= 48 (count items))
      (throw (ex-info "Expected both levels of the 24 leveled Free Edition foci"
                      {:levels (count items)})))
    (resource #'focus-benefits :collection/items items)))

(comment
  (focus-benefits db))

(defn equipment-packages
  "Each starting package occupies its own PDF text object."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [25 25] :query/kind :entities
   :resource/kind :collection :resource/entity :equipment-package}
  [db]
  (let [items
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
             db page-runs keyword? #"[A-Z][a-z]+")]
    (resource #'equipment-packages
              (assoc (introduction db (:equipment-packages introductions))
                     :collection/items items))))

(comment
  (equipment-packages db))

(defn class-and-style-table
  "Quick creation d8, including the six scores and signed modifiers."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [26 26] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :class}
  [db]
  (resource #'class-and-style-table
      (dice-table "Class and Style"
              (d/q '[:find [?die (distinct ?entry)]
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
                     [(hash-map :table/roll ?roll :class/name ?class :class/style ?style
                                :class/attributes ?attributes :class/hp ?hp :class/attack-bonus ?attack) ?entry]]
                   db #"(?m)^(d\d+) Class and Style (.+) HP Atk. Bon.\n((?:\d .+\n)+)"
                   #"(?m)^(\d) (\w+) \((\w+)\) (.+) (\S+) ([+-]\d+)$"
                   #"(\d+) \(([+-]\d+)\)" #" " normalize-label)
                  "Str" "Dex" "Con" "Int" "Wis" "Cha" "HP" "Atk. Bon.")))

(comment
  (class-and-style-table db))

(defn background-skills-table
  "Quick creation d20. Keep choices such as Shoot or Trade-0 intact."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [26 26] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :background}
  [db]
  (resource #'background-skills-table
      (dice-table "Background Skills"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?table ?row ?separator
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?table ?text) [_ ?die ?rows]]
                     [(re-seq ?row ?rows) [[_ ?face ?name ?raw]]]
                     [(parse-long ?face) ?roll]
                     [(clojure.string/split ?raw ?separator) ?skills]
                     [(com.shc.stars-without-numbers.chapters/quick-skill-actions ?skills) ?actions]
                     [(hash-map :table/roll ?roll :background/quick-actions ?actions
                                :background/name ?name :background/quick-skills ?skills) ?entry]]
                   db #"(?m)^(d\d+) Background Skills\n((?:\d.+\n)+)" #"(?m)^(\d+) (\w+) (.+)$" #"[,.] "))))

(comment
  (background-skills-table db))

(defn psychic-skill-table
  "Quick creation d6."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [26 26] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :skill}
  [db]
  (resource #'psychic-skill-table
      (assoc (dice-table "Psychic Skill"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?table ?row
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?table ?text) [_ ?die ?rows]]
                     [(re-seq ?row ?rows) [[_ ?face ?name ?digits ?description]]]
                     [(parse-long ?face) ?roll]
                     [(parse-long ?digits) ?level]
                     [(str ?name "-" ?digits) ?label]
                     [(com.shc.stars-without-numbers.chapters/label-ident "training" ?label) ?action]
                     [(hash-map :table/roll ?roll :table/action ?action :skill/name ?name
                                :skill/level ?level :skill/description ?description) ?entry]]
                   db #"(?m)^(d\d+) Psychic Skill\n((?:\d.+\n)+)" #"(?m)^(\d) (\w+)-(\d+), (.+)$"))
             :psychic/class "Psychic"
             :psychic/picks 2
             :psychic/repeat-level 1
             :psychic/free-technique-level-on-repeat 1)))

(comment
  (psychic-skill-table db))

(defn quick-focus-table
  "The d6 for each style. Psychics receive one focus per roll, others two."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [27 27] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :focus
   :resource/name "Quick Character Creation"}
  [db]
  (resource #'quick-focus-table :table/tables
      (into #{}
            (map (fn [[die class style rows]]
                   (assoc (dice-table "Class" [die rows]) :class/name class :class/style style
                          :table/columns ["Class" "1" "2" "3" "4" "5" "6"])))
            (d/q '[:find ?die ?class ?style (distinct ?entry)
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
                   [(hash-map :table/roll ?roll :class/name ?class
                              :class/style ?style :class/foci ?foci) ?entry]]
                 db page-runs #(not= % "Class") #(and (string? %) (not (str/starts-with? % "Now roll")))
                 #(re-matches #"(\w+) \((\w+)\)" %)))))

(comment
  (quick-focus-table db))

(defn bonus-skill-table
  "The last d20 outcome is an upgrade instead of a named skill."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [27 27] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'bonus-skill-table
      (dice-table "Bonus Skill"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?table ?row ?skill
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?table ?text) [_ ?die ?rows]]
                     [(re-seq ?row ?rows) [[_ ?face ?result]]]
                     [(parse-long ?face) ?roll]
                     (or-join [?roll ?result ?entry]
                       (and [(re-matches ?skill ?result) [_ ?name ?description]]
                            [(com.shc.stars-without-numbers.chapters/label-ident "training" ?name) ?action]
                            [(hash-map :table/roll ?roll :table/action ?action :skill/name ?name
                                       :skill/description ?description) ?entry])
                       (and [(not (clojure.string/includes? ?result ":"))]
                            [(com.shc.stars-without-numbers.chapters/label-ident "training" ?result) ?action]
                            [(hash-map :table/roll ?roll :table/action ?action :table/result ?result) ?entry]))]
                   db #"(?m)^(d\d+) Bonus Skill\n((?:\d.+\n)+)" #"(?m)^(\d+) (.+)$" #"(\w+): (.+)"))))

(comment
  (bonus-skill-table db))

(defn training-actions
  "Character creation only. A fixed quick skill, a gain and an upgrade
   have different prerequisites even when they mention the same skill."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [4 27] :query/kind :entities
   :resource/kind :collection :resource/entity :action
   :resource/name "Training Skills and Attributes"}
  [db]
  (let [growth (attribute-growth-rules db)
        [labels actions]
        (d/q '[:find [?labels (distinct ?action)]
               :in $ ?backgrounds ?quick ?psychic-rows ?bonus-rows
                   ?catalog ?list ?before ?after ?label? ?combat ?separator ?growth ?upgrade ?skill
               :where
               [(q ?catalog $ ?list ?before ?after ?label? ?combat) [?ids ?groups]]
               ;; Deduplicate the printed outcomes before resolving any choices.
               [(q [:find (distinct ?text) .
                    :in ?details ?packages ?disciplines ?bonuses
                    :where
                    (or-join [?text]
                      (and [(seq ?details) [?bg ...]]
                           [(get ?bg :background/free-skill) ?text])
                      (and [(concat ?details ?packages) [?bg ...]]
                           [(get ?bg :background/quick-skills) [?text ...]])
                      (and [(seq ?details) [?bg ...]]
                           (or-join [?bg ?table]
                             [(get ?bg :background/growth) ?table]
                             [(get ?bg :background/learning) ?table])
                           [(get ?table :table/rows) [?row ...]]
                           [(get ?row :table/result) ?text])
                      (and [(seq ?disciplines) [?row ...]]
                           [(get ?row :skill/name) ?name]
                           [(get ?row :skill/level) ?level]
                           [(str ?name "-" ?level) ?text])
                      (and [(seq ?bonuses) [?row ...]]
                           (or-join [?row ?text]
                             [(get ?row :skill/name) ?text]
                             [(get ?row :table/result) ?text])))]
                   ?backgrounds ?quick ?psychic-rows ?bonus-rows) ?labels]
               [(seq ?labels) [?label ...]]
               [(com.shc.stars-without-numbers.chapters/label-ident "training" ?label) ?id]
               (or-join [?label ?id ?ids ?groups ?action]
                 (and [(re-matches ?growth ?label) [_ ?digits ?group]]
                      [(parse-long ?digits) ?points]
                      [(com.shc.stars-without-numbers.chapters/label-ident "attribute-group" ?group) ?ref]
                      [(hash-map :db/ident ?id :action/name ?label :action/type :action/increase-attribute
                                 :action/points ?points :action/attribute-group ?ref
                                 :action/rule :swn.rule/attribute-growth) ?action])
                 (and [(re-matches ?upgrade ?label) [_ ?from ?to]]
                      [(parse-long ?from) ?required]
                      [(parse-long ?to) ?level]
                      [(hash-map :db/ident ?id :action/name ?label :action/type :action/upgrade-skill
                                 :action/required-level ?required :action/level ?level) ?action])
                 (and [(re-matches ?skill ?label) [_ ?name ?suffix]]
                      (or-join [?suffix ?effect]
                        (and [(empty? ?suffix)]
                             [(hash-map :action/type :action/gain-skill
                                        :action/rule :swn.rule/skill-training) ?effect])
                        (and [(seq ?suffix)]
                             [(subs ?suffix 1) ?digits]
                             [(parse-long ?digits) ?level]
                             [(hash-map :action/type :action/start-skill :action/level ?level) ?effect]))
                      [(clojure.string/split ?name ?separator) ?named]
                      [(get ?groups ?name ?named) ?names]
                      [(q [:find (distinct ?ref) .
                           :in [?option ...] ?index
                           :where [(get ?index ?option :skill/unknown) ?ref]]
                          ?names ?ids) ?options]
                      [(assoc ?effect :db/ident ?id :action/name ?label :action/skills ?options) ?action]))]
             db (:collection/items (background-details db))
             (:table/rows (background-skills-table db))
             (:table/rows (psychic-skill-table db))
             (:table/rows (bonus-skill-table db))
             skill-catalog-query skill-list-query < > #(str/ends-with? % ":")
             (combat-skill-names growth) #" or "
             #"\+(\d+) (.+)" #"Change a level-(\d+) skill you have to level-(\d+)"
             #"([A-Za-z ]+)(-\d+|)")]
    (when-not (and (seq labels)
                   (= labels (set (map :action/name actions)))
                   (= (count labels) (count (set (map :db/ident actions))))
                   (every? (set (map :db/ident (:growth/groups growth)))
                           (keep :action/attribute-group actions))
                   (not-any? #{:skill/unknown} (mapcat :action/skills actions)))
      (throw (ex-info "Unrecognized or ambiguous training outcome" {:labels labels})))
    (resource #'training-actions
              {:collection/items actions
               :training/rule {:db/ident :swn.rule/skill-training
                               :training/maximum 1
                               :training/receipts
                               #{{:receipt/number 1 :receipt/level 0}
                                 {:receipt/number 2 :receipt/level 1}
                                 {:receipt/number 3 :receipt/replacement :training/any-skill
                                  :receipt/below-level 1}}}
               :training/pick-count 2 :training/pick-from #{:background/learning}
               :training/excluded-picks #{:training/any-skill}
               :training/maximum-rolls 3 :training/roll-from #{:background/growth :background/learning}
               :training/quick-includes-free? true})))

(comment
  (training-actions db))

(defn- cell-value [s]
  (if (re-matches #"[+-]?\d{1,3}(?:,\d{3})+" s)
    (parse-long (str/replace s "," ""))
    (or (parse-long s) s)))

(comment
  (cell-value "10,000"))

;;; Psionics

(def ^:private discipline-pattern
  #"(?ms)^(3[2468]|4[02])• (\w+)\n\2\n(.*?)^Core Technique- ([^\n]+)\n(.*?)(?=^[^\n]+ Level-[1-4]\h*$)")

(defn disciplines
  "The six disciplines with their introductions and core technique names."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities
   :resource/kind :collection :resource/entity :discipline
   :resource/name "Psionic Disciplines"}
  [db]
  (resource #'disciplines :collection/items
      (d/q '[:find (distinct ?entry) .
             :in $ ?pattern ?subheading ?clean
             :where
             [_ :PDFTextStripper/getText ?text]
             [(re-seq ?pattern ?text) [[_ ?number ?name ?intro ?core _]]]
             [(parse-long ?number) ?page]
             [(clojure.string/split ?intro ?subheading 2) [?body]]
             [(?clean ?body) ?description]
             [(com.shc.stars-without-numbers.chapters/label-ident "discipline" ?name) ?id]
             [(com.shc.stars-without-numbers.chapters/label-ident "skill" ?name) ?skill]
             [(com.shc.stars-without-numbers.chapters/label-ident "technique" ?core) ?core-id]
             [(hash-map :db/ident ?id :discipline/skill ?skill :discipline/core ?core-id
                        :discipline/name ?name :discipline/description ?description
                        :discipline/core-technique ?core :section/page ?page) ?entry]]
           db discipline-pattern
           #"(?m)^(?:System Strain|Bending the Future|Using and Detecting Telepathy)$" prose)))

(comment
  (disciplines db))

(defn core-techniques
  "Each discipline's core technique with integer levels 0 through 4."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities
   :resource/kind :collection :resource/entity :technique
   :resource/name "Core Technique"}
  [db]
  (resource #'core-techniques :collection/items
      (d/q '[:find (distinct ?entry) .
             :in $ ?pattern ?level-start ?levels-query ?levels-pattern ?clean ?motion
             :where
             [_ :PDFTextStripper/getText ?text]
             [(re-seq ?pattern ?text) [[_ ?number ?discipline _ ?name ?body]]]
             [(parse-long ?number) ?page]
             [(clojure.string/split ?body ?level-start 2) [?intro]]
             [(?clean ?intro) ?description]
             [(q ?levels-query ?body ?levels-pattern ?clean) ?pairs]
             [(into (sorted-map) ?pairs) ?levels]
             [(com.shc.stars-without-numbers.chapters/label-ident "technique" ?name) ?id]
             [(com.shc.stars-without-numbers.chapters/label-ident "discipline" ?discipline) ?ref]
             (or-join [?id ?description ?base]
               (and [(= ?id :technique/psychic-succor)]
                    [(clojure.string/includes? ?description "for the rest of that scene") ?repeat]
                    [(hash-map :technique/action :action/main :effort/commitment :effort/day
                               :succor/reuse-within-scene? ?repeat :technique/touch? true
                               :strain/target 1 :strain/mortally-wounded 2) ?base])
               (and [(= ?id :technique/psychic-refinement)]
                    [(hash-map :technique/passive? true) ?base])
               (and [(= ?id :technique/oracle)]
                    [(clojure.string/includes? ?description "a week goes by")]
                    [(hash-map :technique/action :action/main :effort/commitment :effort/day
                               :oracle/vision-seconds 60 :oracle/repeat-days 7
                               :oracle/substantial-change-resets? true) ?base])
               (and [(= ?id :technique/telekinetic-manipulation)]
                    [(re-find ?motion ?description) [_ ?die ?digits]]
                    [(parse-long ?digits) ?speed]
                    [(hash-map :technique/action :action/main :effort/commitment :effort/scene
                               :telekinesis/meters-per-round ?speed :telekinesis/object-damage-per-level ?die
                               :telekinesis/damage-immobile-unliving-only? true
                               :telekinesis/touch-or-unaided-vision? true) ?base])
               (and [(= ?id :technique/telepathic-contact)]
                    [(hash-map :technique/action :action/main :effort/commitment :effort/day
                               :technique/duration :duration/scene :contact/unaided-senses? true
                               :contact/success-blocks-saveable-probes-for-scene? true) ?base])
               (and [(= ?id :technique/personal-apportation)]
                    [(clojure.string/includes? ?description "occupied before or can see")]
                    [(hash-map :technique/action :action/main :effort/commitment :effort/scene
                               :apportation/visited-or-visible? true :apportation/natural-carry-limit? true
                               :apportation/passengers-willing-and-touched? true
                               :apportation/abort-unsafe? true :apportation/abort-spends-action-and-effort? true) ?base]))
             [(assoc ?base :db/ident ?id :technique/discipline-ref ?ref
                        :technique/name ?name :technique/discipline ?discipline
                        :technique/description ?description :technique/levels ?levels
                        :section/page ?page) ?entry]]
           db discipline-pattern #"(?m)^Level-0:" level-query level-pattern prose
           #"does (\d+d\d+) damage per skill level .*?Objects move at (\d+) meters")))

(comment
  (core-techniques db))

(defn techniques
  "Optional techniques by discipline, printed page and required level."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities
   :resource/kind :collection :resource/entity :technique
   :resource/name "Psionic Powers and Techniques"}
  [db]
  (resource #'techniques :collection/items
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
             [(com.shc.stars-without-numbers.chapters/label-ident "technique" ?name) ?id]
             [(com.shc.stars-without-numbers.chapters/label-ident "discipline" ?discipline) ?ref]
             [(hash-map :db/ident ?id :technique/discipline-ref ?ref
                        :technique/name ?name :technique/discipline ?discipline
                        :technique/level ?level :technique/description ?description
                        :section/page ?page) ?entry]]
           db #"(?ms)^(32• Biopsionics\n.*?)^SYSTEMS$"
           #"(?m)^(\w+) •(\d+)\h*$"
           #"(?ms)^(\d+)• (\w+)\n(.*?)(?=^\d+•|\z)"
           #"(?ms)^([^\n]+) Level-([1-4])\h*\n(.*?)(?=^(?:[^\n]+ Level-[1-4]\h*|Biopsionics and Hospitals|Bot Scrapping|Telepathic Control)$|\z)"
           prose)))

(comment
  (techniques db))

(defn core-technique-levels
  "The printed level text and the facts it introduces. Range comparisons use meters."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities
   :resource/kind :collection :resource/entity :technique-level :resource/name "Core Technique"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in [?core ...] ?range ?value ?healing ?bonus ?horizon ?counts ?weights
               :where
               [(get ?core :db/ident) ?id]
               [(get ?core :technique/levels) [[?level ?text]]]
               [(get ?core :section/page) ?page]
               (or-join [?id ?level ?text ?facts]
                 (and [(= ?id :technique/personal-apportation)]
                      [(re-find ?range ?text) [_ ?digits ?unit]]
                      [(?value ?digits) ?distance]
                      [(get {"meters" 1 "kilometers" 1000} ?unit) ?factor]
                      [(* ?distance ?factor) ?meters]
                      [(hash-map :range/meters ?meters) ?facts])
                 (and [(= ?id :technique/personal-apportation)]
                      [(clojure.string/includes? ?text "planet’s surface or near orbit")]
                      [(hash-map :range/scope :range/planet-and-near-orbit) ?facts])
                 (and [(= ?id :technique/psychic-succor)]
                      [(= ?level 0)]
                      [(clojure.string/includes? ?text "within six rounds")]
                      [(hash-map :succor/stabilize? true :succor/rounds-after-collapse 6
                                 :succor/excludes-heavy-weapons? true :succor/excludes-decapitation? true) ?facts])
                 (and [(= ?id :technique/psychic-succor)]
                      [(re-find ?healing ?text) [_ ?prior ?roll]]
                      [(parse-long ?prior) ?inherits]
                      [(hash-map :technique/inherits-level ?inherits :succor/healing ?roll
                                 :succor/act-next-round-on-revival? true) ?facts])
                 (and [(= ?id :technique/oracle)]
                      [(re-find ?horizon ?text) [_ ?amount ?unit]]
                      [(get ?counts ?amount) ?n]
                      [(keyword "time" ?unit) ?period]
                      [(hash-map :oracle/horizon ?n :oracle/unit ?period) ?facts])
                 (and [(= ?id :technique/psychic-refinement)]
                      [(re-find ?bonus ?text) [_ ?digits]]
                      [(parse-long ?digits) ?save]
                      [(zero? ?level) ?detect]
                      [(hash-map :refinement/psionic-save-bonus ?save
                                 :refinement/detect-power-use? true) ?base]
                      (or-join [?detect ?base ?facts]
                        (and [(true? ?detect)] [(identity ?base) ?facts])
                        (and [(false? ?detect)] [(assoc ?base :refinement/inspection-rounds 1) ?facts])))
                 (and [(= ?id :technique/psychic-refinement)]
                      [(clojure.string/includes? ?text "maximum Effort increases by an additional point")]
                      [(hash-map :psychic/effort-bonus 1) ?facts])
                 (and [(= ?id :technique/psychic-refinement)]
                      [(clojure.string/includes? ?text "10 hit points of damage")]
                      [(hash-map :torching/replaces-roll? true :torching/hp-damage 10
                                 :torching/after-activation? true :torching/natural-rest-only? true) ?facts])
                 (and [(= ?id :technique/telekinetic-manipulation)]
                      [(zero? ?level)]
                      [(hash-map :telekinesis/hands 1 :telekinesis/own-strength? true) ?facts])
                 (and [(= ?id :technique/telekinetic-manipulation)]
                      [(re-find ?weights ?text) [_ ?mass]]
                      [(get ?counts ?mass) ?kg]
                      [(hash-map :telekinesis/lift-kg ?kg) ?lift]
                      (or-join [?level ?lift ?facts]
                        (and [(= ?level 1)] [(assoc ?lift :telekinesis/hands 2) ?facts])
                        (and [(= ?level 2)] [(assoc ?lift :telekinesis/breach "light wooden construction") ?facts])
                        (and [(= ?level 3)] [(assoc ?lift :telekinesis/objects-per-skill-level 1) ?facts])
                        (and [(= ?level 4)] [(assoc ?lift :telekinesis/breach "TL4 exterior walls or light stone") ?facts])))
                 (and [(= ?id :technique/telepathic-contact)]
                      [(zero? ?level)]
                      [(hash-map :contact/emotions? true :contact/intense-emotion-word-or-image? true) ?facts])
                 (and [(= ?id :technique/telepathic-contact)]
                      [(= ?level 1)]
                      [(hash-map :contact/language-understanding? true :contact/speech-requires-anatomy? true) ?facts])
                 (and [(= ?id :technique/telepathic-contact)]
                      [(clojure.string/includes? ?text "Mental saving throw")]
                      [(clojure.string/includes? ?text "automatically ended") ?ends]
                      [(get {2 :contact/current-thoughts 3 :contact/single-question 4 :contact/topic-memory}
                            ?level) ?depth]
                      [(hash-map :technique/save :save/mental :contact/depth ?depth
                                 :contact/ends-after-probe? ?ends) ?facts]))
               [(assoc ?facts :technique-level/technique ?id :technique/level ?level
                       :technique-level/text ?text :section/page ?page) ?entry]]
             (:collection/items (core-techniques db))
             #"up to ([\d,]+) (meters|kilometers)" cell-value
             #"As level-(\d+).*?(\d+d\d+\+\d+)" #"\+(\d+)"
             #"^(One|Three) (minute|day|week|month|year)s? into"
             {"One" 1 "Three" 3 "two hundred kilograms" 200 "four hundred kilograms" 400
              "eight hundred kilograms" 800 "a metric ton" 1000}
             #"(two hundred kilograms|four hundred kilograms|eight hundred kilograms|a metric ton)")]
    (when-not (= 30 (count items))
      (throw (ex-info "Incomplete core technique levels" {:counts (frequencies (map :technique-level/technique items))})))
    (resource #'core-technique-levels :collection/items items)))

(comment
  (core-technique-levels db))

(defn- matched-label [domain pattern text]
  (when-let [[_ label] (re-find pattern text)]
    (label-ident domain label)))

(comment
  (matched-label "action" #"(On Turn|Main) action" "As an On Turn action"))

(defn technique-effects
  "Optional effects. Join to techniques for the full text and skill requirement.
   An augment's surcharge is independent of its underlying power's cost."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities
   :resource/kind :collection :resource/entity :technique-effect
   :resource/name "Psionic Powers and Techniques"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in [?technique ...] ?label ?timing ?period ?die ?meters ?saving ?integer ?skill ?ac ?kilometers ?value
               :where
               [(get ?technique :db/ident) ?id]
               [(get ?technique :technique/description) ?text]
               [(get ?technique :section/page) ?page]
               (or-join [?id ?text ?facts]

                 ;; Biopsionics
                 (and [(= ?id :technique/mastered-succor)]
                      [(clojure.string/includes? ?text "no longer need to Commit Effort")]
                      [(hash-map :technique/augments :technique/psychic-succor
                                 :effort/waives-base? true :effort/waives-surcharges? false) ?facts])

                 (and [(= ?id :technique/organic-purification-protocols)]
                      [(clojure.string/includes? ?text "cannot cure congenital illnesses")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-seq ?integer ?text) [_ ?digits]]
                      [(parse-long ?digits) ?difficulty]
                      [(hash-map :technique/augments :technique/psychic-succor :effort/surcharge ?cost
                                 :purification/cures #{:poison :disease} :purification/congenital? false
                                 :purification/resistance-check :skill/biopsionics
                                 :purification/attribute :attribute/wisdom :purification/minimum-difficulty ?difficulty) ?facts])

                 (and [(= ?id :technique/remote-repair)]
                      [(clojure.string/includes? ?text "unaided vision")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(hash-map :technique/augments :technique/psychic-succor :effort/surcharge ?cost
                                 :repair/other-touch-powers? true :range/meters ?range
                                 :repair/unaided-vision? true :repair/automatic-hit? true) ?facts])

                 (and [(= ?id :technique/invincible-stand)]
                      [(clojure.string/includes? ?text "once every round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :stand/active-at-zero-hp? true :stand/renew-each-round? true
                                 :stand/additional-commitment-on-damage :effort/scene
                                 :stand/heavy-weapon-lethal? true) ?facts])

                 (and [(= ?id :technique/major-organ-restoration)]
                      [(clojure.string/includes? ?text "one round per level")]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/augments :technique/psychic-succor
                                 :restoration/congenital? true :restoration/regrow-organs-and-limbs? true
                                 :restoration/severe-trauma-rounds-per-level 1
                                 :restoration/severe-trauma-stabilize-only? true :restoration/rest-hours ?n) ?facts])

                 (and [(= ?id :technique/tissue-integrity-field)]
                      [(clojure.string/includes? ?text "within ten meters")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/augments :technique/psychic-succor :effort/surcharge ?cost
                                 :field/radius-meters 10 :field/allies-may-decline? true) ?facts])

                 (and [(= ?id :technique/accelerated-succor)]
                      [(clojure.string/includes? ?text "once per round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/augments :technique/psychic-succor :technique/action ?action
                                 :technique/uses-per-round 1 :succor/instant-surcharge ?cost) ?facts])

                 (and [(= ?id :technique/metamorph)]
                      [(clojure.string/includes? ?text "willing target")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?ac ?text) [_ ?armor-text]]
                      [(parse-long ?armor-text) ?armor]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :technique/touch? true :metamorph/mass-variation-percent ?n
                                 :metamorph/armor-class ?armor :metamorph/flight? false
                                 :metamorph/other-target-limit-km 100 :strain/target 1
                                 :metamorph/strain-recovers-while-active? false) ?facts])

                 (and [(= ?id :technique/teratic-overload)]
                      [(clojure.string/includes? ?text "damage is tripled")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(re-find ?die ?text) ?roll]
                      [(re-seq ?die ?text) [_ ?months]]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/save ?save
                                 :technique/touch? true :technique/uses-per-target-per-scene 1
                                 :damage/per-skill-level ?roll :damage/failed-save-multiplier 3
                                 :overload/covert-commitment :effort/day :overload/covert-hp-damage 0
                                 :overload/untreated-months ?months :overload/treatment-months 1) ?facts])

                 (and [(= ?id :technique/holistic-optimization-patterning)]
                      [(clojure.string/includes? ?text "two points of System Strain")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-seq ?integer ?text) [?a ?b]]
                      [(parse-long ?a) ?bonus]
                      [(parse-long ?b) ?hp]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :strain/target 2
                                 :technique/uses-per-target-per-scene 1 :technique/duration :duration/scene
                                 :optimization/bonus ?bonus :optimization/temporary-hp ?hp
                                 :optimization/attributes #{:attribute/strength :attribute/dexterity}
                                 :optimization/rolls #{:roll/skill :roll/hit :roll/damage}) ?facts])

                 (and [(= ?id :technique/quintessential-reconstruction)]
                      [(clojure.string/includes? ?text "permanent attribute loss")]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :reconstruction/regeneration-hours ?n :reconstruction/maximum-delay-days 7
                                 :reconstruction/maximum-strain-days 7 :reconstruction/zero-hp-fatal-during-recovery? true
                                 :reconstruction/permanent-loss 1 :reconstruction/choice :attribute-group/any-stat) ?facts])


                 ;; Metapsionics
                 (and [(= ?id :technique/cloak-powers)]
                      [(clojure.string/includes? ?text "equal or higher skill")]
                      [(hash-map :effort/commitment :effort/maintained :cloak/opposed-skill :skill/metapsionics
                                 :cloak/attribute :attribute/wisdom :cloak/detector-minimum-equals-user? true
                                 :cloak/refinement-levels #{0 2}) ?facts])

                 (and [(= ?id :technique/mindtracing)]
                      [(clojure.string/includes? ?text "only one round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :mindtracing/rounds 1
                                 :mindtracing/shared-senses #{:sight :hearing} :mindtracing/target-visible? true) ?facts])

                 (and [(= ?id :technique/synthetic-adaptation)]
                      [(clojure.string/includes? ?text "intelligent machines")]
                      [(re-find ?skill ?text) [_ _ ?digits]]
                      [(parse-long ?digits) ?minimum]
                      [(q [:find (distinct ?ref) .
                           :in ?source ?pattern
                           :where
                           [(re-seq ?pattern ?source) [[_ ?title _]]]
                           [(com.shc.stars-without-numbers.chapters/label-ident "skill" ?title) ?ref]]
                          ?text ?skill) ?options]
                      [(hash-map :technique/required-skill-options ?options :technique/minimum-skill-level ?minimum
                                 :adaptation/disciplines #{:discipline/telepathy :discipline/biopsionics}
                                 :adaptation/intelligent-only? true :strain/paid-by-user? true) ?facts])

                 (and [(= ?id :technique/neural-trap)]
                      [(clojure.string/includes? ?text "voluntarily fail")]
                      [(?label "action" ?timing ?text) ?action]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :trap/voluntary-save-failure? true :trap/next-power-denies-save? true
                                 :trap/maximum-per-assailant 1) ?facts])

                 (and [(= ?id :technique/psychic-static)]
                      [(clojure.string/includes? ?text "once per round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :static/uses-per-power-per-round 1 :static/resistance-commitment :effort/day
                                 :static/repeated-counterspending? true :static/reveals-position-to-target? true) ?facts])

                 (and [(= ?id :technique/suspended-manifestation)]
                      [(clojure.string/includes? ?text "Only one")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :effort/surcharge ?cost :suspension/maximum 1
                                 :suspension/holds-effort-until-release? true :suspension/release :action/instant
                                 :suspension/release-with-save :action/on-turn) ?facts])

                 (and [(= ?id :technique/concert-of-minds)]
                      [(clojure.string/includes? ?text "three meters")]
                      [(?label "action" ?timing ?text) ?action]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :concert/initial-meters 3 :concert/partners-per-level 1
                                 :concert/own-effort? true :concert/used-round-surcharge :effort/scene) ?facts])

                 (and [(= ?id :technique/metadimensional-friction)]
                      [(clojure.string/includes? ?text "suffer 1d8 damage")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(re-find ?die ?text) ?roll]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :range/meters ?range
                                 :technique/save ?save :damage/per-skill-level ?roll
                                 :friction/save-after-damage? true :friction/maximum-per-target 1) ?facts])

                 (and [(= ?id :technique/psychic-tutelage)]
                      [(clojure.string/includes? ?text "one hundred")]
                      [(hash-map :tutelage/pupils-at-level-three 10 :tutelage/pupils-at-level-four 100
                                 :tutelage/safety-weeks 1 :tutelage/minimum-years 1 :tutelage/maximum-years 4) ?facts])

                 (and [(= ?id :technique/surge-momentum)]
                      [(clojure.string/includes? ?text "less than half")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :effort/surcharge ?cost :surge/save-penalty-skill :skill/metapsionics
                                 :surge/automatic-failure-below-level-divisor 2 :surge/rounding :rounding/up) ?facts])

                 (and [(= ?id :technique/flawless-mastery)]
                      [(clojure.string/includes? ?text "month of meditation")]
                      [(hash-map :mastery/technique-picks 1 :mastery/retraining-months 1
                                 :effort/waives-base? true :effort/waives-surcharges? false) ?facts])

                 (and [(= ?id :technique/impervious-pavis-of-will)]
                      [(clojure.string/includes? ?text "may be learned more than once")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(hash-map :pavis/discipline-picks 1 :pavis/repeatable? true
                                 :pavis/allies-action ?action :pavis/allies-commitment ?cost
                                 :pavis/allies-radius-meters ?range :pavis/allies-duration :duration/scene) ?facts])


                 ;; Precognition
                 (and [(= ?id :technique/intuitive-response)]
                      [(clojure.string/includes? ?text "cannot be used if the precog has been surprised")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :initiative/above-highest 1 :initiative/normal-roll-breaks-ties? true
                                 :initiative/usable-when-surprised? false) ?facts])

                 (and [(= ?id :technique/sense-the-need)]
                      [(clojure.string/includes? ?text "reasonably acquired and carried")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :foresight/retroactive-items 1 :foresight/requires-plausibility? true) ?facts])

                 (and [(= ?id :technique/terminal-reflection)]
                      [(clojure.string/includes? ?text "rest of the day")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :technique/augments :technique/oracle
                                 :reflection/automatic-warning? true :reflection/negate-party-surprise? true
                                 :reflection/commitment-to-retain ?cost) ?facts])

                 (and [(= ?id :technique/alternate-outcome)]
                      [(clojure.string/includes? ?text "better of the two rolls")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :outcome/failed-rolls #{:roll/hit :roll/save :roll/skill}
                                 :outcome/keep-better? true :outcome/self-or-visible-ally? true
                                 :technique/uses-per-target-per-day 1) ?facts])

                 (and [(= ?id :technique/destiny-s-shield)]
                      [(clojure.string/includes? ?text "damage done is maximized")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :shield/reroll-successful-attack? true :shield/uses-per-attack 1
                                 :shield/maximize-second-hit? true :shield/vehicle-protected? false) ?facts])

                 (and [(= ?id :technique/anguished-vision)]
                      [(clojure.string/includes? ?text "six seconds earlier")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/uses-per-day 1
                                 :vision/rewind-seconds 6 :vision/combat-rewind :initiative/start-of-count) ?facts])

                 (and [(= ?id :technique/cursed-luck)]
                      [(clojure.string/includes? ?text "worst result")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/save ?save
                                 :luck/rolls 2 :luck/target-keeps-worst? true :luck/attackers-may-keep-best? true
                                 :luck/intelligent-only-save? true :luck/unpenalized-save-end-of-round? true) ?facts])

                 (and [(= ?id :technique/forced-outcome)]
                      [(clojure.string/includes? ?text "random mechanical outcome")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/duration :duration/scene
                                 :outcome/controls-mechanical-randomness? true :outcome/human-involvement? false
                                 :outcome/gm-judgment? true) ?facts])

                 (and [(= ?id :technique/not-my-time)]
                      [(clojure.string/includes? ?text "once per week")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :effort/commitment ?cost :survival/automatic-on-imminent-death? true
                                 :survival/uses-per-week 1 :survival/guarantees-intact-body? false) ?facts])

                 (and [(= ?id :technique/prophecy)]
                      [(clojure.string/includes? ?text "only one prophecy")]
                      [(?label "action" ?timing ?text) ?action]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :prophecy/maximum-active 1 :prophecy/uses-per-month 1 :prophecy/horizon-years 1
                                 :prophecy/released-on-fulfillment-or-abandonment? true) ?facts])


                 ;; Telekinesis
                 (and [(= ?id :technique/kinetic-transversal)]
                      [(clojure.string/includes? ?text "five kilos")]
                      [(?label "action" ?timing ?text) ?action]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :transversal/minimum-support-kg 5 :transversal/full-speed-on-liquids? true) ?facts])

                 (and [(= ?id :technique/pressure-field)]
                      [(clojure.string/includes? ?text "up to six comrades")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/action ?action :pressure/temperature-limit-celsius ?n
                                 :pressure/maximum-allies 6 :pressure/allies-commitment ?cost
                                 :pressure/vacc-suit-equivalent? true) ?facts])

                 (and [(= ?id :technique/telekinetic-armory)]
                      [(clojure.string/includes? ?text "does not stack with conventional armor")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?ac ?text) [_ ?armor-text]]
                      [(parse-long ?armor-text) ?armor]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :armor/base-ac ?armor :armor/bonus-skill :skill/telekinesis
                                 :armor/stacks-with-armor? false :armor/dexterity-applies? true :armor/shield-applies? true
                                 :armory/tech-level ?n :armory/attack-skill :skill/telekinesis
                                 :armory/modifiers #{:attribute/dexterity :attribute/wisdom :attribute/constitution}) ?facts])

                 (and [(= ?id :technique/impact-sump)]
                      [(clojure.string/includes? ?text "even after damage is rolled")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/uses-per-day 1
                                 :sump/negate-physical-damage? true :sump/after-roll? true) ?facts])

                 (and [(= ?id :technique/slip-field)]
                      [(clojure.string/includes? ?text "ten meters in diameter")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/save ?save
                                 :slip/diameter-meters 10 :slip/failed-save-prone? true :slip/meters-per-move 1
                                 :slip/driver-skill :skill/pilot :slip/driver-attribute :attribute/dexterity
                                 :slip/driver-difficulty-base ?n :slip/driver-difficulty-skill :skill/telekinesis) ?facts])

                 (and [(= ?id :technique/telekinetic-expertise)]
                      [(clojure.string/includes? ?text "without Committing Effort")]
                      [(hash-map :technique/augments :technique/telekinetic-manipulation :effort/waives-base? true) ?facts])

                 (and [(= ?id :technique/thermokinesis)]
                      [(clojure.string/includes? ?text "inanimate object")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?die ?text) ?roll]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :damage/per-skill-level ?roll
                                 :thermokinesis/lift-limit :technique/telekinetic-manipulation
                                 :thermokinesis/excludes-held-objects? true) ?facts])

                 (and [(= ?id :technique/reactive-telekinesis)]
                      [(clojure.string/includes? ?text "If both rolls hit")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :reflection/trigger :attack/physical-miss :reflection/rerolls-against-attacker 2
                                 :reflection/maximum-damage-on-two-hits? true) ?facts])

                 (and [(= ?id :technique/tangible-force-construct)]
                      [(clojure.string/includes? ?text "three-meter cube")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?ac ?text) [_ ?armor-text]]
                      [(parse-long ?armor-text) ?armor]
                      [(re-seq ?integer ?text) [?t ?h _]]
                      [(parse-long ?t) ?tech]
                      [(parse-long ?h) ?hp]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :construct/uses-per-turn 1
                                 :construct/cube-meters 3 :construct/tech-level ?tech :construct/hp ?hp :construct/ac ?armor) ?facts])

                 (and [(= ?id :technique/telekinetic-ram)]
                      [(clojure.string/includes? ?text "end of the next round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?die ?text) ?roll]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :damage/dice ?roll
                                 :ram/heavy-weapon? true :ram/disrupted-by-movement? true
                                 :ram/detonation :round/end-of-next :ram/breach-meters 5) ?facts])

                 (and [(= ?id :technique/force-puppetry)]
                      [(clojure.string/includes? ?text "no larger than a ground car")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/save ?save
                                 :puppetry/sapient-only-save? true :puppetry/control-action :action/main
                                 :puppetry/maximum-size "ground car" :puppetry/requires-sight? true
                                 :puppetry/directly-suicidal? false :puppetry/controls-speech? false) ?facts])

                 (and [(= ?id :technique/telekinetic-flight)]
                      [(clojure.string/includes? ?text "twice their normal movement")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :flight/maximum-allies 6 :flight/ally-radius-meters ?range
                                 :flight/movement-multiplier 2 :flight/negates-falling-damage? true) ?facts])


                 ;; Telepathy
                 (and [(= ?id :technique/facile-mind)]
                      [(clojure.string/includes? ?text "at least a week")]
                      [(hash-map :technique/augments :technique/telepathic-contact :effort/replacement :effort/scene
                                 :contact/practice-weeks-for-free 1 :contact/instant-commitment :effort/day) ?facts])

                 (and [(= ?id :technique/transmit-thought)]
                      [(clojure.string/includes? ?text "willing target")]
                      [(?label "action" ?timing ?text) ?action]
                      [(hash-map :technique/augments :technique/telepathic-contact :technique/action ?action
                                 :contact/willing-only? true :contact/two-way? true) ?facts])

                 (and [(= ?id :technique/far-thought)]
                      [(re-seq ?kilometers ?text) [[_ ?near] [_ ?far]]]
                      [(?value ?near) ?min-km]
                      [(?value ?far) ?max-km]
                      [(* ?min-km 1000) ?min-m]
                      [(* ?max-km 1000) ?max-m]
                      [(hash-map :technique/level 2 :range/meters ?min-m) ?low]
                      [(hash-map :technique/level 3 :range/meters ?max-m) ?high]
                      [(hash-set ?low ?high) ?ranges]
                      [(hash-map :technique/augments :technique/telepathic-contact :contact/prior-contact? true
                                 :contact/allows-saveable-powers? false :contact/ranges ?ranges
                                 :contact/planetary-level 4) ?facts])

                 (and [(= ?id :technique/suppress-cognition)]
                      [(clojure.string/includes? ?text "block instantly dissolves")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(hash-map :technique/requires :technique/telepathic-contact :technique/action ?action
                                 :effort/commitment ?cost :technique/save ?save :technique/duration :duration/scene
                                 :suppression/ends-on-danger? true :suppression/immunity-after-save :duration/scene) ?facts])

                 (and [(= ?id :technique/reflex-response)]
                      [(clojure.string/includes? ?text "next available action")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(hash-map :technique/requires :technique/telepathic-contact :technique/action ?action
                                 :effort/commitment ?cost :technique/save ?save :impulse/next-action? true
                                 :impulse/self-injury? false :impulse/harm-loved-one? false) ?facts])

                 (and [(= ?id :technique/telepathic-assault)]
                      [(clojure.string/includes? ?text "halve the damage")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(re-seq ?die ?text) [?base ?high]]
                      [(hash-map :technique/requires :technique/telepathic-contact :technique/action ?action
                                 :effort/commitment ?cost :technique/save ?save :damage/dice ?base
                                 :assault/maximum-skill-dice ?high :damage/save-divisor 2 :damage/lethal? false
                                 :assault/unconscious-hours 1 :assault/waking-hp 1 :technique/uses-per-target-per-scene 1) ?facts])

                 (and [(= ?id :technique/memory-editing)]
                      [(clojure.string/includes? ?text "rest of the scene")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/requires :technique/telepathic-contact :technique/action ?action
                                 :effort/commitment ?cost :technique/save ?save :memory/maximum-hours ?n) ?facts])

                 (and [(= ?id :technique/unity-of-thought)]
                      [(clojure.string/includes? ?text "without further Effort")]
                      [(hash-map :technique/augments :technique/telepathic-contact :contact/maximum-willing-participants 6
                                 :contact/best-initiative? true :contact/discussion-minutes-per-round 5
                                 :contact/extra-rounds-per-turn 1 :contact/extra-round-for-caster? false
                                 :range/scope :range/solar-system) ?facts])


                 ;; Teleportation
                 (and [(= ?id :technique/proficient-apportation)]
                      [(clojure.string/includes? ?text "once per round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(hash-map :technique/augments :technique/personal-apportation :technique/action ?action
                                 :technique/uses-per-round 1 :apportation/free-through-meters ?range
                                 :effort/waives-surcharges? false) ?facts])

                 (and [(= ?id :technique/spatial-awareness)]
                      [(clojure.string/includes? ?text "blocked by solid objects")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained :range/meters ?range
                                 :awareness/degrees ?n :awareness/reads-text? false :awareness/colors? false
                                 :awareness/blocked-by-solid-objects? true) ?facts])

                 (and [(= ?id :technique/burdened-apportation)]
                      [(clojure.string/includes? ?text "three human-sized companions")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(hash-map :technique/augments :technique/personal-apportation :effort/surcharge ?cost
                                 :apportation/allies-per-level 3 :apportation/ally-radius-meters ?range
                                 :apportation/inert-kg-per-level 200) ?facts])

                 (and [(= ?id :technique/perceptive-dislocation)]
                      [(clojure.string/includes? ?text "fifteen minutes")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :effort/commitment ?cost :dislocation/maximum-minutes 15
                                 :dislocation/locations :technique/personal-apportation) ?facts])

                 (and [(= ?id :technique/spatial-synchrony-mandala)]
                      [(clojure.string/includes? ?text "one kilogram")]
                      [(hash-map :technique/augments :technique/personal-apportation :mandala/maximum-imprints 1
                                 :mandala/meditation-hours 1 :mandala/arrival-meters 3
                                 :mandala/minimum-kg 1 :mandala/requires-willing-person? true) ?facts])

                 (and [(= ?id :technique/effortless-apportation)]
                      [(clojure.string/includes? ?text "extra cost must still be paid")]
                      [(hash-map :technique/augments :technique/personal-apportation
                                 :effort/waives-base? true :effort/waives-surcharges? false) ?facts])

                 (and [(= ?id :technique/rift-reduplication)]
                      [(clojure.string/includes? ?text "once per round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/augments :technique/personal-apportation :technique/action ?action
                                 :effort/surcharge ?cost :apportation/extra-action :action/on-turn
                                 :technique/uses-per-round 1 :apportation/allows-execution? false) ?facts])

                 (and [(= ?id :technique/stutterjump)]
                      [(clojure.string/includes? ?text "not modified by armor")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?ac ?text) [_ ?armor-text]]
                      [(parse-long ?armor-text) ?armor]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :armor/base-ac ?armor :armor/stacks-with-armor? false
                                 :armor/dexterity-applies? false :armor/shield-applies? false
                                 :stutterjump/negation-action :action/instant :stutterjump/negation-commitment :effort/day
                                 :stutterjump/negations-per-day 1 :stutterjump/after-damage-roll? true) ?facts])

                 (and [(= ?id :technique/deep-intrusion)]
                      [(clojure.string/includes? ?text "cannot control their precise destination")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/augments :technique/personal-apportation :effort/surcharge ?cost
                                 :apportation/visible-structure? true :apportation/precise-arrival? false) ?facts])

                 (and [(= ?id :technique/offensive-apportation)]
                      [(clojure.string/includes? ?text "whether the touch hits or not")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(hash-map :technique/augments :technique/personal-apportation :technique/action ?action
                                 :effort/surcharge ?cost :technique/save ?save :technique/touch? true
                                 :apportation/resisting-target-hit-skill :skill/punch :apportation/hit-bonus-skill :skill/teleportation
                                 :apportation/save-penalty-skill :skill/teleportation :apportation/pay-on-miss? true
                                 :apportation/accompany-with :technique/burdened-apportation) ?facts]))
               [(assoc ?facts :technique-effect/technique ?id :section/page ?page) ?entry]]
             (:collection/items (techniques db)) matched-label
             #"(?i)(Main|Instant|On Turn|Move) (?:action|power)"
             #"Effort(?: point| (?:must )?be Committed)? for the (scene|day)"
             #"\d+d\d+" #"(\d+) meters" #"(Mental|Evasion|Physical) saving throw"
             #"\d+" #"(\w+)-(\d+)" #"(?:AC|Armor Class (?:equal to|of)) (\d+)"
             #"([\d,]+) kilometers" cell-value)]
    (when-not (= 63 (count items))
      (throw (ex-info "Incomplete Free Edition technique effects"
                      {:pages (frequencies (map :section/page items))})))
    (resource #'technique-effects :collection/items items)))

(comment
  (technique-effects db))

(defn torching-table
  "One result for every face, including the two printed ranges."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [31 31] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'torching-table
      (dice-table "Torching Result"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?table ?row
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?table ?text) [_ ?die ?rows]]
                     [(re-seq ?row ?rows) [[_ ?range ?result]]]
                     [(com.shc.stars-without-numbers.chapters/attribute-score-range ?range) [?roll ...]]
                     [(com.shc.stars-without-numbers.chapters/label-ident "torching" ?result) ?action]
                     [(hash-map :table/roll ?roll :table/action ?action :table/result ?result) ?entry]]
                   db #"(?m)^(d\d+) Torching Result\n((?:\d[^\n]+\n)+)" #"(?m)^([\d-]+) (.+)$"))))

(comment
  (torching-table db))

(defn torching-actions
  "Permanent consequences of torching. The threshold applies after the loss."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [31 31] :query/kind :entities
   :resource/kind :collection :resource/entity :action :resource/name "Torching Result"}
  [db]
  (let [rows (:table/rows (torching-table db))
        actions
        (d/q '[:find (distinct ?action) .
               :in [?row ...] ?loss ?choice
               :where
               [(get ?row :table/result) ?label]
               [(get ?row :table/action) ?id]
               (or-join [?label ?id ?action]
                 (and [(= ?label "No harm is done by the torching")]
                      [(hash-map :db/ident ?id :action/name ?label :action/type :action/no-harm) ?action])
                 (and [(re-matches ?loss ?label) [_ ?n ?name]]
                      [(parse-long ?n) ?points]
                      [(com.shc.stars-without-numbers.chapters/label-ident "attribute" ?name) ?attr]
                      [(hash-map :db/ident ?id :action/name ?label :action/type :action/lose-attribute
                                 :action/points ?points :action/attribute ?attr
                                 :action/rule :swn.rule/torching) ?action])
                 (and [(re-matches ?choice ?label) [_ ?n]]
                      [(parse-long ?n) ?points]
                      [(hash-map :db/ident ?id :action/name ?label :action/type :action/lose-attribute
                                 :action/points ?points :action/attribute-group :attribute-group/any-stat
                                 :action/rule :swn.rule/torching) ?action]))]
             rows #"Lose (\d+) point from your (\w+) score" #"Lose (\d+) point from an attribute you choose")]
    (when-not (= (set (map :table/result rows)) (set (map :action/name actions)))
      (throw (ex-info "Unrecognized torching outcome" {:rows rows})))
    (resource #'torching-actions
              {:collection/items actions
               :torching/rule {:db/ident :swn.rule/torching
                               :torching/permanent? true :torching/below 3
                               :torching/feral-attribute :attribute/wisdom
                               :torching/other-outcome :torching/dead-or-nonviable}})))

(comment
  (torching-actions db))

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
   :query/pages [3 27] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Character Creation"}
  [db]
  (resource #'character-creation-rules :sections/items
            (d/q section-query db
                 [[3 0 #"(?ms)^(Rolling a Character)\n(.*?)^CHARACTER CREATION$"]
                  [3 1 #"(?ms)^(CHARACTER CREATION)\n(.*?)^What Players Need To Know$"]
                  [3 2 #"(?ms)^(What Players Need To Know)\n(.*?)^4•"]
                  (:character-creation-steps introductions)
                  [6 0 #"(?ms)^(Rolling a PC’s Attributes)\n(.*?)^6•"]
                  [6 1 #"(?ms)^(Attributes)\n(The first step.*?)^Attribute Score Modifier"]
                  [7 0 #"(?ms)^(Skills)\n(Your hero’s learned.*?)^Skill Checks$"]
                  [7 1 #"(?ms)^(Skill Checks)\n(.*?)^8•"]
                  (:skills introductions)
                  (:psychic-skills introductions)
                  (:background-details introductions)
                  (:attribute-growth-rules introductions)
                  [10 0 #"(?ms)^(Building a Background for a PC)\n(.*?)^10•"]
                  (:classes introductions)
                  [19 0 #"(?ms)^(Choosing A Class and Focus)\n(.*?)^Foci •19"]
                  (:foci introductions)
                  [19 2 #"(?ms)^(Origin Foci)\n(.*?)^20•"]
                  [24 0 #"(?ms)^(PCs and Languages)\n(.*?)^24•"]
                  [24 1 #"(?ms)^(Final Touches)\n(.*?)^Final Touches •25"]
                  (:equipment-packages introductions)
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

                     :else (paragraphs s))))))

(comment
  (character-creation-rules db))

(defn psionics-rules
  "Psionics rules and sidebars, including the continuation after the torching table."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [29 43] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Psionics"}
  [db]
  (resource #'psionics-rules :sections/items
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
                 #(paragraphs (str/replace % #"(?m)^(?:30• Psionics\n|d6 Torching Result\n(?:\d.+\n)+)" "")))))

(comment
  (psionics-rules db))

(defn psionic-training-rules
  "Core access, additional purchases and retraining on printed page 30."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [30 30] :query/kind :entities
   :resource/kind :rule :resource/entity :technique :resource/name "Psionic Powers and Techniques"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?level
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?section ?text) [_ ?body]]
               [(?clean ?body) ?rules]
               [(re-find ?level ?rules) [_ ?digits]]
               [(parse-long ?digits) ?minimum]
               [(clojure.string/includes? ?rules "Core techniques improve naturally") ?automatic]
               [(clojure.string/includes? ?rules "paying one point per level")]
               [(clojure.string/includes? ?rules "at the GM’s discretion") ?permission]
               [(clojure.string/includes? ?rules "equal or lower required skill level") ?limited]
               [(hash-map :db/ident :swn.rule/psionic-training
                          :training/core-minimum-level ?minimum :training/core-automatic? ?automatic
                          :training/core-cost 0 :training/additional-cost-per-level 1
                          :training/advancement-rule :swn.rule/class-advancement
                          :training/retraining-gm-approval? ?permission
                          :training/retraining-equal-or-lower? ?limited) ?rule]]
             db #"(?ms)^Psionic Powers and Techniques\n(.*?)^Psionics •31" prose
             #"obtains level-(\d+) proficiency")]
    (resource #'psionic-training-rules rule)))

(comment
  (psionic-training-rules db))

(defn effort-rules
  "Commitment periods and recovery. The class abilities supply maximum Effort."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [31 31] :query/kind :entities
   :resource/kind :rule :resource/entity :effort :resource/name "Effort and Psychic Abilities"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?section ?text) [_ ?body]]
               [(?clean ?body) ?rules]
               [(clojure.string/includes? ?rules "commit only one point")]
               [(clojure.string/includes? ?rules "period is over, the Effort returns") ?returns]
               [(clojure.string/includes? ?rules "refreshed after a good night’s rest") ?rest]
               [(clojure.string/includes? ?rules "once per round") ?once]
               [(clojure.string/includes? ?rules "free point of Effort that lasts for the rest of the scene")]
               [(hash-map :db/ident :swn.rule/effort :effort/points-per-commitment 1
                          :effort/returns-on-expiry? ?returns :effort/rest-refreshes-all? ?rest
                          :torching/action :action/instant :torching/once-per-round? ?once
                          :torching/effort 1 :torching/duration :duration/scene
                          :torching/can-exceed-maximum? true :torching/consequences :swn.rule/torching) ?rule]]
             db #"(?ms)^Effort and Psychic Abilities\n(.*?)^d6 Torching Result$" prose)]
    (resource #'effort-rules rule)))

(comment
  (effort-rules db))

(defn system-strain-rules
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 32] :query/kind :entities
   :resource/kind :rule :resource/entity :system-strain :resource/name "System Strain"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?limit
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?section ?text) [_ ?body]]
               [(?clean ?body) ?rules]
               [(re-find ?limit ?rules) [_ ?name]]
               [(com.shc.stars-without-numbers.chapters/label-ident "attribute" ?name) ?ref]
               [(clojure.string/includes? ?rules "one point after each night of rest")]
               [(clojure.string/includes? ?rules "not compromised by sickness or privation")]
               [(hash-map :db/ident :swn.rule/system-strain :strain/maximum-attribute ?ref
                          :strain/effect-fails-above-maximum? true :strain/recovery-per-night 1
                          :strain/requires-food? true :strain/blocked-by #{:strain/sickness :strain/privation}) ?rule]]
             db #"(?ms)^System Strain\n(Many curative.*?)^Core Technique-" prose
             #"exceed their (\w+) score, the effect fails")]
    (resource #'system-strain-rules rule)))

(comment
  (system-strain-rules db))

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

(comment
  (chapter-rules db #"(?ms)^(A Word to Newbies\n.*?)^Rolling a Character$" 1
                 "A Word to Newbies|INTO THE WAITING NIGHT"))

;;; Stat tables. A capture corresponds to one printed column. Convert
;;; whole numbers only, keeping dice, alternatives, footnotes and units.

(defn- stat-table [db kind labels row fields & {:keys [stop note-pattern]}]
  (let [heading (->> labels
                     (mapcat #(str/split % #" "))
                     (map #(java.util.regex.Pattern/quote %))
                     (str/join "\\s+"))
        scope (re-pattern (str "(?ms)^" heading
                               "\\n(.*?)(?=" (when stop (str "^" stop "|"))
                               "^\\d+• |^[^\\n•]{1,60} •\\d+|\\z)"))
        [rows notes]
        (d/q '[:find [(distinct ?entry) ?notes]
               :in $ ?header ?row ?fields ?value ?footnote
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?header ?text) [_ ?body]]
               [(?footnote ?body ?text) ?notes]
               [(re-seq ?row ?body) [?match ...]]
               [(rest ?match) ?cells]
               [(mapv ?value ?cells) ?values]
               [(zipmap ?fields ?values) ?entry]]
             db scope row fields cell-value
             (fn [body text]
               (if note-pattern
                 (mapv prose (re-seq note-pattern text))
                 (vec (mapcat #(str/split % #"\h+(?=@ )")
                              (re-seq #"(?m)^[*#@] .+$" body))))))]
    (cond-> (assoc (table kind labels rows) :table/fields fields)
      (seq notes) (assoc :table/notes notes))))

(comment
  (stat-table db :lookup ["Circumstance" "Mod"]
              #"(?m)^(.+) ([+-]\d+)\h*$"
              [:hit-roll/circumstance :hit-roll/modifier]))

;;; Tables with a printed die and a result for each face or range.

(defn- roll-table [db tables]
  (into #{}
        (map (fn [[die title rows]] (dice-table title [die rows])))
        (d/q '[:find ?die ?title (distinct ?entry)
               :in $ ?tables ?row ?clean
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-seq ?tables ?text) [[_ ?die ?title ?body]]]
               [(re-seq ?row ?body) [[_ ?range ?raw]]]
               [(com.shc.stars-without-numbers.chapters/attribute-score-range ?range) [?roll ...]]
               [(?clean ?raw) ?result]
               [(hash-map :table/name ?title
                          :table/roll ?roll :table/result ?result) ?entry]]
             db tables #"(?ms)^(\d+(?:-\d+)?) (.*?)(?=^\d+(?:-\d+)? |\z)" prose)))

(comment
  (roll-table db #"(?m)^(2d6) (Reaction Result)\n((?:\d.+\n)+)"))

;; Each independent column has its own result for the same die. Derive
;; the column names from the header cells, before the first printed 1.
(defn- column-rolls [db page table-ns headings]
  (into #{}
        (map (fn [[die key title rows]]
               (assoc (dice-table title [die rows]) :table/key key)))
        (d/q '[:find ?die ?key ?title (distinct ?entry)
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
               [(?decode ?label) ?title]
               [(?slug ?label) ?field]
               [(keyword ?namespace ?field) ?key]
               [(?decode ?cell) ?result]
               [(hash-map :table/roll ?roll :table/name ?key
                          :table/result ?result) ?entry]]
             db page-runs page table-ns headings keyword? #(= "Behavioral Traits" %) #(not= "1" %) normalize-label
             #(str/escape % {\™ "’" \ﬁ "“" \ﬂ "”" \– "…"}))))

(comment
  (column-rolls db 180 "problem" #{"The Restraint"}))

(defn- linked-rolls [db page]
  ;; The first d8 determines which two independent d10 columns to roll on.
  ;; One row group contains a face and label, then five pairs of ranges.
  (let [[die title rows]
          (d/q '[:find [?die ?name (distinct ?entry)]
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
                 [(q [:find ?column ?d10 (distinct ?child)
                      :in [[?a ?b ?c ?d]] ?die1 ?key1 ?die2 ?key2 ?format
                      :where
                      [(vector ?die1 ?key1 ?a ?b) ?first]
                      [(vector ?die2 ?key2 ?c ?d) ?second]
                      [(vector ?first ?second) [[?d10 ?header ?range ?value]]]
                      [(clojure.string/replace ?range "9-0" "9-10") ?span]
                      [(com.shc.stars-without-numbers.chapters/attribute-score-range ?span) [?i ...]]
                      [(?format ?value) ?outcome]
                      [(?format ?header) ?column]
                      [(hash-map :table/name ?column :table/roll ?i
                                 :table/result ?outcome) ?child]]
                     ?rows ?left-die ?left ?right-die ?right ?decode) ?columns]
                 [(q [:find (distinct ?table) .
                      :in [[?column ?d10 ?outcomes]]
                      :where
                      [(vector ?d10 ?column) ?labels]
                      [(hash-map :resource/kind :table :table/kind :dice :table/name ?column
                                 :table/columns ?labels :table/die ?d10 :table/rows ?outcomes) ?table]]
                     ?columns) ?children]
                 [(hash-map :table/name ?name :table/roll ?roll
                            :table/result ?result :table/tables ?children) ?entry]]
               db page-runs page keyword? #(str/escape % {\™ "’" \ﬁ "“" \ﬂ "”" \– "…"}))]
    (dice-table title [die rows])))

(comment
  (linked-rolls db 181))

;;; Into the Waiting Night

(defn into-the-waiting-night-rules
  {:query/book :stars-without-number :query/chapter :into-the-waiting-night
   :query/pages [1 1] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Into the Waiting Night"}
  [db]
  (resource #'into-the-waiting-night-rules :sections/items
            (chapter-rules db #"(?ms)^(A Word to Newbies\n.*?)^Rolling a Character$" 1
                           "A Word to Newbies|INTO THE WAITING NIGHT")))

(comment
  (into-the-waiting-night-rules db))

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
               [(com.shc.stars-without-numbers.chapters/label-ident "save" ?name) ?id]
               [(com.shc.stars-without-numbers.chapters/label-ident "attribute" ?left) ?a]
               [(com.shc.stars-without-numbers.chapters/label-ident "attribute" ?right) ?b]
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
               [(com.shc.stars-without-numbers.chapters/label-ident "attribute" ?attribute) ?attribute-id]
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
           [(com.shc.stars-without-numbers.chapters/label-ident "action" ?title) ?id]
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

(defn combat-actions
  "Use the individual page 50 entries. Preserve the page 59 timing for dropping an item separately."
  {:query/book :stars-without-number :query/chapter :systems
   :query/pages [50 50] :query/kind :entities
   :resource/kind :collection :resource/entity :combat-action :resource/name "Common Actions in Combat"}
  [db]
  (resource #'combat-actions :collection/items
    (d/q '[:find (distinct ?entry) .
           :in $ ?section ?heading ?clean ?modifier ?speed
           :where
           [_ :PDFTextStripper/getText ?book]
           [(re-find ?section ?book) [_ ?body]]
           [(re-seq ?heading ?body) [[_ ?name ?timing ?raw]]]
           [(?clean ?raw) ?text]
           [(com.shc.stars-without-numbers.chapters/label-ident "combat-action" ?name) ?id]
           [(com.shc.stars-without-numbers.chapters/label-ident "action" ?timing) ?type]
           (or-join [?id ?text ?facts]
             (and [(= ?id :combat-action/make-a-melee-attack)]
                  [(hash-map :combat-action/readied? true :shock/minimum-hit-damage? true) ?facts])
             (and [(= ?id :combat-action/make-a-ranged-attack)]
                  [(re-find ?modifier ?text) ?digits]
                  [(parse-long ?digits) ?penalty]
                  [(hash-map :combat-action/readied? true :melee/two-handed-ranged? false
                             :melee/one-handed-or-thrown-penalty ?penalty) ?facts])
             (and [(= ?id :combat-action/make-a-snap-attack)]
                  [(re-find ?modifier ?text) ?digits]
                  [(parse-long ?digits) ?penalty]
                  [(hash-map :combat-action/spends-main? true :attack/hit-modifier ?penalty
                             :combat-action/readied? true :attack/simultaneous? true) ?facts])
             (and [(= ?id :combat-action/total-defense)]
                  [(re-find ?modifier ?text) ?digits]
                  [(parse-long ?digits) ?bonus]
                  [(hash-map :combat-action/spends-main? true :defense/ac-bonus ?bonus
                             :defense/melee-shock-immunity-rounds 1 :defense/until-next-turn? true) ?facts])
             (and [(= ?id :combat-action/club-up-a-weapon)]
                  [(hash-map :club-up/shock? false :club-up/breaks-on-maximum-damage? true
                             :club-up/pistol-size :weapon/small :club-up/rifle-size :weapon/medium) ?facts])
             (and [(= ?id :combat-action/run)]
                  [(re-find ?speed ?text) [_ ?digits]]
                  [(parse-long ?digits) ?meters]
                  [(hash-map :movement/meters ?meters :movement/prone-divisor 2
                             :movement/rough-terrain-divisor 2 :movement/possible-check :skill/exert) ?facts])
             (and [(= ?id :combat-action/fighting-withdrawal)]
                  [(hash-map :withdrawal/includes-movement? false :withdrawal/prevents-free-attack? true) ?facts])
             (and [(= ?id :combat-action/use-a-skill)]
                  [(hash-map :combat-action/skill-check? true) ?facts])
             (and [(= ?id :combat-action/ready-or-stow-an-item)]
                  [(hash-map :combat-action/items 1) ?facts])
             (and [(= ?id :combat-action/reload-a-weapon)]
                  [(hash-map :reload/readied-ammunition? true :reload/arrow-action :action/move) ?facts])
             (and [(= ?id :combat-action/drop-an-item)]
                  [(hash-map :combat-action/summary-action :action/on-turn :source/summary-page 59) ?facts]))
           [(assoc ?facts :db/ident ?id :combat-action/name ?name
                   :combat-action/type ?type :combat-action/description ?text) ?entry]]
         db #"(?ms)^Common Actions in Combat\n(.*?)^Examples of Murder"
         #"(?ms)^([A-Z][A-Za-z ]+?) (Main|Instant|Move) Action\h*\n(.*?)(?=^[A-Z][A-Za-z ]+? (?:Main|Instant|Move) Action\h*$|\z)"
         prose #"[+-]\d+" #"(\d+) meters")))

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

;;; Equipment and Vehicles

(defn equipment-and-vehicles-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [61 91] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Equipment and Vehicles"}
  [db]
  (resource #'equipment-and-vehicles-rules :sections/items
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
                                "Installing Mods|Mods and Maintenance|Building Conventional Gear|Sample Mods"))))

(comment
  (equipment-and-vehicles-rules db))

(defn encumbrance-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [61 61] :query/kind :entities
   :resource/kind :rule :resource/entity :equipment :resource/name "Encumbrance"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?speeds
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 61)]
               [(get ?section :section/title) ?title]
               [(= ?title "Encumbrance")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "half their Strength score, rounded down")]
               [(clojure.string/includes? ?text "Stowed items equal to their full Strength score")]
               [(clojure.string/includes? ?text "Main Action to dig it out")]
               [(clojure.string/includes? ?text "two additional items can be carried Ready or four additional ones Stowed")]
               [(clojure.string/includes? ?text "further two items can be carried Ready or four Stowed")]
               [(re-find ?speeds ?text) [_ ?base ?light ?heavy]]
               [(parse-long ?base) ?normal]
               [(parse-long ?light) ?slow]
               [(parse-long ?heavy) ?slower]
               [(hash-map :db/ident :swn.rule/encumbrance
                          :encumbrance/attribute :attribute/strength
                          :readied/divisor 2 :readied/rounding :rounding/down
                          :stowed/divisor 1 :stowed/retrieve-action :action/main
                          :encumbrance/additional-readied-per-tier 2
                          :encumbrance/additional-stowed-per-tier 4
                          :encumbrance/normal-meters ?normal :encumbrance/light-meters ?slow
                          :encumbrance/heavy-meters ?slower) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db))
             #"from (\d+) meters per round to (\d+) meters.*?reduced to (\d+) meters")]
    (when-not rule (throw (ex-info "Missing Encumbrance" {:page 61})))
    (resource #'encumbrance-rules rule)))

(comment
  (encumbrance-rules db))

(defn burst-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [66 66] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Burst Mode"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?bonus
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 66)]
               [(get ?section :section/title) ?title]
               [(= ?title "Burst Mode")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "fire three rounds of ammunition")]
               [(re-find ?bonus ?text) [_ ?value]]
               [(parse-long ?value) ?n]
               [(hash-map :db/ident :swn.rule/burst
                          :burst/rounds 3 :burst/attack-bonus ?n :burst/damage-bonus ?n) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db))
             #"\+(\d+) bonus to hit and damage")]
    (when-not rule (throw (ex-info "Missing Burst Mode" {:page 66})))
    (resource #'burst-rules rule)))

(comment
  (burst-rules db))

(defn suppression-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [69 69] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Heavy Weapons"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 69)]
               [(get ?section :section/title) ?title]
               [(= ?title "Heavy Weapons")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "Double the usual ammunition")]
               [(clojure.string/includes? ?text "in front of the weapon that is not under hard cover")]
               [(clojure.string/includes? ?text "automatically hit for half normal damage")]
               [(clojure.string/includes? ?text "successful Evasion saving throw eliminates this damage")]
               [(hash-map :db/ident :swn.rule/suppression
                          :suppression/ammunition-multiplier 2 :suppression/automatic-hit? true
                          :suppression/targets-in-front? true :suppression/hard-cover-blocks? true
                          :suppression/damage-divisor 2 :suppression/save :save/evasion
                          :suppression/damage-on-save 0) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db)))]
    (when-not rule (throw (ex-info "Missing Heavy Weapons" {:page 69})))
    (resource #'suppression-rules rule)))

(comment
  (suppression-rules db))

(defn armor-items
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [65 65] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :armor}
  [db]
  (resource #'armor-items
      (table :reference ["Armor Type" "Armor Class" "Cost" "Enc." "Tech Level"]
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
             #"(?m)^(.+?) (\d+(?:/\+1 bonus)?) ([\d,]+) (\d+) (\d+)$" cell-value))))

(comment
  (armor-items db))

(defn ranged-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [67 67] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :weapon}
  [db]
  (resource #'ranged-weapons
      (stat-table db :reference ["Ranged Weapon" "Dmg." "Range" "Cost" "Magazine" "Attr." "Enc" "TL"]
                  #"(?m)^(.+?) (\dd\S+) ([\d,]+/[\d,]+) ([\d,]+) (\S+) (\w+) (\d+) (\d+)\h*$"
                  [:weapon/name :weapon/damage :weapon/range :weapon/cost :weapon/magazine :weapon/attribute :weapon/enc :weapon/tl])))

(comment
  (ranged-weapons db))

(defn ranged-weapon-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [67 67] :query/kind :entities
   :resource/kind :collection :resource/entity :weapon :resource/name "Ranged Weapon"}
  [db]
  (resource #'ranged-weapon-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?ranges ?damage ?number
           :where
           [(get ?row :weapon/range) ?range]
           [(re-matches ?ranges ?range) [_ ?short ?long]]
           [(?number ?short) ?normal]
           [(?number ?long) ?maximum]
           [(get ?row :weapon/damage) ?raw]
           [(re-matches ?damage ?raw) [_ ?dice ?flag]]
           [(= ?flag "*") ?enabled]
           [(get ?row :weapon/magazine) ?magazine]
           (or-join [?row ?magazine ?weapon]
             (and [(= ?magazine "1@")]
                  [(assoc ?row :magazine/rounds 1 :reload/main-actions 2) ?weapon])
             (and [(number? ?magazine)] [(assoc ?row :magazine/rounds ?magazine) ?weapon])
             (and [(= ?magazine "N/A")] [(identity ?row) ?weapon]))
           [(assoc ?weapon :range/normal-meters ?normal :range/maximum-meters ?maximum
                   :damage/dice ?dice :weapon/burst? ?enabled) ?entry]]
         (:table/rows (ranged-weapons db)) #"([\d,]+)/([\d,]+)" #"(\d+d\d+(?:\+\d+)?)([*]?)" cell-value)))

(comment
  (ranged-weapon-effects db))

(defn melee-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [68 68] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :weapon}
  [db]
  (resource #'melee-weapons
      (stat-table db :reference ["Weapon" "Damage" "Shock" "Attribute" "Cost" "Enc." "TL"]
                  #"(?m)^(.+?) (\dd\S+) (.+) (Str(?:/Dex)?) (\S+) (\S+) (\S+)\h*$"
                  [:weapon/name :weapon/damage :weapon/shock :weapon/attribute :weapon/cost :weapon/enc :weapon/tl])))

(comment
  (melee-weapons db))

(defn melee-weapon-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [68 68] :query/kind :entities
   :resource/kind :collection :resource/entity :weapon :resource/name "Weapon"}
  [db]
  (resource #'melee-weapon-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?pattern
           :where
           [(get ?row :weapon/attribute) ?attribute]
           [(get ?row :weapon/shock) ?shock]
           (or-join [?attribute ?options]
             (and [(= ?attribute "Str")] [(hash-set :attribute/strength) ?options])
             (and [(= ?attribute "Str/Dex")] [(hash-set :attribute/strength :attribute/dexterity) ?options]))
           (or-join [?shock ?pattern ?facts]
             (and [(= ?shock "None")] [(hash-map :shock/applies? false) ?facts])
             (and [(re-matches ?pattern ?shock) [_ ?points ?ac]]
                  [(parse-long ?points) ?damage]
                  [(parse-long ?ac) ?limit]
                  [(hash-map :shock/applies? true :shock/damage ?damage :shock/maximum-ac ?limit) ?facts]))
           [(merge ?row ?facts) ?weapon]
           [(assoc ?weapon :weapon/attributes ?options) ?entry]]
         (:table/rows (melee-weapons db)) #"(\d+) points?/AC (\d+)")))

(comment
  (melee-weapon-effects db))

(defn heavy-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [69 69] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :weapon}
  [db]
  (resource #'heavy-weapons
      (stat-table db :reference ["Heavy Weapon" "Dmg." "Range" "Cost" "Mag" "Enc." "Attr." "TL"]
                  #"(?m)^(.+?) (\dd\S+) ([\d,]+/[\d,]+) ([\d,]+) (\S+) (\S+) (\S+) (\d+)\h*$"
                  [:weapon/name :weapon/damage :weapon/range :weapon/cost :weapon/magazine :weapon/enc :weapon/attribute :weapon/tl])))

(comment
  (heavy-weapons db))

(defn heavy-weapon-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [69 69] :query/kind :entities
   :resource/kind :collection :resource/entity :weapon :resource/name "Heavy Weapon"}
  [db]
  (resource #'heavy-weapon-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?ranges ?damage ?number
           :where
           [(get ?row :weapon/range) ?range]
           [(re-matches ?ranges ?range) [_ ?short ?long]]
           [(?number ?short) ?normal]
           [(?number ?long) ?maximum]
           [(get ?row :weapon/damage) ?raw]
           [(re-matches ?damage ?raw) [_ ?dice ?flag]]
           [(= ?flag "#") ?enabled]
           [(assoc ?row :range/normal-meters ?normal :range/maximum-meters ?maximum
                   :damage/dice ?dice :weapon/suppress? ?enabled) ?entry]]
         (:table/rows (heavy-weapons db)) #"([\d,]+)/([\d,]+)" #"(\d+d\d+(?:\+\d+)?)([#]?)" cell-value)))

(comment
  (heavy-weapon-effects db))

(defn general-equipment
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [70 70] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :equipment
   :resource/name "General Equipment"}
  [db]
  (resource #'general-equipment :table/tables
      (into #{}
            (map (fn [[category cost-label notes rows]]
                   (assoc (table :reference [category cost-label "Enc." "TL"] rows)
                          :table/notes notes)))
            (d/q '[:find ?category ?cost-label ?notes (distinct ?entry)
                   :in $ ?scope ?tables ?row ?value ?notes-for
                   :where
                   [_ :PDFTextStripper/getText ?text]
                   [(re-find ?scope ?text) [_ ?page]]
                   [(?notes-for ?page) ?notes]
                   [(re-seq ?tables ?page) [[_ ?category ?cost-label ?body]]]
                   [(re-seq ?row ?body) [[_ ?name ?price ?weight ?tech]]]
                   [(?value ?price) ?cost]
                   [(?value ?weight) ?enc]
                   [(?value ?tech) ?tl]
                   [(hash-map :equipment/category ?category :equipment/name ?name
                              :equipment/cost ?cost :equipment/enc ?enc :equipment/tl ?tl) ?entry]]
                 db #"(?ms)^70• General Equipment(.*?)^General Equipment •71"
                 #"(?m)^([A-Za-z ]+) (Cost(?:/Dose)?) Enc\. TL\n((?:.+ [\d/]+\n)+)"
                 #"(?m)^(.+) (\S+) (\S+) (\S+)$" cell-value
                 #(mapv prose (re-seq #"(?ms)^(?:Some encumbrance entries.*?hindrance\.|Other entries are marked.*?another Main Action\.)" %))))))

(comment
  (general-equipment db))

(defn lifestyle-costs
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :lifestyle}
  [db]
  (resource #'lifestyle-costs
      (stat-table db :lookup ["Lifestyle" "Cost/day"] #"(?m)^(\w+) ([\d,]+)$"
                  [:lifestyle/name :lifestyle/cost-per-day])))

(comment
  (lifestyle-costs db))

(defn employee-wages
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :employee}
  [db]
  (resource #'employee-wages
      (stat-table db :lookup ["Employee" "Wage/day"] #"(?m)^([\w ]+) (\d+/\d+/\d+|Special)$"
                  [:employee/name :employee/wage-per-day]
                  :note-pattern #"(?s)The prices to the right reflect daily\s+wages for NPCs.*?professional skills\.")))

(comment
  (employee-wages db))

(defn service-costs
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :service}
  [db]
  (resource #'service-costs
      (stat-table db :lookup ["Service" "Cost"] #"(?m)^(.+) ([\d,]+(?:/\w+)?)$"
                  [:service/name :service/cost])))

(comment
  (service-costs db))

(defn vehicles
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [78 78] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :vehicle}
  [db]
  (resource #'vehicles
      (stat-table db :reference ["Vehicle" "Cost" "Speed" "Armor" "HP" "Crew" "Tonnage" "TL"]
                  #"(?m)^(.+) ([\d,]+) (\d+) (\S+) (\d+) (\d+) (\d+) (\d+)\h*$"
                  [:vehicle/name :vehicle/cost :vehicle/speed :vehicle/armor :vehicle/hp :vehicle/crew :vehicle/tonnage :vehicle/tl])))

(comment
  (vehicles db))

(defn drones
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [80 80] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :drone}
  [db]
  (resource #'drones
      (stat-table db :reference ["Drone Model" "Cost" "Fittings" "AC" "Enc" "HP" "Range" "TL"]
                  #"(?m)^(.+) ([\d,]+) (\d+) (\d+) (\d+) (\d+) (\d+ k?m) (\d+)\h*$"
                  [:drone/model :drone/cost :drone/fittings :drone/ac :drone/enc :drone/hp :drone/range :drone/tl])))

(comment
  (drones db))

(defn drone-fittings
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [81 81] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :drone-fitting}
  [db]
  (resource #'drone-fittings
      (stat-table db :reference ["Drone Fittings" "Cost" "TL"]
                  #"(?m)^(.+) ([\d,]+) (\d+)\h*$"
                  [:drone-fitting/name :drone-fitting/cost :drone-fitting/tl])))

(comment
  (drone-fittings db))

(defn cyberware
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [83 83] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :cyberware}
  [db]
  (resource #'cyberware
      (stat-table db :reference ["Cyberware" "Cost" "Strain" "TL"]
                  #"(?m)^(.+?) ([\d,]+) (\S+) (\d+) (.+)\h*$"
                  [:cyberware/name :cyberware/cost :cyberware/strain :cyberware/tl :cyberware/effect])))

(comment
  (cyberware db))

;;; Starships

(defn starships-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [93 119] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Starships"}
  [db]
  (resource #'starships-rules :sections/items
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
                                "The Thunder of the Guns"))))

(comment
  (starships-rules db))

(defn ship-weapon-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [102 102] :query/kind :entities
   :resource/kind :rule :resource/entity :ship-weapon :resource/name "Weapon Qualities"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?penalty
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 102)]
               [(get ?section :section/title) ?title]
               [(= ?title "Weapon Qualities")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "double the stored ammo per unit")]
               [(clojure.string/includes? ?text "one free mass unit worth of ammunition")]
               [(clojure.string/includes? ?text "effective armor to zero")]
               [(clojure.string/includes? ?text "all fighter-class ships that have attacked the ship within the past round")]
               [(clojure.string/includes? ?text "twice and take the better result")]
               [(re-find ?penalty ?text) [_ ?digits]]
               [(parse-long ?digits) ?modifier]
               [(hash-map :db/ident :swn.rule/ship-weapon
                          :ammo/included-mass 1 :ammo/multiplier-per-extra-hull-class 2
                          :armor-piercing/minimum-armor 0 :clumsy/fighter-attack-modifier ?modifier
                          :cloud/fighter-attackers-previous-round? true :cloud/attacks-per-target 1
                          :flak/fighter-hit-rolls 2 :flak/fighter-damage-rolls 2 :flak/keep-best? true) ?rule]]
             (:sections/items (starships-rules db))
             #"(-\d+) to hit small fighter")]
    (when-not rule (throw (ex-info "Missing Weapon Qualities" {:page 102})))
    (resource #'ship-weapon-rules rule)))

(comment
  (ship-weapon-rules db))

(defn hulls
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [95 95] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :hull}
  [db]
  (resource #'hulls
      (stat-table db :reference ["Hull Type" "Cost" "Speed" "Armor" "HP" "Crew" "AC" "Power" "Mass" "Hard." "Class"]
                  #"(?m)^(.+) ([\d.]+[km]) (\S+) (\d+) (\d+) ([\d,/]+) (\d+) (\d+) (\d+) (\d+) (\w+)\h*$"
                  [:hull/type :hull/cost :hull/speed :hull/armor :hull/hp :hull/crew :hull/ac :hull/power :hull/mass :hull/hardpoints :hull/class])))

(comment
  (hulls db))

(defn hull-crew
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [95 95] :query/kind :entities
   :resource/kind :collection :resource/entity :hull :resource/name "Hull Type"}
  [db]
  (resource #'hull-crew :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?crew ?number
           :where
           [(get ?row :hull/crew) ?range]
           [(re-matches ?crew ?range) [_ ?low ?high]]
           [(?number ?low) ?minimum]
           [(?number ?high) ?maximum]
           [(assoc ?row :crew/minimum ?minimum :crew/maximum ?maximum) ?entry]]
         (:table/rows (hulls db)) #"([\d,]+)/([\d,]+)" cell-value)))

(comment
  (hull-crew db))

(defn ship-fittings
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [97 97] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :ship-fitting}
  [db]
  (resource #'ship-fittings
      (stat-table db :reference ["Ship Fitting" "Cost" "Power" "Mass" "Class" "Effect"]
                  #"(?m)^(.+?) ([\d.*km/]+|No cost|Special) (\S+) (\S+) (Fighter|Frigate|Cruiser|Capital) +(.+)\h*$"
                  [:ship-fitting/name :ship-fitting/cost :ship-fitting/power :ship-fitting/mass :ship-fitting/class :ship-fitting/effect]
                  :note-pattern #"(?ms)^Some (?:costs are marked with an asterisk.*?capital ship\.|power and mass entries are marked.*?not 25,000\.)")))

(comment
  (ship-fittings db))

(defn ship-defenses
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [101 101] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :ship-defense}
  [db]
  (resource #'ship-defenses
      (stat-table db :reference ["Ship Defense" "Cost" "Power" "Mass" "Class" "Effect"]
                  #"(?m)^(.+?) ([\d.*km/]+|No cost|Special) (\S+) (\S+) (Fighter|Frigate|Cruiser|Capital) +(.+)\h*$"
                  [:ship-defense/name :ship-defense/cost :ship-defense/power :ship-defense/mass :ship-defense/class :ship-defense/effect])))

(comment
  (ship-defenses db))

(defn ship-weapons
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [103 103] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :ship-weapon}
  [db]
  (resource #'ship-weapons
      (stat-table db :reference ["Ship Weapon" "Cost" "Dmg" "Power" "Mass" "Hard." "Class" "TL" "Qualities"]
                  #"(?m)^(.+?) (\S+) (\S+) (\d+) (\d+) (\d+) (\w+) (\d+) (.+)\h*$"
                  [:ship-weapon/name :ship-weapon/cost :ship-weapon/damage :ship-weapon/power :ship-weapon/mass :ship-weapon/hardpoints :ship-weapon/class :ship-weapon/tl :ship-weapon/qualities])))

(comment
  (ship-weapons db))

(defn ship-weapon-qualities
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [103 103] :query/kind :entities
   :resource/kind :collection :resource/entity :ship-weapon :resource/name "Ship Weapon"}
  [db]
  (resource #'ship-weapon-qualities :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?ap ?ammo
           :where
           [(get ?row :ship-weapon/qualities) ?tags]
           [(clojure.string/includes? ?tags "Flak") ?flak]
           [(clojure.string/includes? ?tags "Cloud") ?cloud]
           [(clojure.string/includes? ?tags "Clumsy") ?clumsy]
           (or-join [?tags ?ap ?penetration]
             (and [(re-find ?ap ?tags) [_ ?value]] [(parse-long ?value) ?penetration])
             (and [(not (re-find ?ap ?tags))] [(identity 0) ?penetration]))
           (or-join [?tags ?ammo ?capacity]
             (and [(re-find ?ammo ?tags) [_ ?rounds]]
                  [(parse-long ?rounds) ?count]
                  [(hash-map :ammo/rounds-per-mass ?count) ?capacity])
             (and [(not (re-find ?ammo ?tags))] [(identity {}) ?capacity]))
           [(merge ?row ?capacity) ?weapon]
           [(assoc ?weapon :ship-weapon/flak? ?flak :ship-weapon/cloud? ?cloud
                   :ship-weapon/clumsy? ?clumsy :ship-weapon/armor-piercing ?penetration) ?entry]]
         (:table/rows (ship-weapons db)) #"AP (\d+)" #"Ammo (\d+)")))

(comment
  (ship-weapon-qualities db))

(defn example-starships
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [104 107] :query/kind :entities
   :resource/kind :collection :resource/entity :ship
   :resource/name "Example Starships"}
  [db]
  (resource #'example-starships :collection/items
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
           #"(?ms)^Weapons:\s*(.*?)\nDefenses:\s*(.*?)\nFittings:\s*(.*?)\nCost:\s*(.*?yearly crew cost[^\n]*)\n(.*)" prose)))

(comment
  (example-starships db))

(defn spike-drill-modifiers
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [111 111] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :spike-drill}
  [db]
  (resource #'spike-drill-modifiers
      (let [[base rows]
            (d/q '[:find [?base (distinct ?entry)]
                   :in $ ?scope ?row
                   :where
                   [_ :PDFTextStripper/getText ?text]
                   [(re-find ?scope ?text) [_ ?number ?body]]
                   [(parse-long ?number) ?base]
                   [(re-seq ?row ?body) [[_ ?label ?amount]]]
                   [(parse-long ?amount) ?modifier]
                   [(hash-map :spike-drill/circumstance ?label :spike-drill/modifier ?modifier) ?entry]]
                 db #"(?ms)^Spike Drills\nBase difficulty for a spike drill (\d+)\n(.*?)^3d6 Spike Drill Mishap"
                 #"(?m)^(.+) ([+-]\d+)\h*$")]
        (assoc (table :lookup ["Spike Drills"] rows) :spike-drill/base-difficulty base))))

(comment
  (spike-drill-modifiers db))

(defn spike-drill-mishaps
  "Page 111 prints both 13–16 and 16–17. A roll of 16 has two outcomes."
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [111 111] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'spike-drill-mishaps
      (first (roll-table db #"(?ms)^(3d6) (Spike Drill Mishap)\n(.*?)^112•"))))

(comment
  (spike-drill-mishaps db))

(defn ship-crises
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [118 118] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :ship-crisis}
  [db]
  (resource #'ship-crises
      (dice-table "Ship Crisis"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?table ?row
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?table ?text) [_ ?die ?body]]
                     [(re-seq ?row ?body) [[_ ?face ?name ?type]]]
                     [(parse-long ?face) ?roll]
                     [(hash-map :table/roll ?roll
                                :ship-crisis/name ?name :ship-crisis/type ?type) ?entry]]
                   db #"(?m)^(d10) Ship Crisis Type\n((?:\d.+\n)+)" #"(?m)^(\d+) (.+) (\w+)$")
                  "Type")))

(comment
  (ship-crises db))

;;; The History of Space

(defn the-history-of-space-rules
  {:query/book :stars-without-number :query/chapter :the-history-of-space
   :query/pages [121 127] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "The History of Space"}
  [db]
  (resource #'the-history-of-space-rules :sections/items
            (chapter-rules db #"(?ms)^(THE HISTORY OF SPACE\n.*?)^SECTOR CREATION$" 121
                           (str "THE HISTORY OF SPACE|In the Beginning|The First Wave of Colonization|Retrenchment and the Mandate|"
                                "MES and the Psionic Authority|First Contacts|Pretech, Psitech, and the Gates|The Second Wave|"
                                "The Scream and the Silence|The Silence Ends|A Timeline of the Future"))))

(comment
  (the-history-of-space-rules db))

(defn timeline
  {:query/book :stars-without-number :query/chapter :the-history-of-space
   :query/pages [126 127] :query/kind :entities
   :resource/kind :sequence :resource/entity :event
   :resource/name "A Timeline of the Future"}
  [db]
  (resource #'timeline :sequence/events
      (->> (d/q '[:find ?i ?entry
                  :in $ ?scope ?header ?event ?clean
                  :where
                  [_ :PDFTextStripper/getText ?text]
                  [(re-find ?scope ?text) [_ ?pages]]
                  [(clojure.string/replace ?pages ?header "") ?body]
                  [(re-seq ?event ?body) ?events]
                  [(map-indexed vector ?events) [[?i [_ ?digits ?raw]]]]
                  [(parse-long ?digits) ?year]
                  [(?clean ?raw) ?description]
                  [(hash-map :event/year ?year :event/description ?description) ?entry]]
                db #"(?ms)^A Timeline of the Future\n(.*?)^SECTOR CREATION$" running-head
                #"(?ms)^(\d{4}): (.*?)(?=^\d{4}: |\z)" prose)
           (into (sorted-map))
           vals
           vec)))

(comment
  (timeline db))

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
                     [(hash-map :table/roll ?roll :world-tag/name ?name) ?entry]]
                   db #"(?ms)^(d100) Tag d100 Tag d100 Tag d100 Tag\n(.*?)^Assigning World Tags"
                   #"(?m)^(\d+) (.+?) (2[6-9]|[34]\d|50) (.+?) (5[1-9]|6\d|7[0-5]) (.+?) (\d+) (.+)$"))))

(comment
  (world-tag-index db))

(defn world-tags
  "Join the tag headings to the percentile index, preserving all five prompt fields."
  {:query/book :stars-without-number :query/chapter :sector-creation
   :query/pages [132 159] :query/kind :entities
   :resource/kind :collection :resource/entity :world-tag
   :resource/name "World Tags"}
  [db]
  (resource #'world-tags :collection/items
      (let [index (:table/rows (world-tag-index db))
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
             prose))))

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
                   [(com.shc.stars-without-numbers.chapters/attribute-score-range ?range) [?roll ...]]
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

;;; Adventure Creation

(defn adventure-creation-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [173 191] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Adventure Creation"}
  [db]
  (resource #'adventure-creation-rules :sections/items
            (chapter-rules db #"(?ms)^(ADVENTURE CREATION\n.*?)^XENOBESTIARY$" 173
                           (str "ADVENTURE CREATION|Identify Your Needs|Choose Ingredients|Assemble the Outline|"
                                "Fleshing It Out|Polish It Up|Creating Filler Adventures|Adventure Rewards|"
                                "Rewarding Credits|Rewarding Ships and Major Items|Rewarding Experience Points|Creating Problems|"
                                "Creating People|Creating Places|Adventure Seeds|An Example of Adventure Creation"))))

(comment
  (adventure-creation-rules db))

(defn experience-award-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [178 178] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Rewarding Experience Points"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 178)]
               [(get ?section :section/title) ?title]
               [(= ?title "Rewarding Experience Points")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "basic experience award for each member of a party is three points")]
               [(clojure.string/includes? ?text "drop it to two points, or even one")]
               [(hash-map :db/ident :swn.rule/experience-award
                          :experience/basic-per-member 3 :experience/slower-awards #{1 2}) ?rule]]
             (:sections/items (adventure-creation-rules db)))]
    (when-not rule (throw (ex-info "Missing Rewarding Experience Points" {:page 178})))
    (resource #'experience-award-rules rule)))

(comment
  (experience-award-rules db))

(defn adventure-rewards
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [178 178] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :reward}
  [db]
  (resource #'adventure-rewards
      (stat-table db :reference ["Reward Type" "Amount"] #"(?m)^(.+?) ([\d,]+(?: million| / day)?)$"
                  [:reward/type :reward/amount])))

(comment
  (adventure-rewards db))

(defn problem-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [180 180] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Creating Problems"}
  [db]
  (resource #'problem-tables :table/tables
      (column-rolls db 180 "problem" #{"The Restraint"})))

(comment
  (problem-tables db))

(defn conflict-table
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [181 181] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'conflict-table
      (linked-rolls db 181)))

(comment
  (conflict-table db))

(defn people-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [182 183] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Creating People"}
  [db]
  (resource #'people-tables :table/tables
      (into (column-rolls db 182 "person" #{"Initial Manner"})
            (column-rolls db 183 "person" #{"Their Motivation" "Their Power"}))))

(comment
  (people-tables db))

(defn place-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [184 184] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Creating Places"}
  [db]
  (resource #'place-tables :table/tables
      (column-rolls db 184 "place" #{"Reward"})))

(comment
  (place-tables db))

(defn hazard-table
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [185 185] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'hazard-table
      (linked-rolls db 185)))

(comment
  (hazard-table db))

(defn adventure-seeds
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [186 190] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :adventure-seed}
  [db]
  (resource #'adventure-seeds
      (dice-table "Adventure Seeds"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?die ?scope ?header ?row ?clean
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?scope ?text) [_ ?pages]]
                     [(clojure.string/replace ?pages ?header "") ?body]
                     [(re-seq ?row ?body) [[_ ?digits ?raw]]]
                     [(parse-long ?digits) ?roll]
                     [(?clean ?raw) ?description]
                     [(hash-map :table/roll ?roll :adventure-seed/description ?description) ?entry]]
                   db "d100" #"(?ms)^186• Adventure Seeds\n(.*?)^An Example of Adventure Creation •191" running-head
                   #"(?ms)^(\d+)\.\t\h*(.*?)(?=^\d+\.\t|\z)" prose))))

(comment
  (adventure-seeds db))

;;; Xenobestiary

(defn xenobestiary-rules
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [193 209] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Xenobestiary"}
  [db]
  (resource #'xenobestiary-rules :sections/items
            (chapter-rules db #"(?ms)^(XENOBESTIARY\n.*?)^FACTIONS$" 193
                           (str "XENOBESTIARY|Handling Potential Combat|The Reaction Roll|Humanity|"
                                "Degrees of Danger|Using the Table|Psychics and Special Traits|Robots and VIs|"
                                "Expert Systems and VIs|Expert System Bots|Virtual Intelligences|Types of Bots|"
                                "Robots In Your Campaign|VI Player Characters|Special VI Rules|Android|"
                                "VI Worker Bot|VI Vehicle Bot|Beasts|Creating Beasts|"
                                "Swarms|Beast Behavior|Importing Creatures|Styling the Beast|"
                                "Aliens|The Use of Aliens in the Game|The Like and the Others|Alien Biology|"
                                "Alien Psychology and Lenses|Alien Social Structure|Alien Technology|Aliens in the Sector|"
                                "Alien Motivation|Alien Player Characters"))))

(comment
  (xenobestiary-rules db))

(defn reaction-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [193 193] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'reaction-table
      (first (roll-table db #"(?m)^(2d6) (Reaction Result)\n((?:\d.+\n)+)"))))

(comment
  (reaction-table db))

(def ^:private npc-combat-query
  '[:find (distinct ?entry) .
    :in [?row ...] ?save ?move ?multiple
    :where
    [(get ?row :npc/saves) ?threshold]
    [(re-matches ?save ?threshold) [_ ?digits]]
    [(parse-long ?digits) ?target]
    [(get ?row :npc/move) ?distance]
    [(re-matches ?move ?distance) [_ ?meters]]
    [(parse-long ?meters) ?speed]
    [(get ?row :npc/attack) ?attack]
    (or-join [?attack ?multiple ?facts]
      (and [(number? ?attack)] [(hash-map :attack/bonus ?attack :attack/count 1) ?facts])
      (and [(= ?attack "N/A")] [(hash-map :attack/count 0) ?facts])
      (and [(string? ?attack)]
           [(re-matches ?multiple ?attack) [_ ?modifier ?times]]
           [(parse-long ?modifier) ?bonus]
           [(parse-long ?times) ?n]
           [(hash-map :attack/bonus ?bonus :attack/count ?n) ?facts]))
    [(merge ?row ?facts) ?actor]
    [(assoc ?actor :save/target ?target :movement/meters ?speed) ?entry]])

(defn npcs
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [195 195] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :npc
   :resource/name "Humanity"}
  [db]
  (resource #'npcs :table/tables
      (set (for [title ["General NPC Type" "Specific Examples"]]
             (stat-table db :reference [title "HD" "AC" "Atk." "Dmg." "Move" "ML" "Skills" "Saves"]
                        #"(?m)^(.+?) (\d+(?: HP)?) (\d+(?: \(\w+\))?) (\+\d+(?: x \d+)?|N/A) (.+) (\d+m) (\d+) (\+\d+) (\d+\+)\h*$"
                        [:npc/name :npc/hd :npc/ac :npc/attack :npc/damage :npc/move :npc/morale :npc/skills :npc/saves]
                        :stop (when (= title "General NPC Type") "Specific Examples HD AC "))))))

(comment
  (npcs db))

(defn human-combat
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [195 195] :query/kind :entities
   :resource/kind :collection :resource/entity :npc :resource/name "Humanity"}
  [db]
  (resource #'human-combat :collection/items
    (d/q npc-combat-query (mapcat :table/rows (:table/tables (npcs db)))
         #"(\d+)\+" #"(\d+)m" #"\+(\d+) x (\d+)")))

(comment
  (human-combat db))

(defn expert-system-levels
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [196 196] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :expert-system}
  [db]
  (resource #'expert-system-levels
      (stat-table db :lookup ["Level" "HD" "Atk." "Skill" "Save" "Cost"]
                  #"(?m)^(\d+) (\S+) (\S+) (\S+) (.+) (\S+)\h*$"
                  [:expert-system/level :expert-system/hd :expert-system/attack :expert-system/skill :expert-system/save :expert-system/cost])))

(comment
  (expert-system-levels db))

(defn robots
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [197 197] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :npc}
  [db]
  (resource #'robots
      (stat-table db :reference ["Robot Type" "HD" "AC" "Atk." "Dmg." "Move" "ML" "Skills" "Saves" "Cost"]
                  #"(?m)^(.+?) (\d+(?: HP)?) (\d+(?: \(\w+\))?) (\+\d+(?: x \d+)?|N/A) (.+) (\d+m) (\d+) (\+\d+) (\d+\+) ([\d,]+)\h*$"
                  [:npc/name :npc/hd :npc/ac :npc/attack :npc/damage :npc/move :npc/morale :npc/skills :npc/saves :npc/cost])))

(comment
  (robots db))

(defn robot-combat
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [197 197] :query/kind :entities
   :resource/kind :collection :resource/entity :npc :resource/name "Robot Type"}
  [db]
  (resource #'robot-combat :collection/items
    (d/q npc-combat-query (:table/rows (robots db))
         #"(\d+)\+" #"(\d+)m" #"\+(\d+) x (\d+)")))

(comment
  (robot-combat db))

(defn beasts
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [200 200] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :npc}
  [db]
  (resource #'beasts
      (stat-table db :reference ["Beast Type" "HD" "AC" "Atk." "Dmg." "Move" "ML" "Skills" "Saves"]
                  #"(?m)^(.+?) (\d+(?: HP)?) (\d+(?: \(\w+\))?) (\+\d+(?: x \d+)?|N/A) (.+) (\d+m) (\d+) (\+\d+) (\d+\+)\h*$"
                  [:npc/name :npc/hd :npc/ac :npc/attack :npc/damage :npc/move :npc/morale :npc/skills :npc/saves])))

(comment
  (beasts db))

(defn beast-combat
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [200 200] :query/kind :entities
   :resource/kind :collection :resource/entity :npc :resource/name "Beast Type"}
  [db]
  (resource #'beast-combat :collection/items
    (d/q npc-combat-query (:table/rows (beasts db))
         #"(\d+)\+" #"(\d+)m" #"\+(\d+) x (\d+)")))

(comment
  (beast-combat db))

(defn creature-tables
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 207] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Xenobestiary"}
  [db]
  (resource #'creature-tables :table/tables
      (roll-table db #"(?m)^(d\d+) (Basic Animal Features|Harmful Discharges|Alien Body Traits|Social Structure)\n((?:\d+(?:-\d+)? .+\n)+)")))

(comment
  (creature-tables db))

(defn beast-body-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 201] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Styling the Beast"}
  [db]
  (resource #'beast-body-table :table/tables
      (column-rolls db 201 "beast" #{"Body Plan" "Predator"})))

(comment
  (beast-body-table db))

(defn poison-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 201] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :poison}
  [db]
  (resource #'poison-table
      (dice-table "Poison"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?table ?row ?wrap
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?table ?text) [_ ?die ?body]]
                     [(re-seq ?row ?body) [[_ ?digits ?effect ?onset ?duration]]]
                     [(parse-long ?digits) ?roll]
                     [(clojure.string/replace ?effect ?wrap " ") ?poison]
                     [(hash-map :table/roll ?roll :poison/effect ?poison
                                :poison/onset ?onset :poison/duration ?duration) ?entry]]
                   db #"(?ms)^(d6) Poison Onset Duration\n(.*?)^You can roll"
                   #"(?ms)^(\d) (.*?)\s(Instant|1(?:d6)? \w+) (1(?:0|d6)? \w+)$" #"\s+")
                  "Onset" "Duration")))

(comment
  (poison-table db))

(defn alien-lenses
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [204 206] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :lens}
  [db]
  (resource #'alien-lenses
      (dice-table "Lens"
              (d/q '[:find [?die (distinct ?entry)]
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
                     [(hash-map :table/roll ?roll :lens/name ?name
                                :lens/description ?description) ?entry]]
                   db #"(?ms)^(d20) Lens d20 Lens\n((?:\d[^\n]+\n)+)(.*?)^Aliens •207"
                   #"(\d+) (\w+)" running-head #"(?ms)^([A-Z]\w+)\n(.*?)(?=^[A-Z]\w+$|\z)" prose))))

(comment
  (alien-lenses db))

;;; Factions

(defn factions-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [211 229] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Factions"}
  [db]
  (resource #'factions-rules :sections/items
            (chapter-rules db #"(?ms)^(FACTIONS\n.*?)^GAME MASTER RESOURCES$" 211
                           (str "FACTIONS|Using Factions in Your Game|Factions, Assets, and Turns|Defining a Faction|"
                                "Faction Assets|The Faction Turn|Acting During A Turn|Faction Actions|"
                                "Handling Special Cases|Buying and Using Assets|Using Faction Assets|Bases of Influence|"
                                "Faction Goals|Raising Faction Stats|Cunning Assets|Force Assets|"
                                "Eliminating Force Assets|Wealth Assets|Faction Tags|Factions In Your Campaign|"
                                "Creating PC Factions|Adventures and Factions|Example Factions|An Example of Faction Play|"
                                "Turn One|Turn Two|Turn Three"))))

(comment
  (factions-rules db))

(defn faction-ratings
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [217 217] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :faction}
  [db]
  (resource #'faction-ratings
      (stat-table db :lookup ["Rating" "XP Cost" "Hit Point Value"]
                  #"(?m)^(\d+) (\S+) (\d+)\h*$"
                  [:faction/rating :faction/xp-cost :faction/hit-point-value])))

(comment
  (faction-ratings db))

(defn faction-assets
  "All three asset categories. Keep unpriced and exceptional assets."
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [219 223] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :asset}
  [db]
  (resource #'faction-assets
      (table :reference ["Asset" "HP" "Cost" "TL" "Type" "Attack" "Counter" "Note"]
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
             cell-value))))

(comment
  (faction-assets db))

(defn asset-combat
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [219 223] :query/kind :entities
   :resource/kind :collection :resource/entity :asset :resource/name "Asset"}
  [db]
  (resource #'asset-combat :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?contest ?damage ?id
           :where
           [(get ?row :asset/note) ?codes]
           [(clojure.string/includes? ?codes "A") ?action]
           [(clojure.string/includes? ?codes "P") ?permission]
           [(clojure.string/includes? ?codes "S") ?special]
           [(get ?row :asset/attack) ?attack]
           [(get ?row :asset/counter) ?counter]
           (or-join [?attack ?contest ?id ?offense]
             (and [(= ?attack "None")] [(hash-map :asset/can-attack? false) ?offense])
             (and [(re-matches ?contest ?attack) [_ ?left ?right ?result]]
                  [(?id "faction" ?left) ?attacker]
                  [(?id "faction" ?right) ?defender]
                  [(clojure.string/lower-case ?result) ?outcome]
                  (or-join [?outcome ?effect]
                    (and [(= ?outcome "special")] [(hash-map :attack/special? true) ?effect])
                    (and [(not= ?outcome "special")] [(hash-map :attack/dice ?outcome) ?effect]))
                  [(assoc ?effect :asset/can-attack? true :attack/rating ?attacker
                          :defense/rating ?defender) ?offense]))
           (or-join [?counter ?damage ?response]
             (and [(= ?counter "None")] [(hash-map :asset/can-counter? false) ?response])
             (and [(= ?counter "Special")] [(hash-map :asset/can-counter? true :counter/special? true) ?response])
             (and [(re-find ?damage ?counter) [_ ?dice]]
                  [(hash-map :asset/can-counter? true :counter/dice ?dice) ?response]))
           [(merge ?row ?offense ?response) ?asset]
           [(assoc ?asset :asset/special-action? ?action :asset/permission-required? ?permission
                   :asset/special-feature-or-cost? ?special) ?entry]]
         (:table/rows (faction-assets db))
         #"(?i)(\w+) vs\.? (\w+),? (\d+d\d+(?:[+-]\d+)?|special)(?: damage)?(?: \*)?"
         #"^(\d+d\d+(?:[+-]\d+)?)" label-ident)))

(comment
  (asset-combat db))

(defn faction-tags
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [224 225] :query/kind :entities
   :resource/kind :collection :resource/entity :faction-tag
   :resource/name "Faction Tags"}
  [db]
  (resource #'faction-tags :collection/items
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
           #"(?ms)^([A-Z]\w*(?: [A-Z]\w+)*)\n(.*?)^Effect: (.*?)(?=^[A-Z]\w*(?: [A-Z]\w+)*$|\z)" prose)))

(comment
  (faction-tags db))

(defn example-factions
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [227 227] :query/kind :entities
   :resource/kind :collection :resource/entity :faction
   :resource/name "Example Factions"}
  [db]
  (resource #'example-factions :collection/items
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
           #"(?ms)^([A-Z][A-Za-z ]+)\n(.*?)^Attributes: Force (\d+), Cunning (\d+), Wealth (\d+)\nHit Points: (\d+)\nAssets: (.*?)^Tags: ([^\n]+)" prose)))

(comment
  (example-factions db))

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
               [(com.shc.stars-without-numbers.chapters/cell-value ?expensive) ?c]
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
                          [(com.shc.stars-without-numbers.chapters/attribute-score-range ?faces) [?roll ...]]
                          [(hash-map :name/language ?language :table/name ?title :table/roll ?roll
                                     :name/male ?male :name/female ?female :name/surname ?surname) ?entry])
                     (and [(identity "Place") ?title]
                          [(hash-map ?low ?a ?high ?b) [[?range ?place]]]
                          [(com.shc.stars-without-numbers.chapters/attribute-score-range ?range) [?roll ...]]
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

(comment
  (query-tables 'background-details (background-details db))
  (query-tables 'conflict-table (conflict-table db)))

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

(comment
  (tables db)
  (tables db {:table/kind :dice})
  (tables db {:table/kind #{:lookup :reference}})
  (tables db {:query/chapter :character-creation :table/kind :lookup}))

(defn page-tables
  "Return independent and embedded tables for query ranges covering PDF index n."
  [db n]
  (when (page db n)
    (tables db {:schema/index n})))

(comment
  (page-tables db 9))

(defn backgrounds
  "Join the d20 rows to their details by name, preserving both descriptions."
  [db]
  (->> (d/q '[:find [?background ...]
              :in ?rows ?details
              :where
              [(q [:find ?name ?detail
                   :in [?detail ...]
                   :where [(get ?detail :background/name) ?name]]
                  ?details) ?pairs]
              [(into {} ?pairs) ?by-name]
              [(seq ?rows) [?row ...]]
              [(get ?row :background/name) ?name]
              [(get ?row :background/description) ?blurb]
              [(get ?by-name ?name {}) ?detail]
              [(assoc ?row :background/blurb ?blurb) ?entry]
              [(merge ?entry ?detail) ?background]]
            (:table/rows (background-table db))
            (:collection/items (background-details db)))
       (sort-by :table/roll)
       vec))

(comment
  (backgrounds db))
