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
             prose)]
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
               [(hash-map :db/ident ?id :focus/name ?name :focus/description ?description :focus/levels ?levels) ?entry]]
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
             [(hash-map :discipline/name ?name :discipline/description ?description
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
           db discipline-pattern #"(?m)^Level-0:" level-query level-pattern prose)))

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
             [(hash-map :technique/name ?name :technique/discipline ?discipline
                        :technique/level ?level :technique/description ?description
                        :section/page ?page) ?entry]]
           db #"(?ms)^(32• Biopsionics\n.*?)^SYSTEMS$"
           #"(?m)^(\w+) •(\d+)\h*$"
           #"(?ms)^(\d+)• (\w+)\n(.*?)(?=^\d+•|\z)"
           #"(?ms)^([^\n]+) Level-([1-4])\h*\n(.*?)(?=^(?:[^\n]+ Level-[1-4]\h*|Biopsionics and Hospitals|Bot Scrapping|Telepathic Control)$|\z)"
           prose)))

(comment
  (techniques db))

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

(defn- cell-value [s]
  (if (re-matches #"[+-]?\d{1,3}(?:,\d{3})+" s)
    (parse-long (str/replace s "," ""))
    (or (parse-long s) s)))

(comment
  (cell-value "10,000"))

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
