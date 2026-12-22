(ns com.shc.stars-without-numbers.chapters.character-creation
  (:require [clojure.set]
            [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [page-runs normalize-label resource paragraphs prose table dice-table
                     label-ident level-query level-pattern section-query]]))

(comment
  ;; Evaluate these forms once, then reuse db in the examples below.
  (require '[com.shc.stars-without-numbers.db :as rulebook])
  (def conn (rulebook/connect))
  (def db (d/db conn)))

(comment
  ;; Close the connection when you're done.
  (d/close conn))

;;; Character Creation ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Book order: Summary of Character Creation / Attributes / Skills /
;; Choosing a Background / Character Classes / Choosing a Focus /
;; Final Touches / Equipment Packages / Quick Character Creation.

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
               [(com.shc.stars-without-numbers.chapters.shared/normalize-label ?section-title) ?namespace]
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
               [(com.shc.stars-without-numbers.chapters.shared/normalize-label ?left-label) ?left-field]
               [(com.shc.stars-without-numbers.chapters.shared/normalize-label ?right-label) ?right-field]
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
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?attribute) ?id]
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
               [(com.shc.stars-without-numbers.chapters.shared/normalize-label ?section-title) ?namespace]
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
               [(com.shc.stars-without-numbers.chapters.shared/normalize-label ?left-label) ?left-field]
               [(com.shc.stars-without-numbers.chapters.shared/normalize-label ?right-label) ?right-field]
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
               [(com.shc.stars-without-numbers.chapters.character-creation/attribute-score-range ?score-text)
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
               [(hash-map :skill/level ?level :skill/description ?description) ?entry]]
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
    [(com.shc.stars-without-numbers.chapters.shared/normalize-label ?chapter-name) ?namespace]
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
    [(com.shc.stars-without-numbers.chapters.shared/normalize-label ?list-title) ?field]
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
    [(com.shc.stars-without-numbers.chapters.shared/label-ident "skill" ?name) ?id]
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
                     [(com.shc.stars-without-numbers.chapters.shared/normalize-label ?header) ?namespace]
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
                    [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute-group" ?group) ?id]
                    [(q [:find (distinct ?ref) .
                         :in [?name ...]
                         :where
                         [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?name) ?ref]]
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
                    [(com.shc.stars-without-numbers.chapters.shared/label-ident "training" ?result) ?action]
                    [(hash-map :table/roll ?roll :table/action ?action :table/result ?result) ?entry]]
                   ?faces ?cells) ?growth]
               [(q [:find (distinct ?entry) .
                    :in [[?roll _ ?last]] ?cells
                    :where
                    [(inc ?last) ?i]
                    [(nth ?cells ?i) ?raw]
                    [(clojure.string/trim ?raw) ?result]
                    [(com.shc.stars-without-numbers.chapters.shared/label-ident "training" ?result) ?action]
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
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "training" ?free) ?free-action]
               [(com.shc.stars-without-numbers.chapters.character-creation/quick-skill-actions ?quick) ?quick-actions]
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
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "class" ?name) ?id]
               [(re-find ?start ?advancement) [_ ?roll ?attribute ?floor]]
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?attribute) ?modifier]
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
                           [(com.shc.stars-without-numbers.chapters.shared/label-ident "class" ?title) ?ref]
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
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "focus" ?name) ?id]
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
                      [(com.shc.stars-without-numbers.chapters.shared/label-ident "class" ?heading) ?id]))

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
                      [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?first) ?a]
                      [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?second) ?b]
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
                     [(com.shc.stars-without-numbers.chapters.character-creation/quick-skill-actions ?skills) ?actions]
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
                     [(com.shc.stars-without-numbers.chapters.shared/label-ident "training" ?label) ?action]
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
                            [(com.shc.stars-without-numbers.chapters.shared/label-ident "training" ?name) ?action]
                            [(hash-map :table/roll ?roll :table/action ?action :skill/name ?name
                                       :skill/description ?description) ?entry])
                       (and [(not (clojure.string/includes? ?result ":"))]
                            [(com.shc.stars-without-numbers.chapters.shared/label-ident "training" ?result) ?action]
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
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "training" ?label) ?id]
               (or-join [?label ?id ?ids ?groups ?action]
                 (and [(re-matches ?growth ?label) [_ ?digits ?group]]
                      [(parse-long ?digits) ?points]
                      [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute-group" ?group) ?ref]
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

(defn quick-focus-choices
  "Resolve printed choices to the catalogs. Preserve position and the two page 27 aliases."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [27 27] :query/kind :entities
   :resource/kind :collection :resource/entity :focus-choice :resource/name "Quick Character Creation"}
  [db]
  (resource #'quick-focus-choices :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?table ...] [?focus ...] ?skills ?split
           :where
           [(get ?table :table/rows) [?row ...]]
           [(get ?row :class/name) ?class]
           [(get ?row :class/style) ?style]
           [(get ?row :table/roll) ?roll]
           [(get ?row :class/foci) ?labels]
           [(map-indexed vector ?labels) [[?position ?label]]]
           [(clojure.string/split ?label ?split) ?parts]
           [(first ?parts) ?printed]
           [(get {"Close Combat" "Close Combatant"} ?printed ?printed) ?name]
           [(get ?focus :focus/name) ?name]
           [(get ?focus :db/ident) ?id]
           (or-join [?parts ?skills ?facts]
             (and [(= 1 (count ?parts))] [(identity {}) ?facts])
             (and [(= 2 (count ?parts))]
                  [(second ?parts) ?topic]
                  [(get {"Entertain" "Perform"} ?topic ?topic) ?skill-name]
                  [(seq ?skills) [?s ...]]
                  [(get ?s :skill/name) ?skill-name]
                  [(get ?s :db/ident) ?skill]
                  [(hash-map :focus-choice/skill ?skill) ?facts]))
           [(assoc ?facts :class/name ?class :class/style ?style :table/roll ?roll
                   :focus-choice/index ?position :focus-choice/label ?label :focus-choice/focus ?id) ?entry]]
         (:table/tables (quick-focus-table db)) (:collection/items (foci db))
         (:collection/items (skills db)) #"/")))

(comment
  (quick-focus-choices db))
