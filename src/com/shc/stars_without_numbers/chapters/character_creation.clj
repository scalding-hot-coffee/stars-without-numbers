(ns com.shc.stars-without-numbers.chapters.character-creation
  (:require [clojure.set]
            [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [index-table page-runs normalize-label resource paragraphs prose table dice-table
                     label-ident level-query level-pattern section-query]]))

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
   :backgrounds [9 0 #"(?ms)^(Choosing a Background)\n(.*?)^Training Skills and Attributes$"]})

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

(defn character-creation-steps
  "Numbered steps and their full descriptions across printed pages 4–5."
  {:db/ident :swn.sequence/character-creation-steps
   :query/book :stars-without-number :query/chapter :character-creation
   :query/pages [4 5] :query/kind :entities
   :resource/kind :sequence :resource/entity :step}
  [db]
  (let [steps
        (->> (d/q '[:find ?step ?entry
                    :in $ ?section-title ?marker? ?generation ?attributes ?scores ?credits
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
                    [(hash-map :step/number ?step :step/description ?description) ?item]
                    (or-join [?step ?item ?description ?generation ?attributes ?scores ?credits ?entry]
                      (and [(= ?step 1)]
                           [(re-find ?generation ?description) [_ ?names ?die ?array ?replacement]]
                           [(?attributes ?names) ?order]
                           [(?scores ?array) ?values]
                           [(= (count ?order) (count ?values))]
                           [(assoc ?item :generation/roll ?die :generation/roll-order ?order
                                   :generation/array ?values :generation/replacement (parse-long ?replacement)
                                   :generation/array-any-order? true :generation/optional-replacements 1) ?entry])
                      (and [(clojure.string/includes? ?description "hobby expertise")]
                           [(assoc ?item :step/selection :swn.rule/hobby-skill) ?entry])
                      (and [(= ?step 13)]
                           [(re-find ?credits ?description) [_ ?dice ?scale]]
                           [(assoc ?item :step/equipment :swn.catalog/equipment-packages
                                   :credits/dice ?dice :credits/multiplier (parse-long ?scale)) ?entry])
                      (and [(= ?step 18)]
                           [(clojure.string/includes? ?description "a name and a goal")]
                           [(clojure.string/includes? ?description "goal might change") ?changeable]
                           [(assoc ?item :step/required-fields #{:character/name :character/goal}
                                   :goal/changeable? ?changeable) ?entry])
                      (and [(not (contains? #{1 13 18} ?step))]
                           [(not (clojure.string/includes? ?description "hobby expertise"))]
                           [(identity ?item) ?entry]))]
                  db "Summary of Character Creation" #(boolean (re-matches #"\d+\." %))
                  #"using (.*?)\. .*?Roll (\d+d\d+) .*?in order, or use an array of (.*?) assigned as you wish\. If you randomly roll your scores you may then pick one attribute to change to a score of (\d+)"
                  (fn [names]
                    (mapv #(hash-map :score/attribute (label-ident "attribute" %))
                          (str/split names #", (?:and )?")))
                  (fn [scores] (mapv parse-long (re-seq #"\d+" scores)))
                  #"roll (\d+d\d+) x (\d+) to find out how many starting credits")
             (into (sorted-map))
             vals
             vec)]
    (resource #'character-creation-steps
              (assoc (introduction db (:character-creation-steps introductions))
                     :sequence/steps steps))))

(defn attribute-effects-table
  "Attribute effect rows, keyed by normalized section title and column header."
  {:db/ident :swn.table/attribute-effects
   :query/book :stars-without-number :query/chapter :character-creation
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

(def attribute-score-range #'com.shc.stars-without-numbers.chapters.shared/inclusive-range)

(defn attribute-modifier-table
  "Expanded integer score/modifier rows, keyed by section title and headers."
  {:db/ident :swn.table/attribute-modifier
   :query/book :stars-without-number :query/chapter :character-creation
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
               [(com.shc.stars-without-numbers.chapters.shared/inclusive-range ?score-text)
                [?score ...]]
               [(hash-map ?score-key ?score ?modifier-key ?modifier) ?entry]]
             db "Attributes" "Attribute Score" "Modifier" #(boolean (re-matches #"[+-]\d+" %))))))

(defn skill-level-table
  "Skill levels as integers with their descriptions from printed page 7."
  {:db/ident :swn.table/skill-level
   :query/book :stars-without-number :query/chapter :character-creation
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

(defn training-ident
  "A starting level is a parameter of the grant. Receiving a skill during
   training uses the receipt rules instead, even for the same skill."
  [label]
  (cond
    (str/starts-with? label "Change a level-") :training/upgrade-skill
    (str/starts-with? label "+") (label-ident "training" (str/replace label #"^\+\d+ " "increase "))
    :else (if-let [[_ skill] (re-matches #"(.+)-(\d+)" label)]
            (label-ident "training" (str "start " skill))
            (label-ident "training" label))))

(defn- psychic-skill-table-source [db]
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
                 [(com.shc.stars-without-numbers.chapters.character-creation/training-ident ?label) ?action]
                 [(com.shc.stars-without-numbers.chapters.shared/label-ident "skill" ?name) ?skill-id]
                 [(hash-map :row/skill ?skill-id :table/roll ?roll :table/action ?action :skill/name ?name
                            :skill/level ?level :skill/description ?description) ?entry]]
               db #"(?m)^(d\d+) Psychic Skill\n((?:\d.+\n)+)" #"(?m)^(\d) (\w+)-(\d+), (.+)$"))
         :table/class :class/psychic
         :psychic/selection :ability/psychic-bonus-skills))

(defn- bonus-skill-table-source [db]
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
                        [(com.shc.stars-without-numbers.chapters.character-creation/training-ident ?name) ?action]
                        [(com.shc.stars-without-numbers.chapters.shared/label-ident "skill" ?name) ?skill-id]
                        [(hash-map :row/skill ?skill-id :table/roll ?roll :table/action ?action :skill/name ?name
                                   :skill/description ?description) ?entry])
                   (and [(not (clojure.string/includes? ?result ":"))]
                        [(com.shc.stars-without-numbers.chapters.character-creation/training-ident ?result) ?action]
                        [(hash-map :table/roll ?roll :table/action ?action :table/result ?result) ?entry]))]
               db #"(?m)^(d\d+) Bonus Skill\n((?:\d.+\n)+)" #"(?m)^(\d+) (.+)$" #"(\w+): (.+)")))

(defn- skill-summaries [table]
  (into {} (for [row (:table/rows table) :when (:row/skill row)]
             [(:row/skill row) (:skill/description row)])))

(defn skills
  "Standard skills listed before the Psychic Skills heading on printed page 8."
  {:db/ident :swn.catalog/skills
   :query/book :stars-without-number :query/chapter :character-creation
   :query/pages [8 8] :query/kind :entities
   :resource/kind :collection :resource/entity :skill}
  [db]
  (let [[key items] (d/q skill-list-query db < #(str/ends-with? % ":"))
        summaries (skill-summaries (bonus-skill-table-source db))]
    (resource #'skills
              (assoc (introduction db (:skills introductions))
                     :resource/key key
                     :collection/items (into #{} (map #(assoc % :skill/summary (summaries (:db/ident %)))) items)))))

(defn psychic-skills
  "Psychic skills listed after the Psychic Skills heading on printed page 8."
  {:db/ident :swn.catalog/psychic-skills
   :query/book :stars-without-number :query/chapter :character-creation
   :query/pages [8 8] :query/kind :entities
   :resource/kind :collection :resource/entity :skill}
  [db]
  (let [[key items] (d/q skill-list-query db > #(str/ends-with? % ":"))
        summaries (skill-summaries (psychic-skill-table-source db))]
    (resource #'psychic-skills
              (assoc (introduction db (:psychic-skills introductions))
                     :resource/key key
                     :collection/items (into #{} (map #(assoc % :skill/summary (summaries (:db/ident %)))) items)))))

(defn- background-rolls [db]
  (d/q '[:find ?die ?roll ?background-id ?description
         :in $ ?section-title ?die ?header ?separator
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

         ;; The next ET operator closes this table's text object.
         [?page :PDFStreamParser/parse ?die-token]
         [?die-token :COSString/getString ?die]
         [?die-token :schema/index ?die-index]
         [?page :PDFStreamParser/parse ?header-token]
         [?header-token :COSString/getString ?header]
         [?header-token :schema/index ?start]
         [(< ?die-index ?start)]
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
         [(com.shc.stars-without-numbers.chapters.shared/label-ident "background" ?background) ?background-id]]
       db "Choosing a Background" "d20" "Background" #"^[.,]\s+"))

(defn background-table
  "The background table on printed page 9, with :table/die and a set of :table/rows."
  {:db/ident :swn.table/background
   :query/book :stars-without-number :query/chapter :character-creation
   :query/pages [9 9] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :background}
  [db]
  (resource #'background-table
    (dice-table "Background"
      (d/q '[:find [?die (distinct ?entry)]
             :in [[?die ?roll ?id _]]
             :where
             [(hash-map :table/roll ?roll :row/background ?id) ?entry]]
           (background-rolls db)))))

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

(defn quick-skill-actions [labels]
  (mapv (fn [label]
          (let [[_ digits] (re-matches #".+-(\d+)" label)]
            {:slot/training (training-ident label) :skill/level (parse-long digits)}))
        labels))

(defn backgrounds
  "Backgrounds with page 9 summaries and full profiles from printed pages 10–15."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [10 15] :query/kind :entities
   :resource/kind :collection :resource/entity :background :query/embedded-tables :dice}
  [db]
  (let [items
        (d/q '[:find (distinct ?background) .
               :in $ ?roll-pattern ?skill-pattern ?summaries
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
                    [(com.shc.stars-without-numbers.chapters.character-creation/training-ident ?result) ?action]
                    [(hash-map :table/roll ?roll :table/action ?action :table/result ?result) ?entry]]
                   ?faces ?cells) ?growth]
               [(q [:find (distinct ?entry) .
                    :in [[?roll _ ?last]] ?cells
                    :where
                    [(inc ?last) ?i]
                    [(nth ?cells ?i) ?raw]
                    [(clojure.string/trim ?raw) ?result]
                    [(com.shc.stars-without-numbers.chapters.character-creation/training-ident ?result) ?action]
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
               [(com.shc.stars-without-numbers.chapters.character-creation/training-ident ?free) ?free-action]
               [(re-find #"-([0-9]+)$" ?free) [_ ?free-digits]]
               [(parse-long ?free-digits) ?free-level]
               [(com.shc.stars-without-numbers.chapters.character-creation/quick-skill-actions ?quick) ?quick-actions]
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "background" ?name) ?background-id]
               [(get ?summaries ?background-id) ?summary]
               [(hash-map :db/ident ?background-id :background/name ?name
                          :background/summary ?summary
                          :background/free-action ?free-action :background/free-level ?free-level
                          :background/quick-actions ?quick-actions
                          :background/description ?description
                          :background/free-skill ?free
                          :background/quick-skills ?quick
                          :background/growth ?growth-table
                          :background/learning ?learning-table) ?background]]
             db #"\d+" #".+-\d+"
             (into {} (for [[_ _ id summary] (background-rolls db)] [id summary])))]
    (resource #'backgrounds
              (assoc (introduction db (:backgrounds introductions))
                     :collection/items items))))

(defn- combat-skill-names [growth]
  (let [[_ names] (re-find #"“Any Combat” mean that you can pick either ([^.]+?) as you choose"
                           (:resource/description growth))]
    (set (str/split names #", (?:or )?"))))

(def ^:private class-section
  #"(?ms)^Character Classes •17\h*\n(.*?)^Choosing A Class and Focus$")

(def ^:private class-pattern
  #"(?ms)^(Expert|Warrior|Psychic|Adventurer)\n(.*?)^((?:Class Abilities|Partial Expert)\n.*?)^Hit Points and Attack Bonus\n(.*?)(?=^(?:Psychic|Adventurer|18• Character Classes)$|\z)")

(def ^:private ability-heading
  #"(?ms)^(Class Abilities|Partial \w+)\n(.*?)(?=^Partial \w+$|\z)")

(defn class-abilities
  "One printed grant per entity. Order is one-based within each full or partial class."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [17 18] :query/kind :entities
   :resource/kind :collection :resource/entity :ability :resource/name "Class Abilities"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in $ ?section ?profile ?heading-pattern ?clean ?bullet ?grant
                   ?focus ?attack ?hp ?effort ?skills ?combat ?choice ?psychic
               :where
               [_ :PDFTextStripper/getText ?source]
               [(re-find ?section ?source) [_ ?pages]]
               [(re-seq ?profile ?pages) [[_ ?name ?intro ?block _]]]
               ;; Adventurer's own grant is in the introduction. Its three
               ;; subheadings own the partial grants, never the Adventurer.
               (or-join [?name ?intro ?block ?owner ?parts]
                 (and [(?clean ?intro) ?description]
                      [(re-find ?choice ?description) ?sentence]
                      [(identity ?name) ?owner]
                      [(vector ?sentence) ?parts])
                 (and [(re-seq ?heading-pattern ?block) [[_ ?heading ?raw]]]
                      [(?clean ?raw) ?body]
                      (or-join [?name ?heading ?body ?owner ?parts]
                        (and [(= ?heading "Class Abilities")]
                             [(identity ?name) ?owner]
                             [(clojure.string/split ?body ?bullet) ?sections]
                             [(subvec ?sections 1) ?parts])
                        (and [(not= ?heading "Class Abilities")]
                             [(identity ?heading) ?owner]
                             [(clojure.string/split ?body ?grant) ?parts]))))
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "class" ?owner) ?class]
               [(count ?parts) ?n]
               [(range ?n) [?index ...]]
               [(inc ?index) ?order]
               [(nth ?parts ?index) ?text]
               (or-join [?text ?block ?facts]
                 (and [(re-matches ?choice ?text)]
                      [(q [:find (distinct ?ref) .
                           :in ?body ?pattern
                           :where
                           [(re-seq ?pattern ?body) [[_ ?title _]]]
                           [(com.shc.stars-without-numbers.chapters.shared/label-ident "class" ?title) ?ref]]
                          ?block ?heading-pattern) ?options]
                      [(hash-map :ability/type :ability/partial-classes :ability/picks 2
                                 :ability/partial-classes ?options) ?facts])
                 (and [(re-find ?focus ?text) [_ ?kind]]
                      [(keyword "focus" ?kind) ?category]
                      [(hash-map :ability/type :ability/focus :ability/extra-focus-levels 1
                                 :ability/focus-category ?category :ability/background-related? true) ?facts])
                 (and [(clojure.string/includes? ?text "Once per scene, as an Instant ability")]
                      [(clojure.string/includes? ?text "after the dice are rolled") ?after]
                      [(clojure.string/includes? ?text "negate a successful attack roll") ?negate]
                      [(clojure.string/includes? ?text "turn a missed attack roll") ?hit]
                      [(clojure.string/includes? ?text "effects without an attack roll") ?requires-roll]
                      [(clojure.string/includes? ?text "environmental damage") ?environment]
                      [(clojure.string/includes? ?text "hits on a vehicle") ?vehicle]
                      [(hash-map :ability/type :ability/combat-luck :ability/uses-per-scene 1
                                 :ability/action :action/instant :ability/after-roll? ?after
                                 :ability/negate-hit? ?negate :ability/convert-miss? ?hit
                                 :ability/requires-attack-roll? ?requires-roll
                                 :ability/excludes-environmental-damage? ?environment
                                 :ability/excludes-vehicle-hits? ?vehicle) ?facts])
                 (and [(re-find ?hp ?text) [_ ?amount]]
                      [(get {"two" 2 "2" 2} ?amount) ?bonus]
                      [(hash-map :ability/type :ability/hit-points :ability/hp-per-level ?bonus) ?facts])
                 (and [(re-find ?attack ?text) [_ ?digits]]
                      [(parse-long ?digits) ?increment]
                      [(hash-map :ability/type :ability/attack-bonus :ability/attack-bonus ?increment
                                 :ability/attack-levels #{1 5}) ?facts])
                 (and [(clojure.string/includes? ?text "reroll a failed skill check")]
                      [(clojure.string/includes? ?text "taking the new roll if it’s better") ?better]
                      [(hash-map :ability/type :ability/skill-reroll :ability/uses-per-scene 1
                                 :ability/keep-better? ?better) ?facts])
                 (and [(clojure.string/includes? ?text "skill point ")]
                      [(q [:find (distinct ?ref) .
                           :in [?skill ...] ?excluded
                           :where
                           [(get ?skill :skill/name) ?skill-name]
                           [(not (contains? ?excluded ?skill-name))]
                           [(get ?skill :db/ident) ?ref]]
                          ?skills ?combat) ?allowed]
                      [(hash-map :ability/type :ability/skill-point :ability/extra-skill-points-per-level 1
                                 :ability/eligible-skills ?allowed) ?facts])
                 (and [(clojure.string/includes? ?text "capable of learning psychic disciplines")]
                      [(hash-map :ability/type :ability/disciplines :psychic/restricted? false) ?facts])
                 (and [(clojure.string/includes? ?text "choose any two psychic skills")]
                      [(hash-map :ability/type :ability/bonus-skills :ability/eligible-skills ?psychic
                                 :psychic/skill-picks 2
                                 :psychic/starting-level 0 :psychic/repeat-level 1
                                 :psychic/free-technique-level-on-repeat 1) ?facts])
                 (and [(clojure.string/includes? ?text "Pick one psychic discipline")]
                      [(hash-map :ability/type :ability/bonus-skills :ability/eligible-skills ?psychic
                                 :psychic/skill-picks 1
                                 :psychic/starting-level 0 :psychic/restricted? true) ?facts])
                 (and [(re-find ?effort ?text) [_ ?base ?first ?second ?minimum]]
                      [(parse-long ?base) ?points]
                      [(parse-long ?minimum) ?floor]
                      [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?first) ?a]
                      [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?second) ?b]
                      [(hash-set ?a ?b) ?attributes]
                      [(clojure.string/includes? ?text "highest psychic skill") ?highest]
                      [(get {true :psychic/highest false :psychic/initial-discipline} ?highest) ?skill-source]
                      [(hash-map :ability/type :ability/effort :psychic/effort-base ?points
                                 :psychic/effort-minimum ?floor :psychic/best-modifier-from ?attributes
                                 :psychic/effort-skill ?skill-source) ?facts]))
               [(get ?facts :ability/type) ?type]
               [(name ?type) ?label]
               [(name ?class) ?slug]
               [(str ?slug "-" ?label) ?key]
               [(keyword "ability" ?key) ?id]
               [(assoc ?facts :db/ident ?id :ability/class ?class
                       :ability/order ?order :ability/description ?text) ?entry]]
             db class-section class-pattern ability-heading prose
             #"\s*•\s+" #"\s+(?=Gain (?:\+|\d|an extra)|Your maximum Effort equals)"
             #"free level in a (non-combat|combat)(?:-related)? focus"
             #"Gain \+(\d+) to your attack bonus at first and fifth levels"
             #"(two|2) extra maximum hit points"
             #"maximum Effort (?:equals|is equal to) (\d+) plus .*?your (\w+) or (\w+) modifiers.*?(?:minimum of|lower than) (\d+)"
             (:collection/items (skills db))
             (combat-skill-names (introduction db (:attribute-growth-rules introductions)))
             #"To define your Adventurer’s abilities, pick two of the following three partial classes\."
             (into #{} (map :db/ident) (:collection/items (psychic-skills db))))]
    (when-not (= 17 (count items) (count (set (map :db/ident items))))
      (throw (ex-info "Incomplete or duplicate class abilities" {:ids (mapv :db/ident items)})))
    (resource #'class-abilities :collection/items items)))

(def ^:private class-ability-refs
  '[:find (distinct ?ref) .
    :in [?grant ...] ?class
    :where
    [(get ?grant :ability/class) ?owner]
    [(= ?owner ?class)]
    [(get ?grant :db/ident) ?ref]])

(defn partial-classes
  "The options on page 18. Only the selected pair contributes to an Adventurer."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [18 18] :query/kind :entities
   :resource/kind :collection :resource/entity :class :resource/name "Adventurer"}
  [db]
  (resource #'partial-classes :collection/items
      (d/q '[:find (distinct ?entry) .
             :in $ ?section ?profile ?heading ?clean ?refs ?definitions
             :where
             [_ :PDFTextStripper/getText ?source]
             [(re-find ?section ?source) [_ ?pages]]
             [(re-seq ?profile ?pages) [[_ ?owner _ ?block _]]]
             [(= ?owner "Adventurer")]
             [(re-seq ?heading ?block) [[_ ?name ?raw]]]
             [(?clean ?raw) ?description]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "class" ?name) ?id]
             [(q ?refs ?definitions ?id) ?abilities]
             [(hash-map :db/ident ?id :class/name ?name :class/description ?description
                        :class/abilities ?abilities) ?entry]]
           db class-section class-pattern ability-heading prose class-ability-refs
           (:collection/items (class-abilities db)))))

(defn classes
  "Primary classes and advancement. Apply HP grants to the base die only.
   The printed expression already includes the full Warrior's bonus."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [17 18] :query/kind :entities
   :resource/kind :collection :resource/entity :class}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in $ ?section ?profile ?heading ?clean ?start ?attack ?refs ?definitions ?bullet
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?section ?text) [_ ?pages]]
               [(re-seq ?profile ?pages) [[_ ?name ?intro ?block ?hp]]]
               [(?clean ?intro) ?description]
               [(?clean ?hp) ?advancement]
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "class" ?name) ?id]
               [(re-find ?start ?advancement) [_ ?printed ?roll ?attribute ?floor]]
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
               [(q ?refs ?definitions ?id) ?abilities]
               (or-join [?id ?block ?options]
                 (and [(re-find ?heading ?block) [_ ?title ?raw]]
                      [(= ?title "Class Abilities")]
                      [(?clean ?raw) ?body]
                      [(clojure.string/split ?body ?bullet 2) [?lead _]]
                      [(hash-map :class/ability-introduction ?lead) ?options])
                 (and [(= ?id :class/adventurer)] [(identity {}) ?options]))
               [(assoc ?options :db/ident ?id :class/name ?name :class/description ?description
                       :class/abilities ?abilities :class/hit-points-and-attack-bonus ?advancement
                       :class/printed-hp-roll ?printed :class/starting-hp-roll ?roll
                       :class/hp-modifier ?modifier :class/hp-minimum ?minimum
                       :class/starting-attack-bonus ?initial :class/attack-level-divisor ?divisor
                       :class/attack-rounding :rounding/down) ?entry]]
             db class-section class-pattern ability-heading prose
             #"roll ((\d+d\d+)(?:\+\d+)?) and add your (\w+) modifier, to a minimum of (\d+)"
             #"\+(\d+) at first level"
             class-ability-refs (:collection/items (class-abilities db)) #"\s*•\s+")]
    (resource #'classes
              (assoc (introduction db (:classes introductions))
                     :collection/items items))))

(def ^:private bonus-skill-pattern #"^Gain ([^.]+?) as a bonus(?: skill)?\.")

(defn- focus-profiles [db]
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
           (and [(contains? #{:focus/armsman :focus/gunslinger} ?id)]
                [(clojure.string/includes? ?description "For thrown weapons")]
                [(get {:focus/armsman :focus/gunslinger :focus/gunslinger :focus/armsman} ?id) ?other]
                [(hash-map :thrown/incompatible-focus ?other) ?limits])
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
                [(hash-map :focus/gm-defined? true :focus/may-require-system-strain? true
                           :strain/rule :swn.rule/system-strain) ?limits])
           (and [(not (contains? #{:focus/psychic-training :focus/wild-psychic-talent
                                   :focus/specialist :focus/unique-gift
                                   :focus/armsman :focus/gunslinger} ?id))]
                [(hash-map) ?limits]))
         [(assoc ?limits :db/ident ?id :focus/name ?name
                 :focus/description ?description :focus/levels ?levels) ?entry]]
       db #"(?ms)^The Focus List\n(.*?)^PCs and Languages$"
       #"(?ms)^([A-Z]\w*(?: [A-Z]\w+)*)\h*\n(.*?)(?=^(?:[A-Z]\w*(?: [A-Z]\w+)*\h*$|Foci •|22•)|\z)"
       #"(?m)^Level \d+: " level-query level-pattern #(prose (str/replace % "Int/\nAdminister" "Int/Administer"))))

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

(defn focus-benefits
  "One ability per independent grant on pages 20–23, ordered within its level.
   Bonus skills are alternatives before character-specific restrictions."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [20 23] :query/kind :entities
   :resource/kind :collection :resource/entity :ability :resource/name "The Focus List"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in $ [?focus ...] ?catalog ?list ?before ?after ?label? ?combat ?grant-pattern ?choices-split
                   ?die ?integer ?signed ?ac ?tech ?punch ?drive ?level-pattern
               :where
               [(q ?catalog $ ?list ?before ?after ?label? ?combat) [?ids ?groups]]
               [(get ?focus :db/ident) ?id]
               [(get ?focus :focus/description) ?intro]
               [(get ?focus :focus/levels) ?levels]
               [(get ?levels 1) ?raw]
               [(get ?levels 2) ?two]
               ;; The bonus sentence is optional. A choice of skills grants one pick.
               [(q [:find [?bonus ...]
                    :in ?text ?sentence-pattern ?choice-separator ?groups ?ids
                    :where
                    [(re-find ?sentence-pattern ?text) [?sentence ?choice]]
                    [(clojure.string/split ?choice ?choice-separator) ?named]
                    [(get ?groups ?choice ?named) ?names]
                    [(q [:find (distinct ?ref) .
                         :in [?option ...] ?index
                         :where [(get ?index ?option :skill/unknown) ?ref]]
                        ?names ?ids) ?skills]
                    [(hash-map :ability/type :ability/bonus-skill :ability/description ?sentence
                               :ability/eligible-skills ?skills :ability/skill-picks 1
                               :ability/creation-rule :swn.rule/skill-training
                               :ability/advancement-rule :swn.rule/focus-advancement) ?bonus]]
                   ?raw ?grant-pattern ?choices-split ?groups ?ids) ?bonus-grants]
               [(clojure.string/replace-first ?raw ?grant-pattern "") ?rest]
               [(clojure.string/trim ?rest) ?one]
               (or-join [?id ?intro ?one ?two ?first ?second]
                 (and [(= ?id :focus/alert)]
                      [(clojure.string/includes? ?one "cannot be surprised") ?immune]
                      [(clojure.string/includes? ?one "roll twice and take the best result")]
                      [(clojure.string/includes? ?two "always act first") ?first-in-round]
                      [(clojure.string/split ?one (re-pattern " (?=When you roll initiative)"))
                       [?one0 ?one1]]
                      [(vector (hash-map :ability/type :ability/immunity :ability/description ?one0
                                         :initiative/surprise-immunity? ?immune
                                         :initiative/execution-immunity? true)
                               (hash-map :ability/type :ability/initiative-roll :ability/description ?one1
                                         :initiative/rolls 2 :initiative/keep-best? true)) ?first]
                      [(vector (hash-map :ability/type :ability/act-first :ability/description ?two
                                         :initiative/first? ?first-in-round
                                         :initiative/exception-focus :focus/alert)) ?second])

                 (and [(= ?id :focus/armsman)]
                      [(re-find ?tech ?two) [_ ?tl]]
                      [(parse-long ?tl) ?rating]
                      [(re-find ?die ?two) ?damage]
                      [(clojure.string/split ?one (re-pattern " (?=You may add)"))
                       [?one0 ?one1]]
                      [(vector (hash-map :ability/type :ability/draw :ability/description ?one0
                                         :weapon/types #{:weapon/melee :weapon/thrown}
                                         :ability/action :action/instant
                                         :weapon/sheathe? true)
                               (hash-map :ability/type :ability/damage :ability/description ?one1
                                         :damage/skill :skill/stab
                                         :damage/weapon-types #{:weapon/melee :weapon/thrown}
                                         :shock/bonus-skill :skill/stab :shock/requires-existing-shock? true)) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=Even on a miss)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/overcome-armor :ability/description ?two0
                                         :armor/effective-tech-level ?rating
                                         :armor/weapon-types #{:weapon/primitive-melee :weapon/primitive-thrown})
                               (hash-map :ability/type :ability/miss-damage :ability/description ?two1
                                         :miss/damage ?damage :miss/add-shock? true :miss/melee-only? true
                                         :miss/excluded-skill :skill/punch)) ?second])

                 (and [(= ?id :focus/assassin)]
                      [(clojure.string/includes? ?one "point-blank ranged attacks") ?point-blank]
                      [(clojure.string/includes? ?two "split this Move action") ?split]
                      [(clojure.string/split ?one (re-pattern " (?=You can draw|and your point-blank)"))
                       [?one0 ?one1 ?one2]]
                      [(vector (hash-map :ability/type :ability/conceal :ability/description ?one0
                                         :concealment/maximum-size "knife or pistol"
                                         :concealment/defeated-by "strip search")
                               (hash-map :ability/type :ability/draw :ability/description ?one1
                                         :ability/action :action/on-turn)
                               (hash-map :ability/type :ability/surprise-hit :ability/description ?one2
                                         :surprise/automatic-hit-at-point-blank? ?point-blank
                                         :surprise/requires-concealed-weapon? true)) ?first]
                      [(vector (hash-map :ability/type :ability/execution-move :ability/description ?two
                                         :execution/move-same-round? true :execution/split-move? ?split
                                         :execution/bypass-bodyguards? true
                                         :execution/bypass-physical-barriers? false)) ?second])

                 (and [(= ?id :focus/authority)]
                      [(clojure.string/includes? ?one "Once per day")]
                      [(re-find ?signed ?two) ?digits]
                      [(parse-long ?digits) ?bonus]
                      [(vector (hash-map :ability/type :ability/request :ability/description ?one
                                         :request/uses-per-day 1 :request/attribute :attribute/charisma
                                         :request/skill :skill/lead :request/difficulty :npc/morale
                                         :request/permits-hostile-target? false :request/permits-harm? false
                                         :request/permits-extremely-uncharacteristic? false)) ?first]
                      [(vector (hash-map :ability/type :ability/leadership :ability/description ?two
                                         :follower/npc-only? true :follower/voluntary? true
                                         :follower/direct-leadership? true
                                         :follower/morale-skill :skill/lead
                                         :follower/hit-bonus-skill :skill/lead :follower/check-bonus ?bonus)) ?second])

                 (and [(= ?id :focus/close-combatant)]
                      [(re-find ?ac ?two) [_ ?digits]]
                      [(parse-long ?digits) ?rating]
                      [(clojure.string/split ?one (re-pattern " (?=You ignore Shock)"))
                       [?one0 ?one1]]
                      [(vector (hash-map :ability/type :ability/pistol-in-melee :ability/description ?one0
                                         :melee/pistol-penalty? false)
                               (hash-map :ability/type :ability/shock-immunity :ability/description ?one1
                                         :melee/shock-immunity? true)) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=The Fighting Withdrawal)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/shock :ability/description ?two0
                                         :shock/effective-ac ?rating :shock/melee-only? true)
                               (hash-map :ability/type :ability/withdrawal :ability/description ?two1
                                         :ability/action :action/on-turn :withdrawal/free? true)) ?second])

                 (and [(= ?id :focus/connected)]
                      [(clojure.string/includes? ?one "at least a week")]
                      [(clojure.string/includes? ?two "Once per game session")]
                      [(vector (hash-map :ability/type :ability/contacts :ability/description ?one
                                         :contacts/minimum-weeks 1 :contacts/entirely-hostile? false
                                         :contacts/favors-per-day 1 :contacts/gm-decides-scope? true)) ?first]
                      [(vector (hash-map :ability/type :ability/meeting :ability/description ?two
                                         :contacts/meetings-per-session 1
                                         :contacts/requires-plausibility? true
                                         :contacts/player-chooses-time-and-place? true
                                         :contacts/gm-chooses-person? true)) ?second])

                 (and [(= ?id :focus/die-hard)]
                      [(re-find ?integer ?one) ?digits]
                      [(parse-long ?digits) ?points]
                      [(clojure.string/includes? ?one "retroactively") ?retroactive]
                      [(clojure.string/includes? ?two "first time each day")]
                      [(clojure.string/split ?one (re-pattern " (?=You automatically stabilize)"))
                       [?one0 ?one1]]
                      [(vector (hash-map :ability/type :ability/hit-points :ability/description ?one0
                                         :ability/hp-per-level ?points :hp/retroactive? ?retroactive)
                               (hash-map :ability/type :ability/stabilization :ability/description ?one1
                                         :hp/automatic-stabilization? true :hp/excludes-heavy-weapons? true)) ?first]
                      [(vector (hash-map :ability/type :ability/survival :ability/description ?two
                                         :hp/survivals-per-day 1 :hp/injury-threshold 0 :hp/remaining 1
                                         :hp/excludes-heavy-weapons? true :hp/excludes-similar-trauma? true)) ?second])

                 (and [(= ?id :focus/diplomat)]
                      [(re-find ?integer ?one) ?digits]
                      [(parse-long ?digits) ?reroll]
                      [(clojure.string/includes? ?two "at least thirty seconds")]
                      [(clojure.string/split ?one (re-pattern " (?=Reroll 1s)"))
                       [?one0 ?one1]]
                      [(vector (hash-map :ability/type :ability/languages :ability/description ?one0
                                         :language/common-sector-languages? true :language/working-weeks 1
                                         :language/fluency-months 1)
                               (hash-map :ability/type :ability/reroll :ability/description ?one1
                                         :check/reroll-face ?reroll
                                         :check/scopes #{:check/negotiation :check/diplomacy})) ?first]
                      [(vector (hash-map :ability/type :ability/reaction :ability/description ?two
                                         :reaction/uses-per-session 1 :reaction/minimum-seconds 30
                                         :reaction/steps-toward-friendly 1 :reaction/intelligent-npc? true)) ?second])

                 (and [(= ?id :focus/gunslinger)]
                      [(re-find ?die ?two) ?damage]
                      [(clojure.string/includes? ?two "Once per round")]
                      [(clojure.string/split ?one (re-pattern " (?=You may add)"))
                       [?one0 ?one1]]
                      [(vector (hash-map :ability/type :ability/draw :ability/description ?one0
                                         :weapon/types #{:weapon/ranged :weapon/thrown}
                                         :ability/action :action/on-turn
                                         :weapon/holster? true)
                               (hash-map :ability/type :ability/damage :ability/description ?one1
                                         :damage/skill :skill/shoot
                                         :damage/weapon-types #{:weapon/ranged :weapon/thrown})) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=Even on a miss)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/reload :ability/description ?two0
                                         :ability/uses-per-round 1 :reload/maximum-rounds 1
                                         :ability/action :action/on-turn)
                               (hash-map :ability/type :ability/miss-damage :ability/description ?two1
                                         :miss/skill :skill/shoot :miss/damage ?damage)) ?second])

                 (and [(= ?id :focus/hacker)]
                      [(re-find ?die ?one) ?pool]
                      [(re-find ?die ?two) ?duration]
                      [(re-seq ?integer ?two) ?values]
                      [(last ?values) ?digits]
                      [(parse-long ?digits) ?minutes]
                      [(vector (hash-map :ability/type :ability/check :ability/description ?one
                                         :hacking/rule :swn.rule/program-check :check/dice ?pool
                                         :check/drop-lowest 1)) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=You have an instinctive)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/duration :ability/description ?two0
                                         :hacking/rule :swn.rule/program-check
                                         :hacking/duration-die ?duration :hacking/control-bonus-skill :skill/program
                                         :hacking/minutes-per-unit ?minutes)
                               (hash-map :ability/type :ability/protocols :ability/description ?two1
                                         :hacking/protocols :swn.rule/data-protocols
                                         :hacking/always-familiar? true :hacking/requires-protocols? false)) ?second])

                 (and [(= ?id :focus/healer)]
                      [(re-find ?die ?one) ?pool]
                      [(re-find ?die ?two) ?healing]
                      [(clojure.string/includes? ?two "twice as many hit points")]
                      [(clojure.string/split ?one (re-pattern " (?=When rolling Heal)"))
                       [?one0 ?one1]]
                      [(vector (hash-map :ability/type :ability/stabilize :ability/description ?one0
                                         :stabilize/adjacent-only? true :stabilize/targets-per-round 1
                                         :ability/action :action/on-turn)
                               (hash-map :ability/type :ability/check :ability/description ?one1
                                         :check/skill :skill/heal :check/dice ?pool :check/drop-lowest 1)) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=Using only basic)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/healing :ability/description ?two0
                                         :healing/technology-multiplier 2)
                               (hash-map :ability/type :ability/first-aid :ability/description ?two1
                                         :first-aid/die ?healing :first-aid/skill :skill/heal
                                         :first-aid/minutes 10 :first-aid/group? true
                                         :first-aid/uses-per-target-per-day 1)) ?second])

                 (and [(= ?id :focus/henchkeeper)]
                      [(re-find ?integer ?one) ?digits]
                      [(parse-long ?digits) ?hours]
                      [(clojure.string/includes? ?one "every three character levels")]
                      [(clojure.string/split ?one (re-pattern " (?=These henchmen|You can have one|You can release)"))
                       [?one0 ?one1 ?one2 ?one3]]
                      [(vector (hash-map :ability/type :ability/recruitment :ability/description ?one0
                                         :henchmen/recruitment-hours ?hours
                                         :henchmen/requires-availability? true)
                               (hash-map :ability/type :ability/henchmen :ability/description ?one1
                                         :henchmen/profile "Peaceful Humans"
                                         :henchmen/self-defense-only? true)
                               (hash-map :ability/type :ability/capacity :ability/description ?one2
                                         :henchmen/levels-per-henchman 3 :henchmen/rounding :rounding/up)
                               (hash-map :ability/type :ability/release :ability/description ?one3
                                         :henchmen/release-without-hard-feelings? true
                                         :henchmen/may-rehire? true)) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=You can make faithful)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/henchmen :ability/description ?two0
                                         :henchmen/profile "Martial Humans"
                                         :henchmen/fight-unless-overwhelmed? true)
                               (hash-map :ability/type :ability/recruitment :ability/description ?two1
                                         :henchmen/skilled-recruits-require-favor? true)) ?second])

                 (and [(= ?id :focus/ironhide)]
                      [(re-find ?integer ?one) ?digits]
                      [(parse-long ?digits) ?base]
                      [(clojure.string/includes? ?one "half your character level, rounded up")]
                      [(clojure.string/includes? ?intro "don’t stack with armor")]
                      [(vector (hash-map :ability/type :ability/armor :ability/description ?one
                                         :armor/base-ac ?base :armor/level-divisor 2
                                         :armor/rounding :rounding/up :armor/stacks-with-armor? false
                                         :armor/dexterity-applies? true :armor/shield-applies? true)) ?first]
                      [(vector (hash-map :ability/type :ability/immunity :ability/description ?two
                                         :armor/immunities #{:weapon/unarmed :weapon/primitive}
                                         :armor/immunity-equivalent "powered armor")) ?second])

                 (and [(= ?id :focus/psychic-training)]
                      [(re-seq ?level-pattern ?one) [?skill ?technique]]
                      [(second ?skill) ?required]
                      [(second ?technique) ?free]
                      [(parse-long ?required) ?skill-level]
                      [(parse-long ?free) ?technique-level]
                      [(clojure.string/includes? ?two "retroactively") ?retroactive]
                      [(clojure.string/split ?one (re-pattern " (?=Your maximum Effort)"))
                       [?one0 ?one1]]
                      [(vector (hash-map :ability/type :ability/technique :ability/description ?one0
                                         :psychic/free-technique-at-skill-level ?skill-level
                                         :psychic/free-technique-level ?technique-level
                                         :psychic/same-discipline? true)
                               (hash-map :ability/type :ability/effort :ability/description ?one1
                                         :psychic/effort-bonus 1)) ?first]
                      [(vector (hash-map :ability/type :ability/advancement :ability/description ?two
                                         :psychic/points-per-level 1 :psychic/retroactive? ?retroactive
                                         :psychic/points-bankable? true :psychic/same-discipline? true
                                         :psychic/point-uses #{:psychic/skill :psychic/technique})) ?second])

                 (and [(= ?id :focus/savage-fray)]
                      [(clojure.string/includes? ?one "end of your turn")]
                      [(clojure.string/includes? ?two "first melee hit in a round")]
                      [(vector (hash-map :ability/type :ability/shock :ability/description ?one
                                         :shock/end-of-turn? true :shock/adjacent-enemies? true
                                         :shock/only-unattacked? true :shock/respects-ac? true)) ?first]
                      [(vector (hash-map :ability/type :ability/defense :ability/description ?two
                                         :melee/other-attackers-miss-after-first-hit? true
                                         :melee/first-attacker-can-continue? true
                                         :melee/resets-each-round? true)) ?second])

                 (and [(= ?id :focus/shocking-assault)]
                      [(re-find ?ac ?one) [_ ?digits]]
                      [(parse-long ?digits) ?rating]
                      [(re-find ?signed ?two) ?amount]
                      [(parse-long ?amount) ?bonus]
                      [(vector (hash-map :ability/type :ability/shock :ability/description ?one
                                         :shock/effective-ac ?rating :shock/requires-capable-weapon? true)) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=Regular hits)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/shock :ability/description ?two0
                                         :shock/bonus ?bonus
                                         :shock/weapon-types #{:weapon/melee :weapon/unarmed})
                               (hash-map :ability/type :ability/minimum-damage :ability/description ?two1
                                         :shock/rule :swn.rule/shock)) ?second])

                 (and [(= ?id :focus/sniper)]
                      [(re-find ?die ?one) ?pool]
                      [(re-find ?signed ?two) ?digits]
                      [(parse-long ?digits) ?penalty]
                      [(vector (hash-map :ability/type :ability/check :ability/description ?one
                                         :check/scopes #{:check/execution-attack :check/target-shooting}
                                         :check/dice ?pool :check/drop-lowest 1
                                         :execution/weapon-types #{:weapon/firearm :weapon/bow})) ?first]
                      [(vector (hash-map :ability/type :ability/execution-damage :ability/description ?two
                                         :execution/physical-save-modifier ?penalty
                                         :execution/successful-save-damage-multiplier 2)) ?second])

                 (and [(= ?id :focus/specialist)]
                      [(re-find ?die ?one) ?low]
                      [(re-find ?die ?two) ?high]
                      [(clojure.string/includes? ?two "drop the two lowest")]
                      [(vector (hash-map :ability/type :ability/check :ability/description ?one
                                         :check/chosen-skill? true :check/dice ?low :check/drop-lowest 1)) ?first]
                      [(vector (hash-map :ability/type :ability/check :ability/description ?two
                                         :check/chosen-skill? true :check/dice ?high :check/drop-lowest 2)) ?second])

                 (and [(= ?id :focus/star-captain)]
                      [(clojure.string/includes? ?intro "must take the captain’s role")]
                      [(re-find ?integer ?one) ?points]
                      [(parse-long ?points) ?command]
                      [(re-find ?integer ?two) ?percent]
                      [(parse-long ?percent) ?hp]
                      [(vector (hash-map :ability/type :ability/command :ability/description ?one
                                         :ship/requires-captain? true
                                         :ship/extra-command-points-per-turn ?command)) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=In addition, once)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/temporary-hp :ability/description ?two0
                                         :ship/temporary-hp-percent ?hp :ship/temporary-hp-spent-first? true
                                         :ship/temporary-hp-per-combat? true)
                               (hash-map :ability/type :ability/crisis :ability/description ?two1
                                         :ability/uses-per-engagement 1 :ability/action :action/instant
                                         :ship/requires-explanation? true)) ?second])

                 (and [(= ?id :focus/starfarer)]
                      [(re-find ?integer ?one) ?digits]
                      [(parse-long ?digits) ?difficulty]
                      [(re-find ?drive ?two) [_ ?maximum]]
                      [(parse-long ?maximum) ?cap]
                      [(vector (hash-map :ability/type :ability/drill-success :ability/description ?one
                                         :spike-drill/automatic-success-through ?difficulty)) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=Spike drives|Spike drills)"))
                       [?two0 ?two1 ?two2]]
                      [(vector (hash-map :ability/type :ability/pilot :ability/description ?two0
                                         :spike-drill/pilot-multiplier 2)
                               (hash-map :ability/type :ability/drive :ability/description ?two1
                                         :spike-drill/drive-bonus 1 :spike-drill/drive-maximum ?cap)
                               (hash-map :ability/type :ability/drill-time :ability/description ?two2
                                         :spike-drill/time-divisor 2)) ?second])

                 (and [(= ?id :focus/tinker)]
                      [(clojure.string/includes? ?one "Maintenance score is doubled")]
                      [(clojure.string/includes? ?two "one fewer pretech salvage part")]
                      [(clojure.string/split ?one (re-pattern " (?=Both ship)"))
                       [?one0 ?one1]]
                      [(vector (hash-map :ability/type :ability/maintenance :ability/description ?one0
                                         :mods/maintenance-multiplier 2)
                               (hash-map :ability/type :ability/cost :ability/description ?one1
                                         :mods/credit-divisor 2 :mods/types #{:mods/ship :mods/gear})) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=Advanced mods)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/fix :ability/description ?two0
                                         :mods/fix-bonus 1)
                               (hash-map :ability/type :ability/salvage :ability/description ?two1
                                         :mods/advanced-salvage-reduction 1 :mods/salvage-minimum 0)) ?second])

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
                      [(clojure.string/split ?one (re-pattern " (?=At Punch-1)"))
                       [?one0 ?one1]]
                      [(vector (hash-map :ability/type :ability/damage :ability/description ?one0
                                         :unarmed/damage-by-level ?damage-by-level
                                         :unarmed/free-hands-to-engage 1)
                               (hash-map :ability/type :ability/shock :ability/description ?one1
                                         :shock/skill :skill/punch :shock/minimum-skill-level 1
                                         :shock/maximum-ac ?rating :shock/add-skill-twice? false)) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=Even on a miss)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/overcome-armor :ability/description ?two0
                                         :armor/effective-tech-level ?technology
                                         :armor/weapon-types #{:weapon/unarmed})
                               (hash-map :ability/type :ability/miss-damage :ability/description ?two1
                                         :miss/skill :skill/punch :miss/damage ?damage)) ?second])

                 (and [(= ?id :focus/wanderer)]
                      [(clojure.string/includes? ?one "no more than an hour")]
                      [(re-find ?die ?two) ?hours]
                      [(clojure.string/split ?one (re-pattern " (?=You can always find)"))
                       [?one0 ?one1]]
                      [(vector (hash-map :ability/type :ability/languages :ability/description ?one0
                                         :travel/basic-common-languages? true)
                               (hash-map :ability/type :ability/passage :ability/description ?one1
                                         :travel/free-group-passage? true :travel/traffic-required? true
                                         :travel/search-hours 1 :travel/work-may-be-required? true)) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=When finding transport)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/papers :ability/description ?two0
                                         :travel/paperwork-hours-die ?hours
                                         :travel/wanted-check-attribute :attribute/intelligence
                                         :travel/wanted-check-skill :skill/administer
                                         :travel/opposing-attribute :attribute/wisdom
                                         :travel/opposing-skill :skill/notice)
                               (hash-map :ability/type :ability/transport :ability/description ?two1
                                         :travel/at-least-charter-speed? true)) ?second])

                 (and [(= ?id :focus/wild-psychic-talent)]
                      [(clojure.string/includes? ?two "maximum Effort of two points")]
                      [(re-seq ?level-pattern ?one) [?core ?technique]]
                      [(second ?core) ?core-digits]
                      [(second ?technique) ?technique-digits]
                      [(parse-long ?core-digits) ?core-level]
                      [(parse-long ?technique-digits) ?technique-level]
                      [(vector (hash-map :ability/type :ability/power :ability/description ?one
                                         :wild/effort 1 :wild/ability-picks 1 :wild/core-level ?core-level
                                         :wild/technique-level ?technique-level
                                         :wild/standalone-required? true)) ?first]
                      [(clojure.string/split ?two (re-pattern " (?=You may pick a second)"))
                       [?two0 ?two1]]
                      [(vector (hash-map :ability/type :ability/effort :ability/description ?two0
                                         :wild/effort 2)
                               (hash-map :ability/type :ability/power :ability/description ?two1
                                         :wild/ability-picks 1 :wild/core-level ?core-level
                                         :wild/technique-level ?technique-level
                                         :wild/may-augment-first? true)) ?second]))
               [(into ?bonus-grants ?first) ?initial]
               [(hash-map 1 ?initial 2 ?second) [[?level ?grants]]]
               [(count ?grants) ?n]
               [(range ?n) [?i ...]]
               [(inc ?i) ?order]
               [(nth ?grants ?i) ?grant]
               [(get ?grant :ability/type) ?type]
               [(name ?id) ?focus-slug]
               [(name ?type) ?kind]
               [(str ?focus-slug "-" ?level "-" ?kind) ?slug]
               [(keyword "ability" ?slug) ?ident]
               [(assoc ?grant :db/ident ?ident :ability/focus ?id
                       :ability/level ?level :ability/order ?order) ?entry]]
             db (focus-profiles db) skill-catalog-query skill-list-query < > #(str/ends-with? % ":")
             (combat-skill-names (introduction db (:attribute-growth-rules introductions)))
             bonus-skill-pattern #" or "
             #"\d+d\d+(?:\+\d+)?" #"\d+" #"[+-]\d+" #"AC (\d+)" #"TL(\d+)"
             #"level-(\d+)(?:,? they do | does )(\d+d\d+(?:\+\d+)?)"
             #"maximum of drive-(\d+)" #"level-(\d+)")]
    (doseq [{:ability/keys [type eligible-skills description]} items
            :when (= type :ability/bonus-skill)]
      (when (or (empty? eligible-skills) (contains? eligible-skills :skill/unknown))
        (throw (ex-info "Unrecognized focus bonus" {:text description}))))
    (when-not (and (= 48 (count (set (map (juxt :ability/focus :ability/level) items))))
                   (= (count items) (count (set (map :db/ident items)))))
      (throw (ex-info "Missing or duplicate focus abilities" {:count (count items)})))
    (resource #'focus-benefits :collection/items items)))

(defn foci
  "Focus descriptions and integer levels. Unique Gift has no level entries."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [20 23] :query/kind :entities
   :resource/kind :collection :resource/entity :focus}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in [?focus ...] ?abilities
               :where
               [(get ?focus :db/ident) ?id]
               [(q [:find ?owner (distinct ?ref)
                    :in [?ability ...]
                    :where
                    [(get ?ability :ability/focus) ?owner]
                    [(get ?ability :db/ident) ?ref]]
                   ?abilities) ?pairs]
               [(into {} ?pairs) ?index]
               [(get ?index ?id #{}) ?links]
               [(assoc ?focus :focus/abilities ?links) ?entry]]
             (focus-profiles db) (:collection/items (focus-benefits db)))]
    (resource #'foci
              (assoc (introduction db (:foci introductions))
                     :collection/items items))))

;; The melee catalog groups weapons by size and technology (p. 68).
;; Knives are small, swords and spears medium. Monoblades and thermal wires
;; are advanced. The printed damage distinguishes each profile here.
(def ^:private package-aliases
  {"knife" :weapon/small-primitive-weapon
   "spear" :weapon/medium-primitive-weapon
   "monoblade knife" :weapon/small-advanced-weapon
   "thermal knife" :weapon/small-advanced-weapon
   "monoblade sword" :weapon/medium-advanced-weapon
   "primitive hide armor" :armor/leather-jacks-thick-hides-quilted-armor
   "primitive shield" :armor/shield
   "postech toolkit" :equipment/toolkit-postech})

(def ^:private package-quantities
  {"rounds ammo" {:item/definition :equipment/ammo-20-rounds :item/unit :unit/round}
   "type a cells" {:item/definition :equipment/power-cell-type-a :item/unit :unit/cell}
   "days rations" {:item/definition :equipment/rations-1-day :item/unit :unit/day}
   "m rope" {:item/definition :equipment/rope-20-meters :item/unit :unit/meter :item/tl-unspecified? true}
   "lazarus patches" {:item/definition :equipment/lazarus-patch :item/unit :unit/item}
   "doses of lift" {:item/definition :pharmaceutical/lift :item/unit :unit/dose}
   "units of spare parts" {:item/definition :equipment/spare-parts :item/unit :unit/unit}
   "line shunts" {:item/definition :equipment/line-shunt :item/unit :unit/item}})

(defn equipment-packages
  "Preserve position in each PDF text object, including credits in the middle of Scout."
  {:db/ident :swn.catalog/equipment-packages
   :query/book :stars-without-number :query/chapter :character-creation
   :query/pages [25 25] :query/kind :entities
   :resource/kind :collection :resource/entity :equipment-package}
  [db]
  (let [items
        (d/q '[:find (distinct ?package) .
               :in $ ?runs ?boundary? ?name-pattern ?money ?amount ?damage ?armor ?tech ?aliases ?units
               :where
               [(q ?runs $ 25) ?pairs]
               [(into (sorted-map) ?pairs) ?ordered]
               [(vals ?ordered) ?strings]
               [(partition-by ?boundary? ?strings) [?group ...]]
               [(first ?group) ?name]
               [(string? ?name)]
               [(re-matches ?name-pattern ?name)]
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "equipment-package" ?name) ?id]
               [(rest ?group) ?rest]
               [(vec ?rest) ?labels]
               [(count ?labels) ?length]
               [(range ?length) ?positions]
               [(seq ?positions) [?i ...]]
               [(nth ?labels ?i) ?cash]
               [(re-matches ?money ?cash) [_ ?digits]]
               [(parse-long ?digits) ?credits]
               [(inc ?i) ?credit-order]
               [(q [:find ?order ?entry
                    :in ?lines [?index ...] ?skip ?quantity ?weapon ?ac ?tl ?names ?measures
                    :where
                    [(not= ?index ?skip)]
                    [(nth ?lines ?index) ?label]
                    [(inc ?index) ?order]
                    (or-join [?label ?facts]
                      (and [(re-matches ?quantity ?label) [_ ?number ?what]]
                           [(parse-long ?number) ?n]
                           [(clojure.string/lower-case ?what) ?unit]
                           [(get ?measures ?unit) ?stock]
                           [(assoc ?stock :item/count ?n) ?facts])
                      (and [(not (re-matches ?quantity ?label))]
                           (or-join [?label ?title ?domain ?stats]
                             (and [(re-matches ?weapon ?label) [_ ?title _]]
                                  [(identity "weapon") ?domain]
                                  [(hash-map) ?stats])
                             (and [(re-matches ?ac ?label) [_ ?title]]
                                  [(identity "armor") ?domain]
                                  [(hash-map) ?stats])
                             (and [(re-matches ?tl ?label) [_ ?title ?level]]
                                  [(parse-long ?level) ?rating]
                                  [(identity "equipment") ?domain]
                                  [(hash-map :item/tl ?rating) ?stats])
                             (and [(not (clojure.string/includes? ?label "("))]
                                  [(identity ?label) ?title]
                                  [(identity "equipment") ?domain]
                                  [(hash-map) ?stats]))
                           [(clojure.string/lower-case ?title) ?key]
                           [(com.shc.stars-without-numbers.chapters.shared/label-ident ?domain ?title) ?default]
                           [(get ?names ?key ?default) ?ref]
                           [(assoc ?stats :item/definition ?ref :item/count 1 :item/unit :unit/item) ?facts]))
                    [(assoc ?facts :item/label ?label :item/order ?order) ?entry]]
                   ?labels ?positions ?i ?amount ?damage ?armor ?tech ?aliases ?units) ?entries]
               [(into (sorted-map) ?entries) ?by-position]
               [(vals ?by-position) ?ordered-items]
               [(vec ?ordered-items) ?gear]
               [(hash-map :db/ident ?id :equipment-package/name ?name :equipment-package/items ?gear
                          :equipment-package/credits ?credits :equipment-package/credits-label ?cash
                          :equipment-package/credits-order ?credit-order) ?package]]
             db page-runs keyword? #"[A-Z][a-z]+" #"(\d+) credits" #"(\d+) ?(.+)"
             #"(.+) \((\d+d\d+(?:\+\d+)?) (?:damage|dmg)\)" #"(.+) \((?:AC \d+|[+]\d+ AC)\)"
             #"(.+) \(TL ?(\d+)\)" package-aliases package-quantities)]
    (when-not (and (= 10 (count items) (count (set (map :db/ident items))))
                   (= 71 (count (mapcat :equipment-package/items items))))
      (throw (ex-info "Incomplete starting equipment on page 25" {:packages (mapv :db/ident items)})))
    (resource #'equipment-packages
              (assoc (introduction db (:equipment-packages introductions))
                     :collection/items items))))

(defn class-and-style-table
  "Quick creation d8, including the six scores and signed modifiers."
  {:db/ident :swn.table/class-and-style
   :query/book :stars-without-number :query/chapter :character-creation
   :query/pages [26 26] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :class}
  [db]
  (resource #'class-and-style-table
      (dice-table "Class and Style"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?table ?row ?stat ?space ?definitions
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?table ?text) [_ ?die ?labels ?rows]]
                     [(clojure.string/split ?labels ?space) ?headers]
                     [(re-seq ?row ?rows) [[_ ?face ?class ?style ?scores ?hp ?bonus]]]
                     [(parse-long ?face) ?roll]
                     [(parse-long ?bonus) ?attack]
                     [(re-seq ?stat ?scores) ?stats]
                     [(zipmap ?headers ?stats) ?columns]
                     [(q [:find (distinct ?value) .
                          :in [[?label [_ ?number ?modifier]]] [?definition ...]
                          :where
                          [(get ?definition :attributes/attribute) ?name]
                          [(clojure.string/starts-with? ?name ?label)]
                          [(get ?definition :db/ident) ?id]
                          [(parse-long ?number) ?score]
                          [(parse-long ?modifier) ?mod]
                          [(hash-map :score/attribute ?id :attributes/attribute-score ?score
                                     :attributes/modifier ?mod) ?value]]
                         ?columns ?definitions) ?attributes]
                     [(= 6 (count ?attributes))]
                     [(com.shc.stars-without-numbers.chapters.shared/label-ident "class" ?class) ?class-id]
                     [(str "Quick Focus " ?class " " ?style) ?label]
                     [(com.shc.stars-without-numbers.chapters.shared/label-ident "swn.table" ?label) ?focus-table]
                     [(hash-map :row/class ?class-id :table/roll ?roll :class/style ?style
                                :row/focus-table ?focus-table
                                :row/scores ?attributes :class/hp ?hp :class/attack-bonus ?attack) ?entry]]
                   db #"(?m)^(d\d+) Class and Style (.+) HP Atk. Bon.\n((?:\d .+\n)+)"
                   #"(?m)^(\d) (\w+) \((\w+)\) (.+) (\S+) ([+-]\d+)$"
                   #"(\d+) \(([+-]\d+)\)" #" " (:table/rows (attribute-effects-table db)))
                  "Str" "Dex" "Con" "Int" "Wis" "Cha" "HP" "Atk. Bon.")))

(defn background-skills-table
  "Quick creation d20. Keep choices such as Shoot or Trade-0 intact."
  {:db/ident :swn.table/background-skills
   :query/book :stars-without-number :query/chapter :character-creation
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
                     [(com.shc.stars-without-numbers.chapters.shared/label-ident "background" ?name) ?background-id]
                     [(hash-map :row/background ?background-id :table/roll ?roll :background/quick-actions ?actions
                                :background/quick-skills ?skills) ?entry]]
                   db #"(?m)^(d\d+) Background Skills\n((?:\d.+\n)+)" #"(?m)^(\d+) (\w+) (.+)$" #"[,.] "))))

(defn psychic-skill-table
  "Quick creation d6."
  {:db/ident :swn.table/psychic-skill
   :query/book :stars-without-number :query/chapter :character-creation
   :query/pages [26 26] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :skill}
  [db]
  (resource #'psychic-skill-table (index-table (psychic-skill-table-source db) :row/skill)))

(defn- quick-focus-rolls [db]
  (d/q '[:find ?die ?class-id ?style ?roll ?foci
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
         [(com.shc.stars-without-numbers.chapters.shared/label-ident "class" ?class) ?class-id]]
       db page-runs #(not= % "Class") #(and (string? %) (not (str/starts-with? % "Now roll")))
       #(re-matches #"(\w+) \((\w+)\)" %)))

(defn quick-focus-table
  "The d6 for each style. Psychics receive one focus per roll, others two."
  {:db/ident :swn.table/quick-focus
   :query/book :stars-without-number :query/chapter :character-creation
   :query/pages [27 27] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :focus
   :resource/name "Quick Character Creation"}
  [db]
  (resource #'quick-focus-table :table/tables
    (into #{}
          (map (fn [[die class style id level rows]]
                 (assoc (dice-table "Class" [die rows]) :table/class class :class/style style
                        :db/ident id :focus/level level
                        :table/columns ["Class" "1" "2" "3" "4" "5" "6"])))
          (d/q '[:find ?die ?class ?style ?id ?level (distinct ?entry)
                 :in $ [[?die ?class ?style ?roll ?labels]] ?slot ?pattern
                 :where
                 [_ :PDFTextStripper/getText ?text]
                 [(re-find ?pattern ?text) [_ ?n]]
                 [(parse-long ?n) ?level]
                 [(str "Quick Focus " (name ?class) " " ?style) ?label]
                 [(com.shc.stars-without-numbers.chapters.shared/label-ident "swn.table" ?label) ?id]
                 [(mapv ?slot ?labels) ?choices]
                 [(hash-map :table/roll ?roll :row/focus-choices ?choices) ?entry]]
               db (quick-focus-rolls db)
               (fn [label] {:slot/focus-choice (label-ident "focus-choice" label)})
               #"All the foci listed below are gained at level\s+(\d+)"))))

(defn bonus-skill-table
  "The last d20 outcome is an upgrade instead of a named skill."
  {:db/ident :swn.table/bonus-skill
   :query/book :stars-without-number :query/chapter :character-creation
   :query/pages [27 27] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'bonus-skill-table (index-table (bonus-skill-table-source db) :row/skill)))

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
               [(com.shc.stars-without-numbers.chapters.character-creation/training-ident ?label) ?id]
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
                             [(hash-map :action/type :action/start-skill) ?effect]))
                      [(clojure.string/split ?name ?separator) ?named]
                      [(get ?groups ?name ?named) ?names]
                      [(q [:find (distinct ?ref) .
                           :in [?option ...] ?index
                           :where [(get ?index ?option :skill/unknown) ?ref]]
                          ?names ?ids) ?options]
                      [(assoc ?effect :db/ident ?id :action/name ?name :action/skills ?options) ?action]))]
             db (:collection/items (backgrounds db))
             (:table/rows (background-skills-table db))
             (:table/rows (psychic-skill-table-source db))
             (:table/rows (bonus-skill-table-source db))
             skill-catalog-query skill-list-query < > #(str/ends-with? % ":")
             (combat-skill-names growth) #" or "
             #"\+(\d+) (.+)" #"Change a level-(\d+) skill you have to level-(\d+)"
             #"([A-Za-z ]+)(-\d+|)")]
    (when-not (and (seq labels)
                   (= (set (map training-ident labels)) (set (map :db/ident actions)))
                   (= (count actions) (count (set (map :db/ident actions))))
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
               :training/hobby {:db/ident :swn.rule/hobby-skill :section/page 24
                                :training/pick-count 1 :training/action :training/any-skill
                                :receipt/below-level 1 :training/quick-alternative :swn.table/bonus-skill
                                :action/rule :swn.rule/skill-training}
               :training/custom-background {:section/page 9 :training/pick-count 3 :training/must-fit-past? true
                                            :action/rule :swn.rule/skill-training}
               :training/repeat-pick? true
               :training/pick-count 2 :training/pick-from #{:background/learning}
               :training/excluded-picks #{:training/any-skill}
               :training/maximum-rolls 3 :training/roll-from #{:background/growth :background/learning}
               :training/quick-includes-free? true})))

(defn character-creation-rules
  "Reading order with links to the tables and definitions on each printed page."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [3 27] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Character Creation"}
  [db]
  (let [prose-sections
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
                  (:backgrounds introductions)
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

                     :else (paragraphs s))))
        ;; Each page of backgrounds is alphabetized in print. The PDF
        ;; draws the blocks in a different order on several pages.
        profiles
        (d/q '[:find (distinct ?entry) .
               :in $ ?odd-heading ?pages ?headings ?identify ?order
               :where
               [_ :PDFTextStripper/getText ?text]
               [(clojure.string/replace ?text ?odd-heading "$2• $1") ?normalized]
               [(re-seq ?pages ?normalized) [[_ ?digits ?heading ?body]]]
               [(parse-long ?digits) ?page]
               [(get ?headings ?heading) [?pattern ?edge ?domain]]
               [(re-seq ?pattern ?body) ?names]
               [(?order ?edge ?names) ?ordered]
               [(map-indexed vector ?ordered) [[?i ?name]]]
               [(?identify ?domain ?name) ?id]
               [(get {10 1} ?page 0) ?start]
               [(+ ?start ?i) ?index]
               [(hash-map :section/page ?page :section/index ?index ?edge ?id) ?entry]]
             db #"(?m)^(backgrounds|Character Classes|Foci) •(\d+)\h*$"
             #"(?ms)^(1[0-578]|2[0-3])• (backgrounds|Character Classes|Foci)\n(.*?)(?=^(?:\d+• |Choosing A Class and Focus$|PCs and Languages$))"
             {"backgrounds" [#"(?m)^[A-Z][a-z]+$" :section/background "background"]
              "Character Classes" [#"(?m)^(?:Partial )?[A-Z][a-z]+$" :section/class "class"]
              "Foci" [#"(?m)^(?!The Focus List$)(?:[A-Z]\w*(?: [A-Z]\w+)*)\h*$" :section/focus "focus"]}
             label-ident #(if (= :section/background %1) (sort %2) %2))]
    (resource #'character-creation-rules :sections/items
      (into (set prose-sections)
            (concat
              (for [[page index field id]
                    [[4 1 :section/sequence :swn.sequence/character-creation-steps]
                     [5 0 :section/sequence :swn.sequence/character-creation-steps]
                     [6 2 :section/table :swn.table/attribute-modifier]
                     [6 3 :section/table :swn.table/attribute-effects]
                     [7 2 :section/table :swn.table/skill-level]
                     [8 2 :section/catalog :swn.catalog/skills]
                     [8 3 :section/catalog :swn.catalog/psychic-skills]
                     [9 2 :section/table :swn.table/background]
                     [25 1 :section/catalog :swn.catalog/equipment-packages]
                     [26 1 :section/table :swn.table/class-and-style]
                     [26 2 :section/table :swn.table/background-skills]
                     [26 3 :section/table :swn.table/psychic-skill]
                     [27 1 :section/table :swn.table/quick-focus]
                     [27 2 :section/table :swn.table/bonus-skill]]]
                {:section/page page :section/index index field id})
              profiles)))))

(defn quick-focus-choices
  "Resolve each distinct printed choice to its focus and optional skill. The d6 rows own order."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/pages [27 27] :query/kind :entities
   :resource/kind :collection :resource/entity :focus-choice :resource/name "Quick Character Creation"}
  [db]
  (resource #'quick-focus-choices :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [[_ _ _ _ ?labels]] [?focus ...] ?skills ?split
           :where
           [(seq ?labels) [?label ...]]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "focus-choice" ?label) ?choice]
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
           [(assoc ?facts :db/ident ?choice :focus-choice/label ?label :focus-choice/focus ?id) ?entry]]
         (quick-focus-rolls db) (:collection/items (foci db))
         (:collection/items (skills db)) #"/")))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  ;; Start here. Follow the 84 ordered picks to 30 choices, then to their foci.
  (quick-focus-table db)

  (quick-focus-choices db)

  (foci db)

  (focus-benefits db)

  ;; Compare the skill each roll names with the action it grants.
  (bonus-skill-table db)

  (skills db)

  (psychic-skill-table db)

  (psychic-skills db)

  (training-actions db)

  ;; Follow the d20 rolls to the profiles. Compare quick skill order.
  (background-table db)

  (backgrounds db)

  (background-skills-table db)

  (attribute-growth-rules db)

  ;; Follow Adventurer’s choice ability to its three partial class options.
  (class-and-style-table db)

  (classes db)

  (class-abilities db)

  (partial-classes db)

  ;; Check the Soldier’s quantities, selected tech levels and credits.
  (equipment-packages db)

  ;; Other character creation rules and tables
  (character-creation-steps db)
  (:sequence/steps (character-creation-steps db))

  (attribute-effects-table db)

  (attribute-modifier-table db)

  (skill-level-table db)

  (focus-selection-rules db)

  (character-creation-rules db)

  ;; Inspect the source data and parsing helpers
  (quick-focus-rolls db)

  (training-ident "Telepathy-5")

  (psychic-skill-table-source db)

  (bonus-skill-table-source db)

  (skill-summaries (bonus-skill-table-source db))

  (background-rolls db)

  (quick-skill-actions ["Shoot or Trade-0" "Pilot-0"])

  (combat-skill-names (attribute-growth-rules db))

  (focus-profiles db)

  (attribute-score-range "4–7")

  (introduction db (:character-creation-steps introductions))

  ;; In the published database, follow each roll to its full profile.
  (d/q '[:find ?roll ?name ?blurb ?description
         :where
         [?table :table/name "Background"]
         [?table :table/rows ?rows]
         [?rows :schema/items ?row]
         [?row :table/roll ?roll]
         [?row :row/background ?profile]
         [?profile :background/summary ?blurb]
         [?profile :background/name ?name]
         [?profile :background/description ?description]]
       db)

  (d/close conn))
