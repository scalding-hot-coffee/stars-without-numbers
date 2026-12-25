(ns com.shc.stars-without-numbers.chapters.shared
  (:require [clojure.string :as str]
            [datalevin.core :as d]))

;; PDFTextStripper interleaves the columns on p. 25 and concatenates
;; multiple cells on p. 27. Read strings and text boundaries in draw order.
(def page-runs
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

(defn normalize-label
  "Lowercase kebab-case for PDF labels. Runs of punctuation/whitespace become
   separators; leading/trailing separators are removed. Returns a string so
   keyword and symbol construction stay explicit."
  [s]
  (-> s
      str/lower-case
      (str/replace #"[^\p{L}\p{N}]+" "-")
      (str/replace #"^-|-$" "")))

;; Returned resources carry the same discriminators as their discoverable vars.
(defn resource
  ([query fields]
   (let [{:keys [query/book query/chapter query/pages] :as m} (meta query)]
     (merge {:resource/query (symbol query)
             :source/book book :source/chapter chapter :source/pages pages}
            (select-keys m [:db/ident :resource/kind :resource/entity :resource/name :table/kind])
            (when-let [title (:table/name fields)] {:resource/name title})
            fields)))
  ([query field items]
   (resource query {field items})))

(defn index-table
  "Keep the printed headings and the outcome of each row. Its target owns the stat block."
  [table ref]
  (let [rows (:table/rows table)
        fields (cond-> [ref :table/roll :table/action :table/result]
                 (= ref :row/skill) (conj :skill/level))
        index (into #{} (map #(select-keys % fields)) rows)]
    (when-not (and (= (count rows) (count index))
                   (every? #(or (ref %) (:table/action %)) index))
      (throw (ex-info "Missing or ambiguous catalog reference" {:table (:table/name table) :ref ref})))
    (assoc table :table/rows index)))

(defn paragraphs [s]
  ;; PDFTextStripper leaves a space at most soft wraps. A bare newline
  ;; starts a paragraph. Keep the hyphen in e.g. "level-0".
  (-> s
      (str/replace #"(?<!\bnon)-\n(?=\p{Ll})" "")
      (str/replace #"(?<=-)\n" "")
      (str/replace #"\h+\n(?!•)" " ")
      (str/replace #"\h+" " ")
      str/trim
      (str/split #"\n+")))

(defn prose [s]
  (str/join "\n\n" (paragraphs s)))

;; Column labels are in printed order. Keep units and punctuation intact.
(defn table [kind columns rows]
  {:resource/kind :table :table/kind kind :table/name (first columns)
   :table/columns columns :table/rows rows})

(defn dice-table [title [die rows] & labels]
  (assoc (table :dice (into [die title] labels) rows) :table/name title :table/die die))

(defn label-ident
  "Stable reference within a domain whose printed labels have distinct meanings."
  [domain label]
  ;; EDN cannot read a digit immediately after the namespace separator.
  (let [[_ points group] (re-matches #"\+(\d+) (.+)" label)]
    (keyword domain (normalize-label (if points (str group "-" points) label)))))

(def level-query
  '[:find ?level ?description
    :in ?source ?pattern ?format
    :where
    [(re-seq ?pattern ?source) [[_ ?digits ?body]]]
    [(parse-long ?digits) ?level]
    [(?format ?body) ?description]])

(def level-pattern
  #"(?ms)^Level[ -](\d+): (.*?)(?=^Level[ -]\d+:|\z)")

(defn cell-value [s]
  (if (re-matches #"[+-]?\d{1,3}(?:,\d{3})+" s)
    (parse-long (str/replace s "," ""))
    (or (parse-long s) s)))

;;; Prose in reading order. Sidebar positions refer to printed pages.

(def section-query
  '[:find (distinct ?section) .
    :in $ [[?page ?index ?pattern]] ?format
    :where
    [_ :PDFTextStripper/getText ?text]
    [(re-find ?pattern ?text) [_ ?title ?raw]]
    [(?format ?raw) ?paragraphs]
    [(hash-map :section/page ?page :section/index ?index :section/title ?title
               :section/paragraphs ?paragraphs) ?section]])

;;; Shared page and table queries. The PDF stores the text of the entire book in one
;;; string. Most pages begin with a running head. On a few, the sidebar
;;; is drawn before that head. Use the sidebar as the boundary in those cases.

(def ^:private sidebar-head
  #"(?m)^(?:(?:46|72|74|76|116)• .+|[^\n•]+ •(?:51|53|103|107|113|119|195|221)\h*)\n")

(def ^:private page-boundary
  #"(?m)(?=^(?:\d+• |[^\n•]{1,60} •\d+\h*|Poison and Peril$|Examples of Murder$|Desperate Measures$|System Quick Reference Sheet$|Foreign Protocols$|Building New Tech$|Local Brands$|Ground Weapons vs\. Ships$|Building a Ship$|Sneaking In$|Running a Crisis$|The Thunder of the Guns$|Psychics and Special Traits$|Eliminating Force Assets$))")

(def running-head
  #"(?m)^(?:\d+• .+|[^\n•]{1,60} •\d+.*)\n")

(defn chapter-rules [db scope start headings]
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

(defn stat-table
  "Use :reference [attribute domain] when the first printed column uniquely names an entity."
  [db kind labels row fields & {:keys [stop note-pattern reference]}]
  (let [heading (->> labels
                     (mapcat #(str/split % #" "))
                     (map #(java.util.regex.Pattern/quote %))
                     (str/join "\\s+"))
        scope (re-pattern (str "(?ms)^" heading
                               "\\n(.*?)(?=" (when stop (str "^" stop "|"))
                               "^\\d+• |^[^\\n•]{1,60} •\\d+|\\z)"))
        [rows notes]
        (d/q '[:find [(distinct ?entry) ?notes]
               :in $ ?header ?row ?fields ?value ?entry-map ?footnote
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?header ?text) [_ ?body]]
               [(?footnote ?body ?text) ?notes]
               [(re-seq ?row ?body) [?match ...]]
               [(rest ?match) ?cells]
               [(mapv ?value ?cells) ?values]
               [(?entry-map ?fields ?values) ?entry]]
             db scope row fields cell-value
             (if-let [[attr domain] reference]
               (fn [ks vs] (assoc (zipmap ks vs) attr (label-ident domain (first vs))))
               zipmap)
             (fn [body text]
               (if note-pattern
                 (mapv prose (re-seq note-pattern text))
                 (vec (mapcat #(str/split % #"\h+(?=@ )")
                              (re-seq #"(?m)^[*#@] .+$" body))))))]
    (cond-> (assoc (table kind labels rows) :table/fields fields)
      (seq notes) (assoc :table/notes notes))))

;;; Tables with a printed die and a result for each face or range.

(defn inclusive-range
  "Inclusive integers for a single number or range. Accepts hyphen,
   en dash and em dash. Returns a vector even for a single score."
  [text]
  (let [[_ lower upper] (when (string? text)
                          (re-matches #"\s*(\d+)(?:\s*[-–—]\s*(\d+))?\s*" text))
        lower (when lower (parse-long lower))
        upper (if upper (parse-long upper) lower)]
    (when-not (and lower upper (<= lower upper))
      (throw (ex-info "Invalid numeric range" {:text text})))
    (vec (range lower (inc upper)))))

(defn roll-table [db tables]
  (into #{}
        (map (fn [[die title rows]] (dice-table title [die rows])))
        (d/q '[:find ?die ?title (distinct ?entry)
               :in $ ?tables ?row ?clean
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-seq ?tables ?text) [[_ ?die ?title ?body]]]
               [(re-seq ?row ?body) [[_ ?range ?raw]]]
               [(com.shc.stars-without-numbers.chapters.shared/inclusive-range ?range) [?roll ...]]
               [(?clean ?raw) ?result]
               [(hash-map :table/roll ?roll :table/result ?result) ?entry]]
             db tables #"(?ms)^(\d+(?:-\d+)?) (.*?)(?=^\d+(?:-\d+)? |\z)" prose)))

;; Each independent column has its own result for the same die. Derive
;; the column names from the header cells, before the first printed 1.
(defn column-rolls [db page table-ns headings]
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
               [(hash-map :table/roll ?roll
                          :table/result ?result) ?entry]]
             db page-runs page table-ns headings keyword? #(= "Behavioral Traits" %) #(not= "1" %) normalize-label
             #(str/escape % {\™ "’" \ﬁ "“" \ﬂ "”" \– "…"}))))

(defn linked-rolls [db page]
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
                      [(com.shc.stars-without-numbers.chapters.shared/inclusive-range ?span) [?i ...]]
                      [(?format ?value) ?outcome]
                      [(?format ?header) ?column]
                      [(hash-map :table/roll ?i
                                 :table/result ?outcome) ?child]]
                     ?rows ?left-die ?left ?right-die ?right ?decode) ?columns]
                 [(q [:find (distinct ?table) .
                      :in [[?column ?d10 ?outcomes]]
                      :where
                      [(vector ?d10 ?column) ?labels]
                      [(hash-map :resource/kind :table :table/kind :dice :table/name ?column
                                 :table/columns ?labels :table/die ?d10 :table/rows ?outcomes) ?table]]
                     ?columns) ?children]
                 [(hash-map :table/roll ?roll
                            :table/result ?result :table/tables ?children) ?entry]]
               db page-runs page keyword? #(str/escape % {\™ "’" \ﬁ "“" \ﬂ "”" \– "…"}))]
    (dice-table title [die rows])))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (normalize-label "Skill Level")

  (resource (requiring-resolve 'com.shc.stars-without-numbers.chapters.character-creation/skills)
            :collection/items #{})

  (index-table (dice-table "Tag" ["d100" #{{:table/roll 1 :row/world-tag :world-tag/abandoned-colony}}])
               :row/world-tag)

  (paragraphs "First para-\ngraph.\nSecond paragraph.")

  (prose "A wrapped \nline.\nAnother paragraph.")

  (table :lookup ["Score" "Modifier"] #{{:attribute/score 10 :attribute/modifier 0}})

  (dice-table "Background" ["d20" #{{:table/roll 1 :row/background :background/barbarian}}])

  (label-ident "skill" "Shoot")

  (cell-value "10,000")

  (chapter-rules db #"(?ms)^(A Word to Newbies\n.*?)^Rolling a Character$" 1
                 "A Word to Newbies|INTO THE WAITING NIGHT")

  (stat-table db :lookup ["Circumstance" "Mod"]
              #"(?m)^(.+) ([+-]\d+)\h*$"
              [:hit-roll/circumstance :hit-roll/modifier])

  (inclusive-range "4–7")

  (roll-table db #"(?m)^(2d6) (Reaction Result)\n((?:\d.+\n)+)")

  (column-rolls db 180 "problem" #{"The Restraint"})

  (linked-rolls db 181)

  (d/close conn))
