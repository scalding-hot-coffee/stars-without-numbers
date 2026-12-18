(ns com.shc.stars-without-numbers.transform
  "Transform step of the ELT pipeline (see db.clj for the picture):
   query the loaded raw tree, parse the content, and transact it back
   as first-class entities under their own schema.

   The relational work — block slicing, value derivation, disjunctive
   repair — is Datalog. The clause functions below are row-local and
   pure: one row (or one table) in, a destructured shape out. Where a
   value depends on cross-row facts (an orphan learning value's row
   number), the query derives it relationally — e.g. by negation over
   the numbers the other rows already claim — not by a sequential walk."
  (:require [clojure.string :as str]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(def ^:private t 'com.shc.stars-without-numbers.transform)

;;; Character Creation: backgrounds ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def background-list-key "Character Creation/Choosing a Background")

(def ^:private skill-token-re
  "A background skill entry like \"Talk-0\", \"Any Combat-0\" or the
   compound \"Shoot or Trade-0\"."
  #"[A-Z][A-Za-z]*(?: (?:or )?[A-Z][A-Za-z]*)*-[01]")

(def ^:private swn-skills
  "The game's skill vocabulary (Skills chapter), used to resolve learning
   values that tabula fuses into the neighboring prose mid-word — e.g.
   \"Connectderstanding...\" -> Connect. Constant because the book is."
  #{"Administer" "Any Combat" "Any Skill" "Connect" "Exert" "Fix" "Heal"
    "Know" "Lead" "Notice" "Perform" "Pilot" "Program" "Punch" "Shoot"
    "Sneak" "Stab" "Survive" "Talk" "Trade" "Work"})

(def ^:private list-blurb-fixups
  "Tabula fuses the adjacent prose column into two of the d20 list rows
   (\"...or worseskills that fit that past.\"); the printed blurbs for
   those rolls are restored here. Fixed artifact, fixed repair."
  {"Criminal" "thief, rogue, liar, or worse"
   "Worker" "a cube drone or day laborer"})

;;; clause functions: row-local, pure ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn flat-rows
  "A page's basic tables flattened into [idx row] pairs."
  [tables]
  (map-indexed vector (mapcat identity tables)))

(defn row-key
  "Order key for a row: page index dominates, row index within it."
  [pn ri]
  (+ (* 1000 pn) ri))

(defn title-row?
  "True when `row` is the block's title row for `title`."
  [row title]
  (= title (str/trim (str (first row)))))

(defn heading-row?
  "True when `row` is a block boundary: a solo short capitalized cell
   with no sentence punctuation (the next background's title, or prose
   headings like \"Building a Background for a PC\"). Plain prose rows
   also often have only the prose cell, but they are long and/or
   punctuated."
  [row]
  (let [c0 (str/trim (str (first row)))]
    (and (= 1 (count (filter seq row)))
         (<= (count c0) 40)
         (re-matches #"[A-Z][^.!?,;:]*" c0))))

(defn cue-row?
  "True when `row` carries the Quick Skills cue."
  [row]
  (some #(str/includes? (str %) "Quick Skills") row))

(defn block-cells
  "Split a detail-block row's cells (beyond the prose cell) into
   number/value pairs and orphan values. A bare number pairs with the
   next non-cue cell — or stays valueless when the value fused into the
   prose cell; a fused \"N Value\" cell pairs internally; cues, page
   running headers and skill tokens are neither pair data nor orphans."
  [row]
  (let [cue? (fn [c] (or (contains? #{"Free Skill" "Quick Skills" "Growth" "Learning"} c)
                         (re-matches #"d\d.*" c)
                         (re-matches #".*backgrounds\s+•\d+.*" c)))]
    (loop [cells (rest row) pairs [] orphans [] pending nil]
      (if (empty? cells)
        [pairs orphans]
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
            (let [[_ n v] (re-find #"^(\d+)\s+(.+)$" c)]
              (recur (rest cells) (conj pairs [(parse-long n) v]) orphans nil))

            (and (seq c) (not (cue? c)) (not (re-matches skill-token-re c)))
            (recur (rest cells) pairs (conj orphans c) pending)

            :else (recur (rest cells) pairs orphans pending)))))))

(defn growth-pair
  "The row's first number/value pair when numbered 1-8 — the Growth
   (d8) column always leads the Learning column. Nil otherwise."
  [row]
  (let [[pairs _] (block-cells row)]
    (when-let [[n v] (first pairs)]
      (when (and (<= 1 n 8) v) [n v]))))

(defn learning-pair
  "The row's second number/value pair when numbered 1-6 — the Learning
   (d6) column. The value may be nil when it fused into the prose."
  [row]
  (let [[pairs _] (block-cells row)]
    (when-let [[n v] (second pairs)]
      (when (<= 1 n 6) [n v]))))

(defn valueless-learning-pair
  "The row's learning number when its value fused into the prose cell
   (the pair exists but is valueless). Nil otherwise."
  [row]
  (when-let [[n v] (learning-pair row)]
    (when (or (nil? v) (str/blank? v)) n)))

(defn leading-skill
  "The known skill name prefixing the row's prose cell — the fused
   learning value (\"Connectderstanding...\" -> Connect). Nil otherwise."
  [row]
  (some #(when (str/starts-with? (str (first row)) %) %)
        (sort-by count > swn-skills)))

(defn orphan-value
  "The row's orphan value: a learning-column value whose number the
   extraction dropped. Nil otherwise."
  [row]
  (let [[_ orphans] (block-cells row)]
    (first orphans)))

(defn row-tokens
  "The row's skill tokens: standalone in the second cell, or trailing
   the prose cell."
  [row]
  (keep identity
        [(let [c1 (str/trim (str (or (second row) "")))]
           (when (re-matches skill-token-re c1) c1))
         (some-> (re-find (re-pattern (str "(" skill-token-re ")\\s*$"))
                          (str (first row)))
                 second)]))

(defn list-entry
  "The d20 list entry carried by `row`, as [roll title blurb] — the
   entry usually lives in the second cell; two rows invert, carrying
   the title and blurb fused into the prose cell with the roll bare."
  [row]
  (let [entry (str/trim (str (second row)))
        c0 (str/trim (str (first row)))
        fix (fn [title blurb] {:title title :blurb (or (list-blurb-fixups title) blurb)})]
    (or (when-let [[_ roll title blurb]
                  (re-matches #"(\d+)\s+([A-Za-z]+)[.,]\s+(.*)\s*$" entry)]
          [(parse-long roll) title (:blurb (fix title blurb))])
        (when-let [[_ roll] (re-matches #"(\d+)$" entry)]
          (when-let [[_ title blurb] (re-matches #"([A-Za-z]+)[.,]\s+(.*)" c0)]
            [(parse-long roll) title (:blurb (fix title blurb))])))))

;;; datalog ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def ^:private bg-list-q
  "The d20 background list: one entry per list row, via the row-local
   list-entry clause."
  '[:find ?roll ?title ?blurb
    :in $
    :where
    [?s :section/key "Character Creation/Choosing a Background"]
    [?s :section/start-page ?sp]
    [?p :page/number ?sp]
    [?p :page/basic-tables ?tables]
    [(com.shc.stars-without-numbers.transform/flat-rows ?tables) [[?ri ?row]]]
    [(com.shc.stars-without-numbers.transform/list-entry ?row) [?roll ?title ?blurb]]])

(def ^:private bg-block-rows-q
  "The block rows of one background's detail section, in read order:
   every row after the background's title row, before the next block
   boundary. Block slicing is pure negation — a row belongs to the
   block when no heading row lies between it and the title row."
  '[:find ?k ?row
    :in $ ?title
    :where
    [(clojure.core/str "Character Creation/Choosing a Background/" ?title) ?sk]
    [?s :section/key ?sk]
    [?s :section/start-page ?sp] [?s :section/end-page ?ep]
    [?p :page/number ?pn] [(clojure.core/<= ?sp ?pn ?ep)]
    [?p :page/basic-tables ?tables]
    [(com.shc.stars-without-numbers.transform/flat-rows ?tables) [[?ri ?row]]]
    [(com.shc.stars-without-numbers.transform/row-key ?pn ?ri) ?k]
    ;; the title row and its key (verified to exist for this block)
    [?tp :page/number ?tpn] [(clojure.core/<= ?sp ?tpn ?ep)]
    [?tp :page/basic-tables ?ttables]
    [(com.shc.stars-without-numbers.transform/flat-rows ?ttables) [[?tri ?trow]]]
    [(com.shc.stars-without-numbers.transform/title-row? ?trow ?title)]
    [(com.shc.stars-without-numbers.transform/row-key ?tpn ?tri) ?tk]
    [(clojure.core/< ?tk ?k)]
    ;; no block boundary between the title row and this row
    (not [?h-pn ?h-ri ?h-row]
         [?hp :page/number ?h-pn] [(clojure.core/<= ?sp ?h-pn ?ep)]
         [?hp :page/basic-tables ?htables]
         [(com.shc.stars-without-numbers.transform/flat-rows ?htables) [[?h-ri ?h-row]]]
         [(com.shc.stars-without-numbers.transform/heading-row? ?h-row)]
         [(com.shc.stars-without-numbers.transform/row-key ?h-pn ?h-ri) ?hk]
         [(clojure.core/<= ?tk ?hk)]
         [(clojure.core/< ?hk ?k)])])

(defn unclaimed?
  "Predicate for the orphan repair: ?l is a learning number no numbered
   pair of the block claims. `claimed` is the set derived by
   bg-claimed-learning-q — the negation lives in datalog, this only
   tests it."
  [claimed l]
  (not (contains? claimed l)))

(def ^:private bg-cue-key-q
  "The row key of the block's Quick Skills cue row (find-scalar)."
  '[:find [?ck .]
    :in $ [[?k ?row]]
    :where
    [?k ?row]
    [(com.shc.stars-without-numbers.transform/cue-row? ?row)]])

(def ^:private bg-claimed-learning-q
  "The learning numbers the block's numbered pairs already claim."
  '[:find [?n ...]
    :in $ [[?k ?row]]
    :where
    [?k ?row]
    [(com.shc.stars-without-numbers.transform/learning-pair ?row) [?n ?_]]])

(def ^:private bg-derived-rules
  "Everything derivable from a background's block rows, as
   [?kind ?a ?b] tuples — one rule body per derivation family:

   :growth   [n v]       the row's leading numbered pair (d8)
   :learning [n v]       the row's learning pair, three repairs:
                         - pair complete
                         - pair valueless -> the value fused into the
                           prose cell, resolved against the skill
                           vocabulary
                         - orphan value -> its number is a 1-6 the
                           block's numbered pairs leave unclaimed
   :free     [token]     the skill token on the growth-1 row
   :quick    [token]     skill tokens at/after the cue row

   All bodies are row-local: the cross-row facts (?cue-k, ?claimed)
   are datalog-derived first and passed in bound."
  '[[(derived ?row ?k ?cue-k ?claimed ?kind ?a ?b)
     [(com.shc.stars-without-numbers.transform/growth-pair ?row) [?a ?b]]
     [(clojure.core/identity :growth) ?kind]]
    [(derived ?row ?k ?cue-k ?claimed ?kind ?a ?b)
     [(com.shc.stars-without-numbers.transform/learning-pair ?row) [?n ?v]]
     [(clojure.core/seq ?v)]
     [(clojure.core/identity :learning) ?kind]
     [(clojure.core/identity ?n) ?a]
     [(clojure.core/identity ?v) ?b]]
    [(derived ?row ?k ?cue-k ?claimed ?kind ?a ?b)
     [(com.shc.stars-without-numbers.transform/valueless-learning-pair ?row) ?n]
     [(com.shc.stars-without-numbers.transform/leading-skill ?row) ?v]
     [(clojure.core/identity :learning) ?kind]
     [(clojure.core/identity ?n) ?a]
     [(clojure.core/identity ?v) ?b]]
    [(derived ?row ?k ?cue-k ?claimed ?kind ?a ?b)
     [(com.shc.stars-without-numbers.transform/orphan-value ?row) ?ov]
     [(clojure.core/range 1 7) [?l ...]]
     [(com.shc.stars-without-numbers.transform/unclaimed? ?claimed ?l)]
     [(clojure.core/identity :learning) ?kind]
     [(clojure.core/identity ?l) ?a]
     [(clojure.core/identity ?ov) ?b]]
    [(derived ?row ?k ?cue-k ?claimed ?kind ?a ?b)
     [(com.shc.stars-without-numbers.transform/row-tokens ?row) [?tok ...]]
     [(com.shc.stars-without-numbers.transform/growth-pair ?row) [?g ?_]]
     [(clojure.core/= ?g 1)]
     [(clojure.core/identity :free) ?kind]
     [(clojure.core/identity ?tok) ?a]
     [(clojure.core/identity :token) ?b]]
    [(derived ?row ?k ?cue-k ?claimed ?kind ?a ?b)
     [(com.shc.stars-without-numbers.transform/row-tokens ?row) [?tok ...]]
     [(clojure.core/<= ?cue-k ?k)]
     [(clojure.core/identity :quick) ?kind]
     [(clojure.core/identity ?tok) ?a]
     [(clojure.core/identity :token) ?b]]])

(def ^:private bg-derived-q
  "Run the derived rules over the block rows."
  '[:find ?kind ?a ?b
    :in $ ?title [[?k ?row]] ?cue-k ?claimed %
    :where
    [?k ?row]
    (derived ?row ?k ?cue-k ?claimed ?kind ?a ?b)])

;;; orchestration ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- validate!
  "The parse must be complete — the PDF is a fixed artifact, so partial
   data is a bug, not a variant."
  [title derived]
  (let [by-kind (group-by first derived)
        growth (into (sorted-map) (map #(subvec % 1)) (:growth by-kind))
        learning (into (sorted-map) (map #(subvec % 1)) (:learning by-kind))
        free (second (first (:free by-kind)))
        quick (mapv second (:quick by-kind))]
    (when (or (not= 8 (count growth)) (not= 6 (count learning))
              (nil? free) (not= 3 (count quick)))
      (throw (ex-info "Background block did not parse completely"
                      {:title title
                       :growth-count (count growth)
                       :learning-count (count learning)
                       :free-skill free
                       :quick-skills (count quick)})))
    [growth learning free quick]))

(defn transform-backgrounds!
  "Parse every background's detail block and transact the parsed
   entities. Idempotent: upserts keyed on :background/title and
   :background/roll, so re-running never duplicates."
  [conn]
  (let [dbv (d/db conn)
        entities (for [[roll title blurb] (d/q bg-list-q dbv)
                      :let [rows (d/q bg-block-rows-q dbv title)
                            cue-k (d/q bg-cue-key-q dbv rows)
                            claimed (set (d/q bg-claimed-learning-q dbv rows))
                            derived (d/q bg-derived-q dbv title rows cue-k claimed bg-derived-rules)
                            [growth learning free quick] (validate! title derived)
                            sk (str background-list-key "/" title)]]
                  {:background/roll roll
                   :background/title title
                   :background/blurb blurb
                   :background/free-skill free
                   :background/quick-skills quick
                   :background/growth growth
                   :background/learning learning
                   :background/section [:section/key sk]})]
    (when-not (= 20 (count entities))
      (throw (ex-info "Background transform produced wrong entity count"
                      {:count (count entities)})))
    (d/transact! conn entities)
    (count entities)))

(defn ensure-transformed!
  "Open the db (loading the book if empty, see db/ensure-loaded!) and
   run the transform if no background entities exist. Returns the ready
   conn."
  ([] (ensure-transformed! db/db-path))
  ([path]
   (let [conn (db/ensure-loaded! path)]
     (when (empty? (d/q '[:find [?e ...]
                          :where [?e :background/roll _]]
                        (d/db conn)))
       (transform-backgrounds! conn))
     conn)))
