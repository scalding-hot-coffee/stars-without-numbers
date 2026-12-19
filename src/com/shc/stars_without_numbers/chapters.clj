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
  "One page entity by 0-based PDF index, or nil. Includes raw text,
   legacy Tabula tables, chapter ref, and (when enriched) :page/layout
   and :page/document."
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

(defn basic-tables
  "Legacy whole-page Tabula basic extraction: [[[cell]]]. May merge
   separate tables and prose; use page-tables for layout-derived candidates."
  [db n]
  (:page/basic-tables (page db n)))

(defn spreadsheet-tables
  "Legacy Tabula spreadsheet extraction: [[[cell]]]. May mistake shaded
   rows for separate tables and omit white rows; retained as raw evidence."
  [db n]
  (:page/spreadsheet-tables (page db n)))

(defn page-layout
  "Positioned text, graphics and inferred table evidence for a cached page.
   Nil when absent or not yet enriched; this query never reparses the PDF."
  [db n]
  (:page/layout (page db n)))

(defn page-tables
  "Layout-derived table candidates of one cached page. Each has :header,
   :rows, :bounds and :evidence. Cells have :text, :lines and :glyph-ids;
   :header-status distinguishes inference from a missing header.
   Nil means layout is unavailable; [] means no candidates were detected."
  [db n]
  (:tables (page-layout db n)))

;;; Character Creation ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Book order: Summary of Character Creation / Attributes / Skills /
;; Choosing a Background / Character Classes / Choosing a Focus /
;; Final Touches / Equipment Packages / Quick Character Creation.
;; Parsers for everything before the backgrounds are still to come.

;; Attributes
;;
(defn normalize-label
  "Lowercase kebab-case for PDF labels. Runs of punctuation/whitespace become
   separators; leading/trailing separators are removed. Returns a string so
   keyword and symbol construction stay explicit."
  [s]
  (-> s
      str/lower-case
      (str/replace #"[^\p{L}\p{N}]+" "-")
      (str/replace #"^-|-$" "")))

(defn attribute-effects-table
  "Attribute effect rows, keyed by normalized section title and column header."
  [db]
  (d/q '[:find [?entry ...]
         :in $ ?table-key
         :where
         [?c :chapter/title "Character Creation"]
         [?e :section/chapter ?c]
         [?e :section/title ?section-title]
         [(= ?section-title "Attributes")]
         [(com.shc.stars-without-numbers.chapters/normalize-label ?section-title) ?namespace]
         [?e :section/start-page ?sp]
         [?p :page/number ?sp]
         [?table :table/page ?p]
         [?table :layout/key ?table-key]
         [?body-row :row/table ?table]
         [?body-row :row/role :body]
         [?body-row :row/order ?body-row-index]
         [(q [:find ?key ?body-text
              :in $ ?table ?body-row-index ?namespace
              :where
              [?body-row :row/table ?table]
              [?body-row :row/role :body]
              [?body-row :row/order ?body-row-index]
              [?body-cell :cell/row ?body-row]
              [?body-cell :cell/source-column ?source-column]
              [?header-cell :cell/source-column ?source-column]
              [?header-cell :cell/text ?header-text]
              [?header-cell :cell/row ?header-row]
              [?header-row :row/role :header]
              [?body-cell :cell/text ?body-text]
              [?header-row :row/table ?table]
              [(com.shc.stars-without-numbers.chapters/normalize-label ?header-text) ?field]
              [(keyword ?namespace ?field) ?key]]
             $ ?table ?body-row-index ?namespace)
          ?pairs]
         [(into {} ?pairs) ?entry]]
       db "9/table/0"))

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
         :in $ ?table-key
         :where
         [?c :chapter/title "Character Creation"]
         [?e :section/chapter ?c]
         [?e :section/title ?section-title]
         [(= ?section-title "Attributes")]
         [(com.shc.stars-without-numbers.chapters/normalize-label ?section-title) ?namespace]
         [?e :section/start-page ?sp]
         [?p :page/number ?sp]
         [?table :table/page ?p]
         [?table :layout/key ?table-key]
         [?body-row :row/table ?table]
         [?body-row :row/role :body]
         [(q [:find ?entry
              :in $ ?row ?namespace
              :where
              [?row :row/table ?table]
              [?header-row :row/table ?table]
              [?header-row :row/role :header]
              [?score-header :cell/row ?header-row]
              [?score-header :cell/text ?score-label]
              [(= ?score-label "Attribute Score")]
              [?score-header :cell/column ?score-column]
              [?score-cell :cell/row ?row]
              [?score-cell :cell/column ?score-column]
              [?score-cell :cell/text ?score-text]
              [?modifier-header :cell/row ?header-row]
              [?modifier-header :cell/text ?modifier-label]
              [(= ?modifier-label "Modifier")]
              [?modifier-header :cell/column ?modifier-column]
              [?modifier-cell :cell/row ?row]
              [?modifier-cell :cell/column ?modifier-column]
              [?modifier-cell :cell/text ?modifier-text]
              [(parse-long ?modifier-text) ?modifier]
              [(com.shc.stars-without-numbers.chapters/attribute-score-range ?score-text)
               [?score ...]]
              [(com.shc.stars-without-numbers.chapters/normalize-label ?score-label) ?score-field]
              [(keyword ?namespace ?score-field) ?score-key]
              [(com.shc.stars-without-numbers.chapters/normalize-label ?modifier-label) ?modifier-field]
              [(keyword ?namespace ?modifier-field) ?modifier-key]
              [(hash-map ?score-key ?score ?modifier-key ?modifier) ?entry]]
             $ ?body-row ?namespace)
          [[?entry]]]]
       db "9/table/1"))

(comment
 (attribute-effects-table db)
  (def conn (db/ensure-loaded!))

  (def db (d/db conn))

  (titles db)

  (into {} *1)
  ;; datalevin rejects a literal fn as a clause call head, so the inline
  ;; anonymous fn rides in via : instead
  )
;; => nil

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
