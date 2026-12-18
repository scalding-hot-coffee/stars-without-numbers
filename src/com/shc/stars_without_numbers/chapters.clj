(ns com.shc.stars-without-numbers.chapters
  "Query layer over the loaded rulebook (see db.clj for the ELT picture).

   All fns take an open datalevin conn first and return plain data.
   Pages are 0-based PDF page indices, exactly as loaded. Sections are
   identified by their slash-joined :section/key path, e.g.
   \"Equipment and Vehicles/Armor\".

   This ns reads the raw loaded tree only — no interpretation of content
   beyond what the per-chapter domain queries below document."
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.db :as db]))

(def titles
  "Keyword -> book chapter title registry."
  {:front-matter        "Front Matter"
   :waiting-night       "Into the Waiting Night"
   :character-creation  "Character Creation"
   :psionics            "Psionics"
   :systems             "Systems"
   :equipment           "Equipment and Vehicles"
   :starships           "Starships"
   :history-of-space    "The History of Space"
   :sector-creation     "Sector Creation"
   :adventure-creation  "Adventure Creation"
   :xenobestiary        "Xenobestiary"
   :factions            "Factions"
   :gm-resources        "Game Master Resources"
   :index               "Index"
   :backers             "Kickstarter Backers"})

;;; generic queries ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn all-chapters
  "All chapter entities, in book order. Single-attribute query + pull on
   purpose: multi-attribute joins on one entity hit the Datalevin stale
   join quirk (see db.clj)."
  [conn]
  (let [db (d/db conn)]
    (->> (d/q '[:find [?e ...]
                :where [?e :chapter/title _]]
              db)
         (mapv #(d/pull db '[*] %))
         (sort-by :chapter/order))))

(defn chapter
  "The chapter entity by exact title: {:chapter/title :chapter/order
   :chapter/synthetic :chapter/start-page :chapter/end-page}. Nil if the
   chapter is not loaded."
  [conn title]
  (let [db (d/db conn)]
    (when-let [e (first (d/q '[:find [?e ...]
                              :in $ ?t
                              :where [?e :chapter/title ?t]]
                             db title))]
      (d/pull db '[*] e))))

(defn sections
  "All section entities of the chapter, in document order (by start page,
   then key). Each carries :section/key, :section/title, :section/depth,
   :section/order, :section/start-page, :section/end-page, :section/parent
   and :section/chapter."
  [conn title]
  (let [db (d/db conn)]
    (->> (d/q '[:find ?e ?k ?sp
                :in $ ?t
                :where [?e :section/chapter ?c]
                       [?c :chapter/title ?t]
                       [?e :section/key ?k]
                       [?e :section/start-page ?sp]]
              db title)
         (sort-by (fn [[_ k sp]] [sp k]))
         (mapv first)
         (mapv #(d/pull db '[*] %)))))

(defn subsections
  "Direct children of the section at `key`, in outline order."
  [conn key]
  (let [db (d/db conn)]
    (->> (d/q '[:find ?e ?o
                :in $ ?k
                :where [?p :section/key ?k]
                       [?e :section/parent ?p]
                       [?e :section/order ?o]]
              db key)
         (sort-by second)
         (mapv first)
         (mapv #(d/pull db '[*] %)))))

(defn chapter-subsections
  "The chapter's direct sections (depth 0), in outline order — the chapter
   itself is not a section, so its top-level children have no parent."
  [conn title]
  (->> (sections conn title)
       (filterv #(zero? (:section/depth %)))))

(defn section
  "The section entity at `key`, or nil."
  [conn key]
  (let [db (d/db conn)]
    (when-let [e (first (d/q '[:find [?e ...]
                              :in $ ?k
                              :where [?e :section/key ?k]]
                            db key))]
      (d/pull db '[*] e))))

(defn page
  "One raw page entity by 0-based PDF index: {:page/number :page/text
   :page/basic-tables :page/spreadsheet-tables :page/chapter}."
  [conn n]
  (let [db (d/db conn)]
    (when-let [e (first (d/q '[:find [?e ...]
                              :in $ ?n
                              :where [?e :page/number ?n]]
                            db n))]
      (d/pull db '[*] e))))

(defn pages
  "All page entities owned by the chapter, in page order."
  [conn title]
  (let [db (d/db conn)]
    (->> (d/q '[:find [?e ...]
                :in $ ?t
                :where [?e :page/chapter ?c] [?c :chapter/title ?t]]
              db title)
         (sort)
         (mapv #(d/pull db '[*] %)))))

(defn page-numbers
  "Just the 0-based page indices owned by the chapter, in order."
  [conn title]
  (d/q '[:find [?n ...]
         :in $ ?t
         :where [?e :page/chapter ?c] [?c :chapter/title ?t] [?e :page/number ?n]]
       (d/db conn) title))

(defn section-pages
  "Pages inside the section's [start end) range. NB: the last page of a
   section can be shared with the next one (sections start mid-page)."
  [conn key]
  (when-let [{:keys [section/start-page section/end-page]} (section conn key)]
    (->> (range start-page end-page)
         (mapv #(page conn %))
         (remove nil?)
         vec)))

(defn chapter-text
  "Raw stripper text of every page in the chapter, joined in page order."
  [conn title]
  (str/join "\n\n" (map :page/text (pages conn title))))

(defn page-text
  "Raw stripper text of one page (0-based index)."
  [conn n]
  (:page/text (page conn n)))

(defn basic-tables
  "Raw tabula basic-extraction tables of one page: [[[cell]]]."
  [conn n]
  (:page/basic-tables (page conn n)))

(defn spreadsheet-tables
  "Raw tabula spreadsheet-extraction tables of one page: [[[cell]]]."
  [conn n]
  (:page/spreadsheet-tables (page conn n)))

;;; Character Creation ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn backgrounds
  "The background names, in book order (Barbarian ... Worker)."
  [conn]
  (mapv :section/title
        (subsections conn "Character Creation/Choosing a Background")))

(defn classes
  "The character class names (Expert, Psychic, Warrior, Adventurer)."
  [conn]
  (mapv :section/title
        (subsections conn "Character Creation/Character Classes")))

(defn foci
  "The focus names, in book order (Alert ... Wild Psychic Talent)."
  [conn]
  (mapv :section/title
        (subsections conn "Character Creation/Choosing a Focus/The Focus List")))

(comment
  ;; Scratchpad — evaluate forms here against the loaded db. ensure-loaded!
  ;; opens the persisted db (data/swn, gitignored) and only runs the
  ;; pdf extract/load pipeline when the db is empty — an ordinary REPL
  ;; pays nothing. See db.clj for the ELT pipeline.
  (def conn (db/ensure-loaded!))

  (count (all-chapters conn))
  (mapv :section/title (sections conn (:character-creation titles)))
  (take 5 (backgrounds conn))
  (classes conn)
  (count (foci conn))

  (first (ranged-weapons conn))
  (first (melee-weapons conn))
  (first (heavy-weapons conn))
  (first (vehicles conn))
  (first (hulls conn))
  (first (armor-items conn))
  (count (world-tag-index conn))
  (count (faction-assets conn :cunning))

  (mapv :section/title (chapter-subsections conn (:psionics titles)))
  (chapter-text conn (:front-matter titles))

  (db/close conn)
  )

;;; Psionics ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn disciplines
  "The seven psionic disciplines, in book order: the chapter's direct
   sections after the two introductory ones (Psionic Skills; Psionic
   Powers and Techniques)."
  [conn]
  (->> (chapter-subsections conn (:psionics titles))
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
  [conn]
  (let [rows (->> (section-pages conn "Equipment and Vehicles/Armor")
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
  [conn]
  (->> (section-pages conn "Starships/Building a Starship/Starship Hulls")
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
  [conn key]
  (->> (section-pages conn key)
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
  [conn]
  (keep (fn [[head _ _ cost magazine tail]]
          (when-let [[name dmg range] (parse-dmg-cell head)]
            (when-let [[attr enc tl] (parse-attr-tail tail)]
              {:name name :dmg dmg :range range
               :cost cost :magazine magazine
               :attr attr :enc enc :tl tl})))
        (table-rows conn "Equipment and Vehicles/Ranged Weapons")))

(defn melee-weapons
  "Parsed rows of the Melee Weapons stat table (basic extraction,
   pdf page 71): {:name :dmg :shock :attr :cost :enc :tl} maps. The
  generic rows (Small primitive weapon ...) are included; the Unarmed
  attack row has \"-\" cost/enc/tl."
  [conn]
  (keep (fn [[head tail]]
          (when-let [[_ name dmg shock]
                     (re-matches #"(.+?)\s+(1d\d+(?:\+\d+)?)\s+(.+?)\s*$"
                                 (str head))]
            (when-let [[_ attr cost enc tl]
                       (re-matches #"(\S+)\s+([\d,-]+)\s+([\d,-]+)\s+([\d,-]+)\s*$"
                                   (str tail))]
              {:name name :dmg dmg :shock shock
               :attr attr :cost cost :enc enc :tl tl})))
        (table-rows conn "Equipment and Vehicles/Melee Weapons")))

(defn heavy-weapons
  "Parsed rows of the Heavy Weapons stat table (basic extraction,
   pdf page 72): {:name :dmg :range :cost :magazine :enc :attr :tl}
  maps. Magazine/attr can be \"-\"; dmg can carry a \"#\" (auto-hit cone)."
  [conn]
  (keep (fn [[head tail]]
          (when-let [[name dmg range] (parse-dmg-cell head)]
            (when-let [[_ cost magazine enc attr tl]
                       (re-matches #"([\d,-]+)\s+([\d,-]+)\s+([\d,*-]+)\s+(\S+)\s+(\d+)\s*$"
                                   (str tail))]
              {:name name :dmg dmg :range range
               :cost cost :magazine magazine :enc enc
               :attr attr :tl tl})))
        (table-rows conn "Equipment and Vehicles/Heavy Weapons")))

(defn vehicles
  "Parsed rows of the Types of Vehicles stat table (basic extraction,
   pdf page 81): {:name :cost :speed :armor :hp :crew :tonnage :tl}
  maps. Values are raw strings; the gravtank's speed is \"Special\"."
  [conn]
  (keep (fn [[left right]]
          (when-let [[_ name cost speed]
                     (re-matches #"(.+?)\s+([\d,]+)\s+(\S+)\s*$" (str left))]
            (when-let [[_ armor hp crew tonnage tl]
                       (re-matches #"(\S+)\s+(\S+)\s+(\S+)\s+(\S+)\s+(\S+)\s*$"
                                   (str right))]
              {:name name :cost cost :speed speed :armor armor
               :hp hp :crew crew :tonnage tonnage :tl tl})))
        (table-rows conn "Equipment and Vehicles/Vehicles")))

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
  [conn category]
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
        (table-rows conn (get faction-asset-categories category))))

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
  [conn]
  (->> (take 1 (section-pages conn "Sector Creation/World Tags"))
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
