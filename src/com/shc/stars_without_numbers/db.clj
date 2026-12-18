(ns com.shc.stars-without-numbers.db
  "Load layer of an ELT pipeline over the rulebook PDF.

   Extract   -> com.shc.stars-without-numbers.pdf (outline, tabula tables, page text)
   Load      -> this namespace, chapter by chapter, as raw data
   Transform -> later, via queries against the loaded tree — nothing here
                interprets, cleans or shapes content.

   Every entity is an idempotent upsert keyed on a unique attribute
   (:chapter/title, :section/key, :page/number), so chapters can be
   (re-)loaded individually, in any order, without duplicating data.
   One caveat of upserts: entities are never deleted, so if the source
   outline changes, stale sections from a previous load linger until the
   db dir is rebuilt.

   Datalevin 1.2.12 quirk: on-disk data is always complete and correct, but
   queries in the same process, in the same instant after a load, can
   transiently serve a stale join view (e.g. ref joins returning nothing).
   Re-query, or re-open the conn — a fresh process always reads the full
   committed state.

   All page indices are 0-based PDF page indices; ranges are half-open
   [start end). Storage lands in `db-path` (gitignored)."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [com.shc.stars-without-numbers.pdf :as pdf]
            [datalevin.core :as d])
  (:import [technology.tabula.extractors SpreadsheetExtractionAlgorithm]))

(def db-path "data/swn")

(def schema
  {:chapter/title      {:db/valueType :db.type/string
                        :db/unique :db.unique/identity
                        :db/cardinality :db.cardinality/one}
   :chapter/order      {:db/valueType :db.type/long
                        :db/cardinality :db.cardinality/one}
   ;; true for the synthetic chapter owning pages before the first outline node
   :chapter/synthetic  {:db/valueType :db.type/boolean
                        :db/cardinality :db.cardinality/one}
   :chapter/start-page {:db/valueType :db.type/long
                        :db/cardinality :db.cardinality/one}
   :chapter/end-page   {:db/valueType :db.type/long
                        :db/cardinality :db.cardinality/one}

   ;; slash-joined path of outline titles, chapter title included,
   ;; e.g. "Character Creation/Skills/Skill List"
   :section/key        {:db/valueType :db.type/string
                        :db/unique :db.unique/identity
                        :db/cardinality :db.cardinality/one}
   :section/title      {:db/valueType :db.type/string
                        :db/cardinality :db.cardinality/one}
   :section/depth      {:db/valueType :db.type/long
                        :db/cardinality :db.cardinality/one}
   :section/order      {:db/valueType :db.type/long
                        :db/cardinality :db.cardinality/one}
   :section/start-page {:db/valueType :db.type/long
                        :db/cardinality :db.cardinality/one}
   :section/end-page   {:db/valueType :db.type/long
                        :db/cardinality :db.cardinality/one}
   :section/parent     {:db/valueType :db.type/ref
                        :db/cardinality :db.cardinality/one}
   :section/chapter    {:db/valueType :db.type/ref
                        :db/cardinality :db.cardinality/one}

   :page/number        {:db/valueType :db.type/long
                        :db/unique :db.unique/identity
                        :db/cardinality :db.cardinality/one}
   :page/chapter       {:db/valueType :db.type/ref
                        :db/cardinality :db.cardinality/one}
   ;; raw PDFTextStripper text of the page
   :page/text          {:db/valueType :db.type/string
                        :db/cardinality :db.cardinality/one}
   ;; raw tabula output, table -> row -> cell, as inline documents
   :page/basic-tables       {:db/valueType :db.type/idoc
                             :db/cardinality :db.cardinality/one}
   :page/spreadsheet-tables {:db/valueType :db.type/idoc
                             :db/cardinality :db.cardinality/one}})

(defn open-conn
  ([] (open-conn db-path))
  ([path] (d/create-conn path schema)))

(defn close
  [conn]
  (d/close conn))

;; ---------------------------------------------------------------------------
;; extraction geometry (structure only — no content interpretation)

(defn book-chapters
  "All chapters with geometry and their raw outline subtrees:
     {:title :order :synthetic :start-page :end-page :outline}
   Together the ranges cover every page of the PDF exactly once. Pages
   before the first top-level outline node become a synthetic
   \"Front Matter\" chapter."
  [doc]
  (let [parsed (mapv #(pdf/->data % doc) (pdf/chapters doc))
        starts (mapv :page parsed)
        n      (.getNumberOfPages doc)]
    (assert (seq parsed) "PDF outline is empty")
    (assert (every? some? starts)
            "every top-level outline node must resolve to a page")
    (assert (apply < starts) "chapter start pages must be increasing")
    (let [real (mapv (fn [i {:keys [title page children]}]
                       {:title title :order i :synthetic false
                        :start-page page
                        :end-page (or (get starts (inc i)) n)
                        :outline children})
                     (range) parsed)]
      (if (pos? (first starts))
        (into [{:title "Front Matter" :order -1 :synthetic true
                :start-page 0 :end-page (first starts) :outline []}]
              real)
        real))))

(defn- flatten-sections
  "Flatten a chapter's outline subtree (pdf/->data shape) into document
   order: {:key :title :depth :order :start-page :parent-key}, where :key is
   the slash-joined title path (chapter title included) and :parent-key is
   nil for the chapter's direct children."
  [chapter-title children]
  (letfn [(walk [prefix depth children]
            (mapcat (fn [order {:keys [title page children]}]
                      (let [key (str/join "/" (conj prefix title))]
                        (into [{:key key :title title :depth depth
                                :order order :start-page page
                                :parent-key (when (pos? depth)
                                              (str/join "/" prefix))}]
                              (walk (conj prefix title) (inc depth) children))))
                    (range)
                    children))]
    (vec (walk [chapter-title] 0 children))))

(defn- with-end-pages
  "Give each flattened section an :end-page: the next section's start page
   in document order, or the chapter's end-page for the last one."
  [chapter-end flat]
  (mapv (fn [i s]
          (assoc s :end-page (or (:start-page (get flat (inc i)))
                                 chapter-end)))
        (range)
        flat))

;; ---------------------------------------------------------------------------
;; loading

(defn- chapter-tx
  [{:keys [title order synthetic start-page end-page]}]
  {:chapter/title title
   :chapter/order order
   :chapter/synthetic (boolean synthetic)
   :chapter/start-page start-page
   :chapter/end-page end-page})

(defn- section-tx
  [chapter-title {:keys [key title depth order start-page end-page parent-key]}]
  (cond-> {:section/key key
           :section/title title
           :section/depth depth
           :section/order order
           :section/start-page start-page
           :section/end-page end-page
           :section/chapter [:chapter/title chapter-title]}
    parent-key (assoc :section/parent [:section/key parent-key])))

(defn- page-tx
  "One page as raw data: stripper text plus both tabula extractions.
   The two algorithms disagree usefully on stat-table pages, so both are
   kept; transform-time consumers pick per section."
  [doc chapter-title idx]
  {:page/number idx
   :page/chapter [:chapter/title chapter-title]
   :page/text (pdf/page-text doc idx)
   :page/basic-tables (pdf/extract-tables doc idx)
   :page/spreadsheet-tables (pdf/extract-tables doc idx
                                                (SpreadsheetExtractionAlgorithm.))})

(defn load-chapter!
  "Extract and transact ONE chapter: its entity, its section spine, and the
   raw content of every page in its [start end) range. Idempotent.

   Sections are transacted depth-by-depth: within one transaction a lookup
   ref only resolves against already-committed entities, so a child's
   :section/parent must be committed in an earlier transaction than the
   child."
  [conn doc {:keys [title start-page end-page outline] :as chapter}]
  (let [flat (with-end-pages end-page (flatten-sections title outline))]
    (d/transact! conn [(chapter-tx chapter)])
    (doseq [depth (sort (distinct (map :depth flat)))]
      (d/transact! conn (mapv #(section-tx title %)
                              (filter #(= depth (:depth %)) flat))))
    (doseq [idx (range start-page end-page)]
      (d/transact! conn [(page-tx doc title idx)]))
    {:title title :sections (count flat) :pages (- end-page start-page)}))

(defn load-book!
  "Load every chapter into an open conn. Returns per-chapter load results.
   Idempotent; drive from a REPL or script."
  [conn doc]
  (mapv #(load-chapter! conn doc %) (book-chapters doc)))

(defn stats
  "Soundness/completeness report for a loaded db. `expected-pages` is the
   page count of the source PDF; a complete load has no missing pages."
  [db expected-pages]
  (let [page-nums (set (d/q '[:find [?n ...] :where [_ :page/number ?n]] db))
        secs      (frequencies
                    (d/q '[:find ?t
                           :where [?s :section/chapter ?c]
                                  [?c :chapter/title ?t]]
                         db))
        chs       (d/q '[:find ?t ?o ?syn ?s ?e
                         :where [?c :chapter/title ?t]
                                [?c :chapter/order ?o]
                                [?c :chapter/synthetic ?syn]
                                [?c :chapter/start-page ?s]
                                [?c :chapter/end-page ?e]]
                       db)]
    {:chapters   (count chs)
     :sections   (count (d/q '[:find ?s :where [?s :section/key]] db))
     :pages      (count page-nums)
     :with-text  (count (d/q '[:find ?e :where [?e :page/number] [?e :page/text]] db))
     :with-basic (count (d/q '[:find ?e :where [?e :page/number] [?e :page/basic-tables]] db))
     :with-sheet (count (d/q '[:find ?e :where [?e :page/number] [?e :page/spreadsheet-tables]] db))
     :missing-pages (vec (sort (set/difference (set (range expected-pages))
                                                page-nums)))
     :chapters*  (->> chs
                      (sort-by second)
                      (mapv (fn [[t o syn s e]]
                              {:title t :order o :synthetic syn
                               :pages (- e s) :sections (get secs t 0)})))}))
