(ns com.shc.stars-without-numbers.db
  "Load layer of an ELT pipeline over the rulebook PDF.

   Extract   -> com.shc.stars-without-numbers.pdf (outline, text, positioned evidence)
   Load      -> this namespace, chapter by chapter, as raw data
   Transform -> later, via queries against the loaded tree — nothing here
                interprets, cleans or shapes content.

   Every entity is an idempotent upsert keyed on a unique attribute
   (:chapter/title, :section/key, :page/number), so chapters can be
   (re-)loaded individually, in any order, without duplicating data.
   Outline upserts do not delete removed sections; rebuild those if the
   source outline changes. Layout graphs are different: each successful
   page write replaces obsolete nodes and refs.

   All page indices are 0-based PDF page indices; ranges are half-open
   [start end). Storage lands in `db-path` (gitignored)."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [com.shc.stars-without-numbers.pdf :as pdf]
            [com.shc.stars-without-numbers.pdf.layout :as layout]
            [com.shc.stars-without-numbers.pdf.graph :as graph]
            [datalevin.core :as d]))

(def project-root
  "The project root, derived from the classpath (resources dir), so the
   db path never depends on the REPL's working directory."
  (delay (-> (io/resource "shared/dice-grammar.bnf")
             io/as-file
             .getParentFile        ; shared/
             .getParentFile        ; resources/
             .getParentFile)))    ; project root

(def db-path (str (io/file @project-root "data" "swn")))

(def schema
  (merge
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
   :page/document       {:db/valueType :db.type/ref
                         :db/cardinality :db.cardinality/one}
   :document/sha256      {:db/valueType :db.type/string
                         :db/unique :db.unique/identity
                         :db/cardinality :db.cardinality/one}
   :document/info        {:db/valueType :db.type/idoc
                         :db/cardinality :db.cardinality/one}

   ;; transform layer: parsed Character Creation backgrounds
   ;; (see transform.clj — upserted idempotently, keyed on identity)
   :background/roll        {:db/valueType :db.type/long
                             :db/unique :db.unique/identity
                             :db/cardinality :db.cardinality/one}
   :background/title       {:db/valueType :db.type/string
                             :db/unique :db.unique/identity
                             :db/cardinality :db.cardinality/one}
   :background/blurb       {:db/valueType :db.type/string
                             :db/cardinality :db.cardinality/one}
   :background/free-skill  {:db/valueType :db.type/string
                             :db/cardinality :db.cardinality/one}
   :background/quick-skills {:db/valueType :db.type/idoc
                              :db/cardinality :db.cardinality/one}
   :background/growth      {:db/valueType :db.type/idoc
                             :db/cardinality :db.cardinality/one}
   :background/learning    {:db/valueType :db.type/idoc
                             :db/cardinality :db.cardinality/one}
   :background/section    {:db/valueType :db.type/ref
                             :db/cardinality :db.cardinality/one}}
  graph/schema))

(defn open-conn
  ([] (open-conn db-path))
  ([path] (d/create-conn path schema)))

(defn close
  [conn]
  (d/close conn))

(defn loaded?
  "True when the db holds a loaded book (any chapter entities)."
  [conn]
  (pos? (count (d/q '[:find [?e ...]
                       :where [?e :chapter/title _]]
                     (d/db conn)))))

;; ---------------------------------------------------------------------------
;; extraction geometry (structure only — no content interpretation)

(defn book-chapters
  "All chapters with geometry and their raw outline subtrees:
     {:title :order :synthetic :start-page :end-page :outline}
   Together the ranges cover every page of the PDF exactly once. Pages
   before the first top-level outline node become a synthetic
   \"Front Matter\" chapter."
  [doc]
  (let [parsed (pdf/->data doc doc)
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

(defn- replacement-tx
  "Replace, rather than accumulate, this graph node's attributes. Retract
   ref-many values before adding the new set; preserve database system attrs."
  [db entity]
  (let [identity (if-let [name (:font/name entity)]
                   [:font/name name]
                   [:layout/key (:layout/key entity)])
        eid (:db/id (d/entity db identity))]
    (conj (if eid
            (into []
                  (keep (fn [datom]
                          (let [a (nth datom 1) v (nth datom 2)]
                            (when (and (not= "db" (namespace a))
                                       (or (not (contains? entity a))
                                           (= :db.cardinality/many
                                              (get-in graph/schema [a :db/cardinality]))))
                              [:db/retract eid a v]))))
                  (d/datoms db :eav eid))
            [])
          entity)))

(defn- write-page!
  "Transact the recursive evidence graph in dependency order. A page is not
   complete until all batches succeed, obsolete nodes are removed, and legacy
   blob fields are retracted. A retry uses the same structural identities."
  [conn evidence attributes]
  (let [[page & nodes] (graph/->tx (graph/->Page evidence) nil)
        old-page (d/entity (d/db conn) [:page/number (:page/number page)])
        old-nodes (when-let [eid (:db/id old-page)]
                    (d/q '[:find ?e ?key ?kind :in $ ?p %
                           :where (page-node ?e ?p)
                           [?e :layout/key ?key] [?e :layout/kind ?kind]]
                         (d/db conn) eid graph/page-node-rules))
        keys (set (keep :layout/key nodes))
        obsolete (remove #(contains? keys (second %)) old-nodes)
        by-kind (group-by :layout/kind nodes)
        legacy-retractions (into []
                                 (keep (fn [a]
                                         (when-let [v (get old-page a)]
                                           [:db/retract (:db/id old-page) a v])))
                                 [:page/layout :page/basic-tables :page/spreadsheet-tables])]
    (d/transact! conn [(merge page attributes {:page/layout-complete false})])
    ;; Lookup refs resolve against committed parents, not hoped-for ordering
    ;; within a transaction. Batch bounded chunks for glyph-heavy pages.
    (doseq [kind [:font :glyph :graphic :table :column :row :cell]
            batch (partition-all 500 (distinct (get by-kind kind)))]
      (d/transact! conn (vec (mapcat #(replacement-tx (d/db conn) %) batch))))
    (d/transact! conn
                 (into (conj legacy-retractions
                             {:page/number (:page/number page) :page/layout-complete true})
                       (map (fn [[eid _ _]] [:db/retractEntity eid]))
                       (sort-by #(get {:cell 0 :row 1 :column 2 :table 3 :glyph 4 :graphic 5}
                                      (nth % 2) 6)
                                obsolete)))
    {:page (:page/number page) :nodes (count (distinct nodes))}))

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
      (let [data (pdf/->data (.getPage doc idx) doc)]
        (write-page! conn (:layout data)
                     {:page/text (:text data) :page/chapter [:chapter/title title]})))
    {:title title :sections (count flat) :pages (- end-page start-page)}))

(defn- record-document!
  [conn doc source]
  (let [info (pdf/document-info doc source)]
    (d/transact! conn [{:document/sha256 (:sha256 info) :document/info info}])
    [:document/sha256 (:sha256 info)]))

(defn load-layout!
  "Add/refresh layout evidence on existing page entities, without repeating
   the original extract/load pipeline. `indices` are 0-based PDF pages.
   Writes table/row/column/cell/glyph/graphic entities and source provenance;
   retracts :page/layout and the obsolete Tabula blob fields only on success.
   Existing text, outline and chapter links remain intact.
   `source` must be the file/URL from which `doc` was opened.
   This is explicit: ensure-loaded! never silently rebuilds the cache."
  ([conn doc indices] (load-layout! conn doc (pdf/book-source) indices))
  ([conn doc source indices]
   (let [indices (vec indices)]
     (doseq [idx indices]
       (when-not (and (integer? idx) (<= 0 idx) (< idx (.getNumberOfPages doc))
                      (d/q '[:find ?e . :in $ ?n :where [?e :page/number ?n]]
                           (d/db conn) idx))
         (throw (ex-info "Layout enrichment requires an existing, valid page"
                         {:page-index idx}))))
     (let [document (record-document! conn doc source)]
       (doseq [idx indices]
         (write-page! conn (layout/->layout (.getPage doc idx) doc)
                      {:page/document document})))
     {:pages (count indices)})))

(defn load-book!
  "Load every chapter, including layout evidence and source provenance.
   Returns per-chapter load results. Supply source when doc is not the default
   rulebook. Idempotent; drive explicitly from a REPL or script."
  ([conn doc] (load-book! conn doc (pdf/book-source)))
  ([conn doc source]
   (let [document (record-document! conn doc source)
         results (mapv #(load-chapter! conn doc %) (book-chapters doc))]
     (d/transact! conn (mapv (fn [idx] {:page/number idx :page/document document})
                            (range (.getNumberOfPages doc))))
     results)))

(defn ensure-loaded!
  "Open a conn (default db-path) and load the book into it ONLY if it is
   empty — the on-disk db is the cache, so an ordinary REPL pays nothing.
   Returns the ready conn."
  ([] (ensure-loaded! db-path))
  ([path]
   (let [conn (open-conn path)]
     (when-not (loaded? conn)
       (let [doc (pdf/load-pdf)]
         (try (load-book! conn doc)
              (finally (.close doc)))))
     conn)))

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
     :with-layout (count (d/q '[:find ?e :where [?e :page/layout-complete true]] db))
     :missing-pages (vec (sort (set/difference (set (range expected-pages))
                                                page-nums)))
     :chapters*  (->> chs
                      (sort-by second)
                      (mapv (fn [[t o syn s e]]
                              {:title t :order o :synthetic syn
                               :pages (- e s) :sections (get secs t 0)})))}))
