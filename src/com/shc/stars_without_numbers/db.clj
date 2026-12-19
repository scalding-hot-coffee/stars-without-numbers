(ns com.shc.stars-without-numbers.db
  "Load layer of an ELT pipeline over the rulebook PDF.

   Extract   -> com.shc.pdf-extraction.pdf (outline, text, positioned evidence)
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
            [com.shc.pdf-extraction.pdf :as pdf]
            [com.shc.pdf-extraction.pdf.layout :as layout]
            [com.shc.pdf-extraction.pdf.graph :as graph]
            [datalevin.core :as d]))

(def project-root
  "The project root, derived from the classpath (resources dir), so the
   db path never depends on the REPL's working directory. Uses the rulebook
   PDF, which lives in this project — not the dice-roller's grammar."
  (delay (-> (io/resource "shared/StarsWithoutNumberRevised-FreeEdition-122917.pdf")
             io/as-file
             .getParentFile        ; shared/
             .getParentFile        ; resources/
             .getParentFile)))    ; project root

(def db-path
  "Versioned cache: rebuilding a new schema never overwrites an open older DB."
  (str (io/file @project-root "data" (str "swn-v" graph/version))))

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
   :book/key             {:db/valueType :db.type/string :db/unique :db.unique/identity}
   :book/status          {:db/valueType :db.type/keyword}
   :book/schema-version  {:db/valueType :db.type/long}
   :book/page-count      {:db/valueType :db.type/long}
   :book/document        {:db/valueType :db.type/ref}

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
  "True only for a fully loaded book in the current schema, not merely a
   database containing one chapter. In-progress/failed builds are not ready."
  [conn]
  (let [db (d/db conn) book (d/entity db [:book/key "rulebook"])]
    (and (= :complete (:book/status book))
         (= graph/version (:book/schema-version book))
         (= (:book/page-count book)
            (count (d/q '[:find [?p ...] :where [?p :page/extraction-complete true]] db))))))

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
  (let [identity (graph/identity-ref entity)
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

(defn- save-images!
  "Write image bytes from the layout evidence to files relative to the db.
   Returns the layout with :image-path and :image-format replacing :bytes
   on each image entry. File names are page-indexed; same-source rebuilds
   produce the same paths, making image replacement idempotent."
  [evidence page-number]
  (let [images (get-in evidence [:graphics :images])
        dir (io/file @project-root "data" (str "swn-v" graph/version) "images")]
    (if (empty? images)
      evidence
      (do
        (.mkdirs dir)
        (assoc-in evidence [:graphics :images]
                  (mapv (fn [idx image]
                          (if-let [bytes (:bytes image)]
                            (let [image-format (or (:format image) "png")
                                  filename (format "page_%d_image_%d.%s"
                                                   page-number idx image-format)
                                  file (io/file dir filename)]
                              (with-open [out (io/output-stream file)]
                                (.write out bytes))
                              (-> image
                                  (dissoc :bytes)
                                  (assoc :image-path (str "images/" filename)
                                         :image-format image-format)))
                            image))
                        (range)
                        images))))))

(defn- write-page!
  "Commit a recursive page graph in dependency order. Completion is explicit;
   replacement removes obsolete owned content and metadata, never shared fonts."
  [conn evidence attributes]
  (let [[page & nodes] (graph/->tx (graph/->Page evidence) nil)
        old-page (d/entity (d/db conn) [:page/number (:page/number page)])
        old-nodes (when-let [eid (:db/id old-page)]
                    (d/q '[:find ?e ?a ?key :in $ ?p [?a ...] %
                           :where (page-node ?e ?p) [?e ?a ?key]]
                         (d/db conn) eid graph/write-order graph/page-node-rules))
        identities (set (map graph/identity-ref nodes))
        obsolete (remove #(contains? identities [(nth % 1) (nth % 2)]) old-nodes)
        by-identity (group-by (comp first graph/identity-ref) nodes)]
    (d/transact! conn [(merge (dissoc page :page/media-box :page/crop-box) attributes
                              {:page/extraction-complete false})])
    (doseq [identity graph/write-order
            batch (partition-all 2000 (distinct (get by-identity identity)))]
      (d/transact! conn
                   (if (seq old-nodes)
                     (vec (mapcat #(replacement-tx (d/db conn) %) batch))
                     (vec batch))))
    (d/transact! conn
                 (into [(merge page attributes {:page/extraction-complete true})]
                       (map (fn [[eid _ _]] [:db/retractEntity eid]))
                       (sort-by #(- (.indexOf graph/write-order (nth % 1))) obsolete)))
    {:page (:page/number page) :nodes (count (distinct nodes))}))

(defn load-chapter!
  "Load one chapter's outline, text and page graphs. With :resume? true,
   skip pages already complete in this extraction version. load-book! checks
   source identity before enabling resume across the whole book."
  ([conn doc chapter] (load-chapter! conn doc chapter {}))
  ([conn doc {:keys [title start-page end-page outline] :as chapter} {:keys [resume?]}]
   (let [flat (with-end-pages end-page (flatten-sections title outline))]
     (d/transact! conn [(chapter-tx chapter)])
     (doseq [depth (sort (distinct (map :depth flat)))]
       (d/transact! conn (mapv #(section-tx title %)
                               (filter #(= depth (:depth %)) flat))))
     (doseq [idx (range start-page end-page)
             :let [old (when resume? (d/entity (d/db conn) [:page/number idx]))]
             :when (not (and (:page/extraction-complete old)
                             (= graph/version (:page/extraction-version old))))]
       (let [data (pdf/->data (.getPage doc idx) doc)
             evidence (save-images! (:layout data) idx)]
         (write-page! conn evidence
                      {:page/text (:text data) :page/chapter [:chapter/title title]})))
     {:title title :sections (count flat) :pages (- end-page start-page)})))

(defn- record-document!
  [conn doc source]
  (let [info (pdf/document-info doc source)]
    (d/transact! conn [{:document/sha256 (:sha256 info) :document/info info}])
    [:document/sha256 (:sha256 info)]))

(defn load-layout!
  "Add/refresh layout evidence on existing page entities, without repeating
   the original extract/load pipeline. `indices` are 0-based PDF pages.
   Writes content, Layout and detection-evidence entities and source provenance.
   Existing text, outline and chapter links remain intact. This updates the
   current graph schema; incompatible older caches are kept at their old path.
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
         (write-page! conn (save-images! (layout/->layout (.getPage doc idx) doc) idx)
                      {:page/document document})))
     {:pages (count indices)})))

(defn load-book!
  "Load the whole book using the production recursive parser/graph writer.
   Optional {:resume? true} skips completed current-version pages only after
   verifying the source bytes match the existing build's source."
  ([conn doc] (load-book! conn doc (pdf/book-source) {}))
  ([conn doc source] (load-book! conn doc source {}))
  ([conn doc source {:keys [resume?] :as options}]
   (let [old (d/entity (d/db conn) [:book/key "rulebook"])
         old-hash (:document/sha256 (:book/document old))
         document (record-document! conn doc source)
         n (.getNumberOfPages doc)]
     (when (and resume? (nil? old-hash)
                (or (:book/status old)
                    (seq (d/q '[:find [?p ...]
                                :where [?p :page/extraction-complete true]] (d/db conn)))))
       (throw (ex-info "Cannot resume pages without a recorded book source" {})))
     (when (and resume? old-hash
                (or (not= old-hash (second document))
                    (not= graph/version (:book/schema-version old))))
       (throw (ex-info "Cannot resume a different source or extraction version"
                       {:expected-source old-hash :actual-source (second document)})))
     (d/transact! conn [{:book/key "rulebook" :book/status :building
                         :book/schema-version graph/version :book/page-count n
                         :book/document document}])
     (try
       (let [results (mapv #(load-chapter! conn doc % options) (book-chapters doc))]
         (d/transact! conn (mapv (fn [idx] {:page/number idx :page/document document})
                                (range n)))
         (when-not (= n (count (d/q '[:find [?p ...]
                                     :where [?p :page/extraction-complete true]]
                                   (d/db conn))))
           (throw (ex-info "Book load has incomplete pages" {:expected n})))
         (d/transact! conn [{:book/key "rulebook" :book/status :complete}])
         results)
       (catch Throwable e
         (d/transact! conn [{:book/key "rulebook" :book/status :failed}])
         (throw e))))))

(defn ensure-loaded!
  "Open the current versioned cache. Load only a genuinely empty cache;
   refuse partial or failed builds instead of returning them as ready."
  ([] (ensure-loaded! db-path))
  ([path]
   (let [conn (open-conn path)]
     (try
       (when-not (loaded? conn)
         (when (or (:book/status (d/entity (d/db conn) [:book/key "rulebook"]))
                   (seq (d/q '[:find [?e ...] :where [?e :chapter/title _]] (d/db conn))))
           (throw (ex-info "Book cache is incomplete; finish/retry load-book!"
                           {:path path :status (:book/status
                                                (d/entity (d/db conn) [:book/key "rulebook"]))})))
         (with-open [doc (pdf/load-pdf)] (load-book! conn doc)))
       conn
       (catch Throwable e (close conn) (throw e))))))

(defn stats
  "Soundness/completeness report for a loaded db. `expected-pages` is the
   page count of the source PDF; a complete load has no missing pages."
  [db expected-pages]
  (let [page-nums (set (d/q '[:find [?n ...] :where [_ :page/number ?n]] db))
        secs      (frequencies
                    (map second
                         (d/q '[:find ?s ?t
                                :where [?s :section/chapter ?c]
                                       [?c :chapter/title ?t]] db)))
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
     :with-layout (count (d/q '[:find ?e :where [?e :page/extraction-complete true]] db))
     :missing-pages (vec (sort (set/difference (set (range expected-pages))
                                                page-nums)))
     :chapters*  (->> chs
                      (sort-by second)
                      (mapv (fn [[t o syn s e]]
                              {:title t :order o :synthetic syn
                               :pages (- e s) :sections (get secs t 0)})))}))
