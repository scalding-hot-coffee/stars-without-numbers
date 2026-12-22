(ns com.shc.stars-without-numbers.db
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [com.shc.edn-schema.core :as schema]
            [com.shc.pdf-extraction.pdf.edn :as pdf]
            [com.shc.stars-without-numbers.resources :as resources]
            [datalevin.core :as d])
  (:import [java.nio.file Files StandardCopyOption]))

(defn connect
  "Open the rulebook database, importing the PDF on first use.
   Pass a fresh directory for a separate import. Close the result with d/close."
  ([] (connect "data/rulebook"))
  ([dir]
   (let [db-dir (io/file dir "db")
         path (.getCanonicalPath db-dir)]
     (if (.exists db-dir)
       (let [conn (d/create-conn path)]
         (try
           (when-not (d/q '[:find ?doc . :where [?doc :PDDocument/getPages _]]
                          (d/db conn))
             (throw (ex-info "No rulebook pages found. Use a fresh directory."
                             {:path path})))
           conn
           (catch Exception e
             (d/close conn)
             (throw e))))
       (let [book "shared/StarsWithoutNumberRevised-FreeEdition-122917.pdf"
             source (or (io/resource book)
                        (throw (ex-info "Missing rulebook resource" {:resource book})))
             tree (pdf/extract source (io/file dir "images"))
             {:keys [schema datoms]} (schema/prepare tree {:reference? list?
                                                           :datom d/datom})]
         (d/conn-from-datoms datoms path schema))))))

(defn- resource-retractions [db]
  ;; Walk owned facts once. retractEntity also searches for incoming edges
  ;; across the entire source schema for each of the 13k resource entities.
  (into [] (comp (mapcat #(d/datoms db :eav (:e %)))
                 (map (fn [fact] [:db/retract (:e fact) (:a fact) (:v fact)])))
        (d/datoms db :ave :swn/derived true)))

(defn retract-resources!
  "Remove the owned facts. Schema stays installed."
  [conn]
  (when-let [tx (not-empty (resource-retractions (d/db conn)))]
    (d/transact! conn tx)))

(defn transact-resources!
  "Extract from the rulebook into the same connection or a dedicated target.
   Replace the complete derived graph. Use a single writer and no external refs."
  ([conn] (transact-resources! (d/db conn) conn))
  ([source-db target]
   (let [records (resources/extract source-db)
         {:keys [schema tx-data]} (resources/prepare records)
         attrs (-> schema
                   (assoc :swn/derived {:db/valueType :db.type/boolean})
                   (assoc-in [:db/ident :db/unique] :db.unique/identity))
         installed (d/schema target)
         defaults {:db/cardinality :db.cardinality/one}
         ids (into #{} (map second) tx-data)]
     (doseq [[k spec] attrs
             :let [existing (installed k)]
             :when (and existing
                        (not= (merge defaults spec)
                              (merge defaults (select-keys existing [:db/valueType :db/cardinality :db/unique]))))]
       (throw (ex-info "Incompatible resource schema" {:attribute k :existing existing :requested spec})))
     ;; Datalevin's built-in :db/ident upserts. Never absorb a source entity.
     (let [db (d/db target)
           names (into #{} (keep (fn [[_ _ a v]] (when (= a :db/ident) v))) tx-data)]
       (doseq [fact (d/datoms db :ave :db/ident)
               :when (and (names (:v fact)) (empty? (d/datoms db :eav (:e fact) :swn/derived true)))]
         (throw (ex-info "Resource identity already in use" {:ident (:v fact)}))))
     (when-let [new-attrs (not-empty (apply dissoc attrs (keys installed)))]
       (d/update-schema target new-attrs))
     (let [old (resource-retractions (d/db target))
           tx (into (into old tx-data)
                    (map (fn [id] [:db/add id :swn/derived true])) ids)]
       (d/transact! target tx)
       {:resources (count records) :entities (count ids)}))))

;; Each edition is built separately. Only the small pointer changes on publish.
(defn- current-snapshot [dir]
  (let [file (io/file dir "current.edn")]
    (when (.isFile file)
      (let [{:keys [generation root] :as snapshot} (edn/read-string (slurp file))]
        (when-not (and (string? generation) (re-matches #"edition-\d+" generation)
                       (pos-int? root) (.isFile (io/file dir generation "data.mdb")))
          (throw (ex-info "Invalid resource snapshot" {:dir dir})))
        snapshot))))

(defn connect-resources
  "Open the published game resources without reading the PDF or rerunning queries."
  ([] (connect-resources "data/resources"))
  ([dir]
   (if-let [{:keys [generation]} (current-snapshot dir)]
     (d/create-conn (.getCanonicalPath (io/file dir generation)))
     (throw (ex-info "No resource snapshot. Run build-resources! first." {:dir dir})))))

(defn publish-resources!
  "Publish a complete vector of extracted records. Reuse an identical edition.
   Existing readers keep their previous snapshot. Run one publisher per directory."
  [dir records]
  (let [{:keys [schema tx-data]} (resources/prepare records)
        current (current-snapshot dir)
        directory (.toPath (io/file dir))]
    (if (and current
             (let [conn (connect-resources dir)]
               (try
                 (let [db (d/db conn)]
                   (and (= (:format current) 1)
                        (= records (schema/read-tree (d/schema conn) (d/datoms db :eav) (:root current)))))
                 (finally (d/close conn)))))
      current
      (let [attrs (make-array java.nio.file.attribute.FileAttribute 0)
            generation (Files/createTempDirectory (Files/createDirectories directory attrs) "edition-" attrs)
            conn (d/create-conn (str (.toAbsolutePath generation)) schema)
            root (try
                   (let [report (d/transact! conn tx-data)
                         root (get (:tempids report) -1)
                         db (d/db conn)]
                     (when-not (and (= (count records) (count (d/datoms db :ave :resource/query)))
                                    (= records (schema/read-tree schema (d/datoms db :eav) root)))
                       (throw (ex-info "Incomplete resource import" {:dir dir})))
                     root)
                   (finally (d/close conn)))
            entry {:format 1 :generation (str (.getFileName generation)) :root root}
            tmp (Files/createTempFile directory "current-" ".edn" attrs)]
        (spit (.toFile tmp) (pr-str entry))
        (Files/move tmp (.resolve directory "current.edn")
                    (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE
                                                   StandardCopyOption/REPLACE_EXISTING]))
        entry))))

(defn build-resources!
  "Run the chapter queries against one PDF database value, then publish."
  ([db] (build-resources! db "data/resources"))
  ([db dir] (publish-resources! dir (resources/extract db))))

(comment
  (def conn (connect))
  (transact-resources! conn)
  (def combined (d/db conn))
  (d/close conn))

(comment
  (def pdf-conn (connect))
  (build-resources! (d/db pdf-conn))
  (d/close pdf-conn)
  (def game-conn (connect-resources))
  (def game (d/db game-conn))
  (d/q '[:find ?name (count ?option)
         :where
         [?bonus :focus-bonus/skills ?shoot]
         [?shoot :db/ident :skill/shoot]
         [?bonus :focus-bonus/skills ?option]
         [?bonus :focus-bonus/focus ?focus]
         [?focus :focus/name ?name]] game)
  (d/close game-conn))
