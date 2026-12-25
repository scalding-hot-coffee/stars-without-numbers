(ns com.shc.stars-without-numbers.db
  {:clj-kondo/config '{:lint-as {datalevin.core/with-transaction clojure.core/let}
                       :linters {:unresolved-var {:exclude [datalevin.core/with-transaction]}}}}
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

(defn replace-resources!
  "Replace the derived graph with a fresh extraction. Use a single writer and no external refs."
  [target records]
  (let [{:keys [schema tx-data]} (resources/prepare records)
        attrs (-> schema
                  (assoc :swn/derived {:db/valueType :db.type/boolean})
                  (assoc-in [:db/ident :db/unique] :db.unique/identity))
        defaults {:db/cardinality :db.cardinality/one}
        current (d/schema target)
        db (d/db target)
        ;; Only derived data may change representation. A populated field
        ;; must be emptied before Datalevin can change its type.
        upgrades (into #{}
                       (for [[k spec] attrs
                             :let [old (merge defaults (current k))]
                             :when (and (not (:db/unique old))
                                        (or (and (resources/reference-attributes k)
                                                 (or (= :db.type/keyword (:db/valueType old))
                                                     (and (#{:armor/category :technique/discipline} k)
                                                          (= :db.type/string (:db/valueType old))))
                                                 (= :db.type/ref (:db/valueType spec))
                                                 (= (:db/cardinality old) (:db/cardinality (merge defaults spec))))
                                            (and (= k :asset/category)
                                                 (= :db.type/string (:db/valueType old))
                                                 (= :db.cardinality/one (:db/cardinality old))
                                                 (= {:db/valueType :db.type/keyword} spec))
                                            (and (= k :class/abilities)
                                                 (= :db.type/ref (:db/valueType old))
                                                 (= :db.cardinality/one (:db/cardinality old))
                                                 (= {:db/valueType :db.type/ref :db/cardinality :db.cardinality/many} spec)))
                                        (every? #(seq (d/datoms db :eav (:e %) :swn/derived true))
                                                (d/datoms db :ave k)))]
                         k))
        installed (apply dissoc current upgrades)
        ids (into #{} (map second) tx-data)]
    (doseq [[k spec] attrs
            :let [existing (installed k)]
            :when (and existing
                       (not= (merge defaults spec)
                             (merge defaults (select-keys existing [:db/valueType :db/cardinality :db/unique]))))]
      (throw (ex-info "Incompatible resource schema" {:attribute k :existing existing :requested spec})))
    ;; Datalevin's built-in :db/ident upserts. Never absorb a source entity.
    (let [names (into #{} (keep (fn [[_ _ a v]] (when (= a :db/ident) v))) tx-data)]
      (doseq [fact (d/datoms db :ave :db/ident)
              :when (and (names (:v fact)) (empty? (d/datoms db :eav (:e fact) :swn/derived true)))]
        (throw (ex-info "Resource identity already in use" {:ident (:v fact)}))))
    (let [new-attrs (apply dissoc attrs (keys installed))
          old (resource-retractions db)
          tx (into tx-data (map (fn [id] [:db/add id :swn/derived true])) ids)]
      (d/with-transaction [writer target]
        (when (seq old) (d/transact! writer old))
        (when (seq new-attrs) (d/update-schema writer new-attrs))
        (d/transact! writer tx))
      {:resources (count records) :entities (count ids)})))

(defn transact-resources!
  "Extract from the rulebook into the same connection or a dedicated target."
  ([conn] (transact-resources! (d/db conn) conn))
  ([source-db target]
   (replace-resources! target (resources/extract source-db))))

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
  (do
    (def conn (connect))
    (def db (d/db conn)))

  (count (resource-retractions db))

  ;; Demonstrate removal on an empty, temporary connection.
  (let [scratch (d/create-conn)]
    (try (retract-resources! scratch)
         (finally (d/close scratch))))

  (replace-resources! conn (resources/extract db))

  ;; Explicitly rebuild derived resources, then refresh the db value.
  (transact-resources! conn)
  (def db (d/db conn))

  (current-snapshot "data/resources")

  ;; After build-resources! has published a standalone edition.
  (let [game (connect-resources)]
    (try
      (d/q '[:find ?name (count ?option)
             :where
             [?bonus :ability/eligible-skills ?shoot]
             [?shoot :db/ident :skill/shoot]
             [?bonus :ability/eligible-skills ?option]
             [?bonus :ability/focus ?focus]
             [?focus :focus/name ?name]] (d/db game))
      (finally (d/close game))))

  (publish-resources! "data/resources" (resources/extract db))

  (build-resources! db)

  (d/close conn))
