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

(defn- schema-changes [target attrs]
  (let [defaults {:db/cardinality :db.cardinality/one}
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
        installed (apply dissoc current upgrades)]
    (doseq [[k spec] attrs
            :let [existing (installed k)]
            :when (and existing
                       (not= (merge defaults spec)
                             (merge defaults (select-keys existing [:db/valueType :db/cardinality :db/unique]))))]
      (throw (ex-info "Incompatible resource schema" {:attribute k :existing existing :requested spec})))
    (apply dissoc attrs (keys installed))))

(defn replace-resources!
  "Replace the derived graph with a fresh extraction. Use a single writer and no external refs."
  [target records]
  (let [{:keys [schema tx-data]} (resources/prepare records)
        attrs (-> schema
                  (assoc :swn/derived {:db/valueType :db.type/boolean})
                  (assoc-in [:db/ident :db/unique] :db.unique/identity))
        new-attrs (schema-changes target attrs)
        ids (into #{} (map second) tx-data)
        db (d/db target)]
    ;; Datalevin's built-in :db/ident upserts. Never absorb a source entity.
    (let [names (into #{} (keep (fn [[_ _ a v]] (when (= a :db/ident) v))) tx-data)]
      (doseq [fact (d/datoms db :ave :db/ident)
              :when (and (names (:v fact)) (empty? (d/datoms db :eav (:e fact) :swn/derived true)))]
        (throw (ex-info "Resource identity already in use" {:ident (:v fact)}))))
    (let [old (resource-retractions db)
          tx (into tx-data (map (fn [id] [:db/add id :swn/derived true])) ids)]
      (d/with-transaction [writer target]
        (when (seq old) (d/transact! writer old))
        (when (seq new-attrs) (d/update-schema writer new-attrs))
        (d/transact! writer tx))
      {:resources (count records) :entities (count ids)})))

(defn- read-chapter [conn root]
  ;; Follow containment, but read only the identity fact across a book link.
  (let [db (d/db conn)
        layout (d/schema conn)
        children (fn [row]
                   (for [{:keys [a v]} row
                         :when (and (= :db.type/ref (:db/valueType (layout a)))
                                    (not (resources/reference-attributes a)))]
                     (d/datoms db :eav v)))
        facts (mapcat identity (tree-seq seq children (d/datoms db :eav root)))
        links (for [{:keys [a v]} facts :when (resources/reference-attributes a)]
                (first (d/datoms db :eav v :db/ident)))]
    (schema/read-tree layout (concat facts (distinct links)) root)))

(defn- establish-identities! [conn loaders combined?]
  ;; Only the attribute summary and query names survive a batch. Datalevin
  ;; itself indexes the identities, including those from earlier books.
  (reduce
   (fn [{:keys [queries inference]} load-chapter]
     (let [records (load-chapter)
           names (mapv :resource/query records)
           {:keys [schema tx-data inference]}
           (schema/prepare-identities records resources/options inference)]
       (when-not (and (vector? records) (seq names) (every? symbol? names)
                      (apply distinct? names) (not-any? queries names))
         (throw (ex-info "Expected distinct resource queries" {:queries names})))
       (doseq [[_ _ _ id] tx-data]
         (when (seq (d/datoms (d/db conn) :ave :db/ident id))
           (throw (ex-info "Resource identity already in use" {:ident id}))))
       (when (seq tx-data)
         (d/transact! conn (if combined?
                             (into tx-data (map (fn [[_ e]] [:db/add e :swn/derived true])) tx-data)
                             tx-data)))
       {:schema schema :inference inference :queries (into queries names)}))
   {:queries #{}} loaders))

(defn- write-chapters! [conn loaders combined?]
  (when-not (seq loaders) (throw (ex-info "No resource chapters" {})))
  (let [{:keys [inference schema queries]} (establish-identities! conn loaders combined?)
        changes (schema-changes conn (dissoc schema :db/ident))]
    (when (seq changes) (d/update-schema conn changes))
    (let [{:keys [remaining roots entities]}
          (reduce
           (fn [{:keys [roots entities remaining]} load-chapter]
             (let [records (load-chapter)
                   names (mapv :resource/query records)
                   {:keys [tx-data]} (schema/prepare-content records resources/options inference)
                   ids (into #{} (map second) tx-data)]
               (when-not (and (seq names) (apply distinct? names) (every? remaining names))
                 (throw (ex-info "Chapter queries changed between passes" {:queries names})))
               (when combined?
                 ;; A PDF entity with the same ident must never become a book definition.
                 (doseq [ref (into #{} (comp (mapcat (juxt second last)) (filter vector?)) tx-data)
                         :when (not (:swn/derived (d/entity (d/db conn) ref)))]
                   (throw (ex-info "Reference outside the imported books" {:reference ref}))))
               (let [tx (if combined?
                          (into tx-data (for [e ids :when (number? e)] [:db/add e :swn/derived true]))
                          tx-data)
                     report (d/transact! conn tx)
                     root (get (:tempids report) -1)]
                 (when-not combined?
                   (when-not (= records (read-chapter conn root))
                     (throw (ex-info "Chapter did not round-trip" {:queries names}))))
                 {:roots (conj roots root) :entities (+ entities (count ids))
                  :remaining (reduce disj remaining names)})))
           {:roots [] :entities 0 :remaining queries} loaders)]
      (when (seq remaining)
        (throw (ex-info "Missing queries in content pass" {:missing remaining})))
      {:roots roots :entities entities :resources (count queries)})))

(defn transact-resources!
  "Replace the derived graph in one transaction, extracting one chapter at a time."
  ([conn] (transact-resources! (d/db conn) conn))
  ([source-db target]
   (let [loaders (resources/chapter-loaders source-db)]
     (d/with-transaction [writer target]
       (when-not (:swn/derived (d/schema writer))
         (d/update-schema writer {:swn/derived {:db/valueType :db.type/boolean}}))
       (loop []
         (let [db (d/db writer)
               batch (d/datoms db :ave :swn/derived true nil 512)]
           (when (seq batch)
             (d/transact! writer
               (vec (for [marker batch, fact (d/datoms db :eav (:e marker))]
                      [:db/retract (:e fact) (:a fact) (:v fact)])))
             (recur))))
       (dissoc (write-chapters! writer loaders true) :roots)))))

;; Each edition is built separately. Only the small pointer changes on publish.
(defn- current-snapshot [dir]
  (let [file (io/file dir "current.edn")]
    (when (.isFile file)
      (let [{:keys [generation root] :as snapshot} (edn/read-string (slurp file))]
        (when-not (and (string? generation) (re-matches #"edition-\d+" generation)
                       (case (:format snapshot)
                         1 (pos-int? root)
                         2 (and (seq (:roots snapshot)) (every? pos-int? (:roots snapshot)))
                         false)
                       (.isFile (io/file dir generation "data.mdb")))
          (throw (ex-info "Invalid resource snapshot" {:dir dir})))
        snapshot))))

(defn connect-resources
  "Open the published game resources without reading the PDF or rerunning queries."
  ([] (connect-resources "data/resources"))
  ([dir]
   (if-let [{:keys [generation]} (current-snapshot dir)]
     (d/create-conn (.getCanonicalPath (io/file dir generation)))
     (throw (ex-info "No resource snapshot. Run build-resources! first." {:dir dir})))))

(defn connect-campaign
  "Open a persistent campaign. On first use copy a published edition into a
   new directory. Reopening never refreshes or replaces player data."
  ([dir] (connect-campaign dir "data/resources"))
  ([dir publication]
   (let [target (io/file dir)
         path (.getCanonicalPath target)
         fresh? (not (.exists target))]
     (if fresh?
       (let [source (connect-resources publication)]
         (try
           (Files/createDirectories (.getParent (.toPath (.getCanonicalFile target)))
                                    (make-array java.nio.file.attribute.FileAttribute 0))
           (Files/createDirectory (.toPath target) (make-array java.nio.file.attribute.FileAttribute 0))
           (d/copy (d/db source) path)
           (finally (d/close source))))
       (when-not (.isFile (io/file target "data.mdb"))
         (throw (ex-info "Expected a new path or a campaign database" {:dir dir}))))
     (let [conn (d/create-conn path)]
       (try
         (when fresh?
           (d/update-schema conn {:character/id {:db/valueType :db.type/uuid
                                                  :db/unique :db.unique/identity}}))
         (when-not (get (d/schema conn) :character/id)
           (throw (ex-info "Expected a campaign database" {:dir dir})))
         conn
         (catch Exception e
           (d/close conn)
           (throw e)))))))

(defn publish-chapters!
  "Publish a vector of repeatable zero-argument chapter loaders. One writer
   per directory. Keep the previous edition visible until all joins verify."
  [dir loaders]
  (let [attr (make-array java.nio.file.attribute.FileAttribute 0)
        directory (Files/createDirectories (.toPath (io/file dir)) attr)
        current (current-snapshot dir)
        generation (Files/createTempDirectory directory "edition-" attr)
        discard #(doseq [f (reverse (file-seq (.toFile generation)))] (io/delete-file f true))]
    (try
      (let [conn (d/create-conn (str (.toAbsolutePath generation)))
            {:keys [roots]} (try (write-chapters! conn loaders false)
                                 (finally (d/close conn)))
            same? (when (and (= 2 (:format current)) (= (count roots) (count (:roots current))))
                    (let [prior (connect-resources dir)]
                      (try
                        (let [fresh (d/create-conn (str (.toAbsolutePath generation)))]
                          (try
                            (every? (fn [[a b]] (= (read-chapter prior a) (read-chapter fresh b)))
                                    (map vector (:roots current) roots))
                            (finally (d/close fresh))))
                        (finally (d/close prior)))))]
        (if same?
          (do (discard) current)
          (let [entry {:format 2 :generation (str (.getFileName generation))
                       :roots roots}
                tmp (Files/createTempFile directory "current-" ".edn" attr)]
            (spit (.toFile tmp) (pr-str entry))
            (Files/move tmp (.resolve directory "current.edn")
                        (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE
                                                       StandardCopyOption/REPLACE_EXISTING]))
            entry)))
      (catch Exception e (discard) (throw e)))))

(defn publish-resources!
  "Publish an already materialized resource vector as a single batch."
  [dir records]
  (publish-chapters! dir [(constantly records)]))

(defn build-resources!
  "Read each chapter twice from a stable PDF snapshot."
  ([db] (build-resources! db "data/resources"))
  ([db dir] (publish-chapters! dir (resources/chapter-loaders db))))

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

  (let [campaign (connect-campaign "campaigns/example")]
    (d/close campaign))

  (publish-chapters! "data/example-edition" (resources/chapter-loaders db))

  (publish-resources! "data/resources" (resources/extract db))

  (build-resources! db)

  (d/close conn))
