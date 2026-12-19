;; Whole-book rebuild using the production entry point, not a second parser.
;; Run: clj -J-Xmx8g -M dev/rebuild_db.clj
;; Resume an interrupted, same-source build by appending --resume.
;; The schema-versioned target leaves older/open caches at their old paths.
(require '[clojure.java.io :as io]
         '[clojure.edn :as edn]
         '[com.shc.stars-without-numbers.pdf :as pdf]
         '[com.shc.stars-without-numbers.pdf.graph :as graph]
         '[com.shc.stars-without-numbers.db :as book]
         '[datalevin.core :as d])

(let [resume? (= ["--resume"] (vec *command-line-args*))
      manifest "data/rebuild-v3.edn"
      previous (when (and resume? (.exists (io/file manifest)))
                 (edn/read-string (slurp manifest)))
      started (or (:started previous) (System/currentTimeMillis))
      old-path (.getPath (io/file @book/project-root "data" "swn"))
      backup (str "data/backups/pre-v3-" started)
      progress (atom (merge (select-keys previous [:backup])
                            {:status :building :target book/db-path :version graph/version
                             :started started :resumed resume? :completed #{}}))]
  (io/make-parents manifest)
  (spit manifest (pr-str @progress))
  (try
    (when (and (not resume?) (.exists (io/file old-path "data.mdb")))
      (println "Backing up previous cache to" backup) (flush)
      (let [old (d/create-conn old-path)]
        (try
          (io/make-parents (io/file backup "data.mdb"))
          (d/copy (d/db old) backup)
          (swap! progress assoc :backup backup)
          (finally (d/close old)))))
    (let [conn (book/open-conn)]
      (try
        (when resume?
          (swap! progress assoc :completed
                 (set (d/q '[:find [?n ...] :in $ ?version
                              :where [?p :page/extraction-complete true]
                              [?p :page/extraction-version ?version] [?p :page/number ?n]]
                            (d/db conn) graph/version))))
        (d/listen! conn ::progress
                   (fn [report]
                     (doseq [datom (:tx-data report)
                             :when (and (= :page/extraction-complete (nth datom 1))
                                        (true? (nth datom 2)) (true? (nth datom 4)))]
                       (let [idx (:page/number (d/entity (:db-after report) (nth datom 0)))]
                         (swap! progress update :completed conj idx)
                         (spit manifest (pr-str @progress))
                         (println (format "%d/%d: PDF page %d complete (%.1fs elapsed)"
                                          (count (:completed @progress)) (:expected @progress) idx
                                          (/ (- (System/currentTimeMillis) started) 1000.0)))
                         (flush)))))
        (with-open [doc (pdf/load-pdf)]
          (swap! progress assoc :expected (.getNumberOfPages doc)
                 :source (pdf/document-info doc (pdf/book-source)))
          (println "Loading the whole book into" book/db-path) (flush)
          (book/load-book! conn doc (pdf/book-source) {:resume? resume?}))
        (let [db (d/db conn)
              counts {:pages (d/q '[:find (count ?p) . :where [?p :page/number _]] db)
                      :complete (d/q '[:find (count ?p) . :where [?p :page/extraction-complete true]] db)
                      :tables (d/q '[:find (count ?t) . :where [?t :table/key _]] db)
                      :layouts (d/q '[:find (count ?l) . :where [?l :layout/key _]] db)
                      :glyphs (d/q '[:find (count ?g) . :where [?g :glyph/key _]] db)}]
          (when-not (and (book/loaded? conn)
                         (= (:expected @progress) (:pages counts) (:complete counts)))
            (throw (ex-info "Whole-book verification failed" counts)))
          (swap! progress assoc :status :complete :verified counts :finished (System/currentTimeMillis))
          (spit manifest (pr-str @progress))
          (prn :verified counts)
          (println "Rebuild complete. Manifest:" manifest) (flush))
        (finally (d/unlisten! conn ::progress) (book/close conn))))
    (catch Throwable e
      (swap! progress assoc :status :failed :error (ex-message e))
      (spit manifest (pr-str @progress))
      (throw e))))
