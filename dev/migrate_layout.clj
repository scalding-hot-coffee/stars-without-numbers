;; Run from the project root:
;;   clj -J-Xmx2g -M dev/migrate_layout.clj --all
;; Or supply zero-based PDF page indices. Makes a consistent database backup,
;; reports progress per page, and verifies completion before reporting success.
(require '[clojure.java.io :as io]
         '[com.shc.stars-without-numbers.pdf :as pdf]
         '[com.shc.stars-without-numbers.db :as db]
         '[datalevin.core :as d])

(let [args *command-line-args*]
  (when-not (seq args)
    (throw (ex-info "Supply --all or explicit PDF page indices" {})))
  (let [conn (db/open-conn)
        started (System/currentTimeMillis)
        manifest "data/layout-migration.edn"
        progress (atom {:status :running :started started :completed []})]
    (try
      (with-open [doc (pdf/load-pdf)]
        (let [indices (if (= ["--all"] (vec args))
                        (vec (range (.getNumberOfPages doc)))
                        (mapv parse-long args))
              backup (str "data/backups/pre-layout-" started)]
          (when-not (every? #(and (integer? %) (<= 0 %) (< % (.getNumberOfPages doc))) indices)
            (throw (ex-info "Invalid PDF page indices" {:indices indices})))
          (io/make-parents (io/file backup "data.mdb"))
          (println "Backing up database to" backup) (flush)
          (d/copy (d/db conn) backup)
          (swap! progress assoc :backup backup :expected (count indices)
                 :source (pdf/document-info doc (pdf/book-source)))
          (io/make-parents manifest)
          (spit manifest (pr-str @progress))
          (doseq [[i idx] (map-indexed vector indices)]
            (swap! progress assoc :current-page idx)
            (db/load-layout! conn doc [idx])
            (swap! progress update :completed conj idx)
            (spit manifest (pr-str @progress))
            (println (format "%d/%d: PDF page %d complete (%.1fs elapsed)"
                             (inc i) (count indices) idx
                             (/ (- (System/currentTimeMillis) started) 1000.0)))
            (flush))
          (let [dbv (d/db conn)
                incomplete (filterv #(not (true? (:page/extraction-complete
                                                   (d/entity dbv [:page/number %])))) indices)
                legacy (filterv (fn [idx]
                                  (let [p (d/entity dbv [:page/number idx])]
                                    (some #(some? (get p %))
                                          [:page/layout :page/basic-tables :page/spreadsheet-tables])))
                                indices)
                counts {:pages (count indices)
                        :complete (count (d/q '[:find [?p ...]
                                               :where [?p :page/extraction-complete true]] dbv))
                        :tables (d/q '[:find (count ?t) . :where [?t :table/page _]] dbv)
                        :glyphs (d/q '[:find (count ?g) . :where [?g :glyph/page _]] dbv)}]
            (when (or (seq incomplete) (seq legacy))
              (throw (ex-info "Migration verification failed"
                              {:incomplete incomplete :legacy-fields-on-pages legacy})))
            (swap! progress assoc :status :complete :verified counts
                   :finished (System/currentTimeMillis))
            (spit manifest (pr-str @progress))
            (prn :verified counts)
            (println "Migration complete. Manifest:" manifest)
            (flush))))
      (catch Throwable e
        (swap! progress assoc :status :failed :error (ex-message e))
        (io/make-parents manifest)
        (spit manifest (pr-str @progress))
        (throw e))
      (finally (db/close conn)))))
