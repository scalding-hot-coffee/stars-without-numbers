(ns com.shc.stars-without-numbers.db
  (:require [clojure.java.io :as io]
            [com.shc.edn-schema.core :as schema]
            [com.shc.pdf-extraction.pdf.edn :as pdf]
            [datalevin.core :as d]))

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
