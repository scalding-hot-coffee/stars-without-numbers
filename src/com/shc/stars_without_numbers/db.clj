(ns com.shc.stars-without-numbers.db
  "Load layer: wire pdf-extraction and edn-schema. This ns owns the Datalevin connection."
  (:require [clojure.java.io :as io]
            [com.shc.pdf-extraction.pdf :as pdf]
            [com.shc.pdf-extraction.pdf.cos :as cos]
            [com.shc.edn-schema.core :as schema]
            [datalevin.core :as d]))

(def project-root
  (delay (-> (io/resource "shared/StarsWithoutNumberRevised-FreeEdition-122917.pdf")
            io/as-file
            .getParentFile
            .getParentFile
            .getParentFile)))

(def db-path
  (str (io/file @project-root "data" "swn-cos")))

(def identity-keys [:cos.object/number])

(defn open-conn
  ([] (open-conn db-path))
  ([path] (d/create-conn path)))

(defn close [conn] (d/close conn))

(defn loaded? [conn]
  (pos? (count (d/q '[:find [?e ...]
                      :where [?e :cos.object/number _]]
                    (d/db conn)))))

(defn load-book!
  ([] (load-book! db-path))
  ([path]
   (with-open [doc (pdf/load-pdf)]
     (let [walker-output (cos/walk (.. doc getDocumentCatalog getCOSObject))
           {:keys [schema entities]} (schema/prepare walker-output identity-keys)
           conn (open-conn path)]
       (d/transact! conn entities)
       conn))))

(defn ensure-loaded!
  ([] (ensure-loaded! db-path))
  ([path]
   (let [conn (open-conn path)]
     (if (loaded? conn)
       conn
       (do (close conn) (load-book! path))))))
