;; Run from the project root:
;;   clj -J-Xmx2g -M dev/audit_pdf.clj [report.edn]
;; Reads the default rulebook; never changes the database. Default report is
;; under gitignored data/. Inferred tables are candidates, not semantic truth.
(require '[clojure.java.io :as io]
         '[com.shc.stars-without-numbers.pdf :as pdf]
         '[com.shc.stars-without-numbers.pdf.layout :as layout])

(defn audit-page [doc idx]
  (try
    (let [page (layout/->layout (.getPage doc idx) doc)]
      {:page idx :glyphs (count (:glyphs page))
       :paths (count (get-in page [:graphics :paths]))
       :images (count (get-in page [:graphics :images]))
       :rotation (:rotation page)
       :tables (mapv (fn [t]
                       (select-keys t [:method :bounds :header-status :trailing-row-status
                                       :header :rows :evidence]))
                     (:tables page))})
    (catch Exception e {:page idx :error (ex-message e) :class (str (class e))})))

(with-open [doc (pdf/load-pdf)]
  (let [pages (mapv #(audit-page doc %) (range (.getNumberOfPages doc)))
        summary {:pages (count pages)
                 :errors (vec (filter :error pages))
                 :glyphs (reduce + (keep :glyphs pages))
                 :paths (reduce + (keep :paths pages))
                 :images (reduce + (keep :images pages))
                 :table-candidates (reduce + (map #(count (:tables %)) pages))
                 :pages-with-candidates (count (filter #(seq (:tables %)) pages))}
        target (or (first *command-line-args*) "data/pdf-layout-audit.edn")]
    (io/make-parents target)
    (spit target (pr-str {:source (pdf/document-info doc (pdf/book-source))
                         :summary summary :pages pages}))
    (prn summary)
    (println "Report:" target)
    (when (seq (:errors summary)) (System/exit 1))))
