;; Run from the project root: clj -J-Xmx8g -M dev/verify_db.clj
;; Stream indexes for whole-graph invariants without a broad low-selectivity join.
;; Requires a complete cache: PDF extraction is explicitly disabled.
(require '[datalevin.core :as d]
         '[com.shc.stars-without-numbers.db :as book]
         '[com.shc.stars-without-numbers.pdf :as pdf]
         '[com.shc.stars-without-numbers.pdf.graph :as graph]
         '[com.shc.stars-without-numbers.chapters :as chapters])
(let [conn (with-redefs [pdf/load-pdf (fn [& _] (throw (ex-info "Cache unexpectedly rebuilt" {})))]
             (book/ensure-loaded!))]
  (try
    (let [db (d/db conn)
          layouts (into #{} (map #(nth % 0)) (d/datoms db :ave :layout/key))
          _ (println :indexed-layouts (count layouts))
          mixed (reduce +
                        (for [a (conj (vec (remove #{:layout/key} graph/write-order)) :page/number)]
                          (reduce (fn [n datom] (if (contains? layouts (nth datom 0)) (inc n) n))
                                  0 (d/datoms db :ave a))))
          misplaced (reduce +
                            (for [a [:layout/x :layout/y :layout/width :layout/height]]
                              (reduce (fn [n datom] (if (contains? layouts (nth datom 0)) n (inc n)))
                                      0 (d/datoms db :ave a))))
          _ (println :mixed mixed :misplaced misplaced)
          dangling (reduce +
                           (for [a [:page/media-box :page/crop-box :table/layout :column/layout
                                    :cell/layout :glyph/layout :graphic/layout]]
                             (reduce (fn [n datom] (if (contains? layouts (nth datom 2)) n (inc n)))
                                     0 (d/datoms db :ave a))))
          stats (book/stats db 261)
          effects (chapters/attribute-effects-table db)
          modifiers (chapters/attribute-modifier-table db)
          table (first (chapters/page-tables db 9))
          result {:cache book/db-path :ready (book/loaded? conn)
                  :pages (:pages stats) :complete (:with-layout stats)
                  :chapters (:chapters stats) :sections (:sections stats)
                  :section-count-sum (reduce + (map :sections (:chapters* stats)))
                  :missing (:missing-pages stats) :mixed-geometry mixed :misplaced-geometry misplaced
                  :dangling-layouts dangling :layout-count (count layouts)
                  :effect-rows (count effects) :modifier-rows (count modifiers)
                  :table-keys (set (keys (into {} table)))
                  :layout-keys (set (keys (into {} (:table/layout table))))}]
      (assert (= 0 mixed misplaced dangling))
      (assert (= 261 (:pages stats) (:with-layout stats)))
      (assert (= 15 (:chapters stats)))
      (assert (= 176 (:sections stats) (:section-count-sum result)))
      (assert (= 6 (count effects)))
      (assert (= (set (map (fn [s m] {:attributes/attribute-score s :attributes/modifier m})
                           (range 3 19) [-2 -1 -1 -1 -1 0 0 0 0 0 0 1 1 1 1 2])) (set modifiers)))
      (assert (= "9/table/0" (:table/key table)))
      (assert (= 210.0 (:layout/width (:table/layout table))))
      (spit "data/schema-v3-verification.edn" (pr-str result))
      (prn result))
    (finally (book/close conn))))
