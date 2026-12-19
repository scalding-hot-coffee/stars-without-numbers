(ns com.shc.stars-without-numbers.pdf.layout-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.pdf :as pdf]
            [com.shc.stars-without-numbers.pdf.layout :as layout]
            [com.shc.stars-without-numbers.pdf.graph :as graph]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [org.apache.pdfbox.pdmodel PDDocument PDPage PDPageContentStream]
           [org.apache.pdfbox.pdmodel.font PDType1Font]))

(defn- text! [stream x y text bold?]
  (.beginText stream)
  (.setFont stream (if bold? PDType1Font/HELVETICA_BOLD PDType1Font/HELVETICA) 10)
  (.newLineAtOffset stream (float x) (float (- 792 y)))
  (.showText stream text)
  (.endText stream))

(defn- table! [stream top headers rows]
  ;; One compound fill for all shaded cells, like the actual rulebook.
  (.setNonStrokingColor stream (float 0.8))
  (doseq [i (range 0 (count rows) 2) x [300 400]]
    (.addRect stream (float x) (float (- 792 top (* i 20) 20)) 100.0 20.0))
  (.fill stream)
  (.setNonStrokingColor stream (float 0))
  (doseq [[i s] (map-indexed vector headers)]
    (text! stream (+ 305 (* 100 i)) (- top 6) s true))
  (doseq [[i row] (map-indexed vector rows)
          [j s] (map-indexed vector row)]
    (text! stream (+ 305 (* 100 j)) (+ top (* i 20) 12) s false)))

(defn- fixture []
  (let [doc (PDDocument.) page (PDPage.)]
    (.addPage doc page)
    (with-open [out (PDPageContentStream. doc page)]
      (text! out 40 110 "Prose beside the tables must not become a cell." false)
      (table! out 100 ["Name" "Description"]
              [["A" "First"] ["B" "Second"] ["C" "Third"]
               ["D" "Fourth"] ["E" "Fifth"] ["F" "Sixth"]])
      (table! out 320 ["Score" "Modifier"]
              [["3" "-2"] ["4-7" "-1"] ["8-13" "+0"]
               ["14-17" "+1"] ["18" "+2"]]))
    doc))

(defn- values [table] (mapv #(mapv :text %) (:rows table)))
(defn- headers [table] (mapv :text (:header table)))

(deftest recursive-protocols-preserve-their-contracts
  (with-open [doc (fixture)]
    (.addPage doc (PDPage.))
    (let [tree (layout/->layout doc doc)
          page (.getPage doc 0)]
      (is (= 2 (:page-count tree)))
      (is (= [0 1] (mapv :page-index (:pages tree))))
      (is (= 2 (count (:tables (first (:pages tree))))))
      (is (nil? (layout/->layout nil doc)))
      ;; The page protocol owns the full extraction; the outline branch
      ;; retains its original tree shape.
      (let [data (pdf/->data page doc)]
        (is (= 0 (:page-index data)))
        (is (string? (:text data)))
        (is (.contains (:text data) "Prose beside the tables"))
        (is (= (layout/->layout page doc) (:layout data)))
        (is (= #{:page-index :text :layout} (set (keys data))))
        (is (not (contains? data :basic-tables)))
        (is (not (contains? data :spreadsheet-tables))))
      (is (nil? (pdf/->data doc doc))))))

(deftest recursive-graph-protocol-emits-flat-entities
  (with-open [doc (fixture)]
    (let [evidence (layout/->layout (.getPage doc 0) doc)
          tx (graph/->tx (graph/->Page evidence) nil)
          by-kind (group-by :layout/kind tx)]
      (is (= 2 (count (:table by-kind))))
      (is (= 13 (count (:row by-kind))))
      (is (= 26 (count (:cell by-kind))))
      (is (= 4 (count (:column by-kind))))
      (is (= (count (:glyphs evidence)) (count (:glyph by-kind))))
      (is (every? #(not (contains? % :page/layout)) tx))
      (is (not (contains? db/schema :page/layout)))
      (is (= :db.type/ref (get-in db/schema [:cell/row :db/valueType])))
      (is (= :db.type/string (get-in db/schema [:cell/text :db/valueType]))))))

(deftest separate-tables-with-headers-and-unshaded-rows
  (with-open [doc (fixture)]
    (let [layout (layout/->layout (.getPage doc 0) doc)
          [names modifiers :as tables] (:tables layout)]
      (is (= 2 (count tables)))
      (is (= ["Name" "Description"] (headers names)))
      (is (= ["Score" "Modifier"] (headers modifiers)))
      (is (= [["A" "First"] ["B" "Second"] ["C" "Third"]
              ["D" "Fourth"] ["E" "Fifth"] ["F" "Sixth"]]
             (values names)))
      (is (= [["3" "-2"] ["4-7" "-1"] ["8-13" "+0"]
              ["14-17" "+1"] ["18" "+2"]]
             (values modifiers)))
      (is (every? #(= :inferred-preceding-line (:header-status %)) tables))
      (is (every? seq (map :glyph-ids (mapcat identity (:rows names)))))
      (is (seq (:glyphs layout)))
      (is (seq (get-in layout [:graphics :paths])))
      (is (every? #(and (:font %) (:font-size %) (= 6 (count (:matrix %))))
                  (:glyphs layout))))))

(deftest rotated-evidence-is-not-mislabelled-as-a-table
  (with-open [doc (fixture)]
    (.setRotation (.getPage doc 0) 90)
    (let [layout (layout/->layout (.getPage doc 0) doc)]
      (is (= 90 (:rotation layout)))
      (is (seq (:glyphs layout)))
      (is (empty? (:tables layout))))))

(defn- with-cache [f]
  (let [dir (.toFile (Files/createTempDirectory "swn-graph-test" (make-array FileAttribute 0)))
        source (io/file dir "fixture.pdf")]
    (try
      (with-open [doc (fixture)]
        (.save doc source)
        (let [conn (d/create-conn (.getPath (io/file dir "db"))
                                  (merge db/schema
                                         {:page/layout {:db/valueType :db.type/idoc}
                                          :page/basic-tables {:db/valueType :db.type/idoc}
                                          :page/spreadsheet-tables {:db/valueType :db.type/idoc}}))]
          (try
            (d/transact! conn [{:page/number 0 :page/text "existing raw text"
                               :page/layout {:old true}
                               :page/basic-tables [[["old basic"]]]
                               :page/spreadsheet-tables [[["old spreadsheet"]]]}])
            (f conn doc source)
            (finally (db/close conn)))))
      (finally (doseq [file (reverse (file-seq dir))] (io/delete-file file true))))))

(defn- header-query [db]
  (sort (d/q '[:find ?table-order ?column-order ?text
               :where
               [?p :page/number 0] [?p :page/layout-complete true]
               [?table :table/page ?p] [?table :table/order ?table-order]
               [?row :row/table ?table] [?row :row/role :header]
               [?cell :cell/row ?row] [?cell :cell/column ?column]
               [?column :column/order ?column-order] [?cell :cell/text ?text]] db)))

(defn- node-keys [db]
  (set (d/q '[:find [?key ...] :in $ %
              :where [?page :page/number 0] (page-node ?e ?page)
              [?e :layout/key ?key]] db graph/page-node-rules)))

(deftest relational-layout-roundtrip-and-provenance
  (with-cache
    (fn [conn doc source]
      (is (= {:pages 1} (db/load-layout! conn doc source [0])))
      (let [keys-before (node-keys (d/db conn))]
        (is (= {:pages 1} (db/load-layout! conn doc source [0])))
        (is (= keys-before (node-keys (d/db conn)))))
      (let [db (d/db conn) page (d/entity db [:page/number 0])
            info (:document/info (:page/document page))]
        (is (= "existing raw text" (:page/text page)))
        (is (= 2 (:page/layout-version page)))
        (is (true? (:page/layout-complete page)))
        (doseq [a [:page/layout :page/basic-tables :page/spreadsheet-tables]]
          (is (nil? (get page a)) (str a)))
        (is (= [[0 0 "Name"] [0 1 "Description"] [1 0 "Score"] [1 1 "Modifier"]]
               (vec (header-query db))))
        (is (= 64 (count (:sha256 info))))
        (is (= (.length source) (:byte-count info)))
        (is (= 1 (count (d/q '[:find [?e ...] :where [?e :document/sha256 _]] db))))
        (testing "cell -> glyph -> font is an actual ref traversal"
          (is (pos? (count (d/q '[:find ?cell ?text ?font
                                  :where [?cell :cell/glyphs ?glyph]
                                  [?glyph :glyph/text ?text] [?glyph :glyph/font ?f]
                                  [?f :font/name ?font]] db)))))
        (testing "cells and parents navigate as entities"
          (let [cell (d/entity db [:layout/key "0/table/0/row/0/cell/0"])]
            (is (= "Name" (:cell/text cell)))
            (is (= :header (:row/role (:cell/row cell))))
            (is (= 0 (:table/order (:row/table (:cell/row cell)))))
            (is (= 0 (:page/number (:table/page (:row/table (:cell/row cell)))))))))
      (let [data (pdf/->data (.getPage doc 0) doc)]
        (db/load-chapter! conn doc {:title "Fixture" :order 0 :synthetic false
                                   :start-page 0 :end-page 1 :outline []})
        (is (= (:text data) (:page/text (d/entity (d/db conn) [:page/number 0]))))
        (is (= 4 (count (header-query (d/db conn)))))))))

(deftest graph-replacement-removes-obsolete-nodes-and-refs
  (with-cache
    (fn [conn doc source]
      (let [evidence (layout/->layout (.getPage doc 0) doc)
            changed (assoc evidence :tables
                           [(-> (first (:tables evidence))
                                (assoc :header nil :header-status :not-found)
                                (update :rows #(subvec % 0 2))
                                (assoc-in [:rows 0 0 :glyph-ids] [])
                                (update :evidence dissoc :path-id))])]
        (db/load-layout! conn doc source [0])
        (with-redefs [layout/->layout (fn [& _] changed)]
          (db/load-layout! conn doc source [0]))
        (let [db (d/db conn)]
          (is (empty? (header-query db)))
          (is (nil? (d/entity db [:layout/key "0/table/1"])))
          (is (nil? (d/entity db [:layout/key "0/table/0/row/0"])))
          (is (nil? (d/entity db [:layout/key "0/table/0/row/6"])))
          (is (empty? (:cell/glyphs (d/entity db [:layout/key "0/table/0/row/1/cell/0"]))))
          (is (nil? (:table/path (d/entity db [:layout/key "0/table/0"])))))))))

(deftest failed-graph-write-is-marked-incomplete-and-can-be-retried
  (with-cache
    (fn [conn doc source]
      (let [transact! d/transact! calls (atom 0)]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Injected failure"
              (with-redefs [d/transact! (fn [& args]
                                         (if (= 3 (swap! calls inc))
                                           (throw (ex-info "Injected failure" {}))
                                           (apply transact! args)))]
                (db/load-layout! conn doc source [0]))))
        (let [page (d/entity (d/db conn) [:page/number 0])]
          (is (false? (:page/layout-complete page)))
          (is (= {:old true} (:page/layout page))))
        (db/load-layout! conn doc source [0])
        (is (= 4 (count (header-query (d/db conn)))))
        (is (true? (:page/layout-complete (d/entity (d/db conn) [:page/number 0]))))))))

(deftest unshaded-tables-are-not-guessed-from-prose
  (with-open [doc (PDDocument.)]
    (let [page (PDPage.)]
      (.addPage doc page)
      (with-open [out (PDPageContentStream. doc page)]
        (text! out 40 100 "A paragraph is not a detected table." false))
      (let [layout (layout/->layout (.getPage doc 0) doc)]
        (is (seq (:glyphs layout)))
        (is (empty? (:tables layout)))))))

(deftest actual-attributes-page-regression
  ;; Optional local integration fixture: the rulebook is not distributed in git.
  (when-let [source (pdf/book-source)]
    (with-open [doc (pdf/load-pdf source)]
      (let [[attributes modifiers :as tables] (:tables (layout/->layout (.getPage doc 9) doc))]
        (is (= 2 (count tables)))
        (is (= ["Attribute" "Affects...."] (headers attributes)))
        (is (= ["Attribute Score" "Modifier"] (headers modifiers)))
        (is (= ["Strength" "Dexterity" "Constitution" "Intelligence" "Wisdom" "Charisma"]
               (mapv first (values attributes))))
        (is (= "Physical prowess, melee combat, carrying gear, brute force"
               (get-in (values attributes) [0 1])))
        (is (= [["3" "-2"] ["4—7" "-1"] ["8—13" "+0"]
                ["14—17" "+1"] ["18" "+2"]]
               (values modifiers)))))))

(deftest actual-other-table-styles-regression
  (when-let [source (pdf/book-source)]
    (with-open [doc (pdf/load-pdf source)]
      (testing "the ranged-weapons footnote is not a 26th weapon"
        (let [table (first (:tables (layout/->layout (.getPage doc 70) doc)))]
          (is (= 25 (count (:rows table))))
          (is (= :rejected-cross-column-flow (:trailing-row-status table)))
          (is (= "Primitive Bow" (get-in (values table) [0 0])))
          (is (= "Distortion Cannon" (first (last (values table)))))))
      (testing "each one-roll page yields six independent, headed tables"
        (doseq [idx [247 248 249 250]]
          (let [tables (:tables (layout/->layout (.getPage doc idx) doc))]
            (is (= 6 (count tables)) (str "PDF page " idx))
            (is (= #{4 6 8 10 12 20} (set (map #(count (:rows %)) tables))))))))))
