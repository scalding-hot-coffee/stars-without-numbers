(ns com.shc.stars-without-numbers.chapters-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters :as chapters]
            [com.shc.stars-without-numbers.db :as book]
            [datalevin.core :as d])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest normalized-labels
  (doseq [[label expected] [["Attribute Score" "attribute-score"]
                           ["Affects...." "affects"]
                           ["  Atk. Bon. " "atk-bon"]
                           ["Cost/day" "cost-day"]
                           ["Élan Vital" "élan-vital"]
                           ["Repeated---Separators" "repeated-separators"]
                           ["  Attribute\tScore\n" "attribute-score"]]]
    (is (= expected (chapters/normalize-label label))))
  (is (= :attributes/affects
         (keyword (chapters/normalize-label "Attributes")
                  (chapters/normalize-label "Affects...."))))
  (is (= 'attribute-score (symbol (chapters/normalize-label "Attribute Score")))))

(deftest inclusive-attribute-score-ranges
  (doseq [[text expected] [["3" [3]]
                           ["18" [18]]
                           [" 3 " [3]]
                           ["4-7" [4 5 6 7]]
                           ["4–7" [4 5 6 7]]
                           ["8—13" [8 9 10 11 12 13]]
                           ["14 — 17" [14 15 16 17]]
                           ["3-3" [3]]]]
    (testing (str text)
      (let [result (chapters/attribute-score-range text)]
        (is (vector? result))
        (is (= expected result)))))
  (doseq [text [nil "" "three" "7-4" "3-5-7" "99999999999999999999999"]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid attribute score range"
                          (chapters/attribute-score-range text)))))

(defn- seed-table! [conn key headers rows]
  (d/transact! conn [{:table/key key :table/page [:page/number 9]}])
  (d/transact! conn
               (mapv (fn [i]
                       {:column/key (str key "/column/" i)
                        :column/table [:table/key key] :column/order i})
                     (range (count headers))))
  (let [all-rows (into [headers] rows)]
    (d/transact! conn
                 (mapv (fn [i]
                         {:row/key (str key "/row/" i)
                          :row/table [:table/key key] :row/order i
                          :row/role (if (zero? i) :header :body)})
                       (range (count all-rows))))
    (d/transact! conn
                 (vec (for [[ri row] (map-indexed vector all-rows)
                            [ci text] (map-indexed vector row)]
                        {:cell/key (str key "/row/" ri "/cell/" ci)
                         :cell/row [:row/key (str key "/row/" ri)]
                         :cell/column [:column/key (str key "/column/" ci)]
                         :cell/order ci :cell/source-column ci :cell/text text})))))

(deftest namespaced-attribute-table-rows
  ;; Self-contained graph fixture: no rulebook or existing database required.
  (let [dir (.toFile (Files/createTempDirectory "swn-attribute-query" (make-array FileAttribute 0)))
        conn (book/open-conn (.getPath dir))]
    (try
      (d/transact! conn [{:chapter/title "Character Creation"}])
      (d/transact! conn [{:section/key "Character Creation/Attributes"
                         :section/title "Attributes" :section/start-page 9
                         :section/chapter [:chapter/title "Character Creation"]}
                        {:page/number 9}])
      (seed-table! conn "9/table/0" ["Attribute" "Affects...."]
                   [["Strength" "Physical prowess"] ["Dexterity" "Speed"]])
      (seed-table! conn "9/table/1" ["Attribute Score" "Modifier"]
                   [["3" "-2"] ["4—7" "-1"] ["8—13" "+0"]
                    ["14—17" "+1"] ["18" "+2"]])
      (let [db (d/db conn)
            effects (chapters/attribute-effects-table db)
            modifiers (chapters/attribute-modifier-table db)]
        (is (= {:character-creation "Character Creation"} (chapters/titles db)))
        (is (vector? effects))
        (is (vector? modifiers))
        (is (= #{{:attributes/attribute "Strength" :attributes/affects "Physical prowess"}
                 {:attributes/attribute "Dexterity" :attributes/affects "Speed"}}
               (set effects)))
        (is (= (set (map (fn [score modifier]
                          {:attributes/attribute-score score :attributes/modifier modifier})
                        (range 3 19) [-2 -1 -1 -1 -1 0 0 0 0 0 0 1 1 1 1 2]))
               (set modifiers)))
        (is (= 16 (count modifiers)))
        (is (every? integer? (map :attributes/modifier modifiers)))
        (is (every? #(= "attributes" (namespace %))
                    (mapcat keys (concat effects modifiers)))))
      (finally
        (book/close conn)
        (doseq [f (reverse (file-seq dir))] (io/delete-file f true))))))
