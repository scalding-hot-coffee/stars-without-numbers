(ns com.shc.stars-without-numbers.gm-test
  (:require [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.game-master-resources :as gm]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest game-master-resources
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            index (:sections/items (gm/game-master-resources-rules snapshot))
            tables (concat (:table/tables (gm/name-generators snapshot))
                           (:table/tables (gm/one-roll-tables snapshot)))
            rows (mapcat :table/rows tables)]
        (testing "The Skill Checks continuation belongs to the same heading on both pages"
          (is (= #{232 233} (set (keep #(when (= "Skill Checks" (:section/title %)) (:section/page %)) index)))))
        (testing "Only the primary discipline rounds up in the printed conversion"
          (let [examples (:conversion/examples (gm/psionic-conversion-rules snapshot))]
            (is (= #{[:skill/telepathy 9 true 5] [:skill/metapsionics 7 false 3] [:skill/biopsionics 2 false 1]}
                   (set (map (juxt :conversion/skill :conversion/old-rating :conversion/primary? :skill/level)
                             examples))))))
        (testing "All 44 tables have one placement and own their shared labels"
          (is (= 44 (count (keep :section/table index)) (count (set (map :db/ident tables)))))
          (is (= (set (map :db/ident tables)) (set (keep :section/table index))))
          (is (= 8 (count (keep :section/rule index))))
          (is (= 2240 (count rows)))
          (is (not-any? (some-fn :table/name :name/language :table/group :table/die) rows))
          (is (= 4 (count (filter #(and (>= (:section/page %) 244)
                                        (= 2 (count (:section/paragraphs %)))) index))))
          (is (= ["Adan" "Magrit" "Yaman"]
                 (mapv (into {} (map (juxt :table/roll :name/place))
                             (:table/rows (first (filter #(= :swn.table/arabic-place (:db/ident %)) tables))))
                       [1 51 100]))))
        (testing "One-Roll mechanics and revised edition conversions"
          (is (= ["1d4" "1d4"] (keep :reroll/dice rows)))
          (is (= #{["1d4" 100] ["1d6" 10]}
                 (set (map (juxt :distance/dice :distance/meters-per-point) (filter :distance/dice rows)))))
          (is (= :skill/shoot (:conversion/skill (gm/character-conversion-rules snapshot))))
          (is (= :skill/trade (:conversion/skill (gm/sourcebook-conversion-rules snapshot))))
          (is (= #{[:size/small 1 15] [:size/medium 2 13] [:size/large 2 15]}
                 (set (map (juxt :weapon/size :shock/damage :shock/maximum-ac)
                           (:conversion/melee-shock (gm/equipment-conversion-rules snapshot))))))))
      (finally (d/close conn)))))
