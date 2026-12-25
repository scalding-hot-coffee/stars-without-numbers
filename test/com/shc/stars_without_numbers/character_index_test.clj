(ns com.shc.stars-without-numbers.character-index-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.character-creation :as c]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest quick-character-and-placements
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            rows (:sections/items (c/character-creation-rules snapshot))
            items (fn [q] (:collection/items (q snapshot)))
            foci (items c/foci)]
        (testing "Each score joins to the corresponding attribute and printed modifier"
          (is (= 48 (count
                     (d/q '[:find ?roll ?id
                            :in [?row ...] [?attribute ...] [?pair ...]
                            :where
                            [(get ?row :table/roll) ?roll]
                            [(get ?row :row/scores) [?entry ...]]
                            [(get ?entry :score/attribute) ?id]
                            [(get ?attribute :db/ident) ?id]
                            [(get ?entry :attributes/attribute-score) ?score]
                            [(get ?pair :attributes/attribute-score) ?score]
                            [(get ?entry :attributes/modifier) ?modifier]
                            [(get ?pair :attributes/modifier) ?modifier]]
                          (:table/rows (c/class-and-style-table snapshot))
                          (:table/rows (c/attribute-effects-table snapshot))
                          (:table/rows (c/attribute-modifier-table snapshot)))))))
        (testing "The character index covers all pages and follows printed background order"
          (is (= (set (range 3 28)) (set (map :section/page rows))))
          (doseq [[edge profiles] [[:section/focus foci]
                                   [:section/background (items c/backgrounds)]
                                   [:section/class (concat (items c/classes) (items c/partial-classes))]]]
            (is (= (set (map :db/ident profiles)) (set (keep edge rows)))))
          (is (= [:background/merchant :background/noble :background/official :background/peasant]
                 (map :section/background (sort-by :section/index (filter #(= 12 (:section/page %)) rows))))))
        (testing "Wanderer preserves the opposed skill check across the soft wrap"
          (let [profile (first (filter #(= :focus/wanderer (:db/ident %)) foci))
                grant (first (filter :travel/wanted-check-skill (items c/focus-benefits)))]
            (doseq [text [(get-in profile [:focus/levels 2]) (:ability/description grant)]]
              (is (str/includes? text "Int/Administer versus Wis/Notice")))
            (is (= [:attribute/intelligence :skill/administer :attribute/wisdom :skill/notice]
                   ((juxt :travel/wanted-check-attribute :travel/wanted-check-skill
                          :travel/opposing-attribute :travel/opposing-skill) grant))))))
      (finally (d/close conn)))))
