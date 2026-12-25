(ns com.shc.stars-without-numbers.adventure-creation-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.adventure-creation :as a]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest adventure-creation
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            sections (:sections/items (a/adventure-creation-rules snapshot))
            rules (mapv #(% snapshot) [a/major-item-rules a/experience-award-rules a/session-award-rules
                                      a/personal-goal-rules a/mission-award-rules a/loot-advancement-rules
                                      a/spending-advancement-rules a/creating-problems-rules
                                      a/creating-people-rules a/creating-places-rules])
            by-id (into {} (map (juxt :db/ident identity)) rules)
            seed-table (a/adventure-seeds snapshot)
            tables (concat [seed-table (a/adventure-rewards snapshot)
                            (a/conflict-table snapshot) (a/hazard-table snapshot)]
                           (mapcat #(:table/tables (% snapshot))
                                   [a/problem-tables a/people-tables a/place-tables]))]
        (testing "The reading order points to all ten rules and all fifteen top-level tables"
          (is (= 10 (count by-id) (count (keep :section/rule sections))))
          (is (= (set (keys by-id)) (set (keep :section/rule sections))))
          (is (= 15 (count tables)))
          (is (= [186 187 188 189 190]
                 (sort (for [s sections :when (= (:db/ident seed-table) (:section/table s))]
                         (:section/page s)))))
          (is (= {186 25 187 21 188 17 189 19 190 18}
                 (frequencies (map :section/page (:table/rows seed-table)))))
          (is (= (set (map :db/ident tables)) (set (keep :section/table sections))))
          (is (not-any? #(re-find #"Reward Type Amount|d20 The Restraint|^1\. An Enemy" %)
                        (concat (mapcat :section/paragraphs sections) (map :rule/description rules))))
          (is (every? #(= #{:table/roll :table/result} (set (keys %)))
                      (mapcat :table/rows (filter #(= "d20" (:table/die %)) tables)))))
        (testing "Session text crosses page 178's credit table and spending reuses loot"
          (is (= [3 #{1 2}]
                 ((juxt :experience/basic-per-member :experience/slower-awards)
                  (by-id :swn.rule/experience-award))))
          (is (str/includes? (:rule/description (by-id :swn.rule/session-award)) "worthy of their skills."))
          (is (= #{[:swn.rule/session-award 3] [:swn.rule/mission-award 3] [:swn.rule/personal-goal 3]}
                 (d/q '[:find ?method ?points
                        :in [?m ...] ?index
                        :where
                        [(get ?m :reward/base-award) ?ref]
                        [(get ?m :db/ident) ?method]
                        [(get ?index ?ref) ?base]
                        [(get ?base :experience/basic-per-member) ?points]]
                      rules by-id)))
          (let [spending (by-id :swn.rule/spending-advancement)
                loot (by-id (:spending/base-rule spending))]
            (is (:spending/excludes-useful-items? spending))
            (is (not (contains? loot :spending/excludes-useful-items?)))
            (is (= [5000 2 1] ((juxt :loot/credits-for-second-level :loot/threshold-multiplier
                                      :loot/max-levels-per-haul) loot)))))
        (testing "Seed prompts use the same categories as world-tag suggestions"
          (let [seeds (into {} (map (juxt :table/roll identity)) (:table/rows seed-table))]
            (is (= 100 (count seeds)))
            (is (= [:world-tag/enemies :world-tag/friends :world-tag/things]
                   (mapv :suggestion/category (:adventure-seed/prompts (seeds 1)))))
            (is (= 187 (:section/page (seeds 46))))
            (is (str/ends-with? (:adventure-seed/description (seeds 46)) "theological rebels."))
            (is (empty? (:adventure-seed/prompts (seeds 71)))))))
      (finally (d/close conn)))))
