(ns com.shc.stars-without-numbers.world-tags-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.adventure-creation :as adventure]
            [com.shc.stars-without-numbers.chapters.sector-creation :as sector]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest world-tags-and-adventure-rewards
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            index (:table/rows (sector/world-tag-index snapshot))
            tags (:collection/items (sector/world-tags snapshot))
            categories #{:world-tag/enemies :world-tag/friends :world-tag/complications
                         :world-tag/things :world-tag/places}]
        (testing "Each percentile roll resolves to exactly one tag"
          (is (= 100 (count tags) (count (set (map :db/ident tags)))))
          (is (= (set (range 1 101)) (set (map :table/roll index))))
          (is (= (set (map :row/world-tag index)) (set (map :db/ident tags))))
          (is (not-any? :world-tag/name index))
          (is (not-any? :table/roll tags)))
        (testing "All five suggestion lists on every tag retain their order and punctuation"
          (is (= {2 6, 3 363, 4 120, 5 11}
                 (frequencies (for [tag tags
                                    group (vals (group-by :suggestion/category (:world-tag/suggestions tag)))]
                                (count group)))))
          (doseq [tag tags
                  :let [groups (group-by :suggestion/category (:world-tag/suggestions tag))]]
            (is (= categories (set (keys groups))) (:world-tag/name tag))
            (doseq [category categories
                    :let [ordered (sort-by :suggestion/order (groups category))
                          ;; Independent check against the three embedded commas in
                          ;; Cold War, Local Specialty and Psionics Worship.
                          expected (str/split (category tag)
                                              #",(?: (?!but he’s our bastard|dangerous place|and the psychics)|$)")]]
              (is (= (range 1 (inc (count expected))) (map :suggestion/order ordered)))
              (is (= expected (map :suggestion/text ordered))
                  (str (:world-tag/name tag) " " category)))))
        (testing "Credit comparisons, daily rates and lump sums stay distinct"
          (let [rows (:table/rows (adventure/adventure-rewards snapshot))
                by-type (into {} (map (juxt :reward/type identity)) rows)]
            (is (= 16 (count rows) (count by-type)))
            (is (every? (comp pos-int? :reward/credits) rows))
            (is (= {:wealth 10 :payout 6} (frequencies (map :reward/kind rows))))
            (is (= #{[:day 20] [:lump-sum 500] [:lump-sum 1000]
                     [:lump-sum 5000] [:lump-sum 50000] [:lump-sum 250000]}
                   (d/q '[:find ?period ?credits
                          :in [?row ...]
                          :where
                          [(get ?row :reward/kind) ?kind]
                          [(= :payout ?kind)]
                          [(get ?row :reward/period) ?period]
                          [(get ?row :reward/credits) ?credits]]
                        rows)))
            (doseq [[label expected] {"Oligarch’s available liquid funds" ["5 million" "5 million" 5000000 nil]
                                      "A lot of money to an oligarch" ["1 million" "1 million" 1000000 nil]
                                      "Ordinary worker’s maximum funds" ["1,000" 1000 1000 nil]
                                      "Moderately-skilled short contract work" ["20 / day" "20 / day" 20 :day]}]
              (is (= expected ((juxt :reward/printed-amount :reward/amount :reward/credits :reward/period)
                               (by-type label))) label)))))
      (finally (d/close conn)))))
