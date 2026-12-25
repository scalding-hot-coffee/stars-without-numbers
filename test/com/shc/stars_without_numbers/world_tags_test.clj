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
            (is (not-any? categories (keys tag)))
            (doseq [group (vals groups)]
              (is (= (range 1 (inc (count group))) (sort (map :suggestion/order group))))))
          (let [prompts (mapcat :world-tag/suggestions tags)]
            (is (= 2 (count (filter :suggestion/trailing-comma? prompts))))
            (is (= 3 (count (filter #(str/includes? (:suggestion/text %) ",") prompts))))))
        (testing "The chapter links each tag and all five tables resolve to their descriptions"
          (let [sections (:sections/items (sector/sector-creation-rules snapshot))
                tables (:table/tables (sector/world-generation-tables snapshot))
                profiles (mapcat #(:collection/items (% snapshot))
                                 [sector/atmosphere-types sector/climate-types sector/biosphere-types
                                  sector/population-sizes sector/planetary-tech-levels])
                rows (mapcat :table/rows tables)]
            (is (= (set (map :db/ident tags)) (set (keep :section/world-tag sections))))
            (is (= (set (range 129 172)) (set (map :section/page sections))))
            (is (= (set (map :section/page profiles))
                   (set (keep #(when (:section/catalog %) (:section/page %)) sections))))
            (is (= :swn.rule/faction-creation
                   (:sector/faction-creation-rule (sector/sector-faction-rules snapshot))))
            (is (= 35 (count profiles)))
            (is (= 55 (count rows)))
            (is (= (set (map :db/ident profiles)) (set (map :row/world-type rows))))
            (is (= :technology/tl4 (:world-type/technology (first (filter :world-type/specialties? profiles)))))))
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
            (doseq [[label expected] {"Oligarch’s available liquid funds" ["5 million" 5000000 nil]
                                      "A lot of money to an oligarch" ["1 million" 1000000 nil]
                                      "Ordinary worker’s maximum funds" ["1,000" 1000 nil]
                                      "Moderately-skilled short contract work" ["20 / day" 20 :day]}]
              (is (= expected ((juxt :reward/printed-amount :reward/credits :reward/period)
                               (by-type label))) label)))))
      (finally (d/close conn)))))
