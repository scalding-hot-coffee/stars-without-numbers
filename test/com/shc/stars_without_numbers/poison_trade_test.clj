(ns com.shc.stars-without-numbers.poison-trade-test
  (:require [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.xenobestiary :as xeno]
            [com.shc.stars-without-numbers.chapters.game-master-resources :as gm]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest poison-and-trade
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)]
        (testing "Three independent poison rolls allow every combination of the three columns"
          (let [effects (:collection/items (xeno/poison-effects snapshot))
                intervals (:collection/items (xeno/poison-intervals snapshot))
                rows (:table/rows (xeno/poison-table snapshot))
                by-id (into {} (map (juxt :db/ident identity)) effects)
                outcomes (d/q '[:find ?effect ?onset ?duration
                                :in [?a ...] [?b ...] [?c ...]
                                :where
                                [(get ?a :row/poison-effect) ?effect]
                                [(get ?b :row/onset) ?onset]
                                [(get ?c :row/duration) ?duration]]
                              rows rows rows)]
            (is (= 3 (:poison/independent-rolls (xeno/creature-poison-rules snapshot))))
            (is (= 9 (count intervals)))
            (is (= 216 (count outcomes)))
            (is (= [:poison/death :poison/paralysis :poison/damage :poison/convulsions
                    :poison/blindness :poison/hallucinations]
                   (map (comp :poison/type by-id :row/poison-effect) (sort-by :table/roll rows))))
            (is (= (set (map :db/ident intervals)) (set (mapcat (juxt :row/onset :row/duration) rows))))
            (is (every? #(= #{:table/roll :row/poison-effect :row/onset :row/duration} (set (keys %))) rows))
            (is (not-any? #(or (:poison/onset %) (:poison/duration %)) effects))
            (let [roll (into {} (map (juxt :table/roll identity)) rows)
                  interval (into {} (map (juxt :db/ident identity)) intervals)
                  damage (by-id (:row/poison-effect (roll 3)))
                  repeat-field (:poison/repeat-interval damage)]
              (is (= [1 :time/minute] ((juxt :interval/count :interval/unit)
                                       (interval (get (roll 4) repeat-field)))))
              (is (= "1d6 hours" (:interval/text (interval (:row/duration (roll 5))))))
              (is (:interval/instant? (interval (get (roll 1) repeat-field)))))
            (is (= [["1d4" :row/onset]]
                   (map (juxt :poison/damage-dice :poison/repeat-interval)
                        (filter :poison/damage-dice effects))))))
        (testing "On a risk roll of two only a deal where the party bargained goes wrong"
          (let [deals (:trade/deals (gm/quick-trade-rules snapshot))
                check (into {} (map (juxt :trade/type :trade/bargaining)) deals)
                losses (fn [roll bargained]
                         (d/q '[:find ?trigger ?lost
                                :in [?deal ...] ?roll ?attempts
                                :where
                                [(get ?deal :trade/type) ?side]
                                [(get ?deal :trade/risk) ?risk]
                                [(get ?risk :trade/trigger) ?trigger]
                                [(get ?risk :trade/loss-at-or-below) ?limit]
                                [(get ?risk :trade/losses) ?lost]
                                (or-join [?side ?risk ?attempts ?modifier]
                                  (and [(contains? ?attempts ?side)]
                                       [(get ?risk :trade/bargaining-risk-modifier) ?modifier])
                                  (and [(not (contains? ?attempts ?side))]
                                       [(identity 0) ?modifier]))
                                [(+ ?roll ?modifier) ?total]
                                [(<= ?total ?limit)]]
                              deals roll bargained))
                purchase [:trade/before-loading #{:trade/goods}]
                sale [:trade/after-sale #{:trade/goods :trade/money}]]
            (is (= 2 (count deals)))
            (is (= [10 :trade/firm-price]
                   ((juxt :trade/discount-percent-per-level :trade/on-failure) (check :trade/purchase))))
            (is (= [10 :trade/must-accept-offer]
                   ((juxt :trade/premium-percent-per-level :trade/on-failure) (check :trade/sale))))
            (is (= #{purchase sale} (losses 1 #{})))
            (is (empty? (losses 2 #{})))
            (is (= #{purchase} (losses 2 #{:trade/purchase})))
            (is (= #{sale} (losses 2 #{:trade/sale})))
            (is (empty? (losses 3 #{:trade/purchase :trade/sale}))))))
      (finally (d/close conn)))))
