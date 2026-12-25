(ns com.shc.stars-without-numbers.xenobestiary-test
  (:require [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.xenobestiary :as x]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest xenobestiary
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            sections (:sections/items (x/xenobestiary-rules snapshot))]
        (testing "Printed order and links survive removal of duplicated table and catalog text"
          (is (= 20 (count (filter :section/table sections))))
          (is (not-any? #(re-find #"^(?:d6 Poison|d20 Lens|Robot Type HD|2d6 Reaction)" %)
                        (mapcat :section/paragraphs sections)))
          (let [profiles (:collection/items (x/alien-lens-profiles snapshot))
                rows (:table/rows (x/alien-lenses snapshot))]
            (is (= {204 5 205 9 206 6} (frequencies (map :section/page profiles))))
            (is (= (set (map :db/ident profiles)) (set (map :row/lens rows))))
            (is (every? #(= #{:row/lens :table/roll} (set (keys %))) rows))
            (is (some #(and (= :lens/faith (:db/ident %))
                            (re-find #"blank incomprehension" (:lens/description %))) profiles))))
        (testing "Stock robots, VIs and player characters have distinct defaults"
          (is (= [[0 1] [-1 2] [-1 4] [-2 8]]
                 (map (juxt :expert-system/save-modifier :expert-system/cost-multiplier)
                      (sort-by :expert-system/level (:table/rows (x/expert-system-levels snapshot))))))
          (is (= [7 9 11] ((juxt :expert-system/partial-difficulty
                                   :expert-system/uncovered-difficulty
                                   :expert-system/dangerous-uncovered-difficulty)
                             (x/expert-system-rules snapshot))))
          (is (:vi/destroyed-at-repeat-zero-before-overhaul? (x/virtual-intelligence-rules snapshot)))
          (is (= :save/physical (:vi/repeat-zero-save (x/vi-player-rules snapshot))))
          (let [foci (:collection/items (x/vi-origin-foci snapshot))]
            (is (= #{:focus/android :focus/vi-vehicle-bot :focus/vi-worker-bot} (set (map :db/ident foci))))
            (is (= :skill/pilot (some :focus/bonus-skill foci)))
            (is (some #(re-find #"surrogate body" (get-in % [:focus/levels 1])) foci))))
        (testing "Alien benefits are optional ingredients for an origin"
          (is (= 2 (:origin/typical-benefits (x/alien-origin-rules snapshot))))
          (let [benefits (:collection/items (x/alien-origin-options snapshot))]
            (is (= 11 (count benefits)))
            (is (= 3 (some :origin/attribute-modifier-cap benefits))))))
      (finally (d/close conn)))))
