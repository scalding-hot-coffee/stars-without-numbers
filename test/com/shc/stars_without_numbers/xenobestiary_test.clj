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
        (testing "Printed defenses and damage retain their numeric and conditional parts"
          (let [actors (into {} (map (juxt :npc/name identity))
                             (mapcat #(:collection/items (% snapshot))
                                     [x/human-combat x/robot-combat x/beast-combat]))]
            (is (= 34 (count actors)))
            (is (every? (comp integer? :npc/armor-class) (vals actors)))
            (is (= [20 :armor-category/powered-armor true 4]
                   ((juxt :npc/armor-class :npc/armor-category :damage/by-weapon? :damage/bonus)
                    (actors "Legendary Fighter"))))
            (is (= ["2d8" "plasma"]
                   ((juxt :damage/dice :damage/qualifier) (actors "Heavy Warbot"))))
            (is (= ["1d10" "each" 2]
                   ((juxt :damage/dice :damage/qualifier :attack/count) (actors "Terrifying Apex Predator"))))
            (is (some #(and (= "N/A" (:npc/damage %)) (nil? (:damage/dice %))) (vals actors)))))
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
          (is (= [:equipment/power-cell-type-b :equipment/spare-parts :attribute/constitution]
                 ((juxt :vi/power-cell :vi/repair-parts :vi/graft-attribute) (x/vi-player-rules snapshot))))
          (let [foci (:collection/items (x/vi-origin-foci snapshot))
                grants (:collection/items (x/vi-origin-benefits snapshot))
                bonuses (filter #(= :ability/bonus-skill (:ability/type %)) grants)
                armor (first (filter #(= :ability/armor (:ability/type %)) grants))]
            (is (= #{:focus/android :focus/vi-vehicle-bot :focus/vi-worker-bot} (set (map :db/ident foci))))
            (is (= 7 (count grants)))
            (is (= (set (map (juxt :ability/focus :db/ident) grants))
                   (set (for [f foci id (:focus/abilities f)] [(:db/ident f) id]))))
            (is (= 3 (count bonuses)))
            (is (every? #(= [1 1 1] ((juxt :ability/order :ability/level :ability/skill-picks) %)) bonuses))
            (is (= [#{:skill/pilot}] (keep :ability/eligible-skills bonuses)))
            (is (= {:skill-choice/intended-function 2} (frequencies (keep :ability/skill-choice bonuses))))
            (is (= [true 10 :attribute/dexterity :skill/fix 3 1000]
                   ((juxt :armor/uses-vehicle-armor? :armor/base-ac :armor/attribute
                          :armor/improvement-skill :armor/max-purchased-ac-per-fix :armor/credits-per-ac) armor)))
            (is (some #(re-find #"surrogate body" (get-in % [:focus/levels 1])) foci))))
        (testing "Alien benefits are optional ingredients for an origin"
          (is (= 2 (:origin/typical-benefits (x/alien-origin-rules snapshot))))
          (let [benefits (:collection/items (x/alien-origin-options snapshot))]
            (is (= 11 (count benefits)))
            (is (= 3 (some :origin/attribute-modifier-cap benefits))))))
      (finally (d/close conn)))))
