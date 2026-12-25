(ns com.shc.stars-without-numbers.hazard-rules-test
  (:require [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.systems :as systems]
            [com.shc.stars-without-numbers.chapters.xenobestiary :as xeno]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest hazard-rules
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)]
        (testing "A first-level PC with Strength 5 and Constitution 14 saves on 14"
          (let [r (systems/saving-throws snapshot)
                physical (some #(when (= :save/physical (:db/ident %)) %) (:collection/items r))
                modifiers {:attribute/strength -1 :attribute/constitution 1}
                best (apply max (map modifiers (:save/best-modifier-from physical)))]
            (is (:save/subtract-best-modifier? r))
            (is (= [14 13]
                   (for [level [1 2]]
                     (- (:save/initial r) best
                        (* (- level (:save/initial-level r)) (:save/decrease-per-level r))))))))
        (testing "The same 1 HP after ten minutes has different consequences"
          (let [r (systems/injury-rules snapshot)]
            (is (= [1 10 false]
                   ((juxt :recovery/nonlethal-hp :recovery/nonlethal-minutes :recovery/nonlethal-fragile?) r)))
            (is (= [1 10 true true]
                   ((juxt :recovery/stabilized-hp :recovery/stabilized-minutes
                          :recovery/stabilized-fragile? :recovery/fragile-damage-fatal?) r)))
            (is (= [1 :save/physical :skill/heal "1d4" true]
                   ((juxt :recovery/tl2-or-lower-months-before-save :recovery/tl2-or-lower-save
                          :recovery/low-tech-bonus-skill :recovery/low-tech-success-extra-weeks
                          :recovery/low-tech-failure-fatal?) r)))))
        (testing "Exposure and falling thresholds"
          (let [r (systems/radiation-rules snapshot)
                v (systems/vacuum-rules snapshot)
                f (systems/falling-rules snapshot)]
            (is (= [0 1 2] (map #(quot % (:falling/full-meters-per-die f)) [2 3 6])))
            (is (= [1 "1d20" true]
                   ((juxt :vacuum/base-rounds :vacuum/damage-per-round
                          :vacuum/save-only-if-standing-after-damage?) v)))
            (is (= [:nonfatal :delayed :immediate]
                   (for [con [5 4 2]]
                     (cond
                       (< con (:radiation/instant-death-below r)) :immediate
                       (and (:radiation/delayed-death-below-half? r) (< con (/ 10 2))) :delayed
                       :else :nonfatal))))
            (is (false? (:radiation/revival-after-death? r)))
            (is (= #{:care/hospital :care/ship-sick-bay} (:radiation/fatal-care-sites r)))))
        (testing "The NPC guidance qualifies the summary's half-down trigger"
          (let [morale (systems/morale-rules snapshot)
                triggers (xeno/npc-morale-triggers snapshot)]
            (is (= (:db/ident morale) (:morale/rule triggers)))
            (is (= #{:morale/flee :morale/withdraw :morale/surrender} (:morale/failure-outcomes morale)))
            (is (= #{:morale/unusual-peril :morale/first-sign-of-losing
                     :morale/lethal-combat-begins :morale/first-harm-from-prey}
                   (set (map :morale/when (:collection/items triggers))))))))
      (finally (d/close conn)))))

(defn check-game [game]
  (testing "An elapsed round raises the difficulty with the actual patch to seven"
    (is (= #{[7 true]}
           (d/q '[:find ?difficulty ?spent
                  :where
                  [?injury :db/ident :swn.rule/injury]
                  [?injury :stabilize/difficulty-per-elapsed-round ?step]
                  [?injury :stabilize/options ?option]
                  [?option :stabilize/equipment ?gear]
                  [?gear :db/ident :equipment/lazarus-patch]
                  [?option :stabilize/difficulty ?base]
                  [?option :stabilize/spent-on-failure? ?spent]
                  [(+ ?base ?step) ?difficulty]] game))))
  (testing "Purification and creature poison resolve to the same poison definition"
    (is (= #{[:swn.rule/disease] [:swn.rule/poison]}
           (d/q '[:find ?id
                  :where
                  [?grant :purification/condition-rules ?rule]
                  [?rule :db/ident ?id]] game)))
    (is (= #{[9 8 1 :save/physical]}
           (d/q '[:find ?specific ?usual ?tries ?id
                  :where
                  [?creature :poison/base-rule ?base]
                  [?creature :hazard/typical-difficulty ?specific]
                  [?base :hazard/typical-difficulty ?usual]
                  [?base :poison/attempts ?tries]
                  [?base :hazard/save ?save]
                  [?save :db/ident ?id]
                  [?base :poison/revival-rule ?injury]
                  [?injury :db/ident :swn.rule/injury]] game))))
  (testing "Only the nonfatal treatment uses the medkit"
    (is (= #{[10 :attribute/intelligence :skill/heal]}
           (d/q '[:find ?dc ?attribute ?skill
                  :where
                  [?rule :radiation/nonfatal-care ?care]
                  [?care :hazard/typical-difficulty ?dc]
                  [?care :hazard/equipment ?kit]
                  [?kit :db/ident :equipment/medkit]
                  [?care :hazard/attribute ?a]
                  [?a :db/ident ?attribute]
                  [?care :hazard/skill ?s]
                  [?s :db/ident ?skill]] game)))))
