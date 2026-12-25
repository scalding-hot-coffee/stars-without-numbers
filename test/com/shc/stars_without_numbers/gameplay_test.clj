(ns com.shc.stars-without-numbers.gameplay-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [is testing]]
            [com.shc.stars-without-numbers.gameplay :as gameplay]
            [com.shc.stars-without-numbers.gameplay.character-creation :as pc]))

(defn check-character-creation [db]
  (let [pilot {:character/background :background/pilot}
        warrior {:character/class :class/warrior}
        psychic {:character/class :class/psychic}
        adventurer {:character/class :class/adventurer
                    :character/partial-classes #{:class/partial-psychic :class/partial-expert}}]
    (testing "Discover gameplay questions separately and run them with partial input"
      (is (= (set (range 1 11)) (set (map (comp :query/step meta) (gameplay/query-vars {})))))
      (is (= [#'pc/quick-skills #'pc/learning-options] (gameplay/query-vars {:query/step 4})))
      (doseq [sym (gameplay/query-symbols {:query/chapter :character-creation})]
        (let [answer ((requiring-resolve sym) db {})]
          (is (= answer (edn/read-string (pr-str answer))) (str sym)))))
    (testing "Roll order comes from step one, not the order of the effects table"
      (let [options (pc/attribute-generation db {})]
        (is (= [:attribute/strength :attribute/dexterity :attribute/constitution
                :attribute/intelligence :attribute/wisdom :attribute/charisma]
               (:generation/roll-order options)))
        (is (= [14 12 11 10 9 7] (:generation/array options)))
        (is (= ["3d6" 1 14 true]
               ((juxt :generation/roll :generation/optional-replacements
                      :generation/replacement :generation/array-any-order?) options))))
      (doseq [[score expected] [[3 -2] [4 -1] [7 -1] [8 0] [13 0] [14 1] [17 1] [18 2]]]
        (is (= {:character/modifiers {:attribute/strength expected}}
               (pc/attribute-modifiers db {:character/attributes {:attribute/strength score}}))))
      (is (thrown? Exception (pc/attribute-modifiers db {:character/attributes {:attribute/strength 19}}))))
    (testing "Quick, picked and rolled training retain their different constraints"
      (let [backgrounds (pc/available-backgrounds db {})]
        (is (= "d20" (:table/die backgrounds)))
        (is (= (set (range 1 21)) (set (map :table/roll (:table/rows backgrounds)))))
        (is (= 3 (get-in backgrounds [:training/custom-background :training/pick-count])))
        (doseq [{bg :row/background free :action/skills} (:table/rows backgrounds)
                :let [hero {:character/background bg}
                      quick (pc/quick-skills db hero)
                      picks (pc/learning-options db hero)
                      rolls (pc/training-rolls db hero)]]
          (is (true? (:training/quick-includes-free? quick)))
          (is (= 3 (count (:background/quick-actions quick))) (str bg))
          (is (some #(some free (:action/skills %)) (:background/quick-actions quick)) (str bg))
          (is (= [2 true] ((juxt :training/pick-count :training/repeat-pick?) picks)))
          (is (= 3 (:training/maximum-rolls rolls)))
          (doseq [[field die n] [[:background/growth "d6" 6] [:background/learning "d8" 8]]]
            (is (= die (:table/die (field rolls))))
            (is (= (set (range 1 (inc n))) (set (map :table/roll (:table/rows (field rolls))))) (str bg)))))
      (is (= [#{:skill/pilot} #{:skill/fix} #{:skill/shoot :skill/trade}]
             (mapv :action/skills (:background/quick-actions (pc/quick-skills db pilot)))))
      (is (= #{:skill/notice :skill/exert :skill/fix :skill/shoot :skill/pilot :skill/connect :skill/trade}
             (:action/skills (pc/learning-options db pilot))))
      (let [growth (get-in (pc/training-rolls db pilot) [:background/growth :table/rows])]
        (is (= #{2 3} (set (for [r growth :when (= :training/increase-physical (:table/action r))]
                              (:table/roll r)))))
        (is (= #{:attribute/intelligence :attribute/wisdom :attribute/charisma}
               (:attribute-group/attributes (first (filter #(= 4 (:table/roll %)) growth)))))))
    (testing "Only an Adventurer can combine partial grants"
      (is (= #{:class/expert :class/warrior :class/psychic :class/adventurer}
             (set (map :db/ident (:collection/items (pc/available-classes db {}))))))
      (is (= {:ability/picks 2 :ability/partial-classes
              #{:class/partial-warrior :class/partial-psychic :class/partial-expert}}
             (pc/partial-class-options db adventurer)))
      (is (nil? (pc/partial-class-options db warrior)))
      (is (= #{:focus/non-combat}
             (set (map :ability/focus-category (:class/abilities (pc/focus-allowances db adventurer))))))
      (is (= [1 #{}] ((juxt :focus/starting-levels :class/abilities) (pc/focus-allowances db psychic))))
      (doseq [[hero psychic?] [[warrior false] [adventurer true] [psychic true]]
              :let [ids (set (map :db/ident (:collection/items (pc/available-foci db hero))))]]
        (is (= 24 (count ids)))
        (is (= psychic? (contains? ids :focus/psychic-training)))
        (is (= (not psychic?) (contains? ids :focus/wild-psychic-talent))))
      (is (nil? (pc/psychic-skill-options db (assoc adventurer :character/class :class/warrior))))
      (is (= [2 1 1] ((juxt :psychic/skill-picks :psychic/repeat-level
                             :psychic/free-technique-level-on-repeat) (pc/psychic-skill-options db psychic))))
      (is (= 1 (:psychic/skill-picks (pc/psychic-skill-options db adventurer))))
      (is (= 6 (count (:ability/eligible-skills (pc/psychic-skill-options db adventurer))))))
    (testing "Origin and hobby choices"
      (is (= 11 (count (:origin/options (pc/origin-options db {})))))
      (is (= 3 (count (:vi/origin-foci (pc/origin-options db {})))))
      (let [skills (:character/skills (pc/hobby-skill-options db {:character/skills {:skill/pilot 0 :skill/fix 1}}))]
        (is (= 1 (:skill/pilot skills)))
        (is (= 0 (:skill/talk skills)))
        (is (not (contains? skills :skill/fix)))
        (is (not (contains? skills :skill/telepathy)))))))
