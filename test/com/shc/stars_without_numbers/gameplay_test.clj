(ns com.shc.stars-without-numbers.gameplay-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [is testing]]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.gameplay :as gameplay]
            [com.shc.stars-without-numbers.gameplay.character-creation :as pc]))

(defn check-character-creation [db]
  (let [pilot {:character/background :background/pilot}
        warrior {:character/class :class/warrior}
        psychic {:character/class :class/psychic}
        adventurer {:character/class :class/adventurer
                    :character/partial-classes #{:class/partial-psychic :class/partial-expert}}]
    (testing "Discover gameplay questions separately and run them with partial input"
      (is (= (set (range 1 19)) (set (map (comp :query/step meta) (gameplay/query-vars {})))))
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
        (is (not (contains? skills :skill/telepathy))))))
  (let [hero {:character/class :class/warrior
              :character/attributes {:attribute/strength 18 :attribute/dexterity 14
                                     :attribute/constitution 7 :attribute/wisdom 5
                                     :attribute/intelligence 10 :attribute/charisma 3}
              :character/skills {:skill/shoot 1 :skill/punch 2}
              :character/weapons #{:weapon/laser-rifle :weapon/medium-primitive-weapon :weapon/unarmed-attack}
              :character/foci {:focus/gunslinger 1 :focus/die-hard 1}}
        partial-warrior (assoc hero :character/class :class/adventurer
                                    :character/partial-classes #{:class/partial-warrior :class/partial-expert})
        expert (assoc partial-warrior :character/class :class/expert :character/foci {})]
    (testing "Exhausted choices and unrecognized classes"
      (let [skills (keys (:character/skills (pc/hobby-skill-options db {})))]
        (is (= {:training/pick-count 1 :character/skills {}}
               (pc/hobby-skill-options db {:character/skills (zipmap skills (repeat 1))}))))
      (doseq [id [:class/unknown :class/partial-warrior]]
        (is (nil? (pc/available-foci db {:character/class id})))))
    (testing "The whole selection must fit the Adventurer's allowance"
      (let [options (:ability/partial-classes (pc/partial-class-options db partial-warrior))
            invalid (assoc partial-warrior :character/partial-classes options)]
        (doseq [f [pc/focus-allowances pc/available-foci pc/psychic-skill-options
                   pc/maximum-hit-points pc/base-attack-bonus pc/weapon-attack-bonuses
                   pc/weapon-damage pc/armor-class]]
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid partial" (f db invalid))))
        (doseq [partial options
                picks [#{} #{partial} (disj options partial)]
                :let [c (assoc partial-warrior :character/partial-classes picks)]]
          (is (= (contains? picks :class/partial-psychic) (some? (pc/psychic-skill-options db c))))
          (is (= (if (contains? picks :class/partial-warrior) 1 0)
                 (:attack/base-bonus (pc/base-attack-bonus db c)))))))
    (testing "Only positive whole levels can drive statistics"
      (doseq [level [0 -1 1.5]
              f [pc/base-attack-bonus pc/weapon-attack-bonuses pc/weapon-damage
                 pc/armor-class pc/saving-throws pc/maximum-hit-points]]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"positive character level"
                              (f db (assoc hero :character/level level))))))
    (testing "Equipment errors identify invalid choices even among real weapons"
      (doseq [f [pc/weapon-attack-bonuses pc/weapon-damage]]
        (is (= #{:weapon/missing}
               (try (f db (update hero :character/weapons conj :weapon/missing))
                    (catch clojure.lang.ExceptionInfo e (:character/weapons (ex-data e)))))))
      (is (nil? (pc/armor-class db {:character/armor :armor/assault-suit})))
      (doseq [gear [{:character/armor :armor/unknown} {:character/armor :armor/shield}
                    {:character/shield :armor/assault-suit}]]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"misplaced armor"
                              (pc/armor-class db (merge hero gear))))))
    (testing "Focus benefits require permitted ranks and sufficient levels"
      (let [extra (assoc-in hero [:character/foci :focus/ironhide] 1)]
        (doseq [f [pc/weapon-damage pc/maximum-hit-points pc/armor-class]
                c [extra (assoc hero :character/class :class/psychic)
                   (assoc hero :character/foci {:focus/psychic-training 1})
                   (assoc hero :character/foci {:focus/unknown 1})
                   (assoc hero :character/foci {:focus/ironhide 0})
                   (assoc hero :character/foci {:focus/ironhide 3} :character/level 5)]]
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid focus" (f db c))))
        (is (= 17 (:armor/ac (pc/armor-class db (assoc extra :character/level 2)))))
        (is (= 19 (:armor/ac (pc/armor-class db (-> extra (assoc :character/level 5)
                                                       (assoc-in [:character/foci :focus/ironhide] 2))))))
        (is (= 11 (:armor/ac (pc/armor-class db (assoc hero :character/foci {:focus/unique-gift 1})))))))
    (testing "HP and attack follow the class and its actual grants"
      (doseq [character [hero partial-warrior]]
        (is (= {:class/starting-hp-roll "1d6" :hp/modifier -1 :class/hp-minimum 1
                :hp/class-bonus 2 :hp/focus-bonus 2}
               (pc/maximum-hit-points db character))))
      (is (= [0 0] ((juxt :hp/class-bonus :hp/focus-bonus) (pc/maximum-hit-points db expert))))
      (is (nil? (pc/maximum-hit-points db (dissoc hero :character/attributes))))
      (doseq [[character expected] [[hero [1 2 4 5]] [partial-warrior [1 2 3 4]] [expert [0 1 2 2]]]]
        (is (= expected (mapv #(:attack/base-bonus (pc/base-attack-bonus db (assoc character :character/level %)))
                              [1 2 4 5])))))
    (testing "Equipment packages retain quantities and variants alongside the alternative dice"
      (let [start (pc/starting-equipment db {})
            packages (:collection/items start)
            soldier (first (filter #(= :equipment-package/soldier (:db/ident %)) packages))]
        (is (= ["2d6" 100] ((juxt :credits/dice :credits/multiplier) start)))
        (is (= 10 (count packages)))
        (is (= 71 (count (mapcat :equipment-package/items packages))))
        (is (= 100 (:equipment-package/credits soldier)))
        (is (= [0] (for [item (:equipment-package/items soldier)
                         :when (= :equipment/backpack (:item/definition item))] (:item/tl item))))))
    (testing "Use the best attribute, apply energy accuracy once and keep damage separate"
      (let [attacks (into {} (map (juxt :db/ident :attack/bonus)) (:collection/items (pc/weapon-attack-bonuses db hero)))
            damage (into {} (map (juxt :db/ident :damage/modifier)) (:collection/items (pc/weapon-damage db hero)))]
        (is (= {:weapon/laser-rifle 4 :weapon/medium-primitive-weapon 1 :weapon/unarmed-attack 5} attacks))
        (is (= {:weapon/laser-rifle 2 :weapon/medium-primitive-weapon 2 :weapon/unarmed-attack 4} damage)))
      (let [armsman (assoc hero :character/foci {:focus/armsman 1}
                                :character/skills {:skill/shoot 1 :skill/stab 2})
            damage (:collection/items (pc/weapon-damage db armsman))]
        (is (= {:weapon/medium-primitive-weapon 2 :weapon/laser-rifle 0 :weapon/unarmed-attack 0}
               (into {} (map (juxt :db/ident :damage/skill-bonus)) damage))))
      (let [incomplete (assoc hero :character/attributes {:attribute/dexterity 18})]
        (is (= #{:weapon/laser-rifle}
               (set (map :db/ident (:collection/items (pc/weapon-attack-bonuses db incomplete)))))))
      (let [unarmed (assoc hero :character/foci {:focus/unarmed-combatant 1}
                                :character/weapons #{:weapon/unarmed-attack})]
        (is (= "1d10" (:damage/dice (first (:collection/items (pc/weapon-damage db unarmed)))))))
      (let [all (assoc hero :character/weapons (set (d/q '[:find [?id ...] :where
                                                          [?w :weapon/name _] [?w :db/ident ?id]] db)))
            attacks (:collection/items (pc/weapon-attack-bonuses db all))
            damage (:collection/items (pc/weapon-damage db all))]
        (is (= 42 (count damage) (count (:character/weapons all))))
        (is (= (:character/weapons all) (set (map :db/ident damage))))
        (is (= #{:weapon/wheatcutter-belt :weapon/demo-charge}
               (apply disj (:character/weapons all) (map :db/ident attacks))))
        (is (= #{:skill/shoot :skill/exert}
               (set (keep #(when (= :weapon/grenade (:db/ident %)) (:weapon/skill %)) attacks))))
        (is (= #{:weapon/grenade :weapon/demo-charge :weapon/wheatcutter-belt}
               (set (keep #(when (= :save/evasion (:damage/save %)) (:db/ident %)) damage))))))
    (testing "Base armor, an effective shield, and Ironhide"
      (doseq [[gear ac] [[{} 11] [{:character/shield :armor/shield} 14]
                         [{:character/armor :armor/combat-field-uniform :character/shield :armor/shield} 18]
                         [{:character/armor :equipment/vacc-suit} 14]
                         [{:character/foci {:focus/ironhide 1} :character/level 3} 18]
                         [{:character/foci {:focus/ironhide 1} :character/armor :armor/assault-suit} 19]]]
        (is (= ac (:armor/ac (pc/armor-class db (merge hero gear)))))))
    (testing "Use the better modifier even if both are negative"
      (is (= {:save/physical 13 :save/evasion 14 :save/mental 16} (:character/saves (pc/saving-throws db hero))))
      (is (= {:save/physical 12 :save/evasion 13 :save/mental 15}
             (:character/saves (pc/saving-throws db (assoc hero :character/level 2)))))
      (is (empty? (:character/saves (pc/saving-throws db {:character/attributes {:attribute/charisma 10}})))))
    (testing "No narrative choices get invented"
      (is (= #{:character/name :character/goal} (:character/missing (pc/character-goals db {}))))
      (is (= #{:character/goal} (:character/missing (pc/character-goals db {:character/name "Rin" :character/goal "  "}))))
      (is (= {:character/missing #{} :goal/changeable? true}
             (pc/character-goals db {:character/name "Rin" :character/goal "Recover the courier."}))))))
