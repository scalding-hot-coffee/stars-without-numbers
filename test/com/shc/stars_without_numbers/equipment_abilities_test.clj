(ns com.shc.stars-without-numbers.equipment-abilities-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.equipment-and-vehicles :as gear]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest equipment-abilities
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            items (fn [q] (:collection/items (q snapshot)))
            implants (items gear/cyberware-effects)
            effects (items gear/cyberware-abilities)
            mods (items gear/equipment-mods)
            bonuses (items gear/equipment-mod-abilities)
            by-id (into {} (map (juxt :db/ident identity)) (concat implants effects mods bonuses))]
        (testing "Every profile links to exactly its ordered grants and retains the full printed text"
          (doseq [[owners abilities links owner description n m]
                  [[implants effects :cyberware/abilities :ability/cyberware :cyberware/description 24 46]
                   [mods bonuses :mod/abilities :ability/equipment-mod :mod/description 12 14]]]
            (is (= n (count owners) (count (set (map owner abilities)))))
            (is (= m (count abilities) (count (set (map :db/ident abilities)))))
            (is (= (set (map :db/ident abilities)) (set (mapcat links owners))))
            (doseq [item owners
                    :let [grants (sort-by :ability/order (map by-id (links item)))]]
              (testing (str (:db/ident item))
                (is (= #{(:db/ident item)} (set (map owner grants))))
                (is (= (range 1 (inc (count grants))) (map :ability/order grants)))
                (if (= 1 (count grants))
                  (is (and (seq (description item)) (nil? (:ability/description (first grants)))))
                  (is (= (description item) (str/join " " (map :ability/description grants)))))))))
        (is (= {82 4 83 4 84 8 85 8} (frequencies (map :section/page implants))))
        (testing "Activating Twitchlock, taking its penalty and spending Strain are distinct"
          (let [implant (by-id :cyberware/twitchlock-actuators)
                grants (map by-id (:cyberware/abilities implant))
                penalty (by-id :ability/cyberware-twitchlock-actuators-dexterity-penalty)]
            (is (= :action/main (:implant/toggle-action implant)))
            (is (every? :implant/requires-active? grants))
            (is (= [:attribute/dexterity -1]
                   ((juxt :attribute/target :attribute/modifier-change) penalty)))
            (is (= [[:ability/reroll 2 1]]
                   (map (juxt :ability/type :strain/per-reroll :reroll/maximum)
                        (filter :strain/per-reroll (cons implant grants)))))
            (is (= 1 (:strain/per-activation (by-id :ability/cyberware-slowtime-window-surprise-immunity))))
            (is (= [1 1] (map (comp :strain/per-use by-id)
                              (:cyberware/abilities (by-id :cyberware/eelskin-capacitor-mesh)))))))
        (testing "One poison attack, save and cost with two mutually exclusive outcomes"
          (let [refs (:cyberware/abilities (by-id :cyberware/toxin-injector))
                poison (by-id (first refs))]
            (is (= 1 (count refs)))
            (is (= [:save/physical -2 2 1]
                   ((juxt :toxin/save :save/modifier :strain/per-attack :toxin/outcome-picks) poison)))
            (is (= #{{:toxin/lethal-rounds "1d6"} {:toxin/incapacitated-hours "1d6"}}
                   (:toxin/outcomes poison)))))
        (testing "TL5 permits an upgrade but does not grant it on a standard implant"
          (let [available (fn [id tech selected]
                            (d/q '[:find ?kind ?price
                                   :in ?profile [?grant ...] ?tech ?selected
                                   :where
                                   [(get ?profile :cyberware/abilities) ?refs]
                                   [(get ?profile :cyberware/tl) ?base-tl]
                                   [(get ?profile :cyberware/cost) ?cost]
                                   [(get ?grant :db/ident) ?ref]
                                   [(contains? ?refs ?ref)]
                                   [(get ?grant :ability/minimum-tl ?base-tl) ?required]
                                   [(<= ?required ?tech)]
                                   [(get ?grant :ability/optional? false) ?optional]
                                   (or-join [?optional ?ref ?selected]
                                     [(false? ?optional)]
                                     [(contains? ?selected ?ref)])
                                   [(get ?grant :ability/type) ?kind]
                                   [(get ?grant :ability/cost-multiplier 1) ?factor]
                                   [(* ?cost ?factor) ?price]]
                                 (by-id id) effects tech selected))
                upgrades #{:ability/cyberware-dermal-armor-primitive-immunity
                           :ability/cyberware-body-sculpting-heritable}
                base #{[:ability/armor 20000] [:ability/shock-immunity 20000]}
                shock (by-id :ability/cyberware-dermal-armor-shock-immunity)]
            (is (= upgrades (set (map :db/ident (filter :ability/optional? effects)))))
            (is (= 16 (:armor/base-ac (by-id :ability/cyberware-dermal-armor-armor))))
            (is (= [true :weapon/primitive-melee] ((juxt :melee/shock-immunity? :shock/immune-to) shock)))
            (is (= base (available :cyberware/dermal-armor 4 upgrades)))
            (is (= base (available :cyberware/dermal-armor 5 #{})))
            (is (= (conj base [:ability/primitive-immunity 100000])
                   (available :cyberware/dermal-armor 5 upgrades)))
            (is (= #{[:ability/appearance 10000]} (available :cyberware/body-sculpting 4 upgrades)))
            (is (= #{[:ability/appearance 10000]} (available :cyberware/body-sculpting 5 #{})))
            (is (= #{[:ability/appearance 10000] [:ability/heritable 100000]}
                   (available :cyberware/body-sculpting 5 upgrades)))))
        (testing "Action costs attach to the particular ability"
          (is (= {:ability/command :action/move :ability/sensors :action/instant
                  :ability/shock :action/instant :ability/disguise :action/main}
                 (into {} (map (juxt :ability/type :ability/action)) (filter :ability/action effects)))))
        (testing "Customized and Flexible distinguish the designated user from other wearers"
          (let [eligible (fn [mod item designated? shield?]
                           (d/q '[:find [?grant ...]
                                  :in ?profile [?grant ...] ?item ?designated ?shield
                                  :where
                                  [(get ?profile :mod/excludes-shields? false) ?exclude]
                                  [(not= (vector true true) (vector ?exclude ?shield))]
                                  [(get ?profile :mod/abilities) ?refs]
                                  [(get ?grant :db/ident) ?id]
                                  [(contains? ?refs ?id)]
                                  [(get ?grant :mod/designated-user? ?designated) ?user]
                                  [(= ?user ?designated)]
                                  [(get ?grant :mod/target) ?target]
                                  [(= ?target ?item)]]
                                (by-id mod) bonuses item designated? shield?))
                customized :equipment-mod/customized
                flexible :equipment-mod/flexible]
            (is (= [1] (map :attack/modifier (eligible customized :item/weapon true false))))
            (is (= [1] (map :armor/ac-bonus (eligible customized :item/armor true false))))
            (is (empty? (eligible customized :item/armor true true)))
            (is (empty? (eligible customized :item/weapon false false)))
            (is (empty? (eligible customized :item/armor false false)))
            (is (= [-1] (map :encumbrance/change (eligible flexible :item/armor true false))))
            (is (= [1] (map :encumbrance/change (eligible flexible :item/armor false false))))
            (is (empty? (eligible flexible :item/weapon true false))))))
      (finally (d/close conn)))))

(deftest augmentation-catalogs
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            items (fn [query] (:collection/items (query snapshot)))
            armor (items gear/artifact-armor)
            weapons (items gear/artifact-weaponry)
            devices (items gear/artifact-equipment)
            artifacts (concat armor weapons devices)
            by-id (into {} (map (juxt :db/ident identity)) artifacts)]
        (testing "Every named artifact has one definition, including page 88"
          (is (= [7 15 10] (mapv count [armor weapons devices])))
          (is (= 32 (count by-id)))
          (is (= {87 4 88 11} (frequencies (map :section/page weapons))))
          (is (= 8 (count (filter :strain/rule artifacts))))
          (is (= #{:weapon-type/projectile} (:artifact/weapon-types (by-id :artifact/valiance-arms))))
          (is (= #{:weapon-type/laser :weapon-type/plasma} (:artifact/weapon-types (by-id :artifact/fiat-lux))))
          (is (every? (comp seq :artifact/description) artifacts))
          (is (= [:armor/storm-armor 21 2]
                 ((juxt :artifact/base-armor :armor/base-ac :damage/reduction-per-instance)
                  (by-id :artifact/titan-powered-armor))))
          (is (= [1 2] ((juxt :attack/modifier :damage/bonus) (by-id :artifact/absolution-armaments))))
          (is (nil? (:attack/modifier (by-id :artifact/convergence-weaponry))))
          (is (= 1 (:artifact/attack-per-wielder (by-id :artifact/convergence-weaponry))))
          (is (= [:skill/stab 2 2]
                 ((juxt :artifact/skill :artifact/target-count-bonus :strain/per-multiple-nomination-round)
                  (by-id :artifact/terminus-est))))
          (is (= ["2d6+2" 1 1]
                 ((juxt :healing/dice :strain/per-use :strain/extra-after-first-dose-in-round)
                  (by-id :artifact/integrity-stims)))))
        (testing "Permanent implant strain belongs to the shared rule"
          (let [rule (gear/cyberware-rules snapshot)
                implants (items gear/cyberware-effects)]
            (is (= #{(:db/ident rule)} (set (map :cyberware/rule implants))))
            (is (:strain/until-surgical-removal? rule))
            (is (not-any? :strain/until-surgical-removal? implants))
            (is (= 2 (count (filter :cyberware/heading implants))))
            (is (not (str/includes? (:rule/description rule) "Adrenal Suppression Pump:")))))
        (testing "Installing, maintaining and constructing equipment are distinct"
          (let [installation (gear/installing-mods-rules snapshot)
                maintenance (gear/equipment-mod-maintenance-rules snapshot)
                building (gear/building-conventional-gear-rules snapshot)
                limits (gear/equipment-mod-limits snapshot)
                mods (items gear/equipment-mods)]
            (is (= [100 25000 :skill/fix :ship-fitting/workshop]
                   ((juxt :mod/workshop-daily-credits :mod/workshop-purchase-credits
                          :mod/skill :mod/workshop-fitting) installation)))
            (is (= [3 24 1 1]
                   ((juxt :maintenance/skill-multiplier :maintenance/mod-fails-hours
                          :maintenance/device-fails-weeks :maintenance/clear-backlog-hours) maintenance)))
            (is (= [[:quality/jury-rigged 0] [:quality/normal nil] [:quality/mastercrafted nil]]
                   (mapv (juxt :building/quality :mod/minimum-fix) (:building/qualities building))))
            (is (str/includes? (:rule/description building) "less elaborate resources"))
            (is (= #{(mapv :db/ident [installation maintenance limits])}
                   (set (map (juxt :mod/installation :mod/maintenance :mod/limits) mods))))
            (is (not-any? :mod/repeatable? mods))
            (is (= 1 (:mod/installations-per-item limits))))))
      (finally (d/close conn)))))
