(ns com.shc.stars-without-numbers.game-questions-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [is testing]]
            [datalevin.core :as d]))

(defn check-game
  "Ask gameplay questions of a reopened, published Datalevin database value."
  [game]
  (testing "Every saved gameplay query runs against the reopened graph"
    (let [read-suite (fn [part]
                       (edn/read-string
                         (slurp (io/resource (str "com/shc/stars_without_numbers/gameplay/" part ".edn")))))
          expected (read-suite "expectations")
          queries (mapcat read-suite ["character" "pilot" "gear" "worlds" "gm" "structure"])]
      (is (= (frequencies (keys expected)) (frequencies (map key queries))))
      (doseq [[question query] queries]
        (testing (name question)
          (let [answer (d/q query game)
                target (expected question)]
            (is (= target (if (set? target) (set answer) (count answer)))))))))
  (testing "Step nine is one choice, with an alternative roll for quick creation"
    (is (= #{[9 1 1 :training/any-skill :swn.table/bonus-skill 19]}
           (set (d/q '[:find ?step ?picks ?below ?action ?table (count-distinct ?skill)
                       :where
                       [?s :step/number ?step] [?s :step/selection ?choice]
                       [?choice :training/pick-count ?picks] [?choice :receipt/below-level ?below]
                       [?choice :training/action ?a] [?a :db/ident ?action] [?a :action/skills ?skill]
                       [?choice :training/quick-alternative ?t] [?t :db/ident ?table]]
                     game)))))
  (testing "One base has three printed placements"
    (is (= #{[:faction/cunning 219] [:faction/force 221] [:faction/wealth 223]}
           (d/q '[:find ?category ?page
                  :where [?a :db/ident :asset/base-of-influence]
                         [?row :row/asset ?a] [?row :row/category ?category]
                         [?row :section/page ?page]] game))))
  (testing "Ground fire, a vacc suit and a psychic defense affect AC in different contexts"
    (is (= #{[true 10 15 20]}
           (d/q '[:find ?hit ?hover ?low ?passing
                  :where [?r :ground-fire/grounded-auto-hit? ?hit]
                         [?r :ground-fire/hovering-ac ?hover] [?r :ground-fire/low-flight-ac ?low]
                         [?r :ground-fire/in-range-ac ?passing]] game)))
    (is (= #{[13 false]}
           (d/q '[:find ?ac ?stack
                  :where [?s :db/ident :equipment/vacc-suit] [?s :armor/base-ac ?ac]
                         [?s :armor/stacks-with-armor? ?stack]] game))))
  (testing "Installing Regenerative Armor on a Free Merchant versus integrating it into a rebuilt hull"
    (is (= #{[:skill/fix 3 75000 4 375000 8 5000 25000 2]}
           (d/q '[:find ?skill ?level ?cost ?parts ?retrofit-cost ?retrofit-parts ?crew ?yard ?limit
                  :where
                  [?h :db/ident :hull-type/free-merchant] [?h :hull/credits ?base] [?h :hull/class ?class]
                  [?catalog :mod/component-factors ?factors] [?factors :schema/items ?factor]
                  [?factor :hull/class ?class] [?factor :mod/factor ?scale]
                  [?catalog :collection/items ?mods] [?mods :schema/items ?m]
                  [?m :db/ident :ship-mod/regenerative-armor] [?m :mod/minimum-fix ?level]
                  [?m :mod/hull-cost-percent ?rate] [?m :mod/components-per-hull-class ?components]
                  [(* ?base ?rate) ?raw] [(quot ?raw 100) ?cost] [(* ?components ?scale) ?parts]
                  [?catalog :mod/installation ?i] [?i :mod/skill ?s] [?s :db/ident ?skill]
                  [?i :installation/crew-credits-per-day ?crew] [?i :installation/yard-credits-per-day ?yard]
                  [?catalog :mod/redesign ?r] [?r :redesign/integrated-mods-per-skill-level ?limit]
                  [?r :redesign/retrofit ?retrofit] [?retrofit :mod/credit-multiplier ?credits]
                  [?retrofit :mod/component-multiplier ?multiplier]
                  [(* ?cost ?credits) ?retrofit-cost] [(* ?parts ?multiplier) ?retrofit-parts]]
                game))))
  (testing "Which abilities supply base armor class, and which add to it?"
    (is (= #{[:ability/ironhide-1-armor 15]
             [:ability/telekinetic-armory-1-armor 15]
             [:ability/stutterjump-3-armor 20]
             [:ability/cyberware-dermal-armor-armor 16]
             [:ability/vi-vehicle-bot-armor 10]}
           (d/q '[:find ?id ?base
                  :where
                  [?grant :ability/type :ability/armor]
                  [?grant :db/ident ?id]
                  [?grant :armor/base-ac ?base]]
                game)))
    (is (= #{[:ability/total-defense-armor 2]
             [:ability/equipment-mod-customized-armor 1]}
           (d/q '[:find ?id ?bonus
                  :where
                  [?grant :ability/type :ability/armor]
                  [?grant :db/ident ?id]
                  [?grant :armor/ac-bonus ?bonus]]
                game))))
  (testing "Which optional implants can a clinic offer, and what is the total upgraded price?"
    (let [upgrades (fn [tl]
                     (d/q '[:find ?implant ?upgrade ?base ?total
                            :in $ ?tl
                            :where
                            [?profile :cyberware/abilities ?grant]
                            [?grant :ability/cyberware ?profile]
                            [?grant :ability/optional? true]
                            [?grant :ability/minimum-tl ?minimum]
                            [(<= ?minimum ?tl)]
                            [?profile :db/ident ?implant]
                            [?profile :cyberware/cost ?base]
                            [?grant :ability/type ?upgrade]
                            [?grant :ability/cost-multiplier ?factor]
                            [(* ?base ?factor) ?total]]
                          game tl))]
      (is (empty? (upgrades 4)))
      (is (= #{[:cyberware/dermal-armor :ability/primitive-immunity 20000 100000]
               [:cyberware/body-sculpting :ability/heritable 10000 100000]}
             (upgrades 5)))))
  (testing "When does each separate trade risk roll occur?"
    (is (= 2 (d/q '[:find (count ?risk) .
                    :where [?risk :trade/risk-die _]]
                  game)))
    (is (= #{[:trade/purchase :trade/before-loading "1d6" -1 1]
             [:trade/sale :trade/after-sale "1d6" -1 1]}
           (d/q '[:find ?side ?trigger ?die ?modifier ?threshold
                  :where
                  [?rule :db/ident :swn.rule/quick-trade]
                  [?rule :trade/deals ?deals]
                  [?deals :schema/items ?deal]
                  [?deal :trade/type ?side]
                  [?deal :trade/risk ?risk]
                  [?risk :trade/trigger ?trigger]
                  [?risk :trade/risk-die ?die]
                  [?risk :trade/bargaining-risk-modifier ?modifier]
                  [?risk :trade/loss-at-or-below ?threshold]]
                game))))
  (testing "What crew and weapons does a Corvette need?"
    (is (= #{[:hull-type/corvette 10 40 2]}
           (d/q '[:find ?type ?minimum ?maximum ?skill
                  :where
                  [?ship :db/ident :ship/corvette]
                  [?ship :ship/crew-skill ?skill]
                  [?ship :ship/hull ?hull]
                  [?hull :db/ident ?type]
                  [?hull :crew/minimum ?minimum]
                  [?hull :crew/maximum ?maximum]]
                game)))
    (is (= #{["Plasma Beam" 2 4 "3d6"] ["Sandthrower" 1 4 "2d4"]}
           (d/q '[:find ?name ?quantity ?hit ?damage
                  :where
                  [?ship :db/ident :ship/corvette]
                  [?ship :ship/loadout ?loadout]
                  [?loadout :schema/items ?entry]
                  [?entry :installation/category :ship/weapons]
                  [?entry :installation/component ?weapon]
                  [?weapon :ship-weapon/name ?name]
                  [?entry :installation/count ?quantity]
                  [?entry :installation/hit-bonus ?hit]
                  [?entry :installation/damage ?damage]]
                game))))
  (testing "Which bays carry named example ships? Generic fighters have no implied model."
    (is (= #{[:ship/carrier :ship/corvette 5]
             [:ship/battleship :ship/shuttle 1]}
           (d/q '[:find ?host-id ?craft-id ?quantity
                  :where
                  [?host :db/ident ?host-id]
                  [?host :ship/loadout ?loadout]
                  [?loadout :schema/items ?entry]
                  [?entry :bay/ship ?craft]
                  [?craft :db/ident ?craft-id]
                  [?entry :installation/count ?quantity]]
                game)))))
