(ns com.shc.stars-without-numbers.game-questions-test
  (:require [clojure.test :refer [is testing]]
            [datalevin.core :as d]))

(defn check-game
  "Ask gameplay questions of a reopened, published Datalevin database value."
  [game]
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
