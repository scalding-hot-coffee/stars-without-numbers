(ns com.shc.stars-without-numbers.equipment-catalog-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.equipment-and-vehicles :as gear]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest equipment-catalog
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            items (fn [query] (:collection/items (query snapshot)))
            armor (items gear/armor-effects)
            gear-results (gear/equipment-effects snapshot)
            equipment (:collection/items gear-results)
            families (into {} (map (juxt :db/ident identity)) (:equipment/descriptions gear-results))
            stims (items gear/pharmaceutical-effects)
            catalog (concat equipment stims)
            by-id (into {} (map (juxt :db/ident identity)) (concat armor catalog))]
        (testing "Every printed row links to one complete definition without a self-reference"
          (doseq [[rows definitions ref n]
                  [[(:table/rows (gear/armor-items snapshot)) armor :row/armor 18]
                   [(mapcat :table/rows (:table/tables (gear/general-equipment snapshot)))
                    catalog :row/equipment 61]]]
            (is (= n (count rows) (count definitions) (count (set (map :db/ident definitions)))))
            (is (= (set (map ref rows)) (set (map :db/ident definitions))))
            (is (not-any? ref definitions))
            (is (every? #(= #{ref} (set (keys %))) rows))
            (doseq [item definitions]
              (is (some? (or (:armor/cost item) (:equipment/cost item)))))))
        (testing "Descriptions belong to their own headings across columns, sidebars and page breaks"
          (doseq [[rows description] [[equipment #(or (:equipment/description %)
                                                 (:equipment/description (families (:equipment/common-description %))))]
                                      [stims :stim/description]]]
            (is (every? #(and (:section/page %) (not (str/blank? (description %)))) rows)))
          (is (= 9 (count stims)))
          (is (= 71 (:section/page (by-id :equipment/compad))))
          (is (str/starts-with? (:equipment/description (by-id :equipment/compad)) "One of a host"))
          (is (str/ends-with? (:equipment/description (by-id :equipment/survey-scanner)) "basic analysis."))
          (is (str/ends-with? (:equipment/description (by-id :equipment/grav-harness)) "200 kilos."))
          (is (str/starts-with? (:equipment/description (by-id :equipment/instapanel)) "In its compressed"))
          (is (str/includes? (:equipment/description (by-id :equipment/lazarus-patch)) "Lazarus patches are no use"))
          (let [categories (into {} (map (juxt :db/ident identity)) (items gear/armor-categories))]
            (is (= 4 (count categories)))
            (is (every? categories (map :armor/category armor)))
            (is (= 13 (count (filter :armor/description armor))))
            (is (= #{:armor/shield :armor/force-pavis}
                   (set (map :db/ident (filter :shield/rule armor)))))
            (is (true? (:shield/bonus-if-ac-at-least-base? (gear/shield-rules snapshot))))
            (is (= #{[:armor/field-emitter-panoply :armor/storm-armor :armor/assault-suit 24 false]}
                   (d/q '[:find ?id ?storm ?suit ?hours ?requires
                          :in [?a ...] [?b ...] [?c ...]
                          :where
                          [(get ?a :db/ident) ?id]
                          [(get ?a :armor/power-required?) ?requires]
                          [(get ?a :armor/inherits) ?storm]
                          [(get ?b :db/ident) ?storm]
                          [(get ?b :armor/inherits) ?suit]
                          [(get ?c :db/ident) ?suit]
                          [(get ?c :armor/hours-per-cell) ?hours]]
                        armor armor armor))))
          (is (= [[13 1] [15 1]]
                 (map (comp (juxt :shield/base-ac :shield/ac-bonus) by-id) [:armor/shield :armor/force-pavis]))))
        (testing "Shared family headings, individual item facts and medical effects"
          (is (= {:equipment-description/power-cells 2 :equipment-description/toolkits 2}
                 (frequencies (keep :equipment/common-description equipment))))
          (is (not-any? :equipment/description (filter :equipment/common-description equipment)))
          (is (= [30 1440] (map (comp :power/recharge-minutes by-id)
                                 [:equipment/power-cell-type-a :equipment/power-cell-type-b])))
          (is (= [6 720 :equipment/power-cell-type-a]
                 ((juxt :vacc/oxygen-hours :power/minutes-per-cell :equipment/power-cell)
                  (by-id :equipment/vacc-suit))))
          (is (= [:swn.rule/injury 1 :swn.rule/equipment-packing]
                 ((juxt :injury/rule :patch/maximum-per-victim :equipment/packing-rule)
                  (by-id :equipment/lazarus-patch))))
          (is (= [true 2 :skill/shoot :attribute/dexterity]
                 ((juxt :stim/even-rounds-only? :stim/damage-taken-multiplier
                        :stim/shoot-skill :stim/shoot-attribute)
                  (by-id :pharmaceutical/reverie))))
          (is (= 1 (:stim/minimum-heal-increase-per-prior-dose-today (by-id :pharmaceutical/lift)))))
        (testing "Daily wages, service units, shared mounts and built-in fittings"
          (let [employee (into {} (map (juxt :employee/name identity)) (:table/rows (gear/employee-wages snapshot)))
                service (into {} (map (juxt :service/name identity)) (:table/rows (gear/service-costs snapshot)))
                drones (into {} (map (juxt :db/ident identity)) (items gear/drone-ranges))
                models (into {} (map (juxt :db/ident identity)) (items gear/vehicle-effects))
                mounts (gear/vehicle-mounts snapshot)]
            (is (= [[0 50] [1 100] [2 400]]
                   (sort (map (juxt :employee/skill-level :employee/credits-per-day)
                              (:employee/wages (employee "Doctor"))))))
            (is (= 200 (:employee/usual-minimum-per-psychic-level-per-day (employee "Psychic"))))
            (is (= [15 :unit/day :vehicle/groundcar]
                   ((juxt :service/credits :service/per :service/vehicle) (service "Rent a groundcar"))))
            (is (= 9 (count models)))
            (is (not (str/includes? (:vehicle/description (models :vehicle/motorcycle)) "Hovercycles")))
            (is (= 4 (:vehicle/minimum-heavy-tl (models :vehicle/gravtank))))
            (is (= 2 (:mount/heavy-slots mounts)))
            (is (not-any? :mount/heavy-slots (:collection/items mounts)))
            (is (= [:drone-fitting/sensor-transparency 11]
                   ((juxt :drone/integral-fitting :sensor/military-difficulty) (drones :drone/ghostwalker))))
            (is (= :drone-fitting/stationkeeping (:drone/integral-fitting (drones :drone/sleeper))))))
        (testing "Weapon families share only the printed prose, keeping the stats of each model"
          (let [weapons (mapcat items [gear/ranged-weapon-effects gear/melee-weapon-effects gear/heavy-weapon-effects])
                by-weapon (into {} (map (juxt :db/ident identity)) weapons)
                families (into {} (map (juxt :db/ident identity)) (items gear/weapon-families))
                description (fn [id]
                              (let [weapon (by-weapon id)]
                                (or (:weapon/description weapon)
                                    (:weapon-family/description (families (:weapon/family weapon))))))]
            (is (= 8 (count families)))
            (is (= 18 (count (filter :weapon/family weapons))))
            (is (every? #(not= (some? (:weapon/family %)) (some? (:weapon/description %))) weapons))
            (is (= #{:weapon/shotgun :weapon/combat-shotgun}
                   (set (map :db/ident (filter :slug/rule weapons)))))
            (is (= [:swn.rule/energy-weapon :swn.rule/burst #{:attribute/dexterity}]
                   ((juxt :energy/rule :burst/rule :weapon/attributes) (by-weapon :weapon/laser-rifle))))
            (is (= [:combat-action/reload-a-weapon :ability/gunslinger-2-reload]
                   ((juxt :reload/combat-action :reload/exception) (families :weapon-family/bows))))
            (is (= [3 3 true] ((juxt :hydra/hit-rolls :hydra/maximum-targets :hydra/best-damage-per-target?)
                               (by-weapon :weapon/hydra-array))))
            (is (= [:save/evasion :skill/fix nil nil]
                   ((juxt :blast/save :blast/shape-skill :weapon/attributes :magazine/rounds)
                    (by-weapon :weapon/demo-charge))))
            (doseq [[id inner outer] [[:weapon/demo-charge 20 40] [:weapon/wheatcutter-belt 10 20]]]
              (is (= [inner outer nil nil]
                     ((juxt :blast/inner-radius-meters :blast/outer-radius-meters
                            :range/normal-meters :range/maximum-meters) (by-weapon id)))))
            (is (= 7 (count (filter :magazine/rounds (items gear/heavy-weapon-effects)))))
            (is (= 42 (count weapons) (count by-weapon)))
            (is (every? #(and (<= 66 (:section/page %) 69) (not (str/blank? (description (:db/ident %))))) weapons))
            (is (not-any? :row/weapon weapons))
            (is (str/starts-with? (description :weapon/combat-rifle) "Combat rifles "))
            (is (= (description :weapon/laser-pistol) (description :weapon/laser-rifle)))
            (is (= (description :weapon/small-primitive-weapon) (description :weapon/small-advanced-weapon)))
            (is (= ["1d4" "1d6"] (map (comp :damage/dice by-weapon)
                                       [:weapon/small-primitive-weapon :weapon/small-advanced-weapon])))
            (is (str/starts-with? (description :weapon/demo-charge) "Demo Charges "))))
        (testing "Each tech level selects the matching price and encumbrance"
          (is (= #{[:equipment/backpack 0 5 1] [:equipment/backpack 4 50 "*"]
                   [:equipment/rope-20-meters 0 4 2] [:equipment/rope-20-meters 4 40 1]
                   [:equipment/binoculars 3 20 1] [:equipment/binoculars 4 200 1]
                   [:equipment/grav-chute 4 300 1] [:equipment/grav-chute 5 1000 1]}
                 (d/q '[:find ?id ?tl ?cost ?enc
                        :in [?entry ...]
                        :where
                        [(get ?entry :db/ident) ?id]
                        [(get ?entry :equipment/variants #{}) [?variant ...]]
                        [(get ?variant :variant/tl) ?tl]
                        [(get ?variant :variant/cost) ?cost]
                        [(get ?variant :variant/enc) ?enc]]
                      equipment)))))
      (finally (d/close conn)))))
