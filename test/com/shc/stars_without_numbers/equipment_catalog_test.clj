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
            equipment (items gear/equipment-effects)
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
          (doseq [[rows description] [[armor :armor/description] [equipment :equipment/description]
                                      [stims :stim/description]]]
            (is (every? #(and (:section/page %) (not (str/blank? (description %)))) rows)))
          (is (= 9 (count stims)))
          (is (= 71 (:section/page (by-id :equipment/compad))))
          (is (str/starts-with? (:equipment/description (by-id :equipment/compad)) "One of a host"))
          (is (str/ends-with? (:equipment/description (by-id :equipment/survey-scanner)) "basic analysis."))
          (is (str/ends-with? (:equipment/description (by-id :equipment/grav-harness)) "200 kilos."))
          (is (str/starts-with? (:equipment/description (by-id :equipment/instapanel)) "In its compressed"))
          (is (str/includes? (:equipment/description (by-id :equipment/lazarus-patch)) "Lazarus patches are no use"))
          (is (= 3 (count (filter :armor/category-description? armor))))
          (is (= [[13 1] [15 1]]
                 (map (comp (juxt :shield/base-ac :shield/ac-bonus) by-id) [:armor/shield :armor/force-pavis]))))
        (testing "Weapon families share only the printed prose, keeping the stats of each model"
          (let [weapons (mapcat items [gear/ranged-weapon-effects gear/melee-weapon-effects gear/heavy-weapon-effects])
                by-weapon (into {} (map (juxt :db/ident identity)) weapons)
                description (comp :weapon/description by-weapon)]
            (is (= 42 (count weapons) (count by-weapon)))
            (is (every? #(and (<= 66 (:section/page %) 69) (not (str/blank? (:weapon/description %)))) weapons))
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
