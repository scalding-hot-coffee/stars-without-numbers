(ns com.shc.stars-without-numbers.equipment-packages-test
  (:require [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.character-creation :as character]
            [com.shc.stars-without-numbers.chapters.equipment-and-vehicles :as gear]
            [com.shc.stars-without-numbers.chapters.shared :as shared]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest starting-equipment
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            packages (:collection/items (character/equipment-packages snapshot))
            entries (mapcat :equipment-package/items packages)
            by-id (into {} (map (juxt :db/ident identity)) packages)
            definitions (mapcat #(:collection/items (% snapshot))
                                [gear/armor-effects gear/equipment-effects gear/pharmaceutical-effects
                                 gear/melee-weapon-effects gear/ranged-weapon-effects])
            catalog (into {} (map (juxt :db/ident identity)) definitions)]
        (testing "Reconstruct the ten printed lists, including the Scout's mid-list credits"
          (let [lines (vals (into (sorted-map) (d/q shared/page-runs snapshot 25)))
                printed (into {} (map (juxt first rest)) (partition-by keyword? lines))]
            (is (= 10 (count packages) (count by-id)))
            (is (= 71 (count entries)))
            (is (= 8 (:equipment-package/credits-order (by-id :equipment-package/scout))))
            (doseq [{:equipment-package/keys [name items credits credits-order credits-label]} packages
                    :let [labels (assoc (into (sorted-map) (map (juxt :item/order :item/label)) items)
                                        credits-order credits-label)]]
              (is (= (str credits " credits") credits-label))
              (is (= (range 1 (+ 2 (count items))) (keys labels)))
              (is (= (get printed name) (vals labels))))))
        (testing "Every alias resolves and each printed weapon and armor value agrees with its profile"
          (is (= 33 (count (set (map :item/definition entries)))))
          (doseq [{id :item/definition :item/keys [count unit tl] :as item} entries
                  :let [definition (catalog id)]]
            (is (some? definition) (str id))
            (is (and (pos-int? count) (keyword? unit)))
            (is (not-any? #(contains? item %) [:damage/dice :armor/ac :armor/ac-bonus]))
            (when-let [[_ dice] (re-find #"\((\d+d\d+(?:\+\d+)?) (?:damage|dmg)\)" (:item/label item))]
              (is (= dice (:damage/dice definition)) (str id)))
            (when-let [[_ score] (re-find #"\(AC (\d+)\)" (:item/label item))]
              (is (= (parse-long score) (:armor/ac definition)) (str id)))
            (when tl
              (is (some #{tl} (map :variant/tl (:equipment/variants definition))) (str id)))))
        (testing "Use the selected TL to read variant stats and leave rope technology open"
          (is (= #{[:equipment/backpack 0 5 1] [:equipment/binoculars 3 20 1]}
                 (d/q '[:find ?id ?level ?cost ?enc
                        :in [?entry ...] [?definition ...]
                        :where
                        [(get ?entry :item/definition) ?id]
                        [(get ?entry :item/tl) ?level]
                        [(get ?definition :db/ident) ?id]
                        [(get ?definition :equipment/variants) ?variants]
                        [(seq ?variants) [?variant ...]]
                        [(get ?variant :variant/tl) ?level]
                        [(get ?variant :variant/cost) ?cost]
                        [(get ?variant :variant/enc) ?enc]]
                      entries definitions)))
          (is (= [[:equipment/rope-20-meters 20 :unit/meter nil]]
                 (mapv (juxt :item/definition :item/count :item/unit :item/tl)
                       (filter :item/tl-unspecified? entries)))))
        (testing "A rifle magazine and the Soldier's supply of ammunition are independent"
          (let [soldier (by-id :equipment-package/soldier)
                kit (into {} (map (juxt :item/definition identity)) (:equipment-package/items soldier))]
            (is (= 100 (:equipment-package/credits soldier)))
            (is (= [80 :unit/round] ((juxt :item/count :item/unit) (kit :equipment/ammo-20-rounds))))
            (is (= ["1d12" 30] ((juxt :damage/dice :magazine/rounds)
                                (catalog (:item/definition (kit :weapon/combat-rifle))))))
            (is (= 71 (:section/page (catalog (:item/definition (kit :equipment/compad)))))))))
      (finally (d/close conn)))))
