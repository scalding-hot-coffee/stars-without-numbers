(ns com.shc.stars-without-numbers.ship-loadouts-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.starships :as ships]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest example-ship-loadouts
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            hulls (:collection/items (ships/hull-crew snapshot))
            fittings (:collection/items (ships/ship-fitting-effects snapshot))
            weapons (:collection/items (ships/ship-weapon-qualities snapshot))
            defenses (:collection/items (ships/ship-defense-effects snapshot))
            catalog (set (map :db/ident (concat fittings weapons defenses)))
            examples (:collection/items (ships/example-starships snapshot))
            by-id (into {} (map (juxt :db/ident identity)) examples)
            installations (mapcat :ship/loadout examples)]
        (is (= [45 19 9] (mapv count [fittings weapons defenses])))
        (testing "Catalog owners retain descriptions, prices and scaling units"
          (is (every? :hull/description hulls))
          (is (every? :ship-weapon/description weapons))
          (is (every? (comp pos-int? :ship/credits) examples))
          (is (= [500000 2500] ((juxt :ship-weapon/credits :ammo/credits-per-round)
                                (first (filter #(= :ship-weapon/torpedo-launcher (:db/ident %)) weapons)))))
          (is (= [0.5 true] ((juxt :fitting/base-mass :fitting/scale-mass?)
                             (first (filter #(= :ship-fitting/workshop (:db/ident %)) fittings))))))
        (testing "Sensors use two independent columns and printed roll 16 stays ambiguous"
          (let [rows (:table/rows (ships/sensor-modifiers snapshot))
                mishaps (:table/rows (ships/spike-drill-mishaps snapshot))]
            (is (= {:observer 8 :target 6} (frequencies (map :sensor/side rows))))
            (is (contains? rows {:sensor/side :target :sensor/modifier 2
                                 :sensor/circumstance "Avoiding planetary population centers"}))
            (is (= 2 (count (filter #(= 16 (:table/roll %)) mishaps))))
            (is (every? #(= #{:table/roll :row/mishap} (set (keys %))) mishaps))))
        (is (= 73 (count catalog)))
        (is (= 10 (count examples) (count by-id)))
        (is (= 88 (count installations)))
        (is (every? catalog (map :installation/component installations)))
        (is (every? #(pos-int? (or (:installation/count %) (:cargo/tons %))) installations))
        (testing "A fitted ship points to its base hull and retains its own stats"
          (let [by-hull (into {} (map (juxt :db/ident identity)) hulls)]
            (is (= 12 (count by-hull)))
            (doseq [ship examples]
              (is (= ((juxt :ship/name :ship/hull-class) ship)
                     ((juxt :hull/type :hull/class) (by-hull (:ship/hull ship))))))
            (is (= ["300/1,500" "200/1,500"]
                   [(:hull/crew (by-hull :hull-type/carrier)) (:ship/crew (by-id :ship/carrier))]))))
        (testing "Positions are local to each printed list, including gaps for stock drives and ammunition"
          (doseq [ship examples
                  :let [entries (:ship/loadout ship)]]
            (is (= (count entries) (count (set (map (juxt :installation/category :installation/order) entries)))))
            (doseq [{:installation/keys [label category order]} entries]
              (is (= label (nth (mapcat #(str/split % #", (?![^()]*\))") (category ship)) (dec order)))))))
        (testing "Generic Fighters remain a printed label without a link to Strike Fighter"
          (is (= #{["Fighters" nil] ["Shuttle" :ship/shuttle] ["Corvettes" :ship/corvette]}
                 (set (map (juxt :bay/craft :bay/ship) (filter :bay/craft installations)))))
          (is (= #{["Battleship" "Shuttle" 1] ["Carrier" "Corvette" 5]}
                 (d/q '[:find ?parent ?carried ?quantity
                        :in [?host ...] [?craft ...]
                        :where
                        [(get ?host :ship/name) ?parent]
                        [(get ?host :ship/loadout) ?items]
                        [(seq ?items) [?bay ...]]
                        [(get ?bay :bay/ship) ?id]
                        [(get ?craft :db/ident) ?id]
                        [(get ?craft :ship/name) ?carried]
                        [(get ?bay :installation/count) ?quantity]]
                      examples examples))))
        (testing "Plural labels resolve to the same weapon definition as singular labels"
          (is (= #{["Corvette" 2 4] ["Heavy Frigate" 2 4] ["Bulk Freighter" 1 3] ["Patrol Boat" 1 4]}
                 (d/q '[:find ?name ?count ?bonus
                        :in [?ship ...] [?weapon ...]
                        :where
                        [(get ?ship :ship/name) ?name]
                        [(get ?ship :ship/loadout) ?items]
                        [(seq ?items) [?item ...]]
                        [(get ?item :installation/component) ?id]
                        [(get ?weapon :db/ident) ?id]
                        [(get ?weapon :ship-weapon/name) ?title]
                        [(= ?title "Plasma Beam")]
                        [(get ?item :installation/count) ?count]
                        [(get ?item :installation/hit-bonus) ?bonus]]
                      examples weapons))))
        (testing "The stock drive isn't an upgrade, and ammunition isn't a launcher count"
          (is (= 1 (:ship/drive-rating (by-id :ship/shuttle))))
          (is (= #{:ship-fitting/atmospheric-configuration :ship-fitting/extended-life-support
                    :ship-fitting/cargo-space}
                 (set (map :installation/component (:ship/loadout (by-id :ship/shuttle))))))
          (let [heavy (by-id :ship/heavy-frigate)
                launcher (first (filter #(= :ship-weapon/torpedo-launcher (:installation/component %))
                                        (:ship/loadout heavy)))]
            (is (= [1 "AP 20, Ammo 4"] ((juxt :installation/count :installation/qualities) launcher)))
            (is (= #{#:ammunition{:label "16 Torpedoes" :rounds 16 :weapon :ship-weapon/torpedo-launcher}}
                   (:ship/ammunition heavy)))))
        (testing "Tons and carried craft retain their original units and labels"
          (is (= #{6 60 160 200 1000 3400} (set (keep :cargo/tons installations))))
          (is (= "3,400 tons of cargo space" (last (:ship/fittings (by-id :ship/bulk-freighter)))))
          (is (= #{[:ship-fitting/ship-bay-fighter 20 "Fighters"]
                   [:ship-fitting/ship-bay-frigate 5 "Corvettes"]}
                 (set (map (juxt :installation/component :installation/count :bay/craft)
                           (filter :bay/craft (:ship/loadout (by-id :ship/carrier)))))))))
      (finally (d/close conn)))))
