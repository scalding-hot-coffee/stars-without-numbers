(ns com.shc.stars-without-numbers.characters-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [is testing]]
            [com.shc.stars-without-numbers.characters :as characters]
            [com.shc.stars-without-numbers.db :as db]
            [com.shc.stars-without-numbers.gameplay :as gameplay]
            [com.shc.stars-without-numbers.gameplay.character-creation :as creation]
            [com.shc.stars-without-numbers.gameplay.characters :as saved]
            [datalevin.core :as d]))

(defn check-campaign [publication path]
  (let [id (random-uuid)
        hero {:character/id id :character/name "Rin" :character/goal "Make it home"
              :character/class :class/adventurer :character/level 1
              :character/background :background/pilot
              :character/partial-classes #{:class/partial-psychic :class/partial-expert}
              :character/attributes {:attribute/strength 8 :attribute/dexterity 14}
              :character/skills {:skill/pilot 0 :skill/telepathy 0}
              :character/foci {:focus/gunslinger 1}
              :character/armor :armor/woven-body-armor
              :character/weapons #{:weapon/laser-rifle}
              :character/inventory [{:item/definition :equipment/compad :item/count 2}
                                    {:item/definition :weapon/laser-rifle :item/count 1}
                                    {:item/definition :equipment/compad :item/count 1}]}
        other (assoc hero :character/id (random-uuid))
        revised (-> hero
                    (dissoc :character/goal :character/armor)
                    (assoc :character/name "Rin II" :character/skills {:skill/pilot 1}
                           :character/weapons #{} :character/foci {} :character/inventory []))
        conn (db/connect-campaign path publication)
        root (fn [c] (:db/id (d/entity (d/db c) [:character/id id])))
        initial
        (try
          (is (nil? (characters/load-character conn id)))
          (is (= id (characters/save-character! conn hero)))
          (is (= hero (characters/load-character conn id)))
          (let [snapshot (d/db conn)
                facts (count (d/datoms snapshot :eav))
                rows (set (d/datoms snapshot :eav (root conn)))]
            (is (= id (characters/save-character! conn hero)))
            (is (= rows (set (d/datoms (d/db conn) :eav (root conn)))))
            (is (= facts (count (d/datoms (d/db conn) :eav)))))
          (characters/save-character! conn other)
          (testing "Join saved state to the catalog with only a UUID"
            (let [snapshot (d/db conn) input {:character/id id}
                  skills (:collection/items (saved/learned-skills snapshot input))]
              (is (= #{#'saved/class-abilities #'saved/inventory #'saved/learned-skills}
                     (set (gameplay/query-vars {:query/source :campaign}))))
              (is (= #{["Pilot" 0] ["Telepathy" 0]} (set (map (juxt :skill/name :skill/level) skills))))
              (is (every? (comp seq :skill/description) skills))
              (is (= #{:class/adventurer :class/partial-expert :class/partial-psychic}
                     (set (map :ability/class (:collection/items (saved/class-abilities snapshot input))))))
              (is (= [["Compad" 2] ["Laser Rifle" 1] ["Compad" 1]]
                     (mapv (juxt :item/label :item/count) (:collection/items (saved/inventory snapshot input)))))
              (is (= #{[:attribute/dexterity 14 :focus/gunslinger 1]}
                     (d/q '[:find ?attr ?value ?focus ?level
                            :in $ ?id
                            :where
                            [?pc :character/id ?id]
                            [?pc :character/attributes ?score]
                            [?score :score/attribute ?a]
                            [?a :db/ident ?attr]
                            [(= ?attr :attribute/dexterity)]
                            [?score :attributes/attribute-score ?value]
                            [?pc :character/foci ?pick]
                            [?pick :selection/focus ?f]
                            [?f :db/ident ?focus]
                            [?pick :focus/level ?level]] snapshot id)))))
          (testing "Invalid changes cannot erase an existing snapshot"
            (doseq [bad [{:character/background :background/missing}
                         {:character/background :skill/pilot}
                         {:character/class :class/partial-psychic}
                         {:character/partial-classes #{:class/partial-expert :class/partial-warrior :class/partial-psychic}}
                         {:character/skills {:skill/missing 0}}
                         {:character/inventory [{:item/definition :weapon/laser-rifle :item/count 0}]}
                         {:character/attack 7}]]
              (is (thrown? clojure.lang.ExceptionInfo (characters/save-character! conn (merge hero bad))))
              (is (= hero (characters/load-character conn id)))))
          (let [eid (root conn)
                children (mapv :v (mapcat #(d/datoms (d/db conn) :eav eid %)
                                          [:character/skills :character/attributes :character/foci :character/inventory]))]
            (characters/save-character! conn revised)
            (is (every? #(empty? (d/datoms (d/db conn) :eav %)) children))
            eid)
          (finally (d/close conn)))]
    (testing "Reopen independently of the publication and reuse the existing gameplay functions"
      (let [campaign (db/connect-campaign path (io/file path "absent"))]
        (try
          (is (= initial (root campaign)))
          (is (= revised (characters/load-character campaign id)))
          (is (= other (characters/load-character campaign (:character/id other))))
          (is (= {:collection/items []} (saved/inventory (d/db campaign) revised)))
          (is (= 11 (:armor/ac (creation/armor-class (d/db campaign) (characters/load-character campaign id)))))
          (is (= #{[id 1] [(:character/id other) 0]}
                 (d/q '[:find ?uuid ?level
                        :where
                        [?pc :character/id ?uuid] [?pc :character/skills ?row]
                        [?row :selection/skill ?s] [?s :db/ident :skill/pilot]
                        [?row :skill/level ?level]] (d/db campaign))))
          (finally (d/close campaign)))))
    (let [source (db/connect-resources publication)]
      (try
        (is (nil? (:character/id (d/schema source))))
        (is (thrown? clojure.lang.ExceptionInfo (characters/save-character! source hero)))
        (finally (d/close source))))))
