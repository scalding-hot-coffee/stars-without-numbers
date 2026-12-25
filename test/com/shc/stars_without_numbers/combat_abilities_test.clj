(ns com.shc.stars-without-numbers.combat-abilities-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.systems :as systems]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest common-actions-in-combat
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            actions (:collection/items (systems/combat-actions snapshot))
            grants (:collection/items (systems/combat-action-abilities snapshot))
            by-owner (group-by :ability/combat-action grants)]
        (is (= 11 (count actions) (count by-owner)))
        (is (= 12 (count grants) (count (set (map :db/ident grants)))))
        (doseq [{:combat-action/keys [abilities activation description] :db/keys [ident]} actions]
          (let [effects (sort-by :ability/order (by-owner ident))]
            (is (seq effects))
            (is (= abilities (set (map :db/ident effects))))
            (is (= (range 1 (inc (count effects))) (map :ability/order effects)))
            (is (= description (str/join " " (keep identity (cons activation (map :ability/description effects))))))))
        (testing "A single Main Action pays for two independently expiring effects"
          (is (= #{:combat-action/make-a-snap-attack :combat-action/total-defense}
                 (set (map :db/ident (filter :combat-action/spends-main? actions)))))
          (is (not-any? :combat-action/spends-main? grants))
          (is (= #{[:ability/shock-immunity :duration/current-round]
                   [:ability/armor :duration/until-next-turn]}
                 (d/q '[:find ?type ?duration
                        :in [?action ...] [?grant ...]
                        :where
                        [(get ?action :db/ident) ?owner]
                        [(= ?owner :combat-action/total-defense)]
                        [(get ?action :combat-action/spends-main?)]
                        [(get ?action :combat-action/abilities) ?refs]
                        [(get ?grant :db/ident) ?id]
                        [(contains? ?refs ?id)]
                        [(get ?grant :ability/type) ?type]
                        [(get ?grant :ability/duration) ?duration]]
                      actions grants)))
          (let [[shock armor] (sort-by :ability/order (by-owner :combat-action/total-defense))]
            (is (true? (:melee/shock-immunity? shock)))
            (is (nil? (:armor/ac-bonus shock)))
            (is (= 2 (:armor/ac-bonus armor)))
            (is (nil? (:melee/shock-immunity? armor)))
            (is (every? #(empty? (select-keys % [:defense/ac-bonus :defense/until-next-turn?
                                                 :defense/melee-shock-immunity-rounds]))
                        [shock armor]))))
        (testing "A Snap Attack spends one Main Action for either attack, with one penalty"
          (let [snap (first (by-owner :combat-action/make-a-snap-attack))]
            (is (= [1 -4 true] ((juxt :attack/count :attack/modifier :attack/simultaneous-snap-attacks?) snap)))
            (is (= #{["Make a Melee Attack" :action/instant] ["Make a Ranged Attack" :action/instant]}
                   (d/q '[:find ?choice ?timing
                          :in [?owner ...] ?grant [?option ...]
                          :where
                          [(get ?grant :ability/combat-action) ?id]
                          [(get ?owner :db/ident) ?id]
                          [(get ?owner :combat-action/spends-main?)]
                          [(get ?owner :combat-action/accepts-pending-main?)]
                          [(get ?owner :combat-action/readied?)]
                          [(get ?owner :combat-action/type) ?timing]
                          [(get ?grant :attack/options) ?options]
                          [(get ?option :db/ident) ?ref]
                          [(contains? ?options ?ref)]
                          [(get ?option :combat-action/name) ?choice]]
                        actions snap actions)))))
        (testing "The ranged weapon restriction and penalty share a melee trigger"
          (let [ranged (first (by-owner :combat-action/make-a-ranged-attack))]
            (is (= [:melee/armed-enemy-in-range false -4]
                   ((juxt :melee/trigger :melee/two-handed-ranged? :melee/one-handed-or-thrown-penalty) ranged)))
            (is (nil? (:attack/modifier ranged))))))
      (finally (d/close conn)))))
