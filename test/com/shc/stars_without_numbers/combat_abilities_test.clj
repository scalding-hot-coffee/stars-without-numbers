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
            by-id (into {} (map (juxt :db/ident identity)) actions)
            by-owner (group-by :ability/combat-action grants)
            attack (systems/attack-rules snapshot)
            modifiers (systems/hit-roll-modifiers snapshot)]
        (is (= 15 (count actions) (count by-owner)))
        (is (= 16 (count grants) (count (set (map :db/ident grants)))))
        (doseq [{:combat-action/keys [abilities activation description] :db/keys [ident]} actions]
          (let [effects (sort-by :ability/order (by-owner ident))]
            (is (seq effects))
            (is (= abilities (set (map :db/ident effects))))
            (is (= (range 1 (inc (count effects))) (map :ability/order effects)))
            (is (not (str/blank? description)))
            (if activation
              (is (= description (str/join " " (cons activation (map :ability/description effects)))))
              (is (not-any? :ability/description effects)))))
        (testing "The continuation on page 51 includes an On Turn action and holding an action"
          (is (= #{[:combat-action/pick-up-an-item :action/move]
                   [:combat-action/stand-up :action/move]
                   [:combat-action/go-prone :action/on-turn]
                   [:combat-action/hold-an-action :action/move]}
                 (set (map (juxt :db/ident :combat-action/timing)
                           (filter #(= 51 (:section/page %)) actions)))))
          (is (= [:action/instant :duration/current-round true]
                 ((juxt :hold/release-action :ability/duration :hold/resolves-before-trigger?)
                  (first (by-owner :combat-action/hold-an-action)))))
          (is (= (:db/ident modifiers) (:prone/modifiers (first (by-owner :combat-action/go-prone)))
                 (:attack/modifiers attack)))
          (is (= "Hit Roll Modifiers" (:table/name modifiers)))
          (is (= #{[true 2] [false -2]}
                 (set (map (juxt :hit-roll/adjacent? :hit-roll/modifier)
                           (filter :hit-roll/target-prone? (:table/rows modifiers)))))))
        (testing "Actions borrow the general attack and movement rules"
          (is (= :swn.rule/shock (:shock/rule attack)))
          (is (false? (:damage/npc-add-modifier? attack)))
          (is (true? (:damage/pc-add-modifier? attack)))
          (doseq [id [:combat-action/make-a-melee-attack :combat-action/make-a-ranged-attack]]
            (is (= (:db/ident attack) (:attack/rule (first (by-owner id))))))
          (is (not-any? :shock/minimum-hit-damage? (cons attack grants)))
          (is (= :action/move (:combat-action/timing (by-id :combat-action/run))))
          (is (not-any? :movement/meters grants))
          (is (= [:weapon/small-primitive-weapon :weapon/medium-primitive-weapon false]
                 ((juxt :club-up/pistol-weapon :club-up/rifle-weapon :club-up/shock?)
                  (first (by-owner :combat-action/club-up-a-weapon))))))
        (testing "Execution does not impose the sniper check on adjacent targets"
          (let [{:execution/keys [prepared helpless]} (systems/execution-attack-rules snapshot)]
            (is (= [:skill/shoot 6 8 10]
                   ((juxt :execution/skill :execution/point-blank-difficulty
                          :execution/normal-difficulty :execution/extreme-difficulty)
                    (:execution/sniper prepared))))
            (is (= [true false] ((juxt :execution/automatic-hit? :execution/may-close-this-round?)
                                 (:execution/melee prepared))))
            (is (= [true :injury/mortal] ((juxt :execution/automatic-hit? :execution/outcome) helpless)))
            (is (not-any? :execution/skill [prepared (:execution/melee prepared) helpless]))))
        (testing "A single Main Action pays for two independently expiring effects"
          (is (= #{:combat-action/make-a-snap-attack :combat-action/total-defense}
                 (set (map :db/ident (filter :combat-action/cost actions)))))
          (is (= [:action/main :action/main] (sort (keep :combat-action/cost actions))))
          (is (not-any? :combat-action/cost grants))
          (is (= #{[:ability/shock-immunity :duration/current-round]
                   [:ability/armor :duration/until-next-turn]}
                 (d/q '[:find ?type ?duration
                        :in [?action ...] [?grant ...]
                        :where
                        [(get ?action :db/ident) ?owner]
                        [(= ?owner :combat-action/total-defense)]
                        [(get ?action :combat-action/cost)]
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
                          [(get ?owner :combat-action/cost)]
                          [(get ?owner :combat-action/accepts-pending-main?)]
                          [(get ?owner :combat-action/readied?)]
                          [(get ?owner :combat-action/timing) ?timing]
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
