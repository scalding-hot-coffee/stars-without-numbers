(ns com.shc.stars-without-numbers.psionic-abilities-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.psionics :as psi]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest psionic-abilities
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            grants (:collection/items (psi/psionic-abilities snapshot))
            by-id (into {} (map (juxt :db/ident identity)) grants)
            by-source (group-by (juxt :ability/technique :ability/level) grants)
            levels (:collection/items (psi/core-technique-levels snapshot))
            techniques (:collection/items (psi/techniques snapshot))]
        (testing "Every level and technique can be reconstructed in printed order"
          (is (= 30 (count levels)))
          (is (= 63 (count techniques)))
          (is (= 93 (count by-source)))
          (is (= 118 (count grants) (count by-id)))
          (is (not-any? (some-fn :technique/action :technique/duration) grants))
          (is (not-any? #(= :ability/power (:ability/type %)) grants))
          (doseq [{:ability/keys [technique level order requires-ability]} grants
                  :when requires-ability
                  :let [parent (by-id requires-ability)]]
            (is (= [technique level] ((juxt :ability/technique :ability/level) parent)))
            (is (< (:ability/order parent) order)))
          (is (= grants (edn/read-string (pr-str grants))))
          (doseq [row (concat levels techniques)
                  :let [id (or (:db/ident row) (:technique-level/technique row))
                        key [id (:technique/level row)]
                        items (sort-by :ability/order (by-source key))
                        text (or (:technique-level/text row) (:technique/description row))]]
            (is (= (range 1 (inc (count items))) (map :ability/order items)) (str key))
            (if (or (= 1 (count items)) (= :technique/telekinetic-manipulation id))
              (is (not-any? :ability/description items) (str key))
              (is (= text (str/join (if (= id :technique/telekinetic-armory) "\n\n" " ")
                                    (map :ability/description items))) (str key))))
          (is (= 34 (count (keep :ability/description grants)))))
        (testing "Reading order includes the disciplines, every power and the consequences of torching"
          (let [rows (:sections/items (psi/psionics-rules snapshot))
                rule (:torching/rule (psi/torching-actions snapshot))
                table (psi/torching-table snapshot)]
            (is (= (set (range 29 44)) (set (map :section/page rows))))
            (is (= (set (map :db/ident (:collection/items (psi/disciplines snapshot))))
                   (set (keep :section/discipline rows))))
            (is (= (set (map first (keys by-source))) (set (keep :section/technique rows))))
            (is (= (:db/ident table) (:torching/table rule) (some :section/table rows)))
            (is (= 6 (count (:table/rows table))))
            (is (str/includes? (:rule/description rule) "Feral psychics"))
            (is (not (str/includes? (:rule/description rule) "d6 Torching Result")))))
        (testing "A single augmentation pays for the bonus and temporary HP"
          (let [[activation bonus hp] (sort-by :ability/order
                                                (by-source [:technique/holistic-optimization-patterning 4]))]
            (is (= [:action/on-turn :effort/day 2 :duration/scene 1 true]
                   ((juxt :ability/action :effort/commitment :strain/target :ability/duration
                          :technique/uses-per-target-per-scene :optimization/self-or-touched-ally?) activation)))
            (is (= [2 #{:attribute/strength :attribute/dexterity} #{:roll/skill :roll/hit :roll/damage}]
                   ((juxt :optimization/bonus :optimization/attributes :optimization/rolls) bonus)))
            (is (= [20 true] ((juxt :optimization/temporary-hp :optimization/temporary-hp-spent-first?) hp)))
            (is (= (:db/ident activation) (:ability/requires-ability bonus) (:ability/requires-ability hp)))
            (is (not-any? (some-fn :effort/commitment :ability/action :strain/target) [bonus hp]))))
        (testing "Slip Field distinguishes a failed save, a driver's check and successful save immunity"
          (let [[field fall vehicle immunity] (sort-by :ability/order (by-source [:technique/slip-field 2]))]
            (is (= [:action/main :effort/scene 10]
                   ((juxt :ability/action :effort/commitment :slip/diameter-meters) field)))
            (is (= [:save/failure :save/evasion true false 1]
                   ((juxt :ability/condition :technique/save :slip/failed-save-prone?
                          :slip/can-stand? :slip/meters-per-move) fall)))
            (is (= [:check/failure true :attribute/dexterity :skill/pilot 8 :skill/telekinesis 1 true]
                   ((juxt :ability/condition :slip/ground-vehicle-only? :slip/driver-attribute
                          :slip/driver-skill :slip/driver-difficulty-base :slip/driver-difficulty-skill
                          :slip/forward-rounds :slip/crashes-into-obstacles?) vehicle)))
            (is (= [:save/success :save/evasion :ability/immunity :duration/scene true]
                   ((juxt :ability/condition :technique/save :ability/type
                          :ability/duration :slip/this-technique-only?) immunity)))
            (is (not-any? :effort/commitment [fall vehicle immunity]))))
        (testing "Movement cancels the Ram. Its damage is limited to the remaining target category."
          (let [[ram vehicle breach damage] (sort-by :ability/order (by-source [:technique/telekinetic-ram 3]))]
            (is (= [:action/main :effort/scene :round/end-of-next true]
                   ((juxt :ability/action :effort/commitment :ram/detonation :ram/disrupted-by-movement?) ram)))
            (is (= [:ram/immobile-civilian-vehicle :ability/destroy-vehicle]
                   ((juxt :ability/condition :ability/type) vehicle)))
            (is (= [:ram/below-hardened-fortification 5]
                   ((juxt :ability/condition :ram/breach-meters) breach)))
            (is (= [:ram/other-target "5d12" true]
                   ((juxt :ability/condition :damage/dice :ram/heavy-weapon?) damage)))
            (is (not-any? :damage/dice [ram vehicle breach]))
            (is (not-any? :effort/commitment [vehicle breach damage]))))
        (testing "Psychic Refinement adds Effort but replaces the save bonus"
          (doseq [[level save effort] [[0 2 0] [1 2 1] [2 3 1] [3 3 2] [4 3 2]]]
            (is (= [save effort]
                   (d/q '[:find [(max ?save) (sum ?effort)]
                          :with ?level
                          :in [?grant ...] ?cap
                          :where
                          [(get ?grant :ability/technique) ?source]
                          [(= ?source :technique/psychic-refinement)]
                          [(get ?grant :ability/level) ?level]
                          [(<= ?level ?cap)]
                          [(get ?grant :refinement/psionic-save-bonus 0) ?save]
                          [(get ?grant :psychic/effort-bonus 0) ?effort]]
                        grants level))
                (str level)))
          (is (= 1 (:refinement/inspection-rounds (by-id :ability/psychic-refinement-2-inspection))))
          (is (false? (:ability/cumulative? (by-id :ability/psychic-refinement-2-psionic-save))))
          (is (true? (:ability/cumulative? (by-id :ability/psychic-refinement-3-effort)))))
        (testing "Both Teratic Overload choices share one target limit"
          (let [[ability] (by-source [:technique/teratic-overload 3])]
            (is (= [1 1 :save/physical]
                   ((juxt :ability/option-picks :technique/uses-per-target-per-scene :technique/save) ability)))
            (is (not (contains? ability :effort/commitment)))
            (is (= #{{:effort/commitment :effort/scene :overload/covert? false
                      :damage/per-skill-level "1d6" :damage/failed-save-multiplier 3}
                     {:effort/commitment :effort/day :overload/covert? true :damage/hp 0}}
                   (:ability/options ability)))))
        (testing "Optional armor shares the weapons commitment. Negating a hit spends additional Effort."
          (is (= #{[:ability/telekinetic-armory-1-weapons :effort/maintained :none]
                   [:ability/stutterjump-3-armor :effort/maintained :effort/day]}
                 (d/q '[:find ?base ?cost ?extra
                        :in [?grant ...] ?index
                        :where
                        [(get ?grant :ability/technique) ?id]
                        [(contains? #{:technique/telekinetic-armory :technique/stutterjump} ?id)]
                        [(get ?grant :ability/requires-ability) ?base]
                        [(get ?index ?base) ?active]
                        [(get ?active :effort/commitment) ?cost]
                        [(get ?grant :effort/commitment :none) ?extra]]
                      grants by-id)))
          (is (= [true 15 :skill/telekinesis]
                 ((juxt :ability/optional? :armor/base-ac :armor/bonus-skill)
                  (by-id :ability/telekinetic-armory-1-armor))))))
      (finally (d/close conn)))))

(defn check-game [game]
  (testing "Pre-core rules remain accessible independently of the core technique"
    (is (= #{[:discipline/precognition :technique/oracle "Bending the Future" 36]
             [:discipline/biopsionics :technique/psychic-succor "System Strain" 32]
             [:discipline/telepathy :technique/telepathic-contact "Using and Detecting Telepathy" 40]}
           (d/q '[:find ?discipline ?core ?title ?page
                  :where
                  [?d :discipline/rule ?rule]
                  [?d :db/ident ?discipline]
                  [?d :discipline/core ?technique]
                  [?technique :db/ident ?core]
                  [?rule :rule/name ?title]
                  [?rule :section/page ?page]
                  [?rule :rule/description _]] game))))
  (testing "Tissue Integrity Field inherits the target cost once from Psychic Succor"
    (is (= #{[1 2 :attribute/constitution]}
           (d/q '[:find ?normal ?wounded ?attribute
                  :where
                  [?field :db/ident :technique/tissue-integrity-field]
                  [?grant :ability/technique ?field]
                  [?grant :technique/augments ?base]
                  [?base :strain/target ?normal]
                  [?base :strain/mortally-wounded ?wounded]
                  [?base :strain/rule ?rule]
                  [?discipline :discipline/core ?base]
                  [?discipline :discipline/rule ?rule]
                  [?rule :db/ident :swn.rule/system-strain]
                  [?rule :strain/maximum-attribute ?attr]
                  [?attr :db/ident ?attribute]
                  (not [?grant :strain/rule _])] game))))
  (testing "System Reset Inductor preserves permanent costs and maximizes strain later"
    (is (= #{[true 48]}
           (d/q '[:find ?temporary-only ?hours
                  :where
                  [?item :db/ident :artifact/system-reset-inductor]
                  [?item :strain/rule ?rule]
                  [?rule :db/ident :swn.rule/system-strain]
                  [?item :strain/clears-nonpermanent? ?temporary-only]
                  [?item :strain/maximum-after-hours ?hours]] game))))
  (testing "Psychic Refinement at level 3 has two distinct Effort grants and a replacement save bonus"
    (is (= 2 (d/q '[:find (sum ?bonus) .
                    :with ?grant
                    :where
                    [?technique :db/ident :technique/psychic-refinement]
                    [?grant :ability/technique ?technique]
                    [?grant :ability/level ?level]
                    [(<= ?level 3)]
                    [?grant :ability/cumulative? true]
                    [?grant :psychic/effort-bonus ?bonus]] game)))
    (is (= 3 (d/q '[:find (max ?bonus) .
                    :where
                    [?technique :db/ident :technique/psychic-refinement]
                    [?grant :ability/technique ?technique]
                    [?grant :ability/level ?level]
                    [(<= ?level 3)]
                    [?grant :ability/cumulative? false]
                    [?grant :refinement/psionic-save-bonus ?bonus]] game))))
  (testing "One On Turn activation grants both the physical roll bonus and temporary HP"
    (is (= #{[:attribute/strength 2 20 :effort/day 2 1] [:attribute/dexterity 2 20 :effort/day 2 1]}
           (d/q '[:find ?attribute ?bonus ?hp ?effort ?strain ?limit
                  :where
                  [?technique :db/ident :technique/holistic-optimization-patterning]
                  [?activation :ability/technique ?technique]
                  [?activation :ability/action ?action]
                  [?action :db/ident :action/on-turn]
                  [?activation :ability/duration :duration/scene]
                  [?activation :effort/commitment ?effort]
                  [?activation :strain/target ?strain]
                  [?activation :technique/uses-per-target-per-scene ?limit]
                  [?roll :ability/requires-ability ?activation]
                  [?roll :optimization/bonus ?bonus]
                  [?roll :optimization/attributes ?attr]
                  [?attr :db/ident ?attribute]
                  [?health :ability/requires-ability ?activation]
                  [?health :optimization/temporary-hp ?hp]
                  [?health :optimization/temporary-hp-spent-first? true]] game))))
  (testing "Slip Field grants immunity on a successful save and tests a ground vehicle driver separately"
    (is (= #{[:save/evasion :duration/scene]}
           (d/q '[:find ?save ?duration
                  :where
                  [?technique :db/ident :technique/slip-field]
                  [?field :ability/technique ?technique]
                  [?fall :ability/requires-ability ?field]
                  [?fall :ability/condition :save/failure]
                  [?fall :slip/failed-save-prone? true]
                  [?fall :technique/save ?s]
                  [?immune :ability/requires-ability ?field]
                  [?immune :ability/condition :save/success]
                  [?immune :ability/type :ability/immunity]
                  [?immune :technique/save ?s]
                  [?s :db/ident ?save]
                  [?immune :ability/duration ?duration]] game)))
    (is (= #{[:attribute/dexterity :skill/pilot 11 1]}
           (d/q '[:find ?attr ?skill ?difficulty ?rounds
                  :in $ ?telekinesis
                  :where
                  [?technique :db/ident :technique/slip-field]
                  [?driver :ability/technique ?technique]
                  [?driver :ability/condition :check/failure]
                  [?driver :slip/ground-vehicle-only? true]
                  [?driver :slip/driver-attribute ?a]
                  [?a :db/ident ?attr]
                  [?driver :slip/driver-skill ?s]
                  [?s :db/ident ?skill]
                  [?driver :slip/driver-difficulty-base ?base]
                  [?driver :slip/driver-difficulty-skill ?scaling]
                  [?scaling :db/ident :skill/telekinesis]
                  [(+ ?base ?telekinesis) ?difficulty]
                  [?driver :slip/forward-rounds ?rounds]
                  [?driver :slip/crashes-into-obstacles? true]] game 3))))
  (testing "Ram resolves according to the stationary target at detonation"
    (is (= #{[:ram/immobile-civilian-vehicle :ability/destroy-vehicle]
             [:ram/below-hardened-fortification :ability/breach]
             [:ram/other-target :ability/damage]}
           (d/q '[:find ?target ?outcome
                  :where
                  [?technique :db/ident :technique/telekinetic-ram]
                  [?ram :ability/technique ?technique]
                  [?ram :ram/detonation :round/end-of-next]
                  [?ram :ram/disrupted-by-movement? true]
                  [?grant :ability/requires-ability ?ram]
                  [?grant :ability/condition ?target]
                  [?grant :ability/type ?outcome]] game)))))
