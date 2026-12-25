(ns com.shc.stars-without-numbers.class-choices-test
  (:require [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.character-creation :as character]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest adventurer-choices
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            classes (:collection/items (character/classes snapshot))
            options (:collection/items (character/partial-classes snapshot))
            abilities (:collection/items (character/class-abilities snapshot))
            by-id (into {} (map (juxt :db/ident identity)) abilities)
            choice (by-id :ability/adventurer-partial-classes)]
        (testing "Only one direct ability belongs to Adventurer"
          (is (= #{[:class/expert 3] [:class/warrior 3] [:class/psychic 3] [:class/adventurer 1]}
                 (set (d/q '[:find ?id (count ?ref)
                             :in [?profile ...] ?index
                             :where
                             [(get ?profile :db/ident) ?id]
                             [(get ?profile :class/abilities) [?ref ...]]
                             [(get ?index ?ref) ?ability]
                             [(get ?ability :ability/class) ?owner]
                             [(= ?id ?owner)]]
                           classes by-id))))
          (is (= #{:class/partial-expert :class/partial-psychic :class/partial-warrior}
                 (:ability/partial-classes choice) (set (map :db/ident options))))
          (is (= 2 (:ability/picks choice))))
        (testing "Only two distinct, eligible selections grant abilities"
          (doseq [[picks expected]
                  [[[:class/partial-expert :class/partial-psychic]
                    #{[:ability/partial-expert-focus] [:ability/partial-expert-skill-point]
                      [:ability/partial-psychic-bonus-skills] [:ability/partial-psychic-effort]}]
                   [[:class/partial-warrior :class/partial-warrior] #{}]
                   [[:class/partial-expert :class/warrior] #{}]
                   [[:class/partial-expert :class/partial-warrior :class/partial-psychic] #{}]]]
            (is (= expected
                   (d/q '[:find ?grant
                          :in ?choice ?selected [?option ...]
                          :where
                          [(get ?choice :ability/partial-classes) ?allowed]
                          [(get ?choice :ability/picks) ?required]
                          [(set ?selected) ?unique]
                          [(count ?selected) ?n]
                          [(count ?unique) ?distinct]
                          [(= ?n ?required ?distinct)]
                          [(every? ?allowed ?unique)]
                          [(get ?option :db/ident) ?id]
                          [(contains? ?unique ?id)]
                          [(get ?option :class/abilities) [?grant ...]]]
                        choice picks options)) (str picks))))
        (testing "First-level Warrior and Partial Warrior each add two HP once"
          (is (= #{[:class/warrior "1d6+2" "1d6" 7] [:class/adventurer "1d6" "1d6" 7]}
                 (d/q '[:find ?id ?printed ?die ?hp
                        :in [?class ...] ?index ?partial ?face ?con
                        :where
                        [(get ?class :db/ident) ?id]
                        [(get ?class :class/printed-hp-roll) ?printed]
                        [(get ?class :class/starting-hp-roll) ?die]
                        [(get ?class :class/hp-minimum) ?minimum]
                        (or-join [?id ?class ?partial ?owner]
                          (and [(= ?id :class/warrior)] [(identity ?class) ?owner])
                          (and [(= ?id :class/adventurer)] [(identity ?partial) ?owner]))
                        [(get ?owner :class/abilities) [?ref ...]]
                        [(get ?index ?ref) ?grant]
                        [(get ?grant :ability/hp-per-level) ?bonus]
                        [(+ ?face ?con ?bonus) ?total]
                        [(max ?minimum ?total) ?hp]]
                      classes by-id (first (filter #(= :class/partial-warrior (:db/ident %)) options)) 4 1)))))
      (finally (d/close conn)))))
