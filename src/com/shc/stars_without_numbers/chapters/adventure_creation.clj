(ns com.shc.stars-without-numbers.chapters.adventure-creation
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource paragraphs prose dice-table running-head chapter-rules stat-table
                     column-rolls linked-rolls]]))

(comment
  ;; Evaluate these forms once, then reuse db in the examples below.
  (require '[com.shc.stars-without-numbers.db :as rulebook])
  (def conn (rulebook/connect))
  (def db (d/db conn)))

(comment
  ;; Close the connection when you're done.
  (d/close conn))

;;; Adventure Creation

(defn adventure-creation-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [173 191] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Adventure Creation"}
  [db]
  (resource #'adventure-creation-rules :sections/items
            (chapter-rules db #"(?ms)^(ADVENTURE CREATION\n.*?)^XENOBESTIARY$" 173
                           (str "ADVENTURE CREATION|Identify Your Needs|Choose Ingredients|Assemble the Outline|"
                                "Fleshing It Out|Polish It Up|Creating Filler Adventures|Adventure Rewards|"
                                "Rewarding Credits|Rewarding Ships and Major Items|Rewarding Experience Points|Creating Problems|"
                                "Creating People|Creating Places|Adventure Seeds|An Example of Adventure Creation"))))

(comment
  (adventure-creation-rules db))

(defn experience-award-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [178 178] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Rewarding Experience Points"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 178)]
               [(get ?section :section/title) ?title]
               [(= ?title "Rewarding Experience Points")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "basic experience award for each member of a party is three points")]
               [(clojure.string/includes? ?text "drop it to two points, or even one")]
               [(hash-map :db/ident :swn.rule/experience-award
                          :experience/basic-per-member 3 :experience/slower-awards #{1 2}) ?rule]]
             (:sections/items (adventure-creation-rules db)))]
    (when-not rule (throw (ex-info "Missing Rewarding Experience Points" {:page 178})))
    (resource #'experience-award-rules rule)))

(comment
  (experience-award-rules db))

(defn adventure-rewards
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [178 178] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :reward}
  [db]
  (resource #'adventure-rewards
      (stat-table db :reference ["Reward Type" "Amount"] #"(?m)^(.+?) ([\d,]+(?: million| / day)?)$"
                  [:reward/type :reward/amount])))

(comment
  (adventure-rewards db))

(defn problem-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [180 180] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Creating Problems"}
  [db]
  (resource #'problem-tables :table/tables
      (column-rolls db 180 "problem" #{"The Restraint"})))

(comment
  (problem-tables db))

(defn conflict-table
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [181 181] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'conflict-table
      (linked-rolls db 181)))

(comment
  (conflict-table db))

(defn people-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [182 183] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Creating People"}
  [db]
  (resource #'people-tables :table/tables
      (into (column-rolls db 182 "person" #{"Initial Manner"})
            (column-rolls db 183 "person" #{"Their Motivation" "Their Power"}))))

(comment
  (people-tables db))

(defn place-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [184 184] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Creating Places"}
  [db]
  (resource #'place-tables :table/tables
      (column-rolls db 184 "place" #{"Reward"})))

(comment
  (place-tables db))

(defn hazard-table
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [185 185] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'hazard-table
      (linked-rolls db 185)))

(comment
  (hazard-table db))

(defn adventure-seeds
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [186 190] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :adventure-seed}
  [db]
  (resource #'adventure-seeds
      (dice-table "Adventure Seeds"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?die ?scope ?header ?row ?clean
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?scope ?text) [_ ?pages]]
                     [(clojure.string/replace ?pages ?header "") ?body]
                     [(re-seq ?row ?body) [[_ ?digits ?raw]]]
                     [(parse-long ?digits) ?roll]
                     [(?clean ?raw) ?description]
                     [(hash-map :table/roll ?roll :adventure-seed/description ?description) ?entry]]
                   db "d100" #"(?ms)^186• Adventure Seeds\n(.*?)^An Example of Adventure Creation •191" running-head
                   #"(?ms)^(\d+)\.\t\h*(.*?)(?=^\d+\.\t|\z)" prose))))

(comment
  (adventure-seeds db))

(defn personal-goal-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [179 179] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Adventure Rewards"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 179)]
               [(get ?section :section/title) ?title]
               [(= ?title "Adventure Rewards")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "at least one long-term goal and one short-term goal")]
               [(clojure.string/includes? ?text "short-term goal during the session, give them a basic award")]
               [(clojure.string/includes? ?text "triple that amount of experience")]
               [(clojure.string/includes? ?text "change old ones at the end of each session")]
               [(hash-map :db/ident :swn.rule/personal-goal
                          :goal/minimum-short 1 :goal/minimum-long 1
                          :goal/short-award-multiplier 1 :goal/long-award-multiplier 3
                          :goal/change-at-session-end? true) ?rule]]
             (:sections/items (adventure-creation-rules db)))]
    (when-not rule (throw (ex-info "Missing Adventure Rewards" {:page 179})))
    (resource #'personal-goal-rules rule)))

(comment
  (personal-goal-rules db))

(defn mission-award-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [179 179] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Adventure Rewards"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 179)]
               [(get ?section :section/title) ?title]
               [(= ?title "Adventure Rewards")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "mission-based system")]
               [(clojure.string/includes? ?text "When the group reaches that goal, they all get an experience award")]
               [(clojure.string/includes? ?text "particularly hard mission they might get an extra bonus")]
               [(hash-map :db/ident :swn.rule/mission-award
                          :mission/award-whole-group? true :mission/hard-bonus-optional? true) ?rule]]
             (:sections/items (adventure-creation-rules db)))]
    (when-not rule (throw (ex-info "Missing Adventure Rewards" {:page 179})))
    (resource #'mission-award-rules rule)))

(comment
  (mission-award-rules db))

(defn loot-advancement-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [179 179] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Adventure Rewards"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?price
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 179)]
               [(get ?section :section/title) ?title]
               [(= ?title "Adventure Rewards")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?price ?text) [_ ?n]]
               [(com.shc.stars-without-numbers.chapters.shared/cell-value ?n) ?credits]
               [(clojure.string/includes? ?text "doubling at each level")]
               [(clojure.string/includes? ?text "reset to zero")]
               [(clojure.string/includes? ?text "more than one level at a time")]
               [(clojure.string/includes? ?text "spending-based system")]
               [(clojure.string/includes? ?text "directly useful items don’t count")]
               [(hash-map :db/ident :swn.rule/loot-advancement
                          :loot/credits-for-second-level ?credits :loot/threshold-multiplier 2
                          :loot/reset-on-level? true :loot/max-levels-per-haul 1
                          :loot/adventuring-income-only? true :spending/excludes-useful-items? true) ?rule]]
             (:sections/items (adventure-creation-rules db))
             #"earn ([\d,]+) credits of liquid funds")]
    (when-not rule (throw (ex-info "Missing Adventure Rewards" {:page 179})))
    (resource #'loot-advancement-rules rule)))

(comment
  (loot-advancement-rules db))
