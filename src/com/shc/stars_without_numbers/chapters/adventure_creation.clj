(ns com.shc.stars-without-numbers.chapters.adventure-creation
  (:require [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource prose dice-table running-head chapter-rules table cell-value
                     column-rolls linked-rolls]]))

;;; Adventure Creation

(defn- adventure-sections [db]
  (chapter-rules db #"(?ms)^(ADVENTURE CREATION\n.*?)^XENOBESTIARY$" 173
                 (str "ADVENTURE CREATION|Identify Your Needs|Choose Ingredients|Assemble the Outline|"
                      "Fleshing It Out|Polish It Up|Creating Filler Adventures|Adventure Rewards|"
                      "Rewarding Credits|Rewarding Ships and Major Items|Rewarding Experience Points|Creating Problems|"
                      "Creating People|Creating Places|Adventure Seeds|An Example of Adventure Creation")))

;; Table and rule owners keep the full text. Only the opening prose of the seed table
;; shares a section with its first rows. Pages 187–190 continue the same d100.
(def ^:private placements
  {178 [nil nil {:section/rule :swn.rule/major-items}
        {:section/rule :swn.rule/experience-award}
        {:section/rule :swn.rule/session-award}
        {:section/table :swn.table/adventure-rewards}]
   179 [{:section/rule :swn.rule/personal-goal}
        {:section/rule :swn.rule/mission-award}
        {:section/rule :swn.rule/loot-advancement}
        {:section/rule :swn.rule/spending-advancement}]
   180 [{:section/rule :swn.rule/creating-problems}
        {:section/table :swn.table/the-restraint} {:section/table :swn.table/the-twist}]
   181 [{:section/table :swn.table/conflict-type}]
   182 [{:section/rule :swn.rule/creating-people}
        {:section/table :swn.table/initial-manner} {:section/table :swn.table/default-deal-outcome}]
   183 [{:section/table :swn.table/their-motivation} {:section/table :swn.table/their-want}
        {:section/table :swn.table/their-power} {:section/table :swn.table/their-hook}]
   184 [{:section/rule :swn.rule/creating-places}
        {:section/table :swn.table/reward} {:section/table :swn.table/civilized-ongoings}
        {:section/table :swn.table/wilderness-ongoings}]
   185 [{:section/table :swn.table/hazard}]
   186 [nil {:section/table :swn.table/adventure-seeds}]
   187 [{:section/table :swn.table/adventure-seeds}]
   188 [{:section/table :swn.table/adventure-seeds}]
   189 [{:section/table :swn.table/adventure-seeds}]
   190 [{:section/table :swn.table/adventure-seeds}]})

(defn adventure-creation-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [173 191] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Adventure Creation"}
  [db]
  (resource #'adventure-creation-rules :sections/items
    (into (d/q '[:find (distinct ?entry) .
                 :in [?section ...] ?continuations ?heading
                 :where
                 [(get ?section :section/page) ?page]
                 [(get ?section :section/index) ?i]
                 [(get ?section :section/title) ?title]
                 [(get ?section :section/paragraphs) ?paragraphs]
                 (or-join [?page ?i ?paragraphs ?heading ?body]
                   (and [(or (< ?page 178) (and (= ?page 178) (< ?i 2)) (= ?page 191))]
                        [(identity ?paragraphs) ?body])
                   (and [(= ?page 186)]
                        [(take-while ?heading ?paragraphs) ?intro]
                        [(vec ?intro) ?body]))
                 [(vector ?page ?i) ?position]
                 [(get ?continuations ?position ?title) ?name]
                 [(assoc ?section :section/title ?name :section/paragraphs ?body) ?entry]]
               (adventure-sections db)
               {[174 0] "Identify Your Needs" [175 0] "Assemble the Outline"
                [176 0] "Fleshing It Out" [177 0] "Polish It Up"}
               #(not (re-find #"^\d+\. " %)))
          (for [[page entries] placements
                [i link] (map-indexed vector entries)
                :when link]
            (assoc link :section/page page :section/index i)))))

(def ^:private rule-section
  '[:find ?rule .
    :in [?s ...] ?page ?title ?end
    :where
    [(= (get ?s :section/page) ?page)]
    [(= (get ?s :section/title) ?title)]
    [(get ?s :section/paragraphs) ?paragraphs]
    [(clojure.string/join "\n\n" ?paragraphs) ?text]
    [(clojure.string/split ?text ?end 2) [?description]]
    [(hash-map :section/page ?page :rule/name ?title :rule/description ?description) ?rule]])

(defn major-item-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [178 178] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Rewarding Ships and Major Items"}
  [db]
  (resource #'major-item-rules
    (d/q '[:find ?rule .
           :in ?section
           :where
           [(get ?section :rule/description) ?text]
           [(clojure.string/includes? ?text "at least one session of adventure")]
           [(assoc ?section :db/ident :swn.rule/major-items
                   :reward/minimum-sessions 1 :reward/gm-discretion? true) ?rule]]
         (d/q rule-section (adventure-sections db) 178 "Rewarding Ships and Major Items" #"\z"))))

(defn experience-award-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [178 178] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Rewarding Experience Points"}
  [db]
  (resource #'experience-award-rules
    (d/q '[:find ?rule .
           :in ?section
           :where
           [(get ?section :rule/description) ?text]
           [(clojure.string/includes? ?text "basic experience award for each member of a party is three points")]
           [(clojure.string/includes? ?text "drop it to two points, or even one")]
           [(assoc ?section :db/ident :swn.rule/experience-award
                   :experience/thresholds :swn.table/experience
                   :experience/basic-per-member 3 :experience/slower-awards #{1 2}) ?rule]]
         (d/q rule-section (adventure-sections db) 178 "Rewarding Experience Points" #"\n\nUse a session-based"))))

(defn adventure-rewards
  "Separate wealth comparisons from job offers. Only payouts have a payment period."
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [178 178] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :reward}
  [db]
  (let [rows
        (d/q '[:find (distinct ?entry) .
               :in [?section ...] ?header ?row ?wealth ?value
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 178)]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join "\n" ?paragraphs) ?text]
               [(re-find ?header ?text) [_ ?body]]
               [(re-seq ?row ?body) [[_ ?type ?amount ?digits ?unit]]]
               [(?value ?digits) ?number]
               [(get {"" [1 :lump-sum] " million" [1000000 :lump-sum] " / day" [1 :day]}
                     ?unit) [?factor ?period]]
               [(* ?number ?factor) ?credits]
               (or-join [?type ?period ?wealth ?facts]
                 (and [(re-find ?wealth ?type)]
                      [(hash-map :reward/kind :wealth) ?facts])
                 (and [(not (re-find ?wealth ?type))]
                      [(hash-map :reward/kind :payout :reward/period ?period) ?facts]))
               [(assoc ?facts :reward/type ?type
                       :reward/printed-amount ?amount :reward/credits ?credits) ?entry]]
             (adventure-sections db)
             #"(?s)Reward Type Amount\n(.*)"
             #"(?m)^(.+?) (([\d,]+)((?: million| / day)?))$"
             #"^A lot of money to | funds$" cell-value)]
    (when-not (= 16 (count rows))
      (throw (ex-info "Incomplete adventure rewards" {:count (count rows)})))
    (resource #'adventure-rewards
              (assoc (table :reference ["Reward Type" "Amount"] rows)
                     :db/ident :swn.table/adventure-rewards
                     :table/fields [:reward/type :reward/printed-amount]))))

;; The credit table interrupts the first method mid-sentence across pp. 178–179.
(defn- award-method [db method]
  (d/q '[:find ?entry .
         :in [?section ...] ?method ?pattern ?start ?table
         :where
         [(get ?section :section/page) ?page]
         [(<= 178 ?page 179)]
         [(get ?section :section/paragraphs) ?paragraphs]
         [(clojure.string/join "\n\n" ?paragraphs) ?text]
         (or-join [?method ?page ?text ?start ?table ?body]
           (and [(= ?method "session")]
                [(= ?page 178)]
                [(re-find ?start ?text) ?opening]
                [(clojure.string/split ?opening ?table 2) [?partial]]
                [(identity ?partial) ?body])
           (and [(not= ?method "session")] [(= ?page 179)] [(identity ?text) ?body]))
         [(re-seq ?pattern ?body) [[_ ?title ?key ?description]]]
         [(= ?method ?key)]
         [(hash-map :rule/name ?title :section/page ?page :rule/description ?description) ?entry]]
       (adventure-sections db) method
       #"(?s)(Use a ([\w -]+?)-based system\.) (.*?)(?=\n\nUse a |\z)"
       #"(?s)Use a session-based system\..*"
       #" Reward Type Amount"))

(defn session-award-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [178 179] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Use a session-based system."}
  [db]
  (resource #'session-award-rules
    (d/q '[:find ?rule .
           :in ?base [?section ...]
           :where
           [(get ?base :rule/description) ?opening]
           [(= 179 (get ?section :section/page))]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(first ?paragraphs) ?continuation]
           [(str ?opening " " ?continuation) ?text]
           [(clojure.string/includes? ?text "end of every gaming session")]
           [(clojure.string/includes? ?text "without facing any real challenges")]
           [(assoc ?base :rule/description ?text :db/ident :swn.rule/session-award
                   :reward/base-award :swn.rule/experience-award
                   :session/award-at-end? true :session/may-withhold-if-unchallenged? true) ?rule]]
         (award-method db "session") (adventure-sections db))))

(defn personal-goal-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [179 179] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Use a personal goal-based system."}
  [db]
  (resource #'personal-goal-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "at least one long-term goal and one short-term goal")]
           [(clojure.string/includes? ?text "short-term goal during the session, give them a basic award")]
           [(clojure.string/includes? ?text "triple that amount of experience")]
           [(clojure.string/includes? ?text "change old ones at the end of each session")]
           [(clojure.string/includes? ?text "until someone else in the group has achieved a goal")]
           [(assoc ?base :db/ident :swn.rule/personal-goal
                   :reward/base-award :swn.rule/experience-award
                   :goal/minimum-short 1 :goal/minimum-long 1
                   :goal/short-award-multiplier 1 :goal/long-award-multiplier 3
                   :goal/shared-allowed? true :goal/gm-judges-challenge? true
                   :goal/alternate-recipients-optional? true :goal/change-at-session-end? true) ?rule]]
         (award-method db "personal goal"))))

(defn mission-award-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [179 179] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Use a mission-based system."}
  [db]
  (resource #'mission-award-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "When the group reaches that goal, they all get an experience award")]
           [(clojure.string/includes? ?text "particularly hard mission they might get an extra bonus")]
           [(assoc ?base :db/ident :swn.rule/mission-award
                   :reward/base-award :swn.rule/experience-award
                   :mission/change-at-session-end? true :mission/award-whole-group? true
                   :mission/hard-bonus-optional? true) ?rule]]
         (award-method db "mission"))))

(defn loot-advancement-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [179 179] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Use a loot-based system."}
  [db]
  (resource #'loot-advancement-rules
    (d/q '[:find ?rule .
           :in ?base ?price
           :where
           [(get ?base :rule/description) ?text]
           [(re-find ?price ?text) [_ ?n]]
           [(com.shc.stars-without-numbers.chapters.shared/cell-value ?n) ?credits]
           [(clojure.string/includes? ?text "doubling at each level")]
           [(clojure.string/includes? ?text "reset to zero")]
           [(clojure.string/includes? ?text "more than one level at a time")]
           [(assoc ?base :db/ident :swn.rule/loot-advancement
                   :loot/credits-for-second-level ?credits :loot/threshold-multiplier 2
                   :loot/reset-on-level? true :loot/max-levels-per-haul 1
                   :loot/adventuring-income-only? true :loot/liquid-credits-only? true) ?rule]]
         (award-method db "loot") #"earn ([\d,]+) credits of liquid funds")))

(defn spending-advancement-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [179 179] :query/kind :entities
   :resource/kind :rule :resource/entity :reward :resource/name "Use a spending-based system."}
  [db]
  (resource #'spending-advancement-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "same way as the loot-based system")]
           [(clojure.string/includes? ?text "directly useful items don’t count")]
           [(assoc ?base :db/ident :swn.rule/spending-advancement
                   :spending/base-rule :swn.rule/loot-advancement
                   :spending/credits-must-be-spent? true :spending/excludes-useful-items? true) ?rule]]
         (award-method db "spending"))))

(defn creating-problems-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [180 180] :query/kind :entities
   :resource/kind :rule :resource/entity :problem :resource/name "Creating Problems"}
  [db]
  (resource #'creating-problems-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "Conflict Type table")]
           [(clojure.string/includes? ?text "The Restraint table")]
           [(clojure.string/includes? ?text "The Twist table")]
           [(assoc ?base :db/ident :swn.rule/creating-problems
                   :problem/conflict :swn.table/conflict-type
                   :problem/restraint :swn.table/the-restraint :problem/twist :swn.table/the-twist
                   :problem/optional-detail-rolls? true) ?rule]]
         (d/q rule-section (adventure-sections db) 180 "Creating Problems" #"\n\nd20 "))))

(defn creating-people-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [182 182] :query/kind :entities
   :resource/kind :rule :resource/entity :person :resource/name "Creating People"}
  [db]
  (resource #'creating-people-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "start with their motivation")]
           [(clojure.string/includes? ?text "an initial manner of approach and a default deal outcome")]
           [(assoc ?base :db/ident :swn.rule/creating-people
                   :person/motivation :swn.table/their-motivation :person/want :swn.table/their-want
                   :person/power :swn.table/their-power :person/hook :swn.table/their-hook
                   :person/initial-manner :swn.table/initial-manner
                   :person/default-deal-outcome :swn.table/default-deal-outcome
                   :person/deal-tables-optional? true) ?rule]]
         (d/q rule-section (adventure-sections db) 182 "Creating People" #"\n\nd20 "))))

(defn creating-places-rules
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [184 184] :query/kind :entities
   :resource/kind :rule :resource/entity :place :resource/name "Creating Places"}
  [db]
  (resource #'creating-places-rules
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "Civilized Ongoing")]
           [(clojure.string/includes? ?text "Wilderness Ongoings")]
           [(clojure.string/includes? ?text "Reward table")]
           [(assoc ?base :db/ident :swn.rule/creating-places
                   :place/civilized-ongoings :swn.table/civilized-ongoings
                   :place/wilderness-ongoings :swn.table/wilderness-ongoings
                   :place/reward :swn.table/reward :place/hazard :swn.table/hazard) ?rule]]
         (d/q rule-section (adventure-sections db) 184 "Creating Places" #"\n\nd20 "))))

(defn- named-columns [tables]
  (d/q '[:find (distinct ?entry) .
         :in [?table ...]
         :where
         [(get ?table :table/name) ?name]
         [(com.shc.stars-without-numbers.chapters.shared/label-ident "swn.table" ?name) ?id]
         [(dissoc ?table :table/key) ?base]
         [(assoc ?base :db/ident ?id) ?entry]]
       tables))

(defn problem-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [180 180] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Creating Problems"}
  [db]
  (resource #'problem-tables :table/tables
      (named-columns (column-rolls db 180 "problem" #{"The Restraint"}))))

(defn conflict-table
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [181 181] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'conflict-table
      (assoc (linked-rolls db 181) :db/ident :swn.table/conflict-type)))

(defn people-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [182 183] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Creating People"}
  [db]
  (resource #'people-tables :table/tables
      (named-columns
        (into (column-rolls db 182 "person" #{"Initial Manner"})
              (column-rolls db 183 "person" #{"Their Motivation" "Their Power"})))))

(defn place-tables
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [184 184] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Creating Places"}
  [db]
  (resource #'place-tables :table/tables
      (named-columns (column-rolls db 184 "place" #{"Reward"}))))

(defn hazard-table
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [185 185] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'hazard-table
      (assoc (linked-rolls db 185) :db/ident :swn.table/hazard)))

(defn adventure-seeds
  "Keep the numbered entry intact across page breaks. Prompt occurrences preserve
   reading order and use Sector Creation's world-tag categories."
  {:query/book :stars-without-number :query/chapter :adventure-creation
   :query/pages [186 190] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :adventure-seed}
  [db]
  (resource #'adventure-seeds
    (assoc
      (dice-table "Adventure Seeds"
        (d/q '[:find [?die (distinct ?entry)]
               :in $ ?die ?scope ?header ?row ?clean ?source ?seed-prefix ?placeholder ?labels
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?scope ?text) [_ ?pages]]
               [(clojure.string/replace ?pages ?header "") ?body]
               [(q [:find ?digits ?page
                    :in [?s ...] ?number
                    :where
                    [(get ?s :section/page) ?page]
                    [(<= 186 ?page 190)]
                    [(get ?s :section/paragraphs) [?paragraph ...]]
                    [(re-find ?number ?paragraph) [_ ?digits]]]
                   ?source ?seed-prefix) ?positions]
               [(into {} ?positions) ?index]
               [(re-seq ?row ?body) [[_ ?digits ?raw]]]
               [(get ?index ?digits) ?page]
               [(parse-long ?digits) ?roll]
               [(?clean ?raw) ?description]
               [(vec (re-seq ?placeholder ?description)) ?words]
               [(q [:find ?i ?prompt
                    :in ?words ?categories
                    :where
                    [(count ?words) ?n]
                    [(range ?n) [?i ...]]
                    [(nth ?words ?i) ?word]
                    [(get ?categories ?word) ?category]
                    [(hash-map :suggestion/category ?category :adventure-seed/label ?word) ?prompt]]
                   ?words ?labels) ?pairs]
               [(into (sorted-map) ?pairs) ?ordered]
               [(vec (vals ?ordered)) ?prompts]
               [(hash-map :table/roll ?roll :section/page ?page
                          :adventure-seed/description ?description :adventure-seed/prompts ?prompts) ?entry]]
             db "d100" #"(?ms)^186• Adventure Seeds\n(.*?)^An Example of Adventure Creation •191" running-head
             #"(?ms)^(\d+)\.\t\h*(.*?)(?=^\d+\.\t|\z)" prose
             (adventure-sections db) #"^(\d+)\. "
             #"\b(?:Friends?|Enemy|Enemies|Things?|Places?|Complications?)\b"
             {"Enemy" :world-tag/enemies "Enemies" :world-tag/enemies
              "Friend" :world-tag/friends "Friends" :world-tag/friends
              "Thing" :world-tag/things "Things" :world-tag/things
              "Place" :world-tag/places "Places" :world-tag/places
              "Complication" :world-tag/complications "Complications" :world-tag/complications}))
      :db/ident :swn.table/adventure-seeds)))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (adventure-sections db)

  (adventure-creation-rules db)

  (major-item-rules db)

  (experience-award-rules db)

  (adventure-rewards db)

  (award-method db "session")

  (session-award-rules db)

  (personal-goal-rules db)

  (mission-award-rules db)

  (loot-advancement-rules db)

  (spending-advancement-rules db)

  (creating-problems-rules db)

  (creating-people-rules db)

  (creating-places-rules db)

  (named-columns (column-rolls db 180 "problem" #{"The Restraint"}))

  (problem-tables db)

  (conflict-table db)

  (people-tables db)

  (place-tables db)

  (hazard-table db)

  (adventure-seeds db)

  (d/close conn))
