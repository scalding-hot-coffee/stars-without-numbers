(ns com.shc.stars-without-numbers.chapters.xenobestiary
  (:require [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource index-table prose dice-table running-head chapter-rules stat-table
                     roll-table column-rolls label-ident]]))

;;; Xenobestiary

(defn- xeno-sections [db]
  (chapter-rules db #"(?ms)^(XENOBESTIARY\n.*?)^FACTIONS$" 193
                 (str "XENOBESTIARY|Handling Potential Combat|The Reaction Roll|Humanity|"
                      "Degrees of Danger|Using the Table|Psychics and Special Traits|Robots and VIs|"
                      "Expert Systems and VIs|Expert System Bots|Virtual Intelligences|Types of Bots|"
                      "Robots In Your Campaign|VI Player Characters|Special VI Rules|Android|"
                      "VI Worker Bot|VI Vehicle Bot|Beasts|Creating Beasts|"
                      "Swarms|Beast Behavior|Importing Creatures|Styling the Beast|"
                      "Aliens|The Use of Aliens in the Game|The Like and the Others|Alien Biology|"
                      "Alien Psychology and Lenses|Alien Social Structure|Alien Technology|Aliens in the Sector|"
                      "Alien Motivation|Alien Player Characters")))

(defn xenobestiary-rules
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [193 209] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Xenobestiary"}
  [db]
  (resource #'xenobestiary-rules :sections/items
    (set
      (for [[page sections] (group-by :section/page (xeno-sections db))
            [i part]
            (map-indexed vector
              (mapcat
                (fn [{:section/keys [index paragraphs] :as section}]
                  (let [body (fn [a b] (assoc section :section/paragraphs (subvec paragraphs a b)))]
                    (case [page index]
                      [193 2] [(body 0 1) {:section/table :swn.table/reaction-result} (body 7 10)]
                      [195 0] [{:section/table :swn.table/general-npc-type}
                               {:section/table :swn.table/specific-examples}
                               (assoc (body 23 29) :section/title "Using the Table")
                               {:section/rule :swn.rule/npc-effort}]
                      [196 2] [{:section/rule :swn.rule/expert-system-bots}
                               {:section/table :swn.table/expert-system-levels}]
                      [197 0] [{:section/table :swn.table/robot-type}]
                      [197 1] [{:section/rule :swn.rule/virtual-intelligences}]
                      [199 1] [{:section/rule :swn.rule/special-vi-rules}]
                      ([199 2] [199 3] [199 4]) [{:section/focus (label-ident "focus" (:section/title section))}]
                      [200 2] [{:section/rule :swn.rule/swarm}]
                      [200 4] [(body 0 1) {:section/table :swn.table/beast-type}]
                      [201 0] [(body 0 2) {:section/table :swn.table/body-plan}
                               {:section/table :swn.table/limb-novelty} {:section/table :swn.table/skin-novelty}
                               {:section/table :swn.table/main-weapon} {:section/table :swn.table/size}
                               {:section/table :swn.table/basic-animal-features}
                               {:section/title (nth paragraphs 19) :section/table :swn.table/predator}
                               {:section/table :swn.table/prey} {:section/table :swn.table/scavenger}
                               {:section/table :swn.table/harmful-discharges} (body 38 39)
                               {:section/table :swn.table/poison} {:section/rule :swn.rule/creature-poison}]
                      [203 1] [(body 0 10) {:section/table :swn.table/alien-body-traits}]
                      [204 0] (into [(body 0 4) {:section/table :swn.table/lens}]
                                    (for [title (take-nth 2 (drop 15 paragraphs))]
                                      {:section/lens (label-ident "lens" title)}))
                      ([205 0] [206 0]) (for [title (take-nth 2 (rest paragraphs))]
                                          {:section/lens (label-ident "lens" title)})
                      [207 0] [(body 0 3) {:section/table :swn.table/social-structure} (body 10 16)]
                      [209 0] (into [{:section/rule :swn.rule/alien-origin}]
                                    (for [title (take-nth 2 (drop 2 paragraphs))]
                                      {:section/alien-origin (label-ident "alien-origin" title)}))
                      [section])))
                (sort-by :section/index sections)))]
        (assoc part :section/page page :section/index i)))))

(defn- identified-table [table]
  (assoc (dissoc table :table/key) :db/ident (label-ident "swn.table" (:table/name table))))

(defn reaction-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [193 193] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'reaction-table
      (identified-table (first (roll-table db #"(?m)^(2d6) (Reaction Result)\n((?:\d.+\n)+)")))))

(def ^:private npc-combat-query
  '[:find (distinct ?entry) .
    :in [?row ...] ?save ?move ?multiple
    :where
    [(get ?row :npc/saves) ?threshold]
    [(re-matches ?save ?threshold) [_ ?digits]]
    [(parse-long ?digits) ?target]
    [(get ?row :npc/move) ?distance]
    [(re-matches ?move ?distance) [_ ?meters]]
    [(parse-long ?meters) ?speed]
    [(get ?row :npc/attack) ?attack]
    (or-join [?attack ?multiple ?facts]
      (and [(number? ?attack)] [(hash-map :attack/bonus ?attack :attack/count 1) ?facts])
      (and [(= ?attack "N/A")] [(hash-map :attack/count 0) ?facts])
      (and [(string? ?attack)]
           [(re-matches ?multiple ?attack) [_ ?modifier ?times]]
           [(parse-long ?modifier) ?bonus]
           [(parse-long ?times) ?n]
           [(hash-map :attack/bonus ?bonus :attack/count ?n) ?facts]))
    [(get ?row :row/npc) ?id]
    [(get ?row :npc/ac) ?ac]
    (or-join [?ac ?armor]
      (and [(number? ?ac)] [(hash-map :npc/armor-class ?ac) ?armor])
      (and [(string? ?ac)]
           [(re-matches (re-pattern "(\\d+) \\((\\w+)\\)") ?ac) [_ ?score ?kind]]
           [(parse-long ?score) ?value]
           [(keyword "armor-category" (str ?kind "-armor")) ?category]
           [(hash-map :npc/armor-class ?value :npc/armor-category ?category) ?armor]))
    [(get ?row :npc/damage) ?damage]
    (or-join [?damage ?hit]
      (and [(= ?damage "N/A")] [(hash-map) ?hit])
      (and [(= ?damage "Unarmed")] [(hash-map :damage/unarmed? true) ?hit])
      (and [(= ?damage "By weapon")] [(hash-map :damage/by-weapon? true) ?hit])
      (and [(re-matches (re-pattern "By weapon \\+(\\d+)") ?damage) [_ ?extra]]
           [(parse-long ?extra) ?flat]
           [(hash-map :damage/by-weapon? true :damage/bonus ?flat) ?hit])
      (and [(re-matches (re-pattern "\\d+d\\d+") ?damage) ?die]
           [(hash-map :damage/dice ?die) ?hit])
      (and [(re-matches (re-pattern "(\\d+d\\d+) (\\w+)") ?damage) [_ ?die ?qualifier]]
           [(hash-map :damage/dice ?die :damage/qualifier ?qualifier) ?hit]))
    [(merge (dissoc ?row :row/npc) ?facts ?armor ?hit) ?actor]
    [(assoc ?actor :db/ident ?id :npc/save-rule :swn.rule/saving-throws
            :morale/rule :swn.rule/morale :save/target ?target :movement/meters ?speed) ?entry]])

(defn- npcs-source [db]
  (set (for [title ["General NPC Type" "Specific Examples"]]
         (stat-table db :reference [title "HD" "AC" "Atk." "Dmg." "Move" "ML" "Skills" "Saves"]
                    #"(?m)^(.+?) (\d+(?: HP)?) (\d+(?: \(\w+\))?) (\+\d+(?: x \d+)?|N/A) (.+) (\d+m) (\d+) (\+\d+) (\d+\+)\h*$"
                    [:npc/name :npc/hd :npc/ac :npc/attack :npc/damage :npc/move :npc/morale :npc/skills :npc/saves]
                    :reference [:row/npc "human-combat"]
                    :stop (when (= title "General NPC Type") "Specific Examples HD AC ")))))

(defn npcs
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [195 195] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :npc
   :resource/name "Humanity"}
  [db]
  (resource #'npcs :table/tables
    (into #{} (map #(identified-table (index-table % :row/npc))) (npcs-source db))))

(defn human-combat
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [195 195] :query/kind :entities
   :resource/kind :collection :resource/entity :npc :resource/name "Humanity"}
  [db]
  (resource #'human-combat :collection/items
    (d/q npc-combat-query (mapcat :table/rows (npcs-source db))
         #"(\d+)\+" #"(\d+)m" #"\+(\d+) x (\d+)")))

(defn expert-system-levels
  "HD, attack, skill and save are signed adjustments. Cost multiplies the stock price."
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [196 196] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :expert-system}
  [db]
  (resource #'expert-system-levels
    (assoc
      (update
        (stat-table db :lookup ["Level" "HD" "Atk." "Skill" "Save" "Cost"]
                  #"(?m)^(\d+) (\S+) (\S+) (\S+) (.+) (\S+)\h*$"
                  [:expert-system/level :expert-system/hit-dice-bonus :expert-system/attack-bonus :expert-system/skill-bonus :expert-system/save-modifier :expert-system/cost-multiplier])
        :table/rows
        (fn [rows]
          (d/q '[:find (distinct ?entry) .
                 :in [?row ...] ?cost ?save
                 :where
                 [(get ?row :expert-system/level) ?level]
                 (or-join [?row ?level ?cost ?save ?entry]
                   (and [(= ?level 1)]
                        [(assoc ?row :expert-system/hit-dice-bonus 0 :expert-system/attack-bonus 0 :expert-system/skill-bonus 0
                                :expert-system/save-modifier 0 :expert-system/cost-multiplier 1) ?entry])
                   (and [(> ?level 1)]
                        [(get ?row :expert-system/cost-multiplier) ?c]
                        [(get ?row :expert-system/save-modifier) ?s]
                        [(re-find ?cost ?c) ?factor]
                        [(re-find ?save ?s) ?points]
                        [(parse-long ?factor) ?multiplier]
                        [(parse-long ?points) ?lower]
                        [(- 0 ?lower) ?modifier]
                        [(assoc ?row :expert-system/save-modifier ?modifier :expert-system/cost-multiplier ?multiplier) ?entry]))]
               rows #"\d+" #"\d+")))
      :db/ident :swn.table/expert-system-levels)))

(defn- robots-source [db]
  (stat-table db :reference ["Robot Type" "HD" "AC" "Atk." "Dmg." "Move" "ML" "Skills" "Saves" "Cost"]
              #"(?m)^(.+?) (\d+(?: HP)?) (\d+(?: \(\w+\))?) (\+\d+(?: x \d+)?|N/A) (.+) (\d+m) (\d+) (\+\d+) (\d+\+) ([\d,]+)\h*$"
              [:npc/name :npc/hd :npc/ac :npc/attack :npc/damage :npc/move :npc/morale :npc/skills :npc/saves :npc/cost]
              :reference [:row/npc "robot-combat"]))

(defn robots
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [197 197] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :npc}
  [db]
  (resource #'robots (identified-table (index-table (robots-source db) :row/npc))))

(defn robot-combat
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [197 197] :query/kind :entities
   :resource/kind :collection :resource/entity :npc :resource/name "Robot Type"}
  [db]
  (resource #'robot-combat :collection/items
    (d/q npc-combat-query (:table/rows (robots-source db))
         #"(\d+)\+" #"(\d+)m" #"\+(\d+) x (\d+)")))

(defn- beasts-source [db]
  (stat-table db :reference ["Beast Type" "HD" "AC" "Atk." "Dmg." "Move" "ML" "Skills" "Saves"]
              #"(?m)^(.+?) (\d+(?: HP)?) (\d+(?: \(\w+\))?) (\+\d+(?: x \d+)?|N/A) (.+) (\d+m) (\d+) (\+\d+) (\d+\+)\h*$"
              [:npc/name :npc/hd :npc/ac :npc/attack :npc/damage :npc/move :npc/morale :npc/skills :npc/saves]
              :reference [:row/npc "beast-combat"]))

(defn beasts
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [200 200] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :npc}
  [db]
  (resource #'beasts (identified-table (index-table (beasts-source db) :row/npc))))

(defn beast-combat
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [200 200] :query/kind :entities
   :resource/kind :collection :resource/entity :npc :resource/name "Beast Type"}
  [db]
  (resource #'beast-combat :collection/items
    (d/q npc-combat-query (:table/rows (beasts-source db))
         #"(\d+)\+" #"(\d+)m" #"\+(\d+) x (\d+)")))

(defn- creature-table [table]
  (update (identified-table table) :table/rows
          (fn [rows]
            (d/q '[:find (distinct ?entry) .
                   :in [?row ...] ?instructions
                   :where
                   [(get ?row :table/result) ?text]
                   [(get ?instructions ?text {}) ?facts]
                   [(merge ?row ?facts) ?entry]]
                 rows {"Roll twice" {:row/roll-count 2}
                       "Roll twice and mix the results." {:row/roll-count 2 :row/mix? true}
                       "Poison" {:row/rule :swn.rule/creature-poison}
                       "Harmful discharge" {:row/table :swn.table/harmful-discharges}
                       "Toxic spittle or cloud, use adjacent chart" {:row/rule :swn.rule/creature-poison}}))))

(defn creature-tables
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 207] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Xenobestiary"}
  [db]
  (resource #'creature-tables :table/tables
    (into #{} (map creature-table)
      (roll-table db #"(?m)^(d\d+) (Basic Animal Features|Harmful Discharges|Alien Body Traits|Social Structure)\n((?:\d+(?:-\d+)? .+\n)+)"))))

(defn beast-body-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 201] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Styling the Beast"}
  [db]
  (resource #'beast-body-table :table/tables
    (into #{} (map creature-table)
      (column-rolls db 201 "beast" #{"Body Plan" "Predator"}))))

(defn- poison-table-source [db]
  (dice-table "Poison"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?table ?row ?wrap
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?table ?text) [_ ?die ?body]]
                     [(re-seq ?row ?body) [[_ ?digits ?effect ?onset ?duration]]]
                     [(parse-long ?digits) ?roll]
                     [(clojure.string/replace ?effect ?wrap " ") ?poison]
                     [(hash-map :table/roll ?roll :poison/effect ?poison
                                :poison/onset ?onset :poison/duration ?duration) ?entry]]
                   db #"(?ms)^(d6) Poison Onset Duration\n(.*?)^You can roll"
                   #"(?ms)^(\d) (.*?)\s(Instant|1(?:d6)? \w+) (1(?:0|d6)? \w+)$" #"\s+")
                  "Onset" "Duration"))

(defn poison-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 201] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :poison}
  [db]
  (resource #'poison-table
    (update (identified-table (poison-table-source db)) :table/rows
            (fn [rows]
              (set (for [{:poison/keys [effect onset duration] :table/keys [roll]} rows]
                     {:table/roll roll
                      :row/poison-effect (label-ident "poison-effect" (str "effect " effect))
                      :row/onset (label-ident "poison-interval" (str "time " onset))
                      :row/duration (label-ident "poison-interval" (str "time " duration))}))))))

(defn- alien-lenses-source [db]
  (dice-table "Lens"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?scope ?row ?header ?lens ?clean
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?scope ?text) [_ ?die ?rows ?pages]]
                     [(clojure.string/replace ?pages ?header "") ?body]
                     [(re-seq ?lens ?body) [[_ ?title ?raw]]]
                     [(re-seq ?row ?rows) [[_ ?digits ?name]]]
                     [(= ?title ?name)]
                     [(parse-long ?digits) ?roll]
                     [(?clean ?raw) ?description]
                     [(com.shc.stars-without-numbers.chapters.shared/label-ident "lens" ?name) ?id]
                     [(hash-map :row/lens ?id :table/roll ?roll :lens/name ?name
                                :lens/description ?description) ?entry]]
                   db #"(?ms)^(d20) Lens d20 Lens\n((?:\d[^\n]+\n)+)(.*?)^Aliens •207"
                   #"(\d+) (\w+)" running-head #"(?ms)^([A-Z]\w+)\n(.*?)(?=^[A-Z]\w+$|\z)" prose)))

(defn alien-lenses
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [204 206] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :lens}
  [db]
  (resource #'alien-lenses
    (identified-table (index-table (alien-lenses-source db) :row/lens))))

(defn npc-morale-triggers
  "Additional and alternative morale triggers in NPC and beast guidance."
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [195 200] :query/kind :entities
   :resource/kind :collection :resource/entity :morale-trigger :resource/name "Morale"}
  [db]
  (resource #'npc-morale-triggers
    {:morale/rule :swn.rule/morale
     :collection/items
     (d/q '[:find (distinct ?trigger) .
            :in [?section ...]
            :where
            [(get ?section :section/page) ?page]
            [(get ?section :section/paragraphs) [?text ...]]
            (or-join [?text ?page ?trigger]
              (and [(= ?page 195)]
                   [(clojure.string/includes? ?text "faces unusual peril")]
                   [(hash-map :section/page ?page :morale/subject :morale/npc
                              :morale/when :morale/unusual-peril) ?trigger])
              (and [(= ?page 195)]
                   [(clojure.string/includes? ?text "first time it looks like they’re losing")]
                   [(hash-map :section/page ?page :morale/subject :morale/group
                              :morale/when :morale/first-sign-of-losing
                              :morale/alternative-to-half-down? true) ?trigger])
              (and [(= ?page 195)]
                   [(clojure.string/includes? ?text "NPCs with no martial aptitude")]
                   [(hash-map :section/page ?page :morale/subject :morale/no-martial-aptitude
                              :morale/when :morale/lethal-combat-begins
                              :morale/failure-outcomes #{:morale/freeze :morale/flee :morale/ignore}) ?trigger])
              (and [(= ?page 200)]
                   [(clojure.string/includes? ?text "harms the predator")]
                   [(hash-map :section/page ?page :morale/subject :morale/predator
                              :morale/when :morale/first-harm-from-prey) ?trigger]))]
          (xeno-sections db))}))

(defn creature-poison-rules
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 201] :query/kind :entities
   :resource/kind :rule :resource/entity :poison :resource/name "Styling the Beast"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?difficulty
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 201)]
               [(get ?section :section/title) ?title]
               [(= ?title "Styling the Beast")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "roll three times")]
               [(clojure.string/includes? ?text "Physical save")]
               [(clojure.string/includes? ?text "Int/Heal skill check")]
               [(re-find ?difficulty ?text) [_ ?n]]
               [(parse-long ?n) ?target]
               [(subvec ?paragraphs 47 49) ?body]
               [(clojure.string/join "\n\n" ?body) ?description]
               [(hash-map :rule/name ?title :section/page ?page :rule/description ?description
                          :db/ident :swn.rule/creature-poison
                          :poison/table :swn.table/poison :poison/base-rule :swn.rule/poison :poison/independent-rolls 3
                          :hazard/typical-difficulty ?target) ?rule]]
             (xeno-sections db)
             #"difficulty is usually (\d+), with one check allowed")]
    (when-not rule (throw (ex-info "Missing Styling the Beast" {:page 201})))
    (resource #'creature-poison-rules rule)))

(defn poison-effects
  "The first d6 selects an effect. Repeating damage uses the separately rolled onset."
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 201] :query/kind :entities
   :resource/kind :collection :resource/entity :poison-effect :resource/name "Poison"}
  [db]
  (resource #'poison-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?damage ?condition
           :where
           [(get ?row :poison/effect) ?text]
           (or-join [?text ?damage ?condition ?facts]
             (and [(re-matches ?damage ?text) [_ ?dice ?field]]
                  [(keyword "row" ?field) ?interval]
                  [(hash-map :poison/type :poison/damage :poison/damage-dice ?dice
                             :poison/repeat-interval ?interval) ?facts])
             (and [(re-matches ?condition ?text)]
                  [(com.shc.stars-without-numbers.chapters.shared/label-ident "poison" ?text) ?type]
                  [(hash-map :poison/type ?type) ?facts]))
           [(str "effect " ?text) ?label]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "poison-effect" ?label) ?id]
           [(assoc ?facts :db/ident ?id :poison/effect ?text) ?entry]]
         (:table/rows (poison-table-source db))
         #"(\d+d\d+) dmg per (onset) interval" #"[A-Za-z]+")))

(defn poison-intervals
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 201] :query/kind :entities
   :resource/kind :collection :resource/entity :poison-interval :resource/name "Poison"}
  [db]
  (resource #'poison-intervals :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] [?field ...] ?interval
           :where
           [(get ?row ?field) ?text]
           (or-join [?text ?interval ?facts]
             (and [(= ?text "Instant")] [(hash-map :interval/instant? true) ?facts])
             (and [(re-matches ?interval ?text) [_ ?amount ?unit]]
                  [(keyword "time" ?unit) ?period]
                  (or-join [?amount ?value]
                    (and [(= ?amount "1d6")] [(hash-map :interval/dice ?amount) ?value])
                    (and [(not= ?amount "1d6")] [(parse-long ?amount) ?n]
                         [(hash-map :interval/count ?n) ?value]))
                  [(assoc ?value :interval/unit ?period) ?facts]))
           [(str "time " ?text) ?label]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "poison-interval" ?label) ?id]
           [(assoc ?facts :db/ident ?id :interval/text ?text) ?entry]]
         (:table/rows (poison-table-source db)) [:poison/onset :poison/duration]
         #"(\d+|1d6) (round|minute|hour|day)s?")))

(defn npc-effort-rules
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [195 195] :query/kind :entities
   :resource/kind :rule :resource/entity :npc :resource/name "Psychics and Special Traits"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 195)]
               [(get ?section :section/title) ?title]
               [(= ?title "Psychics and Special Traits")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "third of their hit dice in maximum Effort, rounded up")]
               [(subvec ?paragraphs 0 2) ?body]
               [(clojure.string/join "\n\n" ?body) ?description]
               [(hash-map :rule/name ?title :section/page ?page :rule/description ?description
                          :db/ident :swn.rule/npc-effort
                          :effort/hit-dice-divisor 3 :effort/rounding :rounding/up) ?rule]]
             (xeno-sections db))]
    (when-not rule (throw (ex-info "Missing Psychics and Special Traits" {:page 195})))
    (resource #'npc-effort-rules rule)))

(defn swarm-rules
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [200 200] :query/kind :entities
   :resource/kind :rule :resource/entity :beast :resource/name "Swarms"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 200)]
               [(get ?section :section/title) ?title]
               [(= ?title "Swarms")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "quadruple its hit dice")]
               [(clojure.string/includes? ?text "only 1 hit point, give the swarm 4 hit dice")]
               [(clojure.string/includes? ?text "anyone in contact")]
               [(clojure.string/includes? ?text "minimum possible damage")]
               [(clojure.string/includes? ?text "automatically hits, assuming the weapon is useful")]
               [(vec ?paragraphs) ?body]
               [(clojure.string/join "\n\n" ?body) ?description]
               [(hash-map :rule/name ?title :section/page ?page :rule/description ?description
                          :db/ident :swn.rule/swarm
                          :swarm/hit-dice-multiplier 4 :swarm/one-hp-base-hit-dice 4
                          :swarm/attack-all-in-contact? true :swarm/minimum-damage-on-miss-unless-immune? true
                          :swarm/automatic-hit-with-effective-weapon? true) ?rule]]
             (xeno-sections db))]
    (when-not rule (throw (ex-info "Missing Swarms" {:page 200})))
    (resource #'swarm-rules rule)))

(defn alien-lens-profiles
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [204 206] :query/kind :entities
   :resource/kind :collection :resource/entity :lens :resource/name "Alien Psychology and Lenses"}
  [db]
  (resource #'alien-lens-profiles :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] [?section ...]
           :where
           [(get ?section :section/page) ?page]
           [(<= 204 ?page 206)]
           [(get ?section :section/paragraphs) [?name ...]]
           [(get ?row :lens/name) ?name]
           [(get ?row :row/lens) ?id]
           [(get ?row :lens/description) ?description]
           [(hash-map :db/ident ?id :section/page ?page
                      :lens/name ?name :lens/description ?description) ?entry]]
         (:table/rows (alien-lenses-source db)) (xeno-sections db))))

(defn expert-system-rules
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [196 196] :query/kind :entities
   :resource/kind :rule :resource/entity :expert-system :resource/name "Expert System Bots"}
  [db]
  (resource #'expert-system-rules
    (d/q '[:find ?rule .
           :in [?section ...] ?check
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Expert System Bots")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(concat (take 2 ?paragraphs) (drop 7 ?paragraphs)) ?body]
           [(clojure.string/join "\n\n" ?body) ?text]
           [(re-find ?check ?text) [_ ?die ?a ?b ?c]]
           [(parse-long ?a) ?partial]
           [(parse-long ?b) ?outside]
           [(parse-long ?c) ?dangerous]
           [(clojure.string/includes? ?text "Fix-0 skill and a postech toolkit")]
           [(clojure.string/includes? ?text "fifteen minutes of work")]
           [(hash-map :db/ident :swn.rule/expert-system-bots :rule/name ?title
                      :rule/description ?text :section/page 196
                      :expert-system/table :swn.table/expert-system-levels
                      :expert-system/confusion-die ?die :expert-system/add-skill-bonus? true
                      :expert-system/partial-difficulty ?partial
                      :expert-system/uncovered-difficulty ?outside
                      :expert-system/dangerous-uncovered-difficulty ?dangerous
                      :expert-system/fix-skill :skill/fix :expert-system/minimum-fix 0
                      :expert-system/repair-minutes-per-unit 15
                      :expert-system/hp-per-unit :expert-system/level
                      :expert-system/destroyed-at-zero? true) ?rule]]
         (xeno-sections db)
         #"rolls (\d+d\d+), adding its skill bonus.*?difficulty (\d+).*?difficulty (\d+).*?would be (\d+)")))

(defn virtual-intelligence-rules
  "Stock VI bots use different repair and destruction rules from player characters."
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [197 197] :query/kind :entities
   :resource/kind :rule :resource/entity :vi :resource/name "Virtual Intelligences"}
  [db]
  (resource #'virtual-intelligence-rules
    (d/q '[:find ?rule .
           :in [?section ...]
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Virtual Intelligences")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join "\n\n" ?paragraphs) ?text]
           [(clojure.string/includes? ?text "ten times the cost")]
           [(clojure.string/includes? ?text "24 hours of work by one tech with Fix-0")]
           [(clojure.string/includes? ?text "before a 24-hour overhaul, however, they perish")]
           [(hash-map :db/ident :swn.rule/virtual-intelligences :rule/name ?title
                      :rule/description ?text :section/page 197
                      :vi/expert-system-cost-multiplier 10 :vi/overhaul-hours 24
                      :vi/fix-skill :skill/fix :vi/minimum-fix 0
                      :vi/destroyed-at-repeat-zero-before-overhaul? true) ?rule]]
         (xeno-sections db))))

(defn vi-player-rules
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [199 199] :query/kind :entities
   :resource/kind :rule :resource/entity :vi :resource/name "Special VI Rules"}
  [db]
  (resource #'vi-player-rules
    (d/q '[:find ?rule .
           :in [?section ...]
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Special VI Rules")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join "\n\n" ?paragraphs) ?text]
           [(clojure.string/includes? ?text "cannot be Psychics nor take the Partial Psychic")]
           [(clojure.string/includes? ?text "at least Program-1")]
           [(clojure.string/includes? ?text "Fix-0 skill")]
           [(clojure.string/includes? ?text "fifteen minutes to apply")]
           [(clojure.string/includes? ?text "24 hours of work")]
           [(clojure.string/includes? ?text "must make a Physical save")]
           [(hash-map :db/ident :swn.rule/special-vi-rules :rule/name ?title
                      :rule/description ?text :section/page 199
                      :vi/excluded-classes #{:class/psychic :class/partial-psychic}
                      :vi/power-cell :equipment/power-cell-type-b :vi/repair-parts :equipment/spare-parts
                      :vi/graft-attribute :attribute/constitution
                      :vi/unarmored-ac 10 :vi/type-b-cells-per-week-off-grid 1
                      :vi/vacuum-immune? true :vi/normal-toxin-immune? true
                      :vi/program-skill :skill/program :vi/minimum-program 1
                      :vi/reprogram-minimum-months 1
                      :vi/fix-skill :skill/fix :vi/minimum-fix 0 :vi/self-repair-without-fix? true
                      :vi/repair-minutes-per-unit 15 :vi/hp-per-unit :character/level
                      :vi/overhaul-hours 24 :vi/overhaul-minimum-parts 1
                      :vi/repeat-zero-save :save/physical :vi/cyberware-allowed? false
                      :vi/integration-weeks 1 :vi/integration-cost-multiplier 2
                      :vi/graft-constitution-divisor 2 :vi/graft-rounding :rounding/down) ?rule]]
         (xeno-sections db))))

(defn- vi-profiles [db]
  (d/q '[:find (distinct ?entry) .
         :in [?section ...] ?level
         :where
         [(get ?section :section/page) ?page]
         [(= ?page 199)]
         [(get ?section :section/title) ?name]
         [(get ?section :section/paragraphs) ?paragraphs]
         [(first ?paragraphs) ?description]
         [(clojure.string/join "\n\n" (rest ?paragraphs)) ?body]
         [(re-matches ?level ?body) [_ ?one]]
         [(com.shc.stars-without-numbers.chapters.shared/label-ident "focus" ?name) ?id]
         [(hash-map 1 ?one) ?levels]
         [(hash-map :db/ident ?id :focus/name ?name :focus/description ?description
                 :focus/levels ?levels :section/page ?page :focus/origin-rule :swn.rule/special-vi-rules) ?entry]]
       (xeno-sections db) #"(?s)Level 1: (.*)"))

(defn vi-origin-benefits
  "The three origin foci grant skills and, in some cases, additional abilities."
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [199 199] :query/kind :entities
   :resource/kind :collection :resource/entity :ability :resource/name "VI Player Characters"}
  [db]
  (resource #'vi-origin-benefits :collection/items
    (d/q '[:find (distinct ?grant) .
           :in [?profile ...] ?sentences
           :where
           [(get ?profile :db/ident) ?id]
           [(get-in ?profile [:focus/levels 1]) ?text]
           [(clojure.string/split ?text ?sentences) ?clauses]
           [(first ?clauses) ?bonus]
           (or-join [?bonus ?clauses ?choice ?additional]
             (and [(= ?bonus "Gain Pilot as a bonus skill.")]
                  [(hash-map :ability/eligible-skills #{:skill/pilot}) ?choice]
                  [(subvec ?clauses 1 6) ?details]
                  [(clojure.string/join " " ?details) ?armor]
                  [(clojure.string/includes? ?armor "gain the vehicle’s Armor score")]
                  [(clojure.string/includes? ?armor "modified by your Dexterity score")]
                  [(clojure.string/includes? ?armor "up to three times their Fix skill")]
                  [(nth ?clauses 6) ?health]
                  [(nth ?clauses 7) ?surrogate]
                  [(clojure.string/includes? ?health "until your own normally-rolled hit point score exceeds")]
                  [(clojure.string/includes? ?surrogate "single surrogate body in lieu of your own Main Action")]
                  [(vector (hash-map :ability/type :ability/armor :ability/description ?armor
                                     :armor/uses-vehicle-armor? true :armor/base-ac 10
                                     :armor/attribute :attribute/dexterity :armor/improvement-skill :skill/fix
                                     :armor/max-purchased-ac-per-fix 3 :armor/credits-per-ac 1000)
                           (hash-map :ability/type :ability/hit-points :ability/description ?health
                                     :vi/use-higher-of-vehicle-and-own-hp? true)
                           (hash-map :ability/type :ability/surrogate :ability/description ?surrogate
                                     :ability/action :action/main :vi/surrogate-limit 1
                                     :vi/ecm-blocks-control? true)) ?additional])
             (and [(clojure.string/includes? ?bonus "intended function")]
                  [(hash-map :ability/skill-choice :skill-choice/intended-function) ?choice]
                  [(second ?clauses) ?next]
                  (or-join [?next ?additional]
                    (and [(clojure.string/starts-with? ?next "Choose an attribute")]
                         [(vector (hash-map :ability/type :ability/attribute-modifier :ability/description ?next
                                            :vi/work-related-attribute? true :vi/modifier-bonus 1
                                            :vi/modifier-cap 2)) ?additional])
                    (and [(clojure.string/starts-with? ?next "You have all the usual traits")]
                         [(vector) ?additional]))))
           [(assoc ?choice :ability/type :ability/bonus-skill :ability/description ?bonus
                   :ability/skill-picks 1 :ability/creation-rule :swn.rule/skill-training
                   :ability/advancement-rule :swn.rule/focus-advancement) ?skill]
           [(vector ?skill) ?first]
           [(into ?first ?additional) ?grants]
           [(map-indexed vector ?grants) [[?index ?effect]]]
           [(inc ?index) ?order]
           [(get ?effect :ability/type) ?kind]
           [(keyword "ability" (str (name ?id) "-" (name ?kind))) ?ability]
           [(assoc ?effect :db/ident ?ability :ability/focus ?id
                   :ability/level 1 :ability/order ?order) ?grant]]
         (vi-profiles db) #"(?<=\.)\s+")))

(defn vi-origin-foci
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [199 199] :query/kind :entities
   :resource/kind :collection :resource/entity :focus :resource/name "VI Player Characters"}
  [db]
  (resource #'vi-origin-foci :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?profile ...] ?grants
           :where
           [(get ?profile :db/ident) ?id]
           [(q [:find (distinct ?ability) .
                :in [?grant ...] ?focus
                :where
                [(get ?grant :ability/focus) ?owner]
                [(= ?focus ?owner)]
                [(get ?grant :db/ident) ?ability]]
               ?grants ?id) ?abilities]
           [(assoc ?profile :focus/abilities ?abilities) ?entry]]
         (vi-profiles db) (:collection/items (vi-origin-benefits db)))))

(defn alien-origin-rules
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [209 209] :query/kind :entities
   :resource/kind :rule :resource/entity :origin :resource/name "Alien Player Characters"}
  [db]
  (resource #'alien-origin-rules
    (d/q '[:find ?entry .
           :in [?section ...]
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Alien Player Characters")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join "\n\n" (take 2 ?paragraphs)) ?text]
           [(clojure.string/includes? ?text "pick two of the following benefits")]
           [(clojure.string/includes? ?text "or three if a couple of them are relatively minor perks")]
           [(hash-map :db/ident :swn.rule/alien-origin :rule/name ?title :rule/description ?text
                      :section/page 209 :origin/initial-focus-picks 1 :origin/typical-benefits 2
                      :origin/benefits-with-two-minor-perks 3) ?entry]]
         (xeno-sections db))))

(defn alien-origin-options
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [209 209] :query/kind :entities
   :resource/kind :collection :resource/entity :origin :resource/name "Alien Player Characters"}
  [db]
  (resource #'alien-origin-options :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?section ...] ?bonuses
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Alien Player Characters")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(partition 2 (drop 2 ?paragraphs)) [[?name ?description]]]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "alien-origin" ?name) ?id]
           [(get ?bonuses ?id {}) ?facts]
           [(assoc ?facts :db/ident ?id :origin/name ?name :origin/description ?description
                   :section/page 209) ?entry]]
         (xeno-sections db)
         {:alien-origin/aptitude-for-violence {:origin/attack-bonus 1}
          :alien-origin/natural-defenses {:origin/base-ac 15 :origin/ac-level-divisor 2 :origin/ac-rounding :rounding/up}
          :alien-origin/origin-skill {:origin/bonus-skill-count 1}
          :alien-origin/psychic-aptitude {:origin/required-classes #{:class/psychic :class/partial-psychic}
                                          :origin/maximum-effort-bonus 1}
          :alien-origin/strong-attribute {:origin/attribute-modifier-bonus 1 :origin/attribute-modifier-cap 3}
          :alien-origin/tough {:origin/maximize-first-hit-die? true :origin/reroll-subsequent-hit-die 1}})))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (xeno-sections db)

  (xenobestiary-rules db)

  (identified-table (robots-source db))

  (reaction-table db)

  (npcs-source db)

  (npcs db)

  (human-combat db)

  (expert-system-levels db)

  (robots-source db)

  (robots db)

  (robot-combat db)

  (beasts-source db)

  (beasts db)

  (beast-combat db)

  (creature-table (first (:table/tables (creature-tables db))))

  (creature-tables db)

  (beast-body-table db)

  (poison-table-source db)

  (poison-table db)

  (alien-lenses-source db)

  (alien-lenses db)

  (npc-morale-triggers db)

  (creature-poison-rules db)

  (poison-effects db)

  (poison-intervals db)

  (npc-effort-rules db)

  (swarm-rules db)

  (alien-lens-profiles db)

  (expert-system-rules db)

  (virtual-intelligence-rules db)

  (vi-player-rules db)

  (vi-profiles db)

  (vi-origin-benefits db)

  (vi-origin-foci db)

  (alien-origin-rules db)

  (alien-origin-options db)

  (d/close conn))
