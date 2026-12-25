(ns com.shc.stars-without-numbers.chapters.xenobestiary
  (:require [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource index-table prose dice-table running-head chapter-rules stat-table
                     roll-table column-rolls]]))

;;; Xenobestiary

(defn xenobestiary-rules
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [193 209] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Xenobestiary"}
  [db]
  (resource #'xenobestiary-rules :sections/items
            (chapter-rules db #"(?ms)^(XENOBESTIARY\n.*?)^FACTIONS$" 193
                           (str "XENOBESTIARY|Handling Potential Combat|The Reaction Roll|Humanity|"
                                "Degrees of Danger|Using the Table|Psychics and Special Traits|Robots and VIs|"
                                "Expert Systems and VIs|Expert System Bots|Virtual Intelligences|Types of Bots|"
                                "Robots In Your Campaign|VI Player Characters|Special VI Rules|Android|"
                                "VI Worker Bot|VI Vehicle Bot|Beasts|Creating Beasts|"
                                "Swarms|Beast Behavior|Importing Creatures|Styling the Beast|"
                                "Aliens|The Use of Aliens in the Game|The Like and the Others|Alien Biology|"
                                "Alien Psychology and Lenses|Alien Social Structure|Alien Technology|Aliens in the Sector|"
                                "Alien Motivation|Alien Player Characters"))))

(defn reaction-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [193 193] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'reaction-table
      (first (roll-table db #"(?m)^(2d6) (Reaction Result)\n((?:\d.+\n)+)"))))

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
    [(merge (dissoc ?row :row/npc) ?facts) ?actor]
    [(assoc ?actor :db/ident ?id :save/target ?target :movement/meters ?speed) ?entry]])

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
    (into #{} (map #(index-table % :row/npc)) (npcs-source db))))

(defn human-combat
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [195 195] :query/kind :entities
   :resource/kind :collection :resource/entity :npc :resource/name "Humanity"}
  [db]
  (resource #'human-combat :collection/items
    (d/q npc-combat-query (mapcat :table/rows (npcs-source db))
         #"(\d+)\+" #"(\d+)m" #"\+(\d+) x (\d+)")))

(defn expert-system-levels
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [196 196] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :expert-system}
  [db]
  (resource #'expert-system-levels
      (stat-table db :lookup ["Level" "HD" "Atk." "Skill" "Save" "Cost"]
                  #"(?m)^(\d+) (\S+) (\S+) (\S+) (.+) (\S+)\h*$"
                  [:expert-system/level :expert-system/hd :expert-system/attack :expert-system/skill :expert-system/save :expert-system/cost])))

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
  (resource #'robots (index-table (robots-source db) :row/npc)))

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
  (resource #'beasts (index-table (beasts-source db) :row/npc)))

(defn beast-combat
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [200 200] :query/kind :entities
   :resource/kind :collection :resource/entity :npc :resource/name "Beast Type"}
  [db]
  (resource #'beast-combat :collection/items
    (d/q npc-combat-query (:table/rows (beasts-source db))
         #"(\d+)\+" #"(\d+)m" #"\+(\d+) x (\d+)")))

(defn creature-tables
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 207] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Xenobestiary"}
  [db]
  (resource #'creature-tables :table/tables
      (roll-table db #"(?m)^(d\d+) (Basic Animal Features|Harmful Discharges|Alien Body Traits|Social Structure)\n((?:\d+(?:-\d+)? .+\n)+)")))

(defn beast-body-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 201] :query/kind :table
   :resource/kind :table :table/kind :dice
   :resource/name "Styling the Beast"}
  [db]
  (resource #'beast-body-table :table/tables
      (column-rolls db 201 "beast" #{"Body Plan" "Predator"})))

(defn poison-table
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [201 201] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :poison}
  [db]
  (resource #'poison-table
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
                  "Onset" "Duration")))

(defn alien-lenses
  {:query/book :stars-without-number :query/chapter :xenobestiary
   :query/pages [204 206] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :lens}
  [db]
  (resource #'alien-lenses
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
                     [(hash-map :table/roll ?roll :lens/name ?name
                                :lens/description ?description) ?entry]]
                   db #"(?ms)^(d20) Lens d20 Lens\n((?:\d[^\n]+\n)+)(.*?)^Aliens •207"
                   #"(\d+) (\w+)" running-head #"(?ms)^([A-Z]\w+)\n(.*?)(?=^[A-Z]\w+$|\z)" prose))))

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
          (:sections/items (xenobestiary-rules db)))}))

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
               [(hash-map :db/ident :swn.rule/creature-poison
                          :poison/base-rule :swn.rule/poison :poison/independent-rolls 3
                          :hazard/typical-difficulty ?target) ?rule]]
             (:sections/items (xenobestiary-rules db))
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
           [(get ?row :table/roll) ?roll]
           [(get ?row :poison/effect) ?text]
           (or-join [?text ?damage ?condition ?facts]
             (and [(re-matches ?damage ?text) [_ ?dice ?field]]
                  [(keyword "poison" ?field) ?interval]
                  [(hash-map :poison/type :poison/damage :poison/damage-dice ?dice
                             :poison/repeat-interval ?interval) ?facts])
             (and [(re-matches ?condition ?text)]
                  [(com.shc.stars-without-numbers.chapters.shared/label-ident "poison" ?text) ?type]
                  [(hash-map :poison/type ?type) ?facts]))
           [(assoc ?facts :table/roll ?roll :poison/effect ?text) ?entry]]
         (:table/rows (poison-table db))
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
           [(get ?row :table/roll) ?roll]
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
           [(assoc ?facts :table/roll ?roll :interval/field ?field :interval/text ?text) ?entry]]
         (:table/rows (poison-table db)) [:poison/onset :poison/duration]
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
               [(hash-map :db/ident :swn.rule/npc-effort
                          :effort/hit-dice-divisor 3 :effort/rounding :rounding/up) ?rule]]
             (:sections/items (xenobestiary-rules db)))]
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
               [(hash-map :db/ident :swn.rule/swarm
                          :swarm/hit-dice-multiplier 4 :swarm/one-hp-base-hit-dice 4
                          :swarm/attack-all-in-contact? true :swarm/minimum-damage-on-miss-unless-immune? true
                          :swarm/automatic-hit-with-effective-weapon? true) ?rule]]
             (:sections/items (xenobestiary-rules db)))]
    (when-not rule (throw (ex-info "Missing Swarms" {:page 200})))
    (resource #'swarm-rules rule)))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (xenobestiary-rules db)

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

  (creature-tables db)

  (beast-body-table db)

  (poison-table db)

  (alien-lenses db)

  (npc-morale-triggers db)

  (creature-poison-rules db)

  (poison-effects db)

  (poison-intervals db)

  (npc-effort-rules db)

  (swarm-rules db)

  (d/close conn))
