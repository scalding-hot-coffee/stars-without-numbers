(ns com.shc.stars-without-numbers.chapters.starships
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource index-table prose table dice-table cell-value
                     chapter-rules stat-table roll-table]]))

;;; Starships

(defn- ship-sections [db]
  (chapter-rules db #"(?ms)^(STARSHIPS\n.*?)^THE HISTORY OF SPACE$" 93
                           (str "STARSHIPS|Acquiring Starships|Navies and Piracy|Starship Hulls|"
                                "Building a Starship|Hull Types|Starship Fittings|Starship Defenses|"
                                "Starship Weaponry|Weapon Qualities|Weapon Descriptions|Ground Weapons vs[.] Ships|"
                                "Example Starships|Building a Ship|Modifying and Tuning Starships|Mods and Maintenance|"
                                "Installing Mods|Redesigning Ships|Example Starship Mods|Space Travel|"
                                "Making Spike Drills|Intra-System Travel|Sensors and Detection|Hiding and Seeking|"
                                "Pursuit and Escape|Sneaking In|Scanning Planets and Ships|Maintenance and Repair|"
                                "Spares, Repairs and Refueling|Six-Month Maintenance|Repairing Hulls and Systems|Space Combat|"
                                "The Combat Round|Ship Departments|Actions and Command Points|Attacks and Damage|"
                                "Running a Crisis|Ship Crises|Handling Crises|Ship Combat Actions|"
                                "Bridge Actions|Captain Actions|Comms Actions|Engineering Actions|"
                                "Gunnery Actions|General Actions|Dealing With a Crisis|Crises|"
                                "The Thunder of the Guns")))

;; PDF text order puts the end of the damage rules after the crisis sidebar.
(defn- rule-prose [db page title]
  (let [sections (ship-sections db)
        paragraphs (fn [p t] (some #(when (= [p t] [(:section/page %) (:section/title %)])
                                      (:section/paragraphs %)) sections))
        parts (paragraphs page title)
        body (case page
               96 (take 3 parts)
               103 (take 3 parts)
               110 (concat (butlast parts) [(str (last parts) " " (first (paragraphs 111 "Space Travel")))])
               111 (if (= title "Space Travel") (rest parts) (take 5 parts))
               112 (if (= title "Pursuit and Escape") (take 4 parts) parts)
               115 (if (= title "Attacks and Damage")
                     (concat parts (drop 4 (paragraphs 116 "Running a Crisis"))) parts)
               parts)]
    {:rule/name title :section/page page :rule/description (str/join "\n\n" body)}))

(def ^:private rule-headings
  {[102 "Weapon Qualities"] :swn.rule/ship-weapon
   [96 "Starship Fittings"] :swn.rule/ship-fitting
   [103 "Ground Weapons vs. Ships"] :swn.rule/ground-weapons-vs-ships
   [108 "Installing Mods"] :swn.rule/ship-mod-installation
   [108 "Redesigning Ships"] :swn.rule/ship-redesign
   [108 "Mods and Maintenance"] :swn.rule/mod-maintenance
   [113 "Spares, Repairs and Refueling"] :swn.rule/field-repair
   [113 "Six-Month Maintenance"] :swn.rule/ship-maintenance
   [113 "Repairing Hulls and Systems"] :swn.rule/hull-repair
   [110 "Making Spike Drills"] :swn.rule/spike-transit
   [111 "Space Travel"] :swn.rule/spike-drill
   [94 "Starship Hulls"] :swn.rule/hull
   [94 "Building a Starship"] :swn.rule/ship-construction
   [111 "Intra-System Travel"] :swn.rule/intra-system
   [112 "Hiding and Seeking"] :swn.rule/detection
   [112 "Pursuit and Escape"] :swn.rule/pursuit
   [113 "Scanning Planets and Ships"] :swn.rule/scanning
   [114 "The Combat Round"] :swn.rule/ship-round
   [115 "Actions and Command Points"] :swn.rule/command-points
   [115 "Attacks and Damage"] :swn.rule/ship-attack
   [116 "Ship Crises"] :swn.rule/ship-crisis})

(defn starships-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [93 119] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Starships"}
  [db]
  (resource #'starships-rules :sections/items
    (d/q '[:find (distinct ?entry) .
           :in [?section ...] ?rules ?layout
           :where
           [(get ?section :section/page) ?page]
           [(get ?section :section/title) ?title]
           [(get ?section :section/index) ?index]
           [(get ?section :section/paragraphs) ?paras]
           [(vector ?page ?title) ?key]
           [(get ?layout ?key [-1]) ?layout-row]
           [(first ?layout-row) ?n]
           [(rest ?layout-row) ?links]
           [(get ?rules ?key false) ?rule]
           (or-join [?rule ?title ?paras ?n ?primary]
             (and [(not= ?rule false)] [(vector (hash-map :section/rule ?rule)) ?primary])
             (and [(= ?rule false)] [(zero? ?n)] [(identity []) ?primary])
             (and [(= ?rule false)] [(not= ?n 0)]
                  [(take (max ?n 0) ?paras) ?prefix]
                  [(get (hash-map -1 ?paras) ?n ?prefix) ?body]
                  [(vector (hash-map :section/title ?title :section/paragraphs (vec ?body))) ?primary]))
           [(into ?primary ?links) ?entries]
           [(range (count ?entries)) [?i ...]]
           [(nth ?entries ?i) ?item]
           [(+ ?index ?i) ?order]
           [(assoc ?item :section/page ?page :section/index ?order) ?entry]]
         (ship-sections db) rule-headings
         ;; Keep only introductory paragraphs ahead of each table or catalog.
         {[95 "Building a Starship"] [0 {:section/table :swn.table/hulls}]
          [95 "Hull Types"] [1 {:section/catalog :swn.catalog/hulls}]
          [96 "Starship Fittings"] [0 {:section/catalog :swn.catalog/ship-fittings}]
          [97 "Building a Starship"] [0 {:section/table :swn.table/ship-fittings}]
          [98 "Building a Starship"] [0 {:section/catalog :swn.catalog/ship-fittings}]
          [99 "Building a Starship"] [0 {:section/catalog :swn.catalog/ship-fittings}]
          [100 "Building a Starship"] [0 {:section/catalog :swn.catalog/ship-fittings}]
          [101 "Starship Defenses"] [1 {:section/catalog :swn.catalog/ship-defenses}
                                     {:section/table :swn.table/ship-defenses}]
          [102 "Weapon Descriptions"] [2 {:section/catalog :swn.catalog/ship-weapons}]
          [103 "Ground Weapons vs. Ships"] [3 {:section/table :swn.table/ship-weapons}
                                           {:section/catalog :swn.catalog/ship-weapons}]
          [104 "Example Starships"] [2 {:section/catalog :swn.catalog/example-starships}]
          [105 "Example Starships"] [0 {:section/catalog :swn.catalog/example-starships}]
          [106 "Example Starships"] [0 {:section/catalog :swn.catalog/example-starships}]
          [107 "Building a Ship"] [8 {:section/catalog :swn.catalog/example-starships}]
          [109 "Example Starship Mods"] [4 {:section/catalog :swn.catalog/starship-mods}]
          [111 "Intra-System Travel"] [0 {:section/table :swn.table/spike-drill-modifiers}
                                        {:section/table :swn.table/spike-drill-mishaps}]
          [112 "Pursuit and Escape"] [0 {:section/table :swn.table/sensor-modifiers}]
          [116 "Running a Crisis"] [4]
          [117 "Bridge Actions"] [0]
          [117 "Captain Actions"] [0]
          [117 "Comms Actions"] [0]
          [117 "Engineering Actions"] [0]
          [117 "Gunnery Actions"] [0]
          [117 "General Actions"] [1 {:section/catalog :swn.catalog/ship-combat-actions}]
          [118 "Crises"] [0 {:section/catalog :swn.catalog/ship-crises}
                          {:section/table :swn.table/ship-crises}]})))

(defn hull-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [94 94] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Starship Hulls"}
  [db]
  (resource #'hull-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "four general hull classes")]
           [(assoc ?source :db/ident :swn.rule/hull
                   :hull/base-drive 1 :hull/speed-check-skill :skill/pilot
                   :hull/full-crew-months 2 :hull/life-support-inversely-proportional? true
                   :hull/external-heavy-damage-divisor 2 :hull/internal-heavy-ignores-armor? true
                   :hull/immune-small-arms? true :hull/heavy-minimum-tl 4
                   :hull/demo-charge-exception :weapon/demo-charge) ?rule]]
         (rule-prose db 94 "Starship Hulls"))))

(defn ship-construction-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [94 94] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Building a Starship"}
  [db]
  (resource #'ship-construction-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "25,000 credits")]
           [(assoc ?source :db/ident :swn.rule/ship-construction
                   :construction/hulls :swn.table/hulls :construction/fittings :swn.table/ship-fittings
                   :construction/defenses :swn.table/ship-defenses :construction/weapons :swn.table/ship-weapons
                   :construction/maintenance :swn.rule/ship-maintenance :construction/credits-per-day 25000
                   :crew/average-daily-wages 100 :crew/daily-stores 20) ?rule]]
         (rule-prose db 94 "Building a Starship"))))

(defn intra-system-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [111 111] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Intra-System Travel"}
  [db]
  (resource #'intra-system-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "forty-eight hours")]
           [(assoc ?source :db/ident :swn.rule/intra-system
                   :travel/within-region-hours 6 :travel/between-regions-hours 48
                   :travel/divide-by-drive? true :check/skill :skill/pilot :check/difficulty 9
                   :travel/trim-speed-bonus 1 :travel/trim-failure-time-multiplier 2) ?rule]]
         (rule-prose db 111 "Intra-System Travel"))))

(defn detection-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [112 112] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Hiding and Seeking"}
  [db]
  (resource #'detection-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "opposed Int/Program")]
           [(assoc ?source :db/ident :swn.rule/detection
                   :check/rule :swn.rule/opposed-skill-checks :check/skill :skill/program
                   :check/attribute :attribute/intelligence :detection/same-region-required? true
                   :detection/observer-wins-ties? false :detection/retry-hours 24
                   :detection/recheck-on-region-change? true :detection/passive-undetectable? true
                   :detection/use-best-in-group? true :detection/modifiers :swn.table/sensor-modifiers) ?rule]]
         (rule-prose db 112 "Hiding and Seeking"))))

(defn pursuit-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [112 112] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Pursuit and Escape"}
  [db]
  (resource #'pursuit-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "pursuer wins or ties")]
           [(assoc ?source :db/ident :swn.rule/pursuit
                   :check/rule :swn.rule/opposed-skill-checks :check/skill :skill/pilot
                   :check/attribute :attribute/intelligence :pursuit/lock :swn.rule/detection
                   :pursuit/same-region-required? true :pursuit/add-drive-rating? true
                   :pursuit/pursuer-wins-ties? true :pursuit/base-lead-hours 6
                   :pursuit/travel :swn.rule/intra-system) ?rule]]
         (rule-prose db 112 "Pursuit and Escape"))))

(defn scanning-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [113 113] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Scanning Planets and Ships"}
  [db]
  (resource #'scanning-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "difficulty 8")]
           [(assoc ?source :db/ident :swn.rule/scanning
                   :check/rule :swn.rule/skill-check :check/attribute :attribute/intelligence
                   :check/skill :skill/program :check/difficulty 8 :scanning/per-success-today 1
                   :scanning/failure-blocks-for-day? true :scanning/upgrade :ship-fitting/survey-sensor-array) ?rule]]
         (rule-prose db 113 "Scanning Planets and Ships"))))

(defn ship-round-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [114 114] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "The Combat Round"}
  [db]
  (resource #'ship-round-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "15 minutes")]
           [(clojure.string/includes? ?text "reroll skill checks or ensure automatic hits once per engagement")]
           [(assoc ?source :db/ident :swn.rule/ship-round
                   :ship-round/limited-abilities #{:ability/expert-skill-reroll :ability/warrior-combat-luck}
                   :ship-round/uses-per-engagement 1
                   :ship-round/minutes 15 :ship-round/die "1d8" :ship-round/pc-wins-ties? true
                   :ship-round/attributes #{:attribute/intelligence :attribute/dexterity}
                   :ship-round/reroll? false :ship-round/captain-orders-departments? true
                   :ship-round/npc-civilian-cp 4 :ship-round/npc-military-cp 5
                   :ship-round/npc-trained-cp 6 :ship-round/npc-elite-cp 7) ?rule]]
         (rule-prose db 114 "The Combat Round"))))

(defn command-points-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [115 115] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Actions and Command Points"}
  [db]
  (resource #'command-points-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "0 Command Points")]
           [(assoc ?source :db/ident :swn.rule/command-points
                   :command/starting-points 0 :command/carry-over? false :command/department-or-general? true
                   :command/round :swn.rule/ship-round) ?rule]]
         (rule-prose db 115 "Actions and Command Points"))))

(defn ship-attack-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [115 116] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Attacks and Damage"}
  [db]
  (resource #'ship-attack-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "better of the gunner")]
           [(assoc ?source :db/ident :swn.rule/ship-attack
                   :ship-attack/die "1d20" :ship-attack/add-attack-bonus? true
                   :ship-attack/best-attribute #{:attribute/dexterity :attribute/intelligence}
                   :ship-attack/add-modifier-to-damage? true :ship-attack/skill :skill/shoot
                   :ship-attack/fighter-alternative :skill/pilot :ship-attack/guns-per-gunner 1
                   :ship-attack/hit-at-or-above-ac? true :ship-attack/subtract-armor? true
                   :ship-attack/qualities :swn.rule/ship-weapon :ship-attack/shoot-foci-by-default? false
                   :ship-attack/luck :ability/warrior-combat-luck :ship-attack/luck-negates-hit? false
                   :ship-attack/luck-per-combat 1 :ship-attack/fighter-zero-hp-destroyed? true
                   :ship-attack/explosion-minutes "2d6" :check/attribute :attribute/intelligence
                   :check/skill :skill/fix :check/difficulty 10) ?rule]]
         (rule-prose db 115 "Attacks and Damage"))))

(defn ship-crisis-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [116 116] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Ship Crises"}
  [db]
  (resource #'ship-crisis-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "one Crisis per round")]
           [(assoc ?source :db/ident :swn.rule/ship-crisis
                   :crisis/voluntary-per-round 1 :crisis/usual-npc-per-combat 1
                   :crisis/exceptions #{:ship-action/into-the-fire :ship-action/keep-it-together}
                   :crisis/table :swn.table/ship-crises :crisis/response :ship-action/deal-with-a-crisis
                   :crisis/negates-hit? true :crisis/one-head-enough? true) ?rule]]
         (rule-prose db 116 "Ship Crises"))))

(defn ground-weapons-vs-ships
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [103 103] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Ground Weapons vs. Ships"}
  [db]
  (resource #'ground-weapons-vs-ships
    (d/q '[:find ?rule .
           :in ?source ?pattern
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "impossible to miss a grounded ship")]
           [(re-find ?pattern ?text) [_ ?hover ?low ?range]]
           [(assoc ?source :db/ident :swn.rule/ground-weapons-vs-ships
                   :ground-fire/grounded-auto-hit? true
                   :ground-fire/hovering-ac (parse-long ?hover)
                   :ground-fire/low-flight-ac (parse-long ?low)
                   :ground-fire/in-range-ac (parse-long ?range)) ?rule]]
         (rule-prose db 103 "Ground Weapons vs. Ships")
         #"AC (\d+) for hovering nearby, AC (\d+) for close-to-earth flight, and AC (\d+)")))

(defn ship-weapon-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [102 102] :query/kind :entities
   :resource/kind :rule :resource/entity :ship-weapon :resource/name "Weapon Qualities"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?penalty
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 102)]
               [(get ?section :section/title) ?title]
               [(= ?title "Weapon Qualities")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "double the stored ammo per unit")]
               [(clojure.string/includes? ?text "one free mass unit worth of ammunition")]
               [(clojure.string/includes? ?text "effective armor to zero")]
               [(clojure.string/includes? ?text "all fighter-class ships that have attacked the ship within the past round")]
               [(clojure.string/includes? ?text "twice and take the better result")]
               [(re-find ?penalty ?text) [_ ?digits]]
               [(parse-long ?digits) ?modifier]
               [(hash-map :db/ident :swn.rule/ship-weapon
                          :ammo/included-mass 1 :ammo/multiplier-per-extra-hull-class 2
                          :armor-piercing/minimum-armor 0 :clumsy/fighter-attack-modifier ?modifier
                          :cloud/fighter-attackers-previous-round? true :cloud/attacks-per-target 1
                          :flak/fighter-hit-rolls 2 :flak/fighter-damage-rolls 2 :flak/keep-best? true) ?rule]]
             (ship-sections db)
             #"(-\d+) to hit small fighter")]
    (when-not rule (throw (ex-info "Missing Weapon Qualities" {:page 102})))
    (resource #'ship-weapon-rules (merge (rule-prose db 102 "Weapon Qualities") rule))))

(defn- credits [raw]
  (if (= raw "No cost")
    0
    (let [[_ amount unit] (re-matches #"([\d.,]+)([kKmM]?)\*?" raw)]
      (long (* (bigdec (str/replace amount "," ""))
               (case (str/lower-case unit) "k" 1000 "m" 1000000 1))))))

(defn- fitting-requirements [cost power mass]
  (let [usage (fn [v]
                (let [s (str v)
                      amount (parse-double (str/replace s "#" ""))]
                  (if (str/starts-with? s "+") (- amount) amount)))]
    (cond-> {:fitting/rule :swn.rule/ship-fitting
             :fitting/scale-credits? (str/ends-with? cost "*")
             :fitting/scale-power? (str/ends-with? (str power) "#")
             :fitting/scale-mass? (str/ends-with? (str mass) "#")
             :fitting/base-power (usage power) :fitting/base-mass (usage mass)}
      (not= cost "Special") (assoc :fitting/base-credits (credits cost)))))

(defn- hulls-source [db]
  (stat-table db :reference ["Hull Type" "Cost" "Speed" "Armor" "HP" "Crew" "AC" "Power" "Mass" "Hard." "Class"]
              #"(?m)^(.+) ([\d.]+[km]) (\S+) (\d+) (\d+) ([\d,/]+) (\d+) (\d+) (\d+) (\d+) (\w+)\h*$"
              [:hull/type :hull/cost :hull/speed :hull/armor :hull/hp :hull/crew :hull/ac :hull/power :hull/mass :hull/hardpoints :hull/class]
              :reference [:row/hull "hull-type"]))

(defn hulls
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [95 95] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :hull}
  [db]
  (resource #'hulls (assoc (index-table (hulls-source db) :row/hull) :db/ident :swn.table/hulls)))

(defn hull-crew
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [95 95] :query/kind :entities
   :resource/kind :collection :resource/entity :hull :resource/name "Hull Type"}
  [db]
  (let [rows
    (d/q '[:find ?entry ?shared
           :in [?row ...] ?crew ?number [?section ...] ?pattern ?credits
           :where
           [(get ?section :section/page) ?page]
           [(= ?page 95)]
           [(get ?section :section/paragraphs) [?paragraph ...]]
           [(re-matches ?pattern ?paragraph) [_ ?heading ?description]]
           [(get ?row :hull/type) ?name]
           [(get {"Small Station" "Stations" "Large Station" "Stations"} ?name ?name) ?heading]
           [(get ?row :hull/cost) ?cost]
           [(?credits ?cost) ?price]
           [(get ?row :row/hull) ?id]
           [(dissoc ?row :row/hull) ?hull]
           [(get ?row :hull/crew) ?range]
           [(re-matches ?crew ?range) [_ ?low ?high]]
           [(?number ?low) ?minimum]
           [(?number ?high) ?maximum]
           (or-join [?heading ?description ?page ?shared ?details]
             (and [(= ?heading "Stations")]
                  [(hash-map :db/ident :hull-description/stations :hull/description ?description
                             :section/page ?page :hull/heading ?heading) ?shared]
                  [(hash-map :hull/common-description :hull-description/stations) ?details])
             (and [(not= ?heading "Stations")]
                  [(hash-map) ?shared]
                  [(hash-map :hull/description ?description) ?details]))
           [(merge ?hull ?details) ?profile]
           [(assoc ?profile :db/ident ?id :hull/rule :swn.rule/hull :section/page ?page
                   :hull/credits ?price
                   :crew/minimum ?minimum :crew/maximum ?maximum) ?entry]]
         (:table/rows (hulls-source db)) #"([\d,]+)/([\d,]+)" cell-value
         (ship-sections db) #"^([^:]+): (.*)" credits)]
    (resource #'hull-crew
      {:db/ident :swn.catalog/hulls
       :collection/items (into #{} (map first) rows)
       :catalog/descriptions (into #{} (keep (comp not-empty second)) rows)})))

(defn- ship-fittings-source [db]
  (stat-table db :reference ["Ship Fitting" "Cost" "Power" "Mass" "Class" "Effect"]
              #"(?m)^(.+?) ([\d.*km/]+|No cost|Special) (\S+) (\S+) (Fighter|Frigate|Cruiser|Capital) +(.+)\h*$"
              [:ship-fitting/name :ship-fitting/cost :ship-fitting/power :ship-fitting/mass :ship-fitting/class :ship-fitting/effect]
              :reference [:row/ship-fitting "ship-fitting"]
              :note-pattern #"(?ms)^Some (?:costs are marked with an asterisk.*?capital ship\.|power and mass entries are marked.*?not 25,000\.)"))

(defn ship-fittings
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [97 97] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :ship-fitting}
  [db]
  (resource #'ship-fittings (assoc (index-table (ship-fittings-source db) :row/ship-fitting) :db/ident :swn.table/ship-fittings)))

(defn- ship-defenses-source [db]
  (stat-table db :reference ["Ship Defense" "Cost" "Power" "Mass" "Class" "Effect"]
              #"(?m)^(.+?) ([\d.*km/]+|No cost|Special) (\S+) (\S+) (Fighter|Frigate|Cruiser|Capital) +(.+)\h*$"
              [:ship-defense/name :ship-defense/cost :ship-defense/power :ship-defense/mass :ship-defense/class :ship-defense/effect]
              :reference [:row/ship-defense "ship-defense"]))

(defn ship-defenses
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [101 101] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :ship-defense}
  [db]
  (resource #'ship-defenses (assoc (index-table (ship-defenses-source db) :row/ship-defense) :db/ident :swn.table/ship-defenses)))

(defn- ship-weapons-source [db]
  (stat-table db :reference ["Ship Weapon" "Cost" "Dmg" "Power" "Mass" "Hard." "Class" "TL" "Qualities"]
              #"(?m)^(.+?) (\S+) (\S+) (\d+) (\d+) (\d+) (\w+) (\d+) (.+)\h*$"
              [:ship-weapon/name :ship-weapon/cost :ship-weapon/damage :ship-weapon/power :ship-weapon/mass :ship-weapon/hardpoints :ship-weapon/class :ship-weapon/tl :ship-weapon/qualities]
              :reference [:row/ship-weapon "ship-weapon"]))

(defn ship-weapons
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [103 103] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :ship-weapon}
  [db]
  (resource #'ship-weapons (assoc (index-table (ship-weapons-source db) :row/ship-weapon) :db/ident :swn.table/ship-weapons)))

(defn ship-weapon-qualities
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [102 103] :query/kind :entities
   :resource/kind :collection :resource/entity :ship-weapon :resource/name "Ship Weapon"}
  [db]
  (assoc (resource #'ship-weapon-qualities :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?ap ?ammo [?section ...] ?description-pattern ?credits ?separator
           :where
           [(get ?section :section/page) ?page]
           [(contains? #{102 103} ?page)]
           [(get ?section :section/paragraphs) [?paragraph ...]]
           [(re-matches ?description-pattern ?paragraph) [_ ?name ?description]]
           [(get ?row :ship-weapon/name) ?name]
           [(get ?row :ship-weapon/cost) ?cost]
           [(clojure.string/split ?cost ?separator) ?prices]
           [(first ?prices) ?base-price]
           [(?credits ?base-price) ?price]
           [(get ?row :ship-weapon/qualities) ?tags]
           [(clojure.string/includes? ?tags "Flak") ?flak]
           [(clojure.string/includes? ?tags "Cloud") ?cloud]
           [(clojure.string/includes? ?tags "Clumsy") ?clumsy]
           (or-join [?tags ?ap ?penetration]
             (and [(re-find ?ap ?tags) [_ ?value]] [(parse-long ?value) ?penetration])
             (and [(not (re-find ?ap ?tags))] [(identity 0) ?penetration]))
           (or-join [?tags ?ammo ?prices ?credits ?capacity]
             (and [(re-find ?ammo ?tags) [_ ?rounds]]
                  [(parse-long ?rounds) ?count]
                  [(second ?prices) ?per-round]
                  [(?credits ?per-round) ?round-price]
                  [(hash-map :ammo/credits-per-round ?round-price :ammo/rounds-per-mass ?count) ?capacity])
             (and [(not (re-find ?ammo ?tags))] [(identity {}) ?capacity]))
           [(get ?row :row/ship-weapon) ?id]
           [(dissoc ?row :row/ship-weapon) ?base]
           [(merge ?base ?capacity) ?weapon]
           [(assoc ?weapon :db/ident ?id :section/page ?page :ship-weapon/description ?description
                   :ship-weapon/credits ?price :ship-weapon/rule :swn.rule/ship-weapon
                   :ship-weapon/flak? ?flak :ship-weapon/cloud? ?cloud
                   :ship-weapon/clumsy? ?clumsy :ship-weapon/armor-piercing ?penetration) ?entry]]
         (:table/rows (ship-weapons-source db)) #"AP (\d+)" #"Ammo (\d+)"
         (ship-sections db) #"^([^:]+): (.*)" credits #"/"))
         :db/ident :swn.catalog/ship-weapons))

(defn example-starships
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [104 107] :query/kind :entities
   :resource/kind :collection :resource/entity :ship
   :resource/name "Example Starships"}
  [db]
  (assoc (resource #'example-starships :collection/items
      (d/q '[:find (distinct ?entry) .
             :in $ ?ship ?columns ?value ?scope ?header ?details ?clean
                 ?drive ?torpedoes ?separator ?cargo ?counted ?weapon ?bay ?aliases ?price-pattern ?credits
             :where
             [_ :PDFTextStripper/getText ?text]
             [(re-find ?scope ?text) [_ ?pages]]
             [(clojure.string/split ?pages ?header) ?parts]
             [(map-indexed vector ?parts) [[?offset ?body]]]
             [(+ 104 ?offset) ?page]
             [(re-seq ?ship ?body) ?matches]
             [(map-indexed vector ?matches) [[?index ?match]]]
             [(inc ?index) ?order]
             [(rest ?match) ?cells]
             [(butlast ?cells) ?numbers]
             [(mapv ?value ?numbers) ?stats]
             [(zipmap ?columns ?stats) ?ship-map]
             [(last ?cells) ?raw]
             [(re-find ?details ?raw) [_ ?weapons ?defenses ?fittings ?cost ?intro]]
             [(?clean ?intro) ?description]
             [(?clean ?cost) ?price]
             [(get ?ship-map :ship/name) ?name]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "ship" ?name) ?id]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "hull-type" ?name) ?hull]
             ;; Drive-1 is part of the base hull. Only higher ratings are fitting upgrades.
             [(re-find ?drive ?fittings) [?drive-label ?rating]]
             [(parse-long ?rating) ?level]
             (or-join [?fittings ?torpedoes ?supplies]
               (and [(re-find ?torpedoes ?fittings) [?label ?digits]]
                    [(parse-long ?digits) ?rounds]
                    [(hash-map :ammunition/label ?label :ammunition/rounds ?rounds
                               :ammunition/weapon :ship-weapon/torpedo-launcher) ?ammo]
                    [(hash-map :ship/ammunition (hash-set ?ammo)) ?supplies])
               (and [(not (re-find ?torpedoes ?fittings))]
                    [(hash-map) ?supplies]))
             [(vector (vector :ship/weapons "ship-weapon" ?weapons)
                      (vector :ship/defenses "ship-defense" ?defenses)
                      (vector :ship/fittings "ship-fitting" ?fittings)) ?lists]
             [(q [:find (distinct ?installation) .
                  :in [[?category ?domain ?lines]] ?split ?ammo-pattern ?tonnage ?quantity ?attack ?hangar ?names
                  :where
                  [(clojure.string/split ?lines ?split) ?labels]
                  [(count ?labels) ?n]
                  [(range ?n) [?i ...]]
                  [(nth ?labels ?i) ?printed]
                  [(not (contains? #{"None" "Spike Drive-1"} ?printed))]
                  [(not (re-matches ?ammo-pattern ?printed))]
                  [(inc ?i) ?position]
                  (or-join [?printed ?tonnage ?quantity ?item ?amount]
                    (and [(re-matches ?tonnage ?printed) [_ ?weight]]
                         [(com.shc.stars-without-numbers.chapters.shared/cell-value ?weight) ?tons]
                         [(identity "Cargo space") ?item]
                         [(hash-map :cargo/tons ?tons) ?amount])
                    (and [(not (re-matches ?tonnage ?printed))]
                         [(re-matches ?quantity ?printed) [_ ?number ?item]]
                         [(parse-long ?number) ?units]
                         [(hash-map :installation/count ?units) ?amount])
                    (and [(not (re-matches ?quantity ?printed))]
                         [(not (re-matches ?tonnage ?printed))]
                         [(identity ?printed) ?item]
                         [(hash-map :installation/count 1) ?amount]))
                  (or-join [?item ?attack ?hangar ?title ?facts]
                    (and [(re-matches ?attack ?item) [_ ?title ?to-hit ?damage ?tags]]
                         [(parse-long ?to-hit) ?bonus]
                         [(hash-map :installation/hit-bonus ?bonus :installation/damage ?damage
                                    :installation/qualities ?tags) ?facts])
                    (and [(re-matches ?hangar ?item) [_ ?title ?craft]]
                         ;; "Fighters" identifies a class, not a specific example ship.
                         [(get {"Corvettes" {:bay/ship :ship/corvette}
                                "Shuttle" {:bay/ship :ship/shuttle}} ?craft {}) ?link]
                         [(assoc ?link :bay/craft ?craft) ?facts])
                    (and [(not (re-matches ?attack ?item))]
                         [(not (re-matches ?hangar ?item))]
                         [(identity ?item) ?title]
                         [(hash-map) ?facts]))
                  [(get ?names ?title ?title) ?catalog-label]
                  [(com.shc.stars-without-numbers.chapters.shared/label-ident ?domain ?catalog-label) ?component]
                  [(merge ?amount ?facts) ?data]
                  [(assoc ?data :installation/component ?component :installation/label ?printed
                                :installation/category ?category :installation/order ?position) ?installation]]
                 ?lists ?separator ?torpedoes ?cargo ?counted ?weapon ?bay ?aliases) ?loadout]
             [(re-matches ?price-pattern ?price) [_ ?base ?maint ?wages ?crew-size]]
             [(?credits ?base) ?purchase]
             [(?credits ?maint) ?upkeep]
             [(?credits ?wages) ?yearly]
             [(?value ?crew-size) ?crew-count]
             [(merge ?ship-map ?supplies) ?profile]
             [(assoc ?profile :db/ident ?id :ship/hull ?hull :section/page ?page :ship/order ?order
                       :ship/drive-rating ?level :ship/loadout ?loadout :ship/drive-label ?drive-label
                        :ship/credits ?purchase :ship/maintenance :swn.rule/ship-maintenance
                       :ship/maintenance-credits ?upkeep :ship/yearly-crew-credits ?yearly
                       :ship/paid-crew ?crew-count :ship/cost ?price :ship/description ?description) ?entry]]
           db #"(?ms)^([^\n]+)\nHP: (\d+) Power: (\d+)/(\d+) free\nAC: (\d+) Mass: (\d+)/(\d+) free\nArmor: (\d+) Crew: ([\d,/]+)\nSpeed: (\d+) Hull Class: (\w+)\nCrew Skill: ([+-]\d+) NPC CP: (\d+)\n(.*?)(?=^[^\n]+\nHP:|^Building a Ship$|\z)"
           [:ship/name :ship/hp :ship/power :ship/free-power :ship/ac :ship/mass :ship/free-mass
            :ship/armor :ship/crew :ship/speed :ship/hull-class :ship/crew-skill :ship/npc-cp]
           cell-value #"(?ms)^104• Example Starships\n(.*?)^108•"
           #"(?m)^(?:Example Starships •105\h*|106• Example Starships|Building a Ship)\n"
           #"(?ms)^Weapons:\s*(.*?)\nDefenses:\s*(.*?)\nFittings:\s*(.*?)\nCost:\s*(.*?yearly crew cost[^\n]*)\n(.*)" prose
           #"(?:Spike )?Drive-(\d+)" #"(\d+) Torpedoes"
           ;; Split between entries, leaving the comma in 3,400 and weapon qualities intact.
           #"\n|, (?![^()]*\))" #"([\d,]+) tons (?:of )?cargo(?: space)?" #"(\d+) (.+)"
           #"(.+) \(([+-]\d+)/(\d+d\d+), (.+)\)" #"(.+) w/(.+)"
           {"Plasma Beams" "Plasma Beam" "Multifocal Lasers" "Multifocal Laser"
            "Light. Charge Mant." "Lightning Charge Mantle" "Vortex Tunnel" "Vortex Tunnel Inductor"
            "Torpedo" "Torpedo Launcher" "Survey Sensors" "Survey sensor array" "Fuel Bunker" "Fuel bunkers"
            "Spike Drive-2" "Drive-2 upgrade" "Spike Drive-3" "Drive-3 upgrade" "Drive-3" "Drive-3 upgrade"}
           #"([\d.,KM]+) base(?: price)?, ([\d.,KM]+) maintenance,?\s+([\d.,KM]+) yearly crew cost for ([\d,]+) (?:crew|pilot)"
           credits))
         :db/ident :swn.catalog/example-starships))

(defn spike-drill-modifiers
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [111 111] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :spike-drill}
  [db]
  (resource #'spike-drill-modifiers
      (let [[_ rows]
            (d/q '[:find [?base (distinct ?entry)]
                   :in $ ?scope ?row
                   :where
                   [_ :PDFTextStripper/getText ?text]
                   [(re-find ?scope ?text) [_ ?number ?body]]
                   [(parse-long ?number) ?base]
                   [(re-seq ?row ?body) [[_ ?label ?amount]]]
                   [(parse-long ?amount) ?modifier]
                   [(hash-map :spike-drill/circumstance ?label :spike-drill/modifier ?modifier) ?entry]]
                 db #"(?ms)^Spike Drills\nBase difficulty for a spike drill (\d+)\n(.*?)^3d6 Spike Drill Mishap"
                 #"(?m)^(.+) ([+-]\d+)\h*$")]
        (assoc (table :lookup ["Spike Drills"] rows) :db/ident :swn.table/spike-drill-modifiers))))

(defn- spike-drill-mishaps-source [db]
  (let [table (first (roll-table db #"(?ms)^(3d6) (Spike Drill Mishap)\n(.*?)^112•"))]
    (assoc table :table/rows
             (d/q '[:find (distinct ?entry) .
                    :in [?row ...] ?sentence
                    :where
                    [(get ?row :table/result) ?text]
                    [(re-find ?sentence ?text) ?label]
                    [(com.shc.stars-without-numbers.chapters.shared/label-ident "mishap" ?label) ?id]
                    [(assoc ?row :row/mishap ?id) ?entry]]
                  (:table/rows table) #"^[^.]+"))))

(defn spike-drill-mishaps
  "Page 111 prints both 13–16 and 16–17. A roll of 16 has two outcomes."
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [111 111] :query/kind :table
   :resource/kind :table :table/kind :dice}
  [db]
  (let [source (spike-drill-mishaps-source db)]
    (resource #'spike-drill-mishaps
      (assoc source :db/ident :swn.table/spike-drill-mishaps
             :table/rows (into #{} (map #(dissoc % :table/result :table/name)) (:table/rows source))))))

(defn sensor-modifiers
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [112 112] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :sensor}
  [db]
  (let [rows (d/q '[:find (distinct ?entry) .
                    :in $ ?scope ?wrap ?pair
                    :where
                    [_ :PDFTextStripper/getText ?text]
                    [(re-find ?scope ?text) [_ ?raw]]
                    [(clojure.string/replace ?raw ?wrap "planetary population centers ") ?body]
                    [(re-seq ?pair ?body) [[_ ?prefix ?label ?n]]]
                    [(get {"" :observer " " :target} ?prefix) ?side]
                    [(parse-long ?n) ?modifier]
                    [(hash-map :sensor/side ?side :sensor/circumstance ?label :sensor/modifier ?modifier) ?entry]]
                  db #"(?ms)^Observer is[.]{3} Mod Target Ship is[.]{3} Mod\n(.*?)^Sneaking In"
                  #"planetary\s+population centers\s+"
                  #"(?m)(^|(?<=[+-]\d) )([A-Za-z ]+?) ([+-]\d+)")]
    (resource #'sensor-modifiers
      (assoc (table :lookup ["Observer is..." "Mod" "Target Ship is..." "Mod"] rows)
             :db/ident :swn.table/sensor-modifiers))))

(defn- ship-crises-source [db]
  (dice-table "Ship Crisis"
          (d/q '[:find [?die (distinct ?entry)]
                 :in $ ?table ?row
                 :where
                 [_ :PDFTextStripper/getText ?text]
                 [(re-find ?table ?text) [_ ?die ?body]]
                 [(re-seq ?row ?body) [[_ ?face ?name ?type]]]
                 [(parse-long ?face) ?roll]
                 [(com.shc.stars-without-numbers.chapters.shared/label-ident "crisis" ?name) ?id]
                 [(hash-map :row/crisis ?id :table/roll ?roll
                            :ship-crisis/name ?name :ship-crisis/type ?type) ?entry]]
               db #"(?m)^(d10) Ship Crisis Type\n((?:\d.+\n)+)" #"(?m)^(\d+) (.+) (\w+)$")
              "Type"))

(defn ship-crises
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [118 118] :query/kind :table
   :resource/kind :table :table/kind :dice :resource/entity :ship-crisis}
  [db]
  (resource #'ship-crises (assoc (index-table (ship-crises-source db) :row/crisis) :db/ident :swn.table/ship-crises)))

(defn spike-transit-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [110 111] :query/kind :entities
   :resource/kind :rule :resource/entity :spike-drill :resource/name "Making Spike Drills"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 110)]
               [(get ?section :section/title) ?title]
               [(= ?title "Making Spike Drills")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "six days per hex traveled, divided by the spike drill rating")]
               [(clojure.string/includes? ?text "increase their effective drive rating by 1")]
               [(hash-map :db/ident :swn.rule/spike-transit
                          :transit/range-equals-rating? true :transit/fuel-loads 1 :transit/trim-adds-range? false
                          :transit/days-per-hex 6 :transit/divide-by-rating? true
                          :transit/trim-speed-rating-bonus 1) ?rule]]
             (ship-sections db))]
    (when-not rule (throw (ex-info "Missing Making Spike Drills" {:page 110})))
    (resource #'spike-transit-rules (merge (rule-prose db 110 "Making Spike Drills") rule))))

(defn spike-drill-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [111 111] :query/kind :entities
   :resource/kind :rule :resource/entity :spike-drill :resource/name "Space Travel"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?drill
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 111)]
               [(get ?section :section/title) ?title]
               [(= ?title "Space Travel")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?drill ?text) [_ ?minutes ?difficulty ?automatic]]
               [(parse-long ?minutes) ?duration]
               [(parse-long ?difficulty) ?base]
               [(parse-long ?automatic) ?safe]
               [(clojure.string/includes? ?text "other sentient-grade intellect")]
               [(clojure.string/includes? ?text "Most ships require at least three crew members")]
               [(hash-map :db/ident :swn.rule/spike-drill
                          :drill/sentient-navigator? true :drill/usual-watch-crew 3 :drill/minimum-pilots 1
                          :check/attribute :attribute/intelligence :check/skill :skill/pilot
                          :check/base-difficulty ?base :check/automatic-at-or-below ?safe
                          :drill/mishaps :swn.table/spike-drill-mishaps :drill/modifiers :swn.table/spike-drill-modifiers
                          :drill/transit :swn.rule/spike-transit :check/rule :swn.rule/skill-check
                          :drill/minutes ?duration :drill/rushed-rounds 1) ?rule]]
             (ship-sections db)
             #"Int/Pilot.*?taking (\d+) minutes.*?one ship combat round.*?base difficulty is (\d+).*?final difficulty is (\d+) or less")]
    (when-not rule (throw (ex-info "Missing Space Travel" {:page 111})))
    (resource #'spike-drill-rules (merge (rule-prose db 111 "Space Travel") rule))))

(defn ship-combat-actions
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [117 117] :query/kind :entities
   :resource/kind :collection :resource/entity :ship-action :resource/name "Ship Combat Actions"}
  [db]
  (assoc (resource #'ship-combat-actions :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?section ...] ?pattern
           :where
           [(get ?section :section/page) ?page]
           [(= ?page 117)]
           [(get ?section :section/title) ?department]
           [(= ?department "General Actions") ?exclusive]
           [(get ?section :section/paragraphs) ?paras]
           [(clojure.string/join " " ?paras) ?text]
           [(re-seq ?pattern ?text) [[_ ?name ?cost ?description]]]
           [(parse-long ?cost) ?cp]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "ship-action" ?name) ?id]
           (or-join [?name ?facts]
             (and [(= ?name "Escape Combat")]
                  [(hash-map :check/rule :swn.rule/opposed-skill-checks
                             :check/attributes #{:attribute/intelligence :attribute/dexterity} :check/skill :skill/pilot :check/add-speed? true :check/opposed? true
                             :escape/against-fastest? true :escape/gain-per-opponent 1
                             :escape/threshold-per-opponent 3) ?facts])
             (and [(= ?name "Evasive Maneuvers")]
                  [(hash-map :check/rule :swn.rule/skill-check
                             :check/attributes #{:attribute/intelligence :attribute/dexterity} :check/skill :skill/pilot :check/difficulty 9
                             :ship-action/until-next-turn? true :ac/bonus-skill :skill/pilot :ship-action/per-round 1) ?facts])
             (and [(= ?name "Pursue Target")]
                  [(hash-map :check/rule :swn.rule/opposed-skill-checks
                             :check/attributes #{:attribute/intelligence :attribute/dexterity} :check/skill :skill/pilot :check/add-speed? true :check/opposed? true :escape/remove 1) ?facts])
             (and [(= ?name "Into the Fire")]
                  [(hash-map :crisis/accept :crisis/crew-lost :command/gain-skill :skill/lead
                             :command/gain-base 1 :ship-action/per-round 1) ?facts])
             (and [(= ?name "Keep It Together")]
                  [(hash-map :ship-action/timing :action/instant :ship-action/per-round 1 :crisis/instead-of-hit? true) ?facts])
             (and [(= ?name "Support Department")]
                  [(hash-map :command/discount 2 :command/discount-actions 1 :ship-action/per-round 1) ?facts])
             (and [(= ?name "Crash Systems")]
                  [(hash-map :check/rule :swn.rule/opposed-skill-checks
                             :check/attribute :attribute/intelligence :check/skill :skill/program :check/opposed? true
                             :command/next-turn-penalty-skill :skill/program) ?facts])
             (and [(= ?name "Defeat ECM")]
                  [(hash-map :check/rule :swn.rule/opposed-skill-checks
                             :check/attribute :attribute/intelligence :check/skill :skill/program :check/opposed? true
                             :attack/bonus-skill :skill/program :attack/bonus-multiplier 2) ?facts])
             (and [(= ?name "Sensor Ghost")]
                  [(hash-map :check/rule :swn.rule/skill-check
                             :check/attribute :attribute/intelligence :check/skill :skill/program :check/difficulty 9
                             :ship-action/until-next-turn? true :ac/bonus-skill :skill/program :ship-action/per-round 1) ?facts])
             (and [(= ?name "Boost Engines")]
                  [(hash-map :check/rule :swn.rule/skill-check
                             :check/attribute :attribute/intelligence :check/skill :skill/fix :check/difficulty 8 :ship-action/until-next-turn? true :speed/bonus 2) ?facts])
             (and [(= ?name "Damage Control")]
                  [(hash-map :check/rule :swn.rule/skill-check
                             :check/attribute :attribute/intelligence :check/skill :skill/fix :check/difficulty 7 :check/per-prior-attempt 1
                             :repair/hp-per-fix {:hull/fighter 2 :hull/frigate 3 :hull/cruiser 4 :hull/capital 6}) ?facts])
             (and [(= ?name "Emergency Repairs")]
                  [(hash-map :check/rule :swn.rule/skill-check
                             :check/attribute :attribute/intelligence :check/skill :skill/fix :check/difficulty 8 :repair/drive-levels 1
                             :repair/destroyed-systems? false) ?facts])
             (and [(= ?name "Fire All Guns")]
                  [(hash-map :ship-attack/rule :swn.rule/ship-attack :attack/all-weapons? true) ?facts])
             (and [(= ?name "Fire One Weapon")]
                  [(hash-map :ship-attack/rule :swn.rule/ship-attack :attack/weapons 1) ?facts])
             (and [(= ?name "Target Systems")]
                  [(hash-map :ship-attack/rule :swn.rule/ship-attack :attack/requires :ship-action/fire-one-weapon :attack/modifier -4
                             :damage/destroys-disabled? true :damage/divisor-before-armor 2 :damage/drive-levels 1) ?facts])
             (and [(= ?name "Above and Beyond")]
                  [(hash-map :check/rule :swn.rule/skill-check
                             :check/difficulty 9 :command/gain-base 1 :command/add-skill? true
                             :command/failure-change -1) ?facts])
             (and [(= ?name "Deal With a Crisis")]
                  [(hash-map :check/rule :swn.rule/skill-check
                             :check/usual-difficulty 10 :check/situational-adjustment 2 :crisis/can-aid? true) ?facts])
             (and [(= ?name "Do Your Duty")]
                  [(hash-map :command/gain-base 1 :ship-action/repeat-same-act? false) ?facts]))
           [(assoc ?facts :db/ident ?id :command/rule :swn.rule/command-points :ship-action/name ?name :ship-action/department ?department
                   :ship-action/description ?description :ship-action/exclusive? ?exclusive
                   :ship-action/command-points ?cp) ?entry]]
         (ship-sections db)
         #"([A-Z]\w+(?: (?:[A-Z]\w+|and|the|a))*) \((\d+) CP\): (.*?)(?= [A-Z]\w+(?: (?:[A-Z]\w+|and|the|a))* \(\d+ CP\):|\z)"))
         :db/ident :swn.catalog/ship-combat-actions))

(defn ship-fitting-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [96 96] :query/kind :entities
   :resource/kind :rule :resource/entity :ship-fitting :resource/name "Starship Fittings"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?costs ?usage
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 96)]
               [(get ?section :section/title) ?title]
               [(= ?title "Starship Fittings")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?costs ?text) [_ ?a ?b ?c]]
               [(re-find ?usage ?text) [_ ?x ?y ?z]]
               [(parse-long ?a) ?f]
               [(parse-long ?b) ?cr]
               [(parse-long ?c) ?cap]
               [(parse-long ?x) ?f2]
               [(parse-long ?y) ?cr2]
               [(parse-long ?z) ?cap2]
               [(hash-map :hull/fighter 1 :hull/frigate ?f :hull/cruiser ?cr :hull/capital ?cap) ?cost]
               [(hash-map :hull/fighter 1 :hull/frigate ?f2 :hull/cruiser ?cr2 :hull/capital ?cap2) ?space]
               [(hash-map :db/ident :swn.rule/ship-fitting
                          :fitting/asterisk-credit-multipliers ?cost
                          :fitting/hash-power-mass-multipliers ?space :fitting/rounding :rounding/up) ?rule]]
             (ship-sections db)
             #"asterisk.*?by (\d+) when.*?by (\d+) when.*?by (\d+) when"
             #"hashmark.*?by (\d+) for frigates, (\d+) for cruisers, and (\d+) for capital ships, rounded up")]
    (when-not rule (throw (ex-info "Missing Starship Fittings" {:page 96})))
    (resource #'ship-fitting-rules (merge (rule-prose db 96 "Starship Fittings") rule))))

(defn ship-mod-installation
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [108 108] :query/kind :entities
   :resource/kind :rule :resource/entity :mod :resource/name "Installing Mods"}
  [db]
  (resource #'ship-mod-installation
    (d/q '[:find ?rule .
           :in ?source ?rates
           :where
           [(get ?source :rule/description) ?text]
           [(re-find ?rates ?text) [_ ?crew ?yard]]
           [(clojure.string/includes? ?text "less than a day that reclaims any pretech components")]
           [(clojure.string/includes? ?text "larger than a frigate-class hull")]
           [(clojure.string/includes? ?text "might take a week’s painstaking labor for every 5,000 credits")]
           [(assoc ?source :db/ident :swn.rule/ship-mod-installation :mod/skill :skill/fix
                   :installation/crew-credits-per-day (* 1000 (parse-long ?crew))
                   :installation/yard-credits-per-day (* 1000 (parse-long ?yard))
                   :installation/solo-maximum-class :hull/frigate
                   :installation/solo-estimated-credits-per-week 5000
                   :removal/under-days 1 :removal/recovers-components? true
                   :removal/recovers-credits? false) ?rule]]
         (rule-prose db 108 "Installing Mods")
         #"crew per (\d+),000 credits in mod cost, or one day per (\d+),000 credits")))

(defn ship-redesign
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [108 108] :query/kind :entities
   :resource/kind :rule :resource/entity :mod :resource/name "Redesigning Ships"}
  [db]
  (resource #'ship-redesign
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "five times the usual cost in credits and twice as many pretech components")]
           [(clojure.string/includes? ?text "only the normal price of the mod")]
           [(clojure.string/includes? ?text "twice the engineer’s Fix skill score")]
           [(clojure.string/includes? ?text "25,000 credits")]
           [(assoc ?source :db/ident :swn.rule/ship-redesign :mod/skill :skill/fix
                   :redesign/requires-shipyard? true :redesign/credits-per-day 25000
                   :redesign/integrated-mods-per-skill-level 2 :redesign/integrated-maintenance? false
                   :redesign/retrofit {:mod/credit-multiplier 5 :mod/component-multiplier 2}
                   :redesign/new-hull {:mod/credit-multiplier 1 :mod/component-multiplier 1}) ?rule]]
         (rule-prose db 108 "Redesigning Ships"))))

(defn mod-maintenance-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [108 108] :query/kind :entities
   :resource/kind :rule :resource/entity :mod :resource/name "Mods and Maintenance"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 108)]
               [(get ?section :section/title) ?title]
               [(= ?title "Mods and Maintenance")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "Intelligence modifier plus their Constitution modifier plus three times their Fix score")]
               [(clojure.string/includes? ?text "whether for equipment or starships")]
               [(clojure.string/includes? ?text "one week of active use")]
               [(clojure.string/includes? ?text "at least 8 hours repairing")]
               [(hash-map :db/ident :swn.rule/mod-maintenance
                          :maintenance/score-rule :swn.rule/equipment-mod-maintenance
                          :maintenance/active-weeks-to-failure 1 :maintenance/parked-counts? false
                          :maintenance/dependent-functions-fail? true :maintenance/minimum-repair-hours 8
                          :maintenance/minimum-fix-as-installation? true) ?rule]]
             (ship-sections db))]
    (when-not rule (throw (ex-info "Missing Mods and Maintenance" {:page 108})))
    (resource #'mod-maintenance-rules (merge (rule-prose db 108 "Mods and Maintenance") rule))))

(defn field-repair-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [113 113] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Spares, Repairs and Refueling"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?prices
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 113)]
               [(get ?section :section/title) ?title]
               [(= ?title "Spares, Repairs and Refueling")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?prices ?text) [_ ?parts ?fuel]]
               [(com.shc.stars-without-numbers.chapters.shared/cell-value ?parts) ?spares]
               [(parse-long ?fuel) ?credits]
               [(hash-map :db/ident :swn.rule/field-repair
                          :repair/spare-credits-per-ton ?spares :repair/field-time-multiplier 4
                          :fuel/credits-per-load ?credits) ?rule]]
             (ship-sections db)
             #"hold ([\d,]+) credits.*?quadrupled.*?flat (\d+) credits")]
    (when-not rule (throw (ex-info "Missing Spares, Repairs and Refueling" {:page 113})))
    (resource #'field-repair-rules (merge (rule-prose db 113 "Spares, Repairs and Refueling") rule))))

(defn ship-maintenance-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [113 113] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Six-Month Maintenance"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?schedule
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 113)]
               [(get ?section :section/title) ?title]
               [(= ?title "Six-Month Maintenance")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?schedule ?text) [_ ?rate ?mod ?threshold ?chance]]
               [(parse-long ?rate) ?percent]
               [(parse-long ?mod) ?penalty]
               [(parse-long ?threshold) ?limit]
               [(parse-long ?chance) ?risk]
               [(hash-map :db/ident :swn.rule/ship-maintenance
                          :maintenance/interval-months 6 :maintenance/non-crew-percent ?percent
                          :maintenance/check-and-hit-penalty-per-miss ?penalty
                          :maintenance/breakdown-threshold ?limit :maintenance/monthly-risk-percent ?risk) ?rule]]
             (ship-sections db)
             #"(\d+)% of its total non-crew cost every six months.*?(-\d+) penalty.*?At (-\d+).*?(\d+)% chance per month")]
    (when-not rule (throw (ex-info "Missing Six-Month Maintenance" {:page 113})))
    (resource #'ship-maintenance-rules (merge (rule-prose db 113 "Six-Month Maintenance") rule))))

(defn hull-repair-rules
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [113 113] :query/kind :entities
   :resource/kind :rule :resource/entity :starship :resource/name "Repairing Hulls and Systems"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?prices
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 113)]
               [(get ?section :section/title) ?title]
               [(= ?title "Repairing Hulls and Systems")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?prices ?text) [_ ?hp ?daily]]
               [(com.shc.stars-without-numbers.chapters.shared/cell-value ?hp) ?cost]
               [(com.shc.stars-without-numbers.chapters.shared/cell-value ?daily) ?rate]
               [(clojure.string/includes? ?text "one-quarter of its original price")]
               [(clojure.string/includes? ?text "disabled again is destroyed")]
               [(hash-map :db/ident :swn.rule/hull-repair
                          :repair/credits-per-hp ?cost :repair/hp-per-day-skill :skill/fix
                          :repair/jury-rig-credits-per-day ?rate :repair/jury-rig-cost-divisor 10
                          :repair/disabled-cost-divisor 4 :repair/jury-rig-destroyed-on-disable? true) ?rule]]
             (ship-sections db)
             #"cost of ([\d,]+) credits per point.*?onetenth.*?per ([\d,]+) credits")]
    (when-not rule (throw (ex-info "Missing Repairing Hulls and Systems" {:page 113})))
    (resource #'hull-repair-rules (merge (rule-prose db 113 "Repairing Hulls and Systems") rule))))

(defn starship-mods
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [109 109] :query/kind :entities
   :resource/kind :collection :resource/entity :ship-mod :resource/name "Example Starship Mods"}
  [db]
  (assoc (resource #'starship-mods :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?section ...] ?pattern ?scaled ?example
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Example Starship Mods")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join " " ?paragraphs) ?text]
           [(re-seq ?pattern ?text) [[_ ?name ?skill ?description ?percent ?components]]]
           [(parse-long ?skill) ?level]
           [(parse-long ?percent) ?price]
           (or-join [?components ?scaled ?parts]
             (and [(= ?components "")] [(identity {}) ?parts])
             (and [(= ?components ", no components")] [(hash-map :mod/components 0) ?parts])
             (and [(= ?components ", one component")] [(hash-map :mod/components 1) ?parts])
             (and [(re-matches ?scaled ?components) [_ ?n]]
                  [(parse-long ?n) ?count]
                  [(hash-map :mod/components-per-hull-class ?count) ?parts]))
           (or-join [?name ?text ?example ?facts]
             (and [(= ?name "Cargo Efficiency Bays")]
                  [(hash-map :mass/free-loss-percent 10 :mass/rounding :rounding/up :cargo/mass-multiplier 2) ?facts])
             (and [(= ?name "Compact Magazines")]
                  [(hash-map :ammo/capacity-multiplier 2) ?facts])
             (and [(= ?name "Drill Velocity Upgrade")]
                  [(hash-map :drill/speed-and-range-bonus 1 :drill/maximum-rating 6) ?facts])
             (and [(= ?name "Emergency Drill Activation")]
                  [(hash-map :drill/rounds 1 :drill/system-difficulty-change 2 :drill/landed-difficulty-change 4
                             :drill/surface-destruction-meters 200 :mod/recharge-weeks 4) ?facts])
             (and [(= ?name "Emergency Thruster Boost")]
                  [(hash-map :mod/uses-per-combat 1 :speed/bonus 2 :speed/rounds 3) ?facts])
             (and [(= ?name "Engine Optimization")]
                  [(hash-map :speed/bonus 1) ?facts])
             (and [(= ?name "Eternal Reactor")]
                  [(hash-map :fuel/refuel-required? false) ?facts])
             (and [(= ?name "Extended Mass Support")]
                  [(hash-map :power/maximum-sacrifice 10 :mass/gain-divisor 2 :mass/rounding :rounding/down
                             :mod/repeatable? true) ?facts])
             (and [(= ?name "Low Emissions")]
                  [(hash-map :sensor/difficulty-change 2) ?facts])
             (and [(= ?name "Nemesis Tracker")]
                  [(hash-map :mod/uses-per-combat 1 :mod/action :action/instant :attack/automatic-hit? true) ?facts])
             (and [(= ?name "Oversized Mountings")]
                  [(hash-map :mount/extra-hull-classes 1) ?facts])
             (and [(= ?name "Power Trunk Streamlining")]
                  [(re-find ?example ?text) [_ ?merchant ?battleship]]
                  [(com.shc.stars-without-numbers.chapters.shared/cell-value ?merchant) ?small]
                  [(com.shc.stars-without-numbers.chapters.shared/cell-value ?battleship) ?large]
                  [(hash-set (hash-map :ship/hull :hull-type/free-merchant :mod/quoted-credits ?small)
                             (hash-map :ship/hull :hull-type/battleship :mod/quoted-credits ?large)) ?examples]
                  [(hash-map :mass/maximum-sacrifice 5 :power/gain-multiplier 2
                             :mod/price-examples ?examples :mod/repeatable? true) ?facts])
             (and [(= ?name "Q-Ship Cladding")]
                  [(hash-map :conceal/undeployed-weapons? true :conceal/same-size-only? true) ?facts])
             (and [(= ?name "Regenerative Armor")]
                  [(hash-map :armor/bonus 5) ?facts])
             (and [(= ?name "Reinforced Armor")]
                  [(hash-map :armor/bonus-skill :skill/fix :armor/uses-installer-skill? true
                             :power/cost 1 :mass/cost 1) ?facts])
             (and [(= ?name "Specialized Mountings")]
                  [(hash-map :mount/power-and-mass-divisor 2 :mount/rounding :rounding/down :mount/minimum 1) ?facts])
             (and [(= ?name "Volley Capacitors")]
                  [(hash-map :mod/uses-per-combat 1 :command/gunnery-only 4) ?facts])
             (and [(= ?name "Weapon Overcharge")]
                  [(hash-map :power/increase-percent 50 :damage/rolls 2 :damage/keep-best? true
                             :mod/repeatable? true) ?facts]))
           [(merge ?facts ?parts) ?mod]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "ship-mod" ?name) ?id]
           [(assoc ?mod :db/ident ?id :mod/name ?name :mod/minimum-fix ?level
                   :mod/hull-cost-percent ?price :mod/description ?description) ?entry]]
         (ship-sections db)
         #"([A-Z][\w-]+(?: [A-Z]\w+)*) \(Fix-(\d+)\): (.*?) Cost: (\d+)% (?:of )?hull((?:, (?:no|one|\d+) components?(?:/hull (?:size|class))?)?)"
         #", (\d+) components?/hull (?:size|class)"
         #"free merchant hull would cost ([\d,]+) credits.*?battleship hull, that same mod would cost ([\d,]+) credits"))
         :db/ident :swn.catalog/starship-mods
         :mod/default-install-limit 1
         :mod/component-factors #{{:hull/class "Fighter" :mod/factor 1}
                                  {:hull/class "Frigate" :mod/factor 2}
                                  {:hull/class "Cruiser" :mod/factor 3}
                                  {:hull/class "Capital" :mod/factor 4}}
         :mod/installation :swn.rule/ship-mod-installation
         :mod/redesign :swn.rule/ship-redesign
         :mod/maintenance :swn.rule/mod-maintenance))

(defn ship-fitting-effects
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [96 100] :query/kind :entities
   :resource/kind :collection :resource/entity :ship-fitting :resource/name "Starship Fittings"}
  [db]
  (let [rows
    (d/q '[:find ?entry ?shared
           :in [?row ...] [?section ...] ?requirements ?pattern ?drive
           :where
           [(get ?section :section/page) ?page]
           [(contains? #{96 98 99 100} ?page)]
           [(get ?section :section/paragraphs) ?paras]
           [(clojure.string/join " " ?paras) ?text]
           [(re-seq ?pattern ?text) [[_ ?heading ?description]]]
           [(get ?row :ship-fitting/name) ?name]
           (or-join [?heading ?name ?drive ?facts]
             (and [(= ?heading "Drive upgrades")]
                  [(re-matches ?drive ?name) [_ ?digits]]
                  [(parse-long ?digits) ?rating]
                  [(hash-map :drive/rating ?rating) ?facts])
             (and [(not= ?heading "Drive upgrades")]
                  [(get {"Advanced lab" "Advanced research lab" "Workshop" "Workshops"
                         "Ship bay/frigate" "Ship bays" "Ship bay/fighter" "Ship bays"}
                        ?name ?name) ?heading]
                  (or-join [?heading ?facts]
                    (and [(= ?heading "Advanced research lab")]
                         [(hash-map :analysis/bonus {:hull/frigate 1 :hull/cruiser 2 :hull/capital 3}) ?facts])
                    (and [(= ?heading "Advanced nav computer")]
                         [(hash-map :drill/difficulty-change -2 :drill/charts-younger-than-years 1) ?facts])
                    (and [(= ?heading "Amphibious operation")]
                         [(hash-map :ship/land? true :ship/underwater? true) ?facts])
                    (and [(= ?heading "Armory")]
                         [(hash-map :supply/weapons-and-armor-tl 4) ?facts])
                    (and [(= ?heading "Atmospheric configuration")]
                         [(hash-map :ship/land? true :ship/allowed-hulls #{:hull/fighter :hull/frigate}) ?facts])
                    (and [(= ?heading "Auto-targeting system")]
                         [(hash-map :attack/unmanned-weapons 1 :attack/bonus 2) ?facts])
                    (and [(= ?heading "Automation support")]
                         [(hash-map :crew/robot-cost 1000 :crew/robot-skill 0 :crew/minimum-supervisors 1) ?facts])
                    (and [(= ?heading "Boarding tubes")]
                         [(hash-map :boarding/disabled-target? true) ?facts])
                    (and [(= ?heading "Cargo lighter")]
                         [(hash-map :cargo/tons 200) ?facts])
                    (and [(= ?heading "Cargo space")]
                         [(hash-map :cargo/pressurized? true) ?facts])
                    (and [(= ?heading "Cold sleep pods")]
                         [(hash-map :stasis/passengers-per-installation :crew/maximum :fitting/repeatable? true) ?facts])
                    (and [(= ?heading "Colony core")]
                         [(hash-map :colony/consumes-starship? true) ?facts])
                    (and [(= ?heading "Drill course regulator")]
                         [(hash-map :drill/known-route-required? true :drill/automatic-hexes-per-pilot 2
                                    :drill/allow-trimming? false) ?facts])
                    (and [(= ?heading "Drop pod")]
                         [(hash-map :drop/passengers 100) ?facts])
                    (and [(= ?heading "Emissions dampers")]
                         [(hash-map :sensor/avoidance-bonus 2 :travel/in-system-time-multiplier 2) ?facts])
                    (and [(= ?heading "Exodus bay")]
                         [(hash-map :stasis/initial-capacity {:hull/cruiser 1000 :hull/capital 5000}) ?facts])
                    (and [(= ?heading "Extended life support")]
                         [(hash-map :crew/add-base-capacity-per-installation 1 :fitting/repeatable? true) ?facts])
                    (and [(= ?heading "Extended medbay")]
                         [(hash-map :medical/extended-care? true) ?facts])
                    (and [(= ?heading "Extended stores")]
                         [(hash-map :stores/base-months 2 :stores/duration-multiplier 2) ?facts])
                    (and [(= ?heading "Fuel bunkers")]
                         [(hash-map :fuel/additional-loads 1) ?facts])
                    (and [(= ?heading "Fuel scoops")]
                         [(hash-map :fuel/refill-days 4 :fuel/sources #{:source/gas-giant :source/star}) ?facts])
                    (and [(= ?heading "Hydroponic production")]
                         [(hash-map :supply/indefinite-crew :crew/maximum :supply/extra-installation-multiplier 2) ?facts])
                    (and [(= ?heading "Lifeboats")]
                         [(hash-map :lifeboat/capacity 20 :lifeboat/total-capacity :crew/maximum) ?facts])
                    (and [(= ?heading "Luxury cabins")]
                         [(hash-map :crew/luxury-percent 10) ?facts])
                    (and [(= ?heading "Mobile extractor")]
                         [(hash-map :mining/refinery? true) ?facts])
                    (and [(= ?heading "Mobile factory")]
                         [(hash-map :factory/tl 4) ?facts])
                    (and [(= ?heading "Precognitive nav chamber")]
                         [(hash-map :drill/minimum-precognition 2 :drill/automatic-difficulty 9
                                    :drill/mishap-modifier 2) ?facts])
                    (and [(= ?heading "Psionic anchorpoint")]
                         [(hash-map :anchor/psychics 12 :anchor/concentration-minutes 1) ?facts])
                    (and [(= ?heading "Sensor mask")]
                         [(hash-map :sensor/base-difficulty 10 :sensor/add-skill :skill/program) ?facts])
                    (and [(= ?heading "Ship bays")]
                         [(hash-map :bay/ships 1) ?facts])
                    (and [(= ?heading "Ship’s locker")]
                         [(hash-map :supply/equipment-tl 4) ?facts])
                    (and [(= ?heading "Shiptender mount")]
                         [(hash-map :tender/smaller-ships 1) ?facts])
                    (and [(= ?heading "Smuggler’s hold")]
                         [(hash-map :cargo/hidden-kg {:hull/fighter 200 :hull/frigate 2000
                                                      :hull/cruiser 20000 :hull/capital 200000}) ?facts])
                    (and [(= ?heading "Survey sensor array")]
                         [(hash-map :survey/check-bonus 2) ?facts])
                    (and [(= ?heading "System drive")]
                         [(hash-map :drill/interstellar? false :drive/in-system-rating 1) ?facts])
                    (and [(= ?heading "Teleportation pads")]
                         [(hash-map :teleport/people 12 :teleport/kilograms 1200) ?facts])
                    (and [(= ?heading "Tractor beams")]
                         [(hash-map :tractor/targets 1) ?facts])
                    (and [(= ?heading "Vehicle transport fittings")]
                         [(hash-map :vehicle/tonnage-divisor 2) ?facts])
                    (and [(= ?heading "Workshops")]
                         [(hash-map :workshop/personal-gear-minimum :hull/frigate) ?facts]))))
           [(get ?row :row/ship-fitting) ?id]
           [(dissoc ?row :row/ship-fitting) ?base]
           [(get ?row :ship-fitting/cost) ?cost]
           [(get ?row :ship-fitting/power) ?power]
           [(get ?row :ship-fitting/mass) ?mass]
           [(?requirements ?cost ?power ?mass) ?usage]
           (or-join [?heading ?description ?page ?shared ?details]
             (and [(contains? #{"Ship bays" "Drive upgrades"} ?heading)]
                  [(com.shc.stars-without-numbers.chapters.shared/label-ident "fitting-description" ?heading) ?ref]
                  [(hash-map :db/ident ?ref :ship-fitting/description ?description
                             :ship-fitting/heading ?heading :section/page ?page) ?shared]
                  [(hash-map :ship-fitting/common-description ?ref) ?details])
             (and [(not (contains? #{"Ship bays" "Drive upgrades"} ?heading))]
                  [(hash-map) ?shared]
                  [(hash-map :ship-fitting/description ?description :ship-fitting/heading ?heading) ?details]))
           [(merge ?base ?facts ?usage ?details) ?fitting]
           [(assoc ?fitting :db/ident ?id
                   :section/page ?page) ?entry]]
         (:table/rows (ship-fittings-source db)) (ship-sections db) fitting-requirements
         #"(?:^|(?<=\.) )([A-Z][\w’ -]{2,32}): (.*?)(?=(?<=\.) [A-Z][\w’ -]{2,32}: |\z)"
         #"Drive-(\d+) upgrade")]
    (resource #'ship-fitting-effects
      {:db/ident :swn.catalog/ship-fittings
       :collection/items (into #{} (map first) rows)
       :catalog/descriptions (into #{} (keep (comp not-empty second)) rows)})))

(defn ship-defense-effects
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [101 101] :query/kind :entities
   :resource/kind :collection :resource/entity :ship-defense :resource/name "Starship Defenses"}
  [db]
  (assoc (resource #'ship-defense-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] [?section ...] ?requirements ?pattern
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Starship Defenses")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join " " ?paragraphs) ?text]
           [(re-seq ?pattern ?text) [[_ ?name ?description]]]
           [(get ?row :ship-defense/name) ?name]
           (or-join [?name ?facts]
             (and [(= ?name "Ablative Hull Compartments")]
                  [(hash-map :armor/ac-bonus 1 :hp/maximum-bonus 20) ?facts])
             (and [(= ?name "Augmented Plating")]
                  [(hash-map :armor/ac-bonus 2 :speed/modifier -1) ?facts])
             (and [(= ?name "Boarding Countermeasures")]
                  [(hash-map :boarding/threat-chance-numerator 1 :boarding/threat-chance-denominator 6) ?facts])
             (and [(= ?name "Burst ECM Generator")]
                  [(hash-map :defense/negate-hits 1 :defense/uses-per-engagement 1
                             :defense/after-damage-roll? true) ?facts])
             (and [(= ?name "Foxer Drones")]
                  [(hash-map :armor/ac-bonus 2 :defense/rounds 1 :ammo/rounds-per-mass 5) ?facts])
             (and [(= ?name "Grav Eddy Displacer")]
                  [(hash-map :defense/negate-numerator 1 :defense/negate-denominator 6) ?facts])
             (and [(= ?name "Hardened Polyceramic Overlay")]
                  [(hash-map :defense/ap-reduction 5) ?facts])
             (and [(= ?name "Planetary Defense Array")]
                  [(hash-map :defense/surface-protection? true) ?facts])
             (and [(= ?name "Point Defense Lasers")]
                  [(hash-map :armor/ac-bonus 2 :defense/ammo-attacks-only? true) ?facts]))
           [(get ?row :row/ship-defense) ?id]
           [(dissoc ?row :row/ship-defense) ?base]
           [(get ?row :ship-defense/cost) ?cost]
           [(get ?row :ship-defense/power) ?power]
           [(get ?row :ship-defense/mass) ?mass]
           [(?requirements ?cost ?power ?mass) ?usage]
           [(merge ?base ?facts ?usage) ?item]
           [(assoc ?item :db/ident ?id :ship-defense/description ?description :section/page 101) ?entry]]
         (:table/rows (ship-defenses-source db)) (ship-sections db) fitting-requirements
         #"([A-Z]\w+(?: [A-Z]\w+)*): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)*: | Ship Defense Cost|\z)"))
         :db/ident :swn.catalog/ship-defenses))

(defn ship-crisis-effects
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [118 118] :query/kind :entities
   :resource/kind :collection :resource/entity :ship-crisis :resource/name "Crises"}
  [db]
  (assoc (resource #'ship-crisis-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] [?section ...] ?pattern
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Crises")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join " " ?paragraphs) ?text]
           [(re-seq ?pattern ?text) [[_ ?name ?description]]]
           [(get ?row :ship-crisis/name) ?name]
           (or-join [?name ?facts]
             (and [(= ?name "Armor Loss")]
                  [(hash-map :armor/divisor 2 :armor/rounding :rounding/down) ?facts])
             (and [(= ?name "Cargo Loss")]
                  [(hash-map :crisis/deadline :round/end-of-next :cargo/loss-die "d10" :cargo/percent-per-point 10) ?facts])
             (and [(= ?name "Crew Lost")]
                  [(hash-map :crisis/deadline :round/end-of-next :crew/incapacitated-percent 10
                             :crew/medbay :ship-fitting/extended-medbay :crew/excluded-life-support :ship-fitting/extended-life-support
                             :injury/rule :swn.rule/injury :crew/excludes-extended-support? true :crew/permanent-loss-divisor 2
                             :crew/medbay-loss-divisor 2 :crew/recovery-days 7 :crew/no-npc-save :save/physical) ?facts])
             (and [(= ?name "Engine Lock")]
                  [(hash-map :crisis/blocks-department "Bridge Actions") ?facts])
             (and [(= ?name "Fuel Bleed")]
                  [(hash-map :crisis/deadline :round/end-of-next :fuel/in-system-only? true) ?facts])
             (and [(= ?name "Haywire Systems")]
                  [(hash-map :command/round-modifier -2 :crisis/stacks? true) ?facts])
             (and [(= ?name "Hull Breach")]
                  [(hash-map :crisis/deadline :round/end-of-next :damage/ignores-armor? true
                             :damage/by-hull {:hull/fighter "1d10" :hull/frigate "2d10"
                                              :hull/cruiser "3d10" :hull/capital "4d10"}) ?facts])
             (and [(= ?name "System Damage")]
                  [(hash-map :damage/drive-levels 1 :damage/destroy-below-drive 0) ?facts])
             (and [(= ?name "Target Decalibration")]
                  [(hash-map :crisis/prevents-targeting? true) ?facts])
             (and [(= ?name "VIP Imperiled")]
                  [(hash-map :crisis/save :save/physical :crisis/saved-hp-loss-divisor 2
                             :crisis/failed-save :injury/mortal :injury/rule :swn.rule/injury) ?facts]))
           [(get ?row :row/crisis) ?id]
           [(dissoc ?row :row/crisis :table/roll) ?source]
           [(merge ?source ?facts) ?item]
           [(assoc ?item :db/ident ?id :crisis/rule :swn.rule/ship-crisis :crisis/description ?description) ?entry]]
         (:table/rows (ship-crises-source db)) (ship-sections db)
         #"([A-Z]\w+(?: [A-Z]\w+)*): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)*: | d10 Ship Crisis Type|\z)"))
         :db/ident :swn.catalog/ship-crises))

(defn spike-drill-outcomes
  {:query/book :stars-without-number :query/chapter :starships
   :query/pages [111 111] :query/kind :entities
   :resource/kind :collection :resource/entity :mishap :resource/name "Spike Drill Mishap"}
  [db]
  (resource #'spike-drill-outcomes :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...]
           :where
           [(get ?row :row/mishap) ?id]
           [(get ?row :table/result) ?text]
           (or-join [?text ?facts]
             (and [(clojure.string/starts-with? ?text "Catastrophic")]
                  [(hash-map :mishap/destination-offset-hexes "1d6" :mishap/all-systems-destroyed? true) ?facts])
             (and [(clojure.string/starts-with? ?text "Shear surge")]
                  [(hash-map :mishap/nearest-origin-star? true :mishap/disable-percent-per-system 50
                             :mishap/disabled-drive-outcome :mishap/catastrophic-dimensional-energy-incursion) ?facts])
             (and [(clojure.string/starts-with? ?text "Power spike")]
                  [(hash-map :mishap/disabled-systems 1 :mishap/disabled-drive-outcome :mishap/catastrophic-dimensional-energy-incursion
                             :mishap/base-time-multiplier 1 :mishap/recheck :skill/pilot) ?facts])
             (and [(clojure.string/starts-with? ?text "Ship off course.")]
                  [(hash-map :mishap/base-time-multiplier 1 :mishap/recheck :skill/pilot) ?facts])
             (and [(clojure.string/includes? ?text "detected early")]
                  [(hash-map :mishap/early-detection? true :mishap/recheck :skill/pilot) ?facts])
             (and [(clojure.string/includes? ?text "twice base time")]
                  [(hash-map :mishap/success? true :mishap/base-time-multiplier 2) ?facts])
             (and [(clojure.string/includes? ?text "by blind luck")]
                  [(hash-map :mishap/success? true :mishap/base-time-multiplier 1) ?facts]))
           [(assoc ?facts :db/ident ?id :mishap/description ?text) ?entry]]
         (:table/rows (spike-drill-mishaps-source db)))))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (ship-sections db)
  (rule-prose db 94 "Starship Hulls")
  (starships-rules db)
  (hull-rules db)
  (ship-construction-rules db)
  (intra-system-rules db)
  (detection-rules db)
  (pursuit-rules db)
  (scanning-rules db)
  (ship-round-rules db)
  (command-points-rules db)
  (ship-attack-rules db)
  (ship-crisis-rules db)

  (ground-weapons-vs-ships db)

  (ship-weapon-rules db)

  (credits "2.5k")
  (fitting-requirements "500*" 1 "0.5#")
  (hulls-source db)

  (hulls db)

  (hull-crew db)

  (ship-fittings-source db)

  (ship-fittings db)

  (ship-defenses-source db)

  (ship-defenses db)

  (ship-weapons-source db)

  (ship-weapons db)

  (ship-weapon-qualities db)

  (example-starships db)

  (spike-drill-modifiers db)

  (spike-drill-mishaps-source db)
  (spike-drill-mishaps db)
  (sensor-modifiers db)

  (ship-crises-source db)

  (ship-crises db)

  (spike-transit-rules db)

  (spike-drill-rules db)

  (ship-combat-actions db)

  (ship-fitting-rules db)

  (ship-mod-installation db)

  (ship-redesign db)

  (mod-maintenance-rules db)

  (field-repair-rules db)

  (ship-maintenance-rules db)

  (hull-repair-rules db)

  (starship-mods db)

  (ship-fitting-effects db)

  (ship-defense-effects db)

  (ship-crisis-effects db)

  (spike-drill-outcomes db)

  (d/close conn))
