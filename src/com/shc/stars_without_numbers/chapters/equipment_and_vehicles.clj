(ns com.shc.stars-without-numbers.chapters.equipment-and-vehicles
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource paragraphs prose table cell-value chapter-rules stat-table]]))

(comment
  ;; Evaluate these forms once, then reuse db in the examples below.
  (require '[com.shc.stars-without-numbers.db :as rulebook])
  (def conn (rulebook/connect))
  (def db (d/db conn)))

(comment
  ;; Close the connection when you're done.
  (d/close conn))

;;; Equipment and Vehicles

(defn equipment-and-vehicles-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [61 91] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Equipment and Vehicles"}
  [db]
  (resource #'equipment-and-vehicles-rules :sections/items
            (chapter-rules db #"(?ms)^(EQUIPMENT AND VEHICLES\n.*?)^STARSHIPS$" 61
                           (str "EQUIPMENT AND VEHICLES|Encumbrance|Credits and Money|Equipment Legality|"
                                "Forbidden Science|Technology Levels|Armor|Types of Armor|"
                                "Common Armor Varieties|Ranged Weapons|Burst Mode|Projectile Weaponry|"
                                "Energy Weaponry|Melee Weapons|Types of Common Weapons|Other Melee Weapons|"
                                "Shock|Heavy Weapons|General Equipment|Ammo and Power|"
                                "Communications|Foreign Protocols|Computing Gear|Pharmaceuticals|"
                                "Building New Tech|Tools and Medical Gear|Field Equipment|Local Brands|"
                                "Lifestyles, Employees, and Services|Vehicles|Vehicle Statistics and Combat|Vehicle Weaponry|"
                                "Types of Vehicles|Drones|Piloting a Drone|Drone Combat|"
                                "Drone Types and Statistics|Drone Fittings and Repair|Cyberware|Artifacts|"
                                "Artifact Armor|Artifact Weaponry|Artifact Equipment|Modding and Building Equipment|"
                                "Installing Mods|Mods and Maintenance|Building Conventional Gear|Sample Mods"))))

(comment
  (equipment-and-vehicles-rules db))

(defn encumbrance-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [61 61] :query/kind :entities
   :resource/kind :rule :resource/entity :equipment :resource/name "Encumbrance"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?speeds
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 61)]
               [(get ?section :section/title) ?title]
               [(= ?title "Encumbrance")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "half their Strength score, rounded down")]
               [(clojure.string/includes? ?text "Stowed items equal to their full Strength score")]
               [(clojure.string/includes? ?text "Main Action to dig it out")]
               [(clojure.string/includes? ?text "two additional items can be carried Ready or four additional ones Stowed")]
               [(clojure.string/includes? ?text "further two items can be carried Ready or four Stowed")]
               [(re-find ?speeds ?text) [_ ?base ?light ?heavy]]
               [(parse-long ?base) ?normal]
               [(parse-long ?light) ?slow]
               [(parse-long ?heavy) ?slower]
               [(hash-map :db/ident :swn.rule/encumbrance
                          :encumbrance/attribute :attribute/strength
                          :readied/divisor 2 :readied/rounding :rounding/down
                          :stowed/divisor 1 :stowed/retrieve-action :action/main
                          :encumbrance/additional-readied-per-tier 2
                          :encumbrance/additional-stowed-per-tier 4
                          :encumbrance/normal-meters ?normal :encumbrance/light-meters ?slow
                          :encumbrance/heavy-meters ?slower) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db))
             #"from (\d+) meters per round to (\d+) meters.*?reduced to (\d+) meters")]
    (when-not rule (throw (ex-info "Missing Encumbrance" {:page 61})))
    (resource #'encumbrance-rules rule)))

(comment
  (encumbrance-rules db))

(defn burst-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [66 66] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Burst Mode"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?bonus
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 66)]
               [(get ?section :section/title) ?title]
               [(= ?title "Burst Mode")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "fire three rounds of ammunition")]
               [(re-find ?bonus ?text) [_ ?value]]
               [(parse-long ?value) ?n]
               [(hash-map :db/ident :swn.rule/burst
                          :burst/rounds 3 :burst/attack-bonus ?n :burst/damage-bonus ?n) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db))
             #"\+(\d+) bonus to hit and damage")]
    (when-not rule (throw (ex-info "Missing Burst Mode" {:page 66})))
    (resource #'burst-rules rule)))

(comment
  (burst-rules db))

(defn suppression-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [69 69] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Heavy Weapons"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 69)]
               [(get ?section :section/title) ?title]
               [(= ?title "Heavy Weapons")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "Double the usual ammunition")]
               [(clojure.string/includes? ?text "in front of the weapon that is not under hard cover")]
               [(clojure.string/includes? ?text "automatically hit for half normal damage")]
               [(clojure.string/includes? ?text "successful Evasion saving throw eliminates this damage")]
               [(hash-map :db/ident :swn.rule/suppression
                          :suppression/ammunition-multiplier 2 :suppression/automatic-hit? true
                          :suppression/targets-in-front? true :suppression/hard-cover-blocks? true
                          :suppression/damage-divisor 2 :suppression/save :save/evasion
                          :suppression/damage-on-save 0) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db)))]
    (when-not rule (throw (ex-info "Missing Heavy Weapons" {:page 69})))
    (resource #'suppression-rules rule)))

(comment
  (suppression-rules db))

(defn armor-items
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [65 65] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :armor}
  [db]
  (resource #'armor-items
      (table :reference ["Armor Type" "Armor Class" "Cost" "Enc." "Tech Level"]
        (d/q '[:find (distinct ?entry) .
               :in $ ?header ?category ?row ?value
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?header ?text) [_ ?table]]
               [(re-seq ?category ?table) [[_ ?type ?body]]]
               [(re-seq ?row ?body) [[_ ?name ?armor ?price ?weight ?tech]]]
               [(?value ?armor) ?ac]
               [(?value ?price) ?cost]
               [(parse-long ?weight) ?enc]
               [(parse-long ?tech) ?tl]
               [(hash-map :armor/name ?name :armor/category ?type :armor/ac ?ac
                          :armor/cost ?cost :armor/enc ?enc :armor/tl ?tl) ?entry]]
             db #"(?ms)^Armor Type Armor Class Cost Enc. Tech Level\n(.*?)^66•"
             #"(?ms)^(\w+ Armor)\n(.*?)(?=^\w+ Armor$|\z)"
             #"(?m)^(.+?) (\d+(?:/\+1 bonus)?) ([\d,]+) (\d+) (\d+)$" cell-value))))

(comment
  (armor-items db))

(defn ranged-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [67 67] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :weapon}
  [db]
  (resource #'ranged-weapons
      (stat-table db :reference ["Ranged Weapon" "Dmg." "Range" "Cost" "Magazine" "Attr." "Enc" "TL"]
                  #"(?m)^(.+?) (\dd\S+) ([\d,]+/[\d,]+) ([\d,]+) (\S+) (\w+) (\d+) (\d+)\h*$"
                  [:weapon/name :weapon/damage :weapon/range :weapon/cost :weapon/magazine :weapon/attribute :weapon/enc :weapon/tl])))

(comment
  (ranged-weapons db))

(defn ranged-weapon-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [67 67] :query/kind :entities
   :resource/kind :collection :resource/entity :weapon :resource/name "Ranged Weapon"}
  [db]
  (resource #'ranged-weapon-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?ranges ?damage ?number
           :where
           [(get ?row :weapon/name) ?name]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "weapon" ?name) ?id]
           [(get ?row :weapon/range) ?range]
           [(re-matches ?ranges ?range) [_ ?short ?long]]
           [(?number ?short) ?normal]
           [(?number ?long) ?maximum]
           [(get ?row :weapon/damage) ?raw]
           [(re-matches ?damage ?raw) [_ ?dice ?flag]]
           [(= ?flag "*") ?enabled]
           [(get ?row :weapon/magazine) ?magazine]
           (or-join [?row ?magazine ?weapon]
             (and [(= ?magazine "1@")]
                  [(assoc ?row :magazine/rounds 1 :reload/main-actions 2) ?weapon])
             (and [(number? ?magazine)] [(assoc ?row :magazine/rounds ?magazine) ?weapon])
             (and [(= ?magazine "N/A")] [(identity ?row) ?weapon]))
           [(assoc ?weapon :db/ident ?id :range/normal-meters ?normal :range/maximum-meters ?maximum
                   :damage/dice ?dice :weapon/burst? ?enabled) ?entry]]
         (:table/rows (ranged-weapons db)) #"([\d,]+)/([\d,]+)" #"(\d+d\d+(?:\+\d+)?)([*]?)" cell-value)))

(comment
  (ranged-weapon-effects db))

(defn melee-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [68 68] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :weapon}
  [db]
  (resource #'melee-weapons
      (stat-table db :reference ["Weapon" "Damage" "Shock" "Attribute" "Cost" "Enc." "TL"]
                  #"(?m)^(.+?) (\dd\S+) (.+) (Str(?:/Dex)?) (\S+) (\S+) (\S+)\h*$"
                  [:weapon/name :weapon/damage :weapon/shock :weapon/attribute :weapon/cost :weapon/enc :weapon/tl])))

(comment
  (melee-weapons db))

(defn melee-weapon-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [68 68] :query/kind :entities
   :resource/kind :collection :resource/entity :weapon :resource/name "Weapon"}
  [db]
  (resource #'melee-weapon-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?pattern
           :where
           [(get ?row :weapon/name) ?name]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "weapon" ?name) ?id]
           [(get ?row :weapon/attribute) ?attribute]
           [(get ?row :weapon/shock) ?shock]
           (or-join [?attribute ?options]
             (and [(= ?attribute "Str")] [(hash-set :attribute/strength) ?options])
             (and [(= ?attribute "Str/Dex")] [(hash-set :attribute/strength :attribute/dexterity) ?options]))
           (or-join [?shock ?pattern ?facts]
             (and [(= ?shock "None")] [(hash-map :shock/applies? false) ?facts])
             (and [(re-matches ?pattern ?shock) [_ ?points ?ac]]
                  [(parse-long ?points) ?damage]
                  [(parse-long ?ac) ?limit]
                  [(hash-map :shock/applies? true :shock/damage ?damage :shock/maximum-ac ?limit) ?facts]))
           [(merge ?row ?facts) ?weapon]
           [(get ?row :weapon/damage) ?dice]
           [(assoc ?weapon :db/ident ?id :weapon/attributes ?options :damage/dice ?dice) ?entry]]
         (:table/rows (melee-weapons db)) #"(\d+) points?/AC (\d+)")))

(comment
  (melee-weapon-effects db))

(defn heavy-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [69 69] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :weapon}
  [db]
  (resource #'heavy-weapons
      (stat-table db :reference ["Heavy Weapon" "Dmg." "Range" "Cost" "Mag" "Enc." "Attr." "TL"]
                  #"(?m)^(.+?) (\dd\S+) ([\d,]+/[\d,]+) ([\d,]+) (\S+) (\S+) (\S+) (\d+)\h*$"
                  [:weapon/name :weapon/damage :weapon/range :weapon/cost :weapon/magazine :weapon/enc :weapon/attribute :weapon/tl])))

(comment
  (heavy-weapons db))

(defn heavy-weapon-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [69 69] :query/kind :entities
   :resource/kind :collection :resource/entity :weapon :resource/name "Heavy Weapon"}
  [db]
  (resource #'heavy-weapon-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?ranges ?damage ?number
           :where
           [(get ?row :weapon/name) ?name]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "weapon" ?name) ?id]
           [(get ?row :weapon/range) ?range]
           [(re-matches ?ranges ?range) [_ ?short ?long]]
           [(?number ?short) ?normal]
           [(?number ?long) ?maximum]
           [(get ?row :weapon/damage) ?raw]
           [(re-matches ?damage ?raw) [_ ?dice ?flag]]
           [(= ?flag "#") ?enabled]
           [(assoc ?row :db/ident ?id :range/normal-meters ?normal :range/maximum-meters ?maximum
                   :damage/dice ?dice :weapon/suppress? ?enabled) ?entry]]
         (:table/rows (heavy-weapons db)) #"([\d,]+)/([\d,]+)" #"(\d+d\d+(?:\+\d+)?)([#]?)" cell-value)))

(comment
  (heavy-weapon-effects db))

(defn general-equipment
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [70 70] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :equipment
   :resource/name "General Equipment"}
  [db]
  (resource #'general-equipment :table/tables
      (into #{}
            (map (fn [[category cost-label notes rows]]
                   (assoc (table :reference [category cost-label "Enc." "TL"] rows)
                          :table/notes notes)))
            (d/q '[:find ?category ?cost-label ?notes (distinct ?entry)
                   :in $ ?scope ?tables ?row ?value ?notes-for
                   :where
                   [_ :PDFTextStripper/getText ?text]
                   [(re-find ?scope ?text) [_ ?page]]
                   [(?notes-for ?page) ?notes]
                   [(re-seq ?tables ?page) [[_ ?category ?cost-label ?body]]]
                   [(re-seq ?row ?body) [[_ ?name ?price ?weight ?tech]]]
                   [(?value ?price) ?cost]
                   [(?value ?weight) ?enc]
                   [(?value ?tech) ?tl]
                   [(hash-map :equipment/category ?category :equipment/name ?name
                              :equipment/cost ?cost :equipment/enc ?enc :equipment/tl ?tl) ?entry]]
                 db #"(?ms)^70• General Equipment(.*?)^General Equipment •71"
                 #"(?m)^([A-Za-z ]+) (Cost(?:/Dose)?) Enc\. TL\n((?:.+ [\d/]+\n)+)"
                 #"(?m)^(.+) (\S+) (\S+) (\S+)$" cell-value
                 #(mapv prose (re-seq #"(?ms)^(?:Some encumbrance entries.*?hindrance\.|Other entries are marked.*?another Main Action\.)" %))))))

(comment
  (general-equipment db))

(defn lifestyle-costs
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :lifestyle}
  [db]
  (resource #'lifestyle-costs
      (stat-table db :lookup ["Lifestyle" "Cost/day"] #"(?m)^(\w+) ([\d,]+)$"
                  [:lifestyle/name :lifestyle/cost-per-day])))

(comment
  (lifestyle-costs db))

(defn employee-wages
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :employee}
  [db]
  (resource #'employee-wages
      (stat-table db :lookup ["Employee" "Wage/day"] #"(?m)^([\w ]+) (\d+/\d+/\d+|Special)$"
                  [:employee/name :employee/wage-per-day]
                  :note-pattern #"(?s)The prices to the right reflect daily\s+wages for NPCs.*?professional skills\.")))

(comment
  (employee-wages db))

(defn service-costs
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :service}
  [db]
  (resource #'service-costs
      (stat-table db :lookup ["Service" "Cost"] #"(?m)^(.+) ([\d,]+(?:/\w+)?)$"
                  [:service/name :service/cost])))

(comment
  (service-costs db))

(defn vehicles
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [78 78] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :vehicle}
  [db]
  (resource #'vehicles
      (stat-table db :reference ["Vehicle" "Cost" "Speed" "Armor" "HP" "Crew" "Tonnage" "TL"]
                  #"(?m)^(.+) ([\d,]+) (\d+) (\S+) (\d+) (\d+) (\d+) (\d+)\h*$"
                  [:vehicle/name :vehicle/cost :vehicle/speed :vehicle/armor :vehicle/hp :vehicle/crew :vehicle/tonnage :vehicle/tl])))

(comment
  (vehicles db))

(defn drones
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [80 80] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :drone}
  [db]
  (resource #'drones
      (stat-table db :reference ["Drone Model" "Cost" "Fittings" "AC" "Enc" "HP" "Range" "TL"]
                  #"(?m)^(.+) ([\d,]+) (\d+) (\d+) (\d+) (\d+) (\d+ k?m) (\d+)\h*$"
                  [:drone/model :drone/cost :drone/fittings :drone/ac :drone/enc :drone/hp :drone/range :drone/tl])))

(comment
  (drones db))

(defn drone-fittings
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [81 81] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :drone-fitting}
  [db]
  (resource #'drone-fittings
      (stat-table db :reference ["Drone Fittings" "Cost" "TL"]
                  #"(?m)^(.+) ([\d,]+) (\d+)\h*$"
                  [:drone-fitting/name :drone-fitting/cost :drone-fitting/tl])))

(comment
  (drone-fittings db))

(defn cyberware
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [83 83] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :cyberware}
  [db]
  (resource #'cyberware
      (stat-table db :reference ["Cyberware" "Cost" "Strain" "TL"]
                  #"(?m)^(.+?) ([\d,]+) (\S+) (\d+) (.+)\h*$"
                  [:cyberware/name :cyberware/cost :cyberware/strain :cyberware/tl :cyberware/effect])))

(comment
  (cyberware db))

(defn vehicle-combat-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [78 78] :query/kind :entities
   :resource/kind :rule :resource/entity :vehicle :resource/name "Vehicle Statistics and Combat"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?hit
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 78)]
               [(get ?section :section/title) ?title]
               [(= ?title "Vehicle Statistics and Combat")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?hit ?text) [_ ?distance ?armor]]
               [(parse-long ?distance) ?feet]
               [(parse-long ?armor) ?ac]
               [(clojure.string/includes? ?text "subtract its Speed")]
               [(clojure.string/includes? ?text "also subtract their Speed")]
               [(clojure.string/includes? ?text "reduced by half when the vehicle is at half hit points")]
               [(clojure.string/includes? ?text "Physical saving throws")]
               [(clojure.string/includes? ?text "vehicle’s maximum hit points in damage")]
               [(clojure.string/includes? ?text "success reduces the damage by half")]
               [(clojure.string/includes? ?text "Armor does not apply to damage done by Heavy")]
               [(hash-map :db/ident :swn.rule/vehicle-combat
                          :vehicle/stationary-auto-hit-feet ?feet :vehicle/base-ac ?ac
                          :vehicle/subtract-moving-speeds? true :vehicle/heavy-ignores-armor? true
                          :vehicle/half-hp-speed-divisor 2 :vehicle/destruction-save :save/physical
                          :vehicle/destruction-damage :vehicle/hp :vehicle/saved-damage-divisor 2) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db))
             #"stationary and within (\d+) feet.*?against AC (\d+)")]
    (when-not rule (throw (ex-info "Missing Vehicle Statistics and Combat" {:page 78})))
    (resource #'vehicle-combat-rules rule)))

(comment
  (vehicle-combat-rules db))

(defn vehicle-mounts
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [78 78] :query/kind :entities
   :resource/kind :collection :resource/entity :vehicle :resource/name "Vehicle Weaponry"}
  [db]
  (resource #'vehicle-mounts :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] [?section ...]
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Vehicle Weaponry")]
           [(get ?section :section/paragraphs) ?paras]
           [(clojure.string/join " " ?paras) ?text]
           [(clojure.string/includes? ?text "Groundcars and gravcars can mount one weapon")]
           [(clojure.string/includes? ?text "gravflyers can mount two")]
           [(clojure.string/includes? ?text "can mount six")]
           [(get ?row :vehicle/name) ?name]
           (or-join [?name ?slots ?single]
             (and [(contains? #{"Groundcar" "Gravcar"} ?name)]
                  [(identity 1) ?slots] [(identity false) ?single])
             (and [(contains? #{"ATV Explorer" "Helicopter" "Atmoflyer" "Gravflyer"} ?name)]
                  [(identity 2) ?slots] [(identity false) ?single])
             (and [(= ?name "Gravtank")] [(identity 6) ?slots] [(identity true) ?single]))
           [(assoc ?row :mount/slots ?slots :mount/heavy-slots 2 :mount/skill :skill/shoot
                   :mount/single-gunner-for-all? ?single :mount/nose-skill-with-approval :skill/pilot) ?entry]]
         (:table/rows (vehicles db)) (:sections/items (equipment-and-vehicles-rules db)))))

(comment
  (vehicle-mounts db))

(defn drone-ranges
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [80 80] :query/kind :entities
   :resource/kind :collection :resource/entity :drone :resource/name "Drone Types and Statistics"}
  [db]
  (resource #'drone-ranges :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?range
           :where
           [(get ?row :drone/range) ?label]
           [(re-matches ?range ?label) [_ ?digits ?unit]]
           [(parse-long ?digits) ?n]
           [(get {"m" 1 "km" 1000} ?unit) ?factor]
           [(* ?n ?factor) ?meters]
           [(assoc ?row :range/meters ?meters) ?entry]]
         (:table/rows (drones db)) #"(\d+) (km|m)")))

(comment
  (drone-ranges db))

(defn drone-combat-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [80 80] :query/kind :entities
   :resource/kind :rule :resource/entity :drone :resource/name "Drone Combat"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 80)]
               [(get ?section :section/title) ?title]
               [(= ?title "Drone Combat")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "up to one weapon")]
               [(clojure.string/includes? ?text "Main Action")]
               [(clojure.string/includes? ?text "Intelligence")]
               [(clojure.string/includes? ?text "better of the pilot’s Pilot or Program")]
               [(clojure.string/includes? ?text "pilot’s base attack bonus")]
               [(hash-map :db/ident :swn.rule/drone-combat
                          :drone/weapons-per-action 1 :drone/action :action/main
                          :drone/attribute :attribute/intelligence :drone/pilot-attack-bonus? true
                          :drone/best-skill-from #{:skill/pilot :skill/program}) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db)))]
    (when-not rule (throw (ex-info "Missing Drone Combat" {:page 80})))
    (resource #'drone-combat-rules rule)))

(comment
  (drone-combat-rules db))

(defn drone-repair-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [81 81] :query/kind :entities
   :resource/kind :rule :resource/entity :drone :resource/name "Drone Fittings and Repair"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 81)]
               [(get ?section :section/title) ?title]
               [(= ?title "Drone Fittings and Repair")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "one unit of spare parts per five hit points")]
               [(clojure.string/includes? ?text "an hour’s work")]
               [(clojure.string/includes? ?text "at least Fix-0")]
               [(clojure.string/includes? ?text "all fittings are destroyed")]
               [(hash-map :db/ident :swn.rule/drone-repair
                          :repair/hp-per-part 5 :repair/hours 1 :repair/skill :skill/fix
                          :repair/minimum-level 0 :drone/destruction-loses-fittings? true) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db)))]
    (when-not rule (throw (ex-info "Missing Drone Fittings and Repair" {:page 81})))
    (resource #'drone-repair-rules rule)))

(comment
  (drone-repair-rules db))

(defn drone-fitting-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [81 81] :query/kind :entities
   :resource/kind :collection :resource/entity :drone-fitting :resource/name "Drone Fittings and Repair"}
  [db]
  (resource #'drone-fitting-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] [?section ...] ?pattern
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Drone Fittings and Repair")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join " " ?paragraphs) ?text]
           [(re-seq ?pattern ?text) [[_ ?name ?description]]]
           [(get ?row :drone-fitting/name) ?name]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "drone-fitting" ?name) ?id]
           (or-join [?name ?facts]
             (and [(= ?name "Ammo Unit")]
                  [(hash-map :ammo/per-weapon 1 :reload/action :action/main) ?facts])
             (and [(= ?name "Bomber")]
                  [(hash-map :bomb/maximum-grenades 2 :bomb/scatter-above-meters 30) ?facts])
             (and [(= ?name "Environmental Power")]
                  [(hash-map :flight/unlimited-with #{:power/sunlight :power/thermal}) ?facts])
             (and [(= ?name "Expert System")]
                  [(hash-map :drone/command-action :action/main :attack/bonus 2
                             :drone/weapons-per-round 1 :drone/blocked-by-quantum-ecm? true) ?facts])
             (and [(= ?name "Extended Flight")]
                  [(hash-map :flight/extra-type-a-cells 1 :fitting/repeatable? true) ?facts])
             (and [(= ?name "Grav Muffles")]
                  [(hash-map :sound/inaudible-beyond-meters 5) ?facts])
             (and [(= ?name "Heavy Lift")]
                  [(hash-map :cargo/kilograms 20 :fitting/repeatable? true) ?facts])
             (and [(= ?name "Holoskin")]
                  [(hash-map :spot/weapons-difficulty 10 :spot/observation-difficulty 12) ?facts])
             (and [(= ?name "Medical Support")]
                  [(hash-map :medical/doses 12 :range/meters 10 :medical/minimum-heal 0
                             :medical/automatic-targets #{:target/willing :target/immobile}) ?facts])
             (and [(= ?name "Observation Suite")]
                  [(hash-map :range/meters 2000 :sensor/visible-light-required? false) ?facts])
             (and [(= ?name "Racing Gravitics")]
                  [(hash-map :flight/endurance-divisor 2 :movement/meters 60 :flight/kph 200) ?facts])
             (and [(= ?name "Reinforced Structure")]
                  [(hash-map :hp/increase-percent 50 :hp/rounding :rounding/up) ?facts])
             (and [(= ?name "Sensor Transparency")]
                  [(hash-map :sensor/military-difficulty 9 :sensor/skill :skill/program
                             :sensor/attribute :attribute/intelligence) ?facts])
             (and [(= ?name "Stationkeeping")]
                  [(hash-map :drone/hold-position-without-action? true
                             :drone/alert-requires :drone-fitting/observation-suite) ?facts])
             (and [(= ?name "Suicide Charge")]
                  [(hash-map :drone/trigger-as-attack? true :drone/charge :weapon/demo-charge) ?facts])
             (and [(= ?name "Weapon Fitting")]
                  [(hash-map :mount/encumbrance 1 :fitting/repeatable? true
                             :mount/requires :drone-fitting/ammo-unit) ?facts]))
           [(merge ?row ?facts) ?fitting]
           [(assoc ?fitting :db/ident ?id :drone-fitting/description ?description) ?entry]]
         (:table/rows (drone-fittings db)) (:sections/items (equipment-and-vehicles-rules db))
         #"([A-Z]\w+(?: [A-Z]\w+)*): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)*: | Drone Fittings Cost|\z)")))

(comment
  (drone-fitting-effects db))

(defn cyberware-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [82 85] :query/kind :entities
   :resource/kind :collection :resource/entity :cyberware :resource/name "Cyberware"}
  [db]
  (resource #'cyberware-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?sections ?catalog ?pattern
           :where
           [(q [:find ?page ?body
                :in [?section ...] ?strip
                :where
                [(get ?section :section/title) ?title]
                [(= ?title "Cyberware")]
                [(get ?section :section/page) ?page]
                [(get ?section :section/paragraphs) ?paragraphs]
                [(clojure.string/join " " ?paragraphs) ?text]
                [(clojure.string/replace ?text ?strip "") ?body]]
               ?sections ?catalog) ?pages]
           [(into (sorted-map) ?pages) ?ordered]
           [(vals ?ordered) ?pieces]
           [(clojure.string/join " " ?pieces) ?joined]
           [(clojure.string/replace ?joined "in- cluding" "including") ?prose]
           [(re-seq ?pattern ?prose) [[_ ?heading ?description]]]
           ;; Two prose headings differ in number from the catalog on page 83.
           [(get {"Holoskin Emitter" "Holoskin Emitters"
                  "Immunofiltration Systems" "Immunofiltration System"} ?heading ?heading) ?name]
           [(get ?row :cyberware/name) ?name]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "cyberware" ?name) ?id]
           (or-join [?name ?facts]
             (and [(= ?name "Adrenal Suppression Pump")]
                  [(hash-map :initiative/bonus 2 :social/check-modifier -2
                             :implant/toggle-rounds 5 :implant/daily-minutes 60) ?facts])
             (and [(= ?name "Bioadaptation Augments")]
                  [(hash-map :survival/native-food-compatible? true) ?facts])
             (and [(= ?name "Body Arsenal Array")]
                  [(hash-map :weapon/integral-projector :weapon/laser-rifle :power/cell :cell/type-a) ?facts])
             (and [(= ?name "Body Sculpting")]
                  [(hash-map :implant/heritable-tl 5 :implant/heritable-cost-multiplier 10
                             :implant/heritable-reversible? false) ?facts])
             (and [(= ?name "Dermal Armor")]
                  [(hash-map :armor/ac 16 :shock/immune-to :weapon/primitive-melee
                             :armor/primitive-immunity-tl 5 :armor/upgrade-cost-multiplier 5) ?facts])
             (and [(= ?name "Drone Control Link")]
                  [(hash-map :drone/command-action :action/move :drone/commands-per-drone-per-round 1
                             :drone/base-links 1 :drone/additional-links-skill :skill/program) ?facts])
             (and [(= ?name "Eelskin Capacitor Mesh")]
                  [(hash-map :implant/action :action/instant :punch/nonlethal-bonus "2d4"
                             :strain/per-use 1) ?facts])
             (and [(= ?name "Gecko Anchors")]
                  [(hash-map :movement/sheer-surfaces? true :movement/normal-encumbrance-only? true) ?facts])
             (and [(= ?name "Ghost Talker Transceiver")]
                  [(hash-map :transmit/meters 20000 :receive/meters 100000) ?facts])
             (and [(= ?name "Holdout Cavity")]
                  [(hash-map :conceal/automatic-below-tl 4) ?facts])
             (and [(= ?name "Holoskin Emitters")]
                  [(hash-map :implant/action :action/main :disguise/size-must-match? true) ?facts])
             (and [(= ?name "Identity Submersion Trigger")]
                  [(hash-map :detect/medical-tl 5 :detect/surgical-tl 4) ?facts])
             (and [(= ?name "Immunofiltration System")]
                  [(hash-map :strain/to-resist 1 :resist/exceptional-threat-extra-save? true) ?facts])
             (and [(= ?name "Induced Coma Trigger")]
                  [(hash-map :coma/maximum-weeks 2 :coma/equal-recovery-time? true) ?facts])
             (and [(= ?name "Neurointruder Alert")]
                  [(hash-map :save/against :skill/telepathy :save/bonus 3 :alert/on-failed-save? true) ?facts])
             (and [(= ?name "Panspectral Optics")]
                  [(hash-map :vision/modes #{:vision/low-light :vision/thermal} :vision/radio-alert? true) ?facts])
             (and [(= ?name "Pressure Sheathing")]
                  [(hash-map :protection/minutes 30 :implant/recharge-hours 48) ?facts])
             (and [(= ?name "Prosthetic Limb")]
                  [(hash-map :implant/replaces-limb? true) ?facts])
             (and [(= ?name "Revenant Wiring")]
                  [(hash-map :revenant/maximum-targets 6 :revenant/duration-rounds "3d4"
                             :revenant/damage-limit 25 :revival/chance-divisor 2) ?facts])
             (and [(= ?name "Slowtime Window")]
                  [(hash-map :initiative/surprise-immunity? true :initiative/requires-activation? true :strain/per-use 1) ?facts])
             (and [(= ?name "Stabilization Overrides")]
                  [(hash-map :stabilize/automatic-at-hp 0 :attribute/target :attribute/constitution
                             :attribute/modifier-change -1) ?facts])
             (and [(= ?name "Tagger Nanites")]
                  [(hash-map :transmit/meters 5000 :strain/per-tag 1) ?facts])
             (and [(= ?name "Toxin Injector")]
                  [(hash-map :toxin/save :save/physical :save/modifier -2 :strain/per-attack 2
                             :toxin/lethal-rounds "1d6" :toxin/incapacitated-hours "1d6") ?facts])
             (and [(= ?name "Twitchlock Actuators")]
                  [(hash-map :implant/toggle-action :action/main :reroll/maximum 1 :strain/per-reroll 2
                             :attribute/target :attribute/dexterity :attribute/modifier-change -1) ?facts]))
           [(merge ?row ?facts) ?implant]
           [(assoc ?implant :db/ident ?id :cyberware/heading ?heading
                   :cyberware/description ?description) ?entry]]
         (:table/rows (cyberware db)) (:sections/items (equipment-and-vehicles-rules db))
         #"^Cyberware Cost .*?hyper-precise accuracy "
         #"([A-Z]\w+(?: [A-Z]\w+)*): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)*: |\z)")))

(comment
  (cyberware-effects db))

(defn grenade-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [66 66] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Projectile Weaponry"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?blast
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 66)]
               [(get ?section :section/title) ?title]
               [(= ?title "Projectile Weaponry")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?blast ?text) [_ ?ac ?miss ?damage ?radius ?threshold]]
               [(parse-long ?ac) ?target]
               [(parse-long ?radius) ?meters]
               [(parse-long ?threshold) ?limit]
               [(clojure.string/includes? ?text "Exert skill instead of Shoot")]
               [(hash-map :db/ident :swn.rule/grenade
                          :grenade/target-ac ?target :grenade/miss-scatter-meters ?miss
                          :grenade/radius-meters ?meters :damage/dice ?damage
                          :grenade/save :save/evasion :grenade/saved-damage-divisor 2
                          :grenade/reduce-damage-per-ac-above ?limit :grenade/skills #{:skill/exert :skill/shoot}) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db))
             #"attack AC (\d+).*?lands (\dd\d+) meters.*?for (\dd\d+) damage.*?within (\d+) meters.*?Evasion save for half damage.*?AC above (\d+)")]
    (when-not rule (throw (ex-info "Missing Projectile Weaponry" {:page 66})))
    (resource #'grenade-rules rule)))

(comment
  (grenade-rules db))

(defn shotgun-slug-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [66 66] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Projectile Weaponry"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?slug
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 66)]
               [(get ?section :section/title) ?title]
               [(= ?title "Projectile Weaponry")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?slug ?text) [_ ?dice ?short ?long]]
               [(parse-long ?short) ?normal]
               [(parse-long ?long) ?maximum]
               [(clojure.string/includes? ?text "Combat shotguns can fire slug rounds")]
               [(hash-map :db/ident :swn.rule/shotgun-slug
                          :slug/weapons #{"Shotgun" "Combat Shotgun"} :damage/dice ?dice
                          :range/normal-meters ?normal :range/maximum-meters ?maximum) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db))
             #"Slug rounds do (\dd\d+) damage and have ranges of (\d+)/(\d+) meters")]
    (when-not rule (throw (ex-info "Missing Projectile Weaponry" {:page 66})))
    (resource #'shotgun-slug-rules rule)))

(comment
  (shotgun-slug-rules db))

(defn sniper-rifle-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [66 66] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Projectile Weaponry"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 66)]
               [(get ?section :section/title) ?title]
               [(= ?title "Projectile Weaponry")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "mortally wounds via an execution attack will die instantly")]
               [(clojure.string/includes? ?text "no chance for stabilization")]
               [(hash-map :db/ident :swn.rule/sniper-rifle
                          :weapon/name "Sniper Rifle" :execution/mortal-wound-kills? true
                          :execution/allow-stabilization? false) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db)))]
    (when-not rule (throw (ex-info "Missing Projectile Weaponry" {:page 66})))
    (resource #'sniper-rifle-rules rule)))

(comment
  (sniper-rifle-rules db))

(defn energy-weapon-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [66 66] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Energy Weaponry"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...] ?bonus
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 66)]
               [(get ?section :section/title) ?title]
               [(= ?title "Energy Weaponry")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(re-find ?bonus ?text) [_ ?n]]
               [(parse-long ?n) ?modifier]
               [(hash-map :db/ident :swn.rule/energy-weapon
                          :weapon/heavy-excluded? true :attack/modifier ?modifier) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db))
             #"non-Heavy energy weapons.*?\+(\d+) bonus to hit")]
    (when-not rule (throw (ex-info "Missing Energy Weaponry" {:page 66})))
    (resource #'energy-weapon-rules rule)))

(comment
  (energy-weapon-rules db))

(defn shock-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [68 68] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Shock"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 68)]
               [(get ?section :section/title) ?title]
               [(= ?title "Shock")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "hit roll fails")]
               [(clojure.string/includes? ?text "AC equal or less")]
               [(clojure.string/includes? ?text "attribute modifier")]
               [(clojure.string/includes? ?text "never does less damage than Shock")]
               [(hash-map :db/ident :swn.rule/shock
                          :shock/on-miss? true :shock/ac-inclusive? true
                          :shock/add-attribute-modifier? true :shock/minimum-hit-damage? true) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db)))]
    (when-not rule (throw (ex-info "Missing Shock" {:page 68})))
    (resource #'shock-rules rule)))

(comment
  (shock-rules db))

(defn other-melee-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [68 68] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Other Melee Weapons"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 68)]
               [(get ?section :section/title) ?title]
               [(= ?title "Other Melee Weapons")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "awakening in ten minutes with one hit point")]
               [(clojure.string/includes? ?text "Every hit with a suit ripper counts as a suit tear")]
               [(clojure.string/includes? ?text "always add the attacker’s Punch skill")]
               [(hash-map :db/ident :swn.rule/other-melee
                          :stun-baton/lethal? false :stun-baton/wake-minutes 10 :stun-baton/wake-hp 1
                          :suit-ripper/tears-per-hit 1 :unarmed/add-damage-skill :skill/punch) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db)))]
    (when-not rule (throw (ex-info "Missing Other Melee Weapons" {:page 68})))
    (resource #'other-melee-rules rule)))

(comment
  (other-melee-rules db))

(defn equipment-mods
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [91 91] :query/kind :entities
   :resource/kind :collection :resource/entity :equipment-mod :resource/name "Sample Mods"}
  [db]
  (resource #'equipment-mods :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?section ...] ?pattern ?cost ?multiple ?salvage ?number
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Sample Mods")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join " " ?paragraphs) ?body]
           [(re-seq ?pattern ?body) [[_ ?name ?level ?text]]]
           [(parse-long ?level) ?fix]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "equipment-mod" ?name) ?id]
           (or-join [?text ?number ?cost ?multiple ?price]
             (and [(re-find ?cost ?text) [_ ?digits]]
                  [(?number ?digits) ?credits] [(hash-map :mod/credits ?credits) ?price])
             (and [(re-find ?multiple ?text) [_ ?word]]
                  [(get {"ten" 10 "five" 5} ?word) ?factor]
                  [(hash-map :mod/base-cost-multiplier ?factor) ?price]))
           (or-join [?text ?salvage ?parts]
             (and [(re-find ?salvage ?text) [_ ?word]]
                  [(get {"one" 1 "two" 2} ?word) ?parts])
             (and [(not (re-find ?salvage ?text))] [(identity 0) ?parts]))
           (or-join [?name ?facts]
             (and [(= ?name "Autotargeting")]
                  [(hash-map :attack/modifier 1) ?facts])
             (and [(= ?name "Boosted")]
                  [(hash-map :damage/bonus 2) ?facts])
             (and [(= ?name "Bubbleseal")]
                  [(hash-map :protection/minutes 60 :protection/automatic-low-pressure? true) ?facts])
             (and [(= ?name "Concealed")]
                  [(hash-map :conceal/defeats-tl 4 :conceal/defeats-physical-inspection? false) ?facts])
             (and [(= ?name "Customized")]
                  [(hash-map :mod/specific-user? true :mod/excludes-shields? true
                             :mod/weapon-attack-bonus 1 :mod/armor-ac-bonus 1) ?facts])
             (and [(= ?name "Extended Magazine")]
                  [(hash-map :magazine/multiplier 2) ?facts])
             (and [(= ?name "Flexible")]
                  [(hash-map :encumbrance/wearer-change -1 :encumbrance/other-change 1) ?facts])
             (and [(= ?name "High Efficiency")]
                  [(hash-map :duration/increase-percent 50) ?facts])
             (and [(= ?name "Infinite Magazine")]
                  [(hash-map :magazine/self-replenishing? true) ?facts])
             (and [(= ?name "Infinite Power")]
                  [(hash-map :power/unlimited-cell :cell/type-a) ?facts])
             (and [(= ?name "Phasing")]
                  [(hash-map :attack/modifier 1) ?facts])
             (and [(= ?name "Polymorphic Blending")]
                  [(hash-map :armor/disguisable? true :armor/retains-encumbrance? true) ?facts]))
           [(merge ?facts ?price) ?mod]
           [(assoc ?mod :mod/name ?name :db/ident ?id :mod/description ?text
                   :mod/minimum-fix ?fix :mod/components ?parts :mod/repeatable? false) ?entry]]
         (:sections/items (equipment-and-vehicles-rules db))
         #"([A-Z]\w+(?: [A-Z]\w+)*) \(Fix-(\d+)\): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)* \(Fix-|\z)"
         #"Costs ([\d,]+) credits" #"Costs (\w+) times" #"and (\w+) units? of pretech salvage" cell-value)))

(comment
  (equipment-mods db))

(defn pharmaceutical-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [73 73] :query/kind :entities
   :resource/kind :collection :resource/entity :pharmaceutical :resource/name "Pharmaceuticals"}
  [db]
  (resource #'pharmaceutical-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?section ...] [?table ...] ?pattern
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Pharmaceuticals")]
           [(get ?table :table/name) ?title]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join " " ?paragraphs) ?body]
           [(re-seq ?pattern ?body) [[_ ?name ?level ?text]]]
           [(get ?table :table/rows) [?row ...]]
           [(get ?row :equipment/name) ?name]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "pharmaceutical" ?name) ?id]
           (or-join [?level ?requirements]
             (and [(= ?level "None")] [(hash-map :stim/requires-heal? false) ?requirements])
             (and [(not= ?level "None")] [(parse-long ?level) ?n]
                  [(hash-map :stim/requires-heal? true :stim/minimum-heal ?n) ?requirements]))
           (or-join [?name ?facts]
             (and [(= ?name "Bezoar")]
                  [(hash-map :treatment/dice "1d6" :treatment/failure 1 :treatment/cure-hours 24
                             :strain/per-use 1) ?facts])
             (and [(= ?name "Brainwave")]
                  [(hash-map :effort/maximum-bonus 2 :duration/minutes 60 :strain/at-end 4
                             :stim/maximum-active-doses 1 :stim/unconscious-at-max-strain-minutes 60) ?facts])
             (and [(= ?name "Hush")]
                  [(hash-map :duration/base-minutes 60 :duration/minutes-per-heal 180
                             :stim/prevents-combat? true :stim/prevents-communication? true) ?facts])
             (and [(= ?name "Lift")]
                  [(hash-map :healing/dice "1d8" :healing/add-skill :skill/heal :healing/rest-minutes 5
                             :healing/requires-stabilization? true :strain/per-use 1 :stim/extra-heal-per-prior-dose-today 1) ?facts])
             (and [(= ?name "Pretech Cosmetic")]
                  [(hash-map :healing/dice "1d6" :strain/per-use 1) ?facts])
             (and [(= ?name "Psych")]
                  [(hash-map :morale/score 12 :check/bonus 1 :duration/minutes 15 :strain/per-use 1
                             :stim/ignores-cover? true) ?facts])
             (and [(= ?name "Reverie")]
                  [(hash-map :duration/minutes 10 :strain/per-use 2 :stim/point-blank-difficulty 7
                             :stim/normal-difficulty 9 :stim/long-difficulty 11) ?facts])
             (and [(= ?name "Squeal")]
                  [(hash-map :duration/minutes 5 :stim/unwilling-save :save/physical
                             :stim/unconscious-hours "1d6") ?facts])
             (and [(= ?name "Tsunami")]
                  [(hash-map :morale/score 12 :hp/temporary 10 :duration/minutes 10
                             :attack/modifier 2 :strain/per-use 2) ?facts]))
           [(merge ?row ?requirements ?facts) ?stim]
           [(assoc ?stim :db/ident ?id :stim/description ?text) ?entry]]
         (:sections/items (equipment-and-vehicles-rules db)) (:table/tables (general-equipment db))
         #"([A-Z]\w+(?: [A-Z]\w+)*) \((?:Heal-)?(\d+|None)\): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)* \((?:Heal-|None)|\z)")))

(comment
  (pharmaceutical-effects db))

(defn equipment-mod-limits
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [91 91] :query/kind :entities
   :resource/kind :rule :resource/entity :equipment-mod :resource/name "Sample Mods"}
  [db]
  (resource #'equipment-mod-limits
    (d/q '[:find ?rule .
           :in [?section ...] ?pattern
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Sample Mods")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join " " ?paragraphs) ?body]
           [(re-find ?pattern ?body) [_ ?cap ?bonus]]
           [(parse-long ?cap) ?max]
           [(parse-long ?bonus) ?skill]
           [(hash-map :db/ident :swn.rule/equipment-mod-limits :mod/maximum-ac-bonus ?max
                      :mod/maximum-attack-bonus ?max :mod/maximum-damage-bonus ?max
                      :mod/maximum-check-bonus ?skill :mod/installations-per-item 1) ?rule]]
         (:sections/items (equipment-and-vehicles-rules db))
         #"stack beyond a \+(\d+) bonus to AC, hit rolls or damage rolls.*?more than \+(\d+).*?installed once")))

(comment
  (equipment-mod-limits db))
