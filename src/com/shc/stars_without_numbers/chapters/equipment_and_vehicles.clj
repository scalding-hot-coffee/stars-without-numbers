(ns com.shc.stars-without-numbers.chapters.equipment-and-vehicles
  (:require [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [label-ident resource index-table table cell-value chapter-rules stat-table]]))

;;; Equipment and Vehicles

(defn- equipment-sections [db]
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
                    "Installing Mods|Mods and Maintenance|Building Conventional Gear|Sample Mods")))

(defn- rule-prose [db page title]
  ;; Bound each rule to its own paragraphs. Tables and item descriptions
  ;; sometimes intervene between a sentence and its continuation.
  (let [sections (equipment-sections db)
        [index start end] (get {[64 "Common Armor Varieties"] [2 0 3]
                                [66 "Energy Weaponry"] [3 0 2]
                                [68 "Shock"] [3 0 4]
                                [69 "Heavy Weapons"] [0 0 2]
                                [69 "Suppression"] [0 2 3]
                                [70 "General Equipment"] [0 0 3]
                                [73 "Pharmaceuticals"] [0 0 2]
                                [78 "Vehicle Weaponry"] [2 0 3]
                                [81 "Drone Fittings and Repair"] [0 0 2]}
                               [page title] [nil 0 nil])]
    (or (d/q '[:find ?rule .
               :in [?s ...] ?page ?title ?index ?start ?end ?continuation
               :where
               [(= (get ?s :section/page) ?page)]
               [(= (get ?s :section/title) ?title)]
               [(= (get ?s :section/index) (or ?index (get ?s :section/index)))]
               [(get ?s :section/paragraphs) ?ps]
               [(subvec ?ps ?start (or ?end (count ?ps))) ?body]
               [(into ?body ?continuation) ?parts]
               [(clojure.string/join "\n\n" ?parts) ?text]
               [(clojure.string/replace ?text "-\n\n" "") ?joined]
               [(clojure.string/replace ?joined "/\n\n" "/") ?description]
               [(hash-map :section/page ?page :rule/name ?title :rule/description ?description) ?rule]]
             sections page (if (= title "Suppression") "Heavy Weapons" title) index start end
             (case [page title]
               [61 "Equipment Legality"] (d/q '[:find ?ps .
                                               :in [?s ...]
                                               :where
                                               [(= 62 (get ?s :section/page))]
                                               [(= "Equipment" (get ?s :section/title))]
                                               [(get ?s :section/paragraphs) ?ps]] sections)
               [66 "Energy Weaponry"] (d/q '[:find ?continuation .
                                            :in [?s ...]
                                            :where
                                            [(= 67 (get ?s :section/page))]
                                            [(get ?s :section/paragraphs) ?ps]
                                            [(subvec ?ps 27 29) ?continuation]] sections)
               []))
        (throw (ex-info "Missing equipment rule" {:page page :heading title})))))

(defn credits-and-money
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [61 61] :query/kind :entities
   :resource/kind :rule :resource/entity :currency :resource/name "Credits and Money"}
  [db]
  (resource #'credits-and-money
    (d/q '[:find ?rule .
           :in ?base
           :where
           [(get ?base :rule/description) ?text]
           [(clojure.string/includes? ?text "A hundred of these chips count as one item")]
           [(clojure.string/includes? ?text "double, triple, or as much as ten times")]
           [(assoc ?base :db/ident :swn.rule/credits-and-money
                   :credits/chips-per-item 100 :credits/interchangeable-by-default? true
                   :credits/assumes-local-manufacture? true :credits/assumes-legal-purchase? true
                   :credits/scarcity-multiplier-examples #{2 3 10}
                   :encumbrance/rule :swn.rule/encumbrance) ?rule]]
         (rule-prose db 61 "Credits and Money"))))

(defn equipment-legality
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [61 62] :query/kind :entities
   :resource/kind :rule :resource/entity :equipment :resource/name "Equipment Legality"}
  [db]
  (resource #'equipment-legality
    (d/q '[:find ?rule .
           :in ?base ?methods
           :where
           [(get ?base :rule/description) ?text]
           [(re-find ?methods ?text) [_ ?one ?two]]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "skill" ?one) ?a]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "skill" ?two) ?b]
           [(assoc ?base :db/ident :swn.rule/equipment-legality
                   :legality/report :equipment/scout-report :legality/relevant-background? true
                   :legality/skills (hash-set ?a ?b) :check/rule :swn.rule/skill-check) ?rule]]
         (rule-prose db 61 "Equipment Legality")
         #"A scouting report, a background .*?or a decent (\w+) or (\w+) check")))

(defn technology-levels
  "Printed technology levels and the capabilities listed for each level."
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [63 63] :query/kind :entities
   :resource/kind :collection :resource/entity :technology :resource/name "Technology Levels"}
  [db]
  (resource #'technology-levels
    {:db/ident :swn.catalog/technology-levels
     :collection/items
     (d/q '[:find (distinct ?entry) .
            :in [?s ...] ?groups
            :where
            [(= 63 (get ?s :section/page))]
            [(get ?s :section/paragraphs) ?ps]
            [(clojure.string/join "\n" ?ps) ?text]
            [(re-seq ?groups ?text) [[_ ?name ?digits ?examples]]]
            [(parse-long ?digits) ?level]
            [(clojure.string/split-lines ?examples) ?capabilities]
            [(keyword "technology" (str "tl" ?digits)) ?id]
            [(hash-map :db/ident ?id :technology/name ?name :technology/level ?level
                       :technology/examples ?capabilities) ?entry]]
          (equipment-sections db)
          #"(?ms)^([^\n]+?) Tech Level (\d+)\n(.*?)(?=\n[^\n]+ Tech Level \d+\n|\z)")}))

;; Page layout in reading order. A vector [block start end] selects prose
;; from the raw PDF sections. A keyword places its definition by reference.
(def ^:private equipment-layout
  {61 [[0] :swn.rule/encumbrance :swn.rule/credits-and-money :swn.rule/equipment-legality]
   62 [[1]]
   63 [[0 0 5] :swn.catalog/technology-levels]
   64 [:swn.rule/armor [1 0 1] :swn.catalog/armor-categories :swn.rule/shield]
   65 [:swn.table/armor-items]
   66 [:swn.rule/ranged-weapons :swn.rule/burst [2 0 1] :swn.catalog/weapon-families :swn.rule/energy-weapon]
   67 [:swn.table/ranged-weapons :swn.catalog/weapon-families]
   68 [[0] [1 0 1] :swn.catalog/weapon-families [1 4] :swn.rule/other-melee :swn.rule/shock :swn.table/melee-weapons]
   69 [:swn.rule/heavy-weapons :swn.rule/suppression :swn.table/heavy-weapons]
   70 [:swn.rule/equipment-packing :swn.table/ammo-and-power :swn.table/communications
       :swn.table/computing-gear :swn.table/field-equipment :swn.table/pharmaceuticals
       :swn.table/tools-and-medical]
   71 [[0 0 1] [1 0 1]]
   72 [[0] [1 0 1]]
   73 [:swn.rule/stims]
   74 [[0] [1 0 1]]
   75 [[0 0 1]]
   76 [[0 0 3]]
   77 [[0] :swn.table/lifestyle-costs [1 32 35] :swn.table/employee-wages [1 35] :swn.table/service-costs]
   78 [[0] :swn.rule/vehicle-combat :swn.rule/vehicle-weaponry :swn.table/vehicles]
   79 [[0 0 1]]
   80 [:swn.table/drones [1] :swn.rule/drone-piloting :swn.rule/drone-combat [4 0 1]]
   81 [:swn.rule/drone-repair :swn.table/drone-fittings]
   82 [:swn.rule/cyberware :swn.catalog/cyberware]
   83 [:swn.table/cyberware :swn.catalog/cyberware]
   84 [:swn.catalog/cyberware]
   85 [:swn.catalog/cyberware]
   86 [[0] [1 0 1] :swn.catalog/artifact-armor]
   87 [[0 0 2] :swn.catalog/artifact-weaponry]
   88 [:swn.catalog/artifact-weaponry]
   89 [:swn.catalog/artifact-equipment]
   90 [[0] :swn.rule/installing-mods :swn.rule/equipment-mod-maintenance :swn.rule/building-conventional-gear]
   91 [:swn.rule/equipment-mod-limits :swn.catalog/equipment-mods]})

(defn equipment-and-vehicles-rules
  "Printed prose and placements of named rules, tables and catalogs."
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [61 91] :query/kind :rules
   :resource/kind :sections :resource/entity :section :resource/name "Equipment and Vehicles"}
  [db]
  (resource #'equipment-and-vehicles-rules :sections/items
    (d/q '[:find (distinct ?entry) .
           :in [[?page ?layout]] ?raw ?fields
           :where
           [(range (count ?layout)) [?index ...]]
           [(nth ?layout ?index) ?part]
           (or-join [?page ?part ?raw ?fields ?content]
             (and [(keyword? ?part)]
                  [(get ?fields (namespace ?part)) ?field]
                  [(hash-map ?field ?part) ?content])
             (and [(vector? ?part)]
                  [(get ?raw (vector ?page (first ?part))) ?section]
                  [(get ?section :section/paragraphs) ?ps]
                  [(get ?part 1 0) ?start]
                  [(get ?part 2 (count ?ps)) ?end]
                  [(subvec ?ps ?start ?end) ?body]
                  [(assoc ?section :section/paragraphs ?body) ?content]))
           [(assoc ?content :section/page ?page :section/index ?index) ?entry]]
         equipment-layout
         (into {} (map (juxt (juxt :section/page :section/index) identity)) (equipment-sections db))
         {"swn.rule" :section/rule "swn.table" :section/table "swn.catalog" :section/catalog})))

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
               [(= ?base "10")]
               [(parse-long ?light) ?slow]
               [(parse-long ?heavy) ?slower]
               [(hash-map :db/ident :swn.rule/encumbrance
                          :encumbrance/attribute :attribute/strength
                          :readied/divisor 2 :readied/rounding :rounding/down
                          :stowed/divisor 1 :stowed/retrieval :combat-action/ready-or-stow-an-item
                          :readied/draw-with-action? true :readied/worn-armor? true
                          :encumbrance/ignores-normal-clothing-and-jewelry? true
                          :encumbrance/tiny-quantities-exempt? true :encumbrance/bundle-gm-discretion? true
                          :bundle/unpack-extra-rounds 1 :bundle/example-cell :equipment/power-cell-type-a
                          :bundle/example-cells 6 :bundle/example-magazines 3
                          :encumbrance/extra-capacities-alternative? true
                          :encumbrance/additional-readied-per-tier 2
                          :encumbrance/additional-stowed-per-tier 4
                          :encumbrance/move :action/move :encumbrance/light-meters ?slow
                          :encumbrance/heavy-meters ?slower) ?rule]]
             (equipment-sections db)
             #"from (\d+) meters per round to (\d+) meters.*?reduced to (\d+) meters")]
    (when-not rule (throw (ex-info "Missing Encumbrance" {:page 61})))
    (resource #'encumbrance-rules (merge (rule-prose db 61 "Encumbrance") rule))))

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
             (equipment-sections db)
             #"\+(\d+) bonus to hit and damage")]
    (when-not rule (throw (ex-info "Missing Burst Mode" {:page 66})))
    (resource #'burst-rules (merge (rule-prose db 66 "Burst Mode") rule))))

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
             (equipment-sections db))]
    (when-not rule (throw (ex-info "Missing Heavy Weapons" {:page 69})))
    (resource #'suppression-rules (merge (rule-prose db 69 "Suppression") rule))))

(defn- armor-items-source [db]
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
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "armor" ?name) ?id]
           [(hash-map :row/armor ?id :armor/name ?name :armor/category-label ?type :armor/ac ?ac
                      :armor/cost ?cost :armor/enc ?enc :armor/tl ?tl) ?entry]]
         db #"(?ms)^Armor Type Armor Class Cost Enc. Tech Level\n(.*?)^66•"
         #"(?ms)^(\w+ Armor)\n(.*?)(?=^\w+ Armor$|\z)"
         #"(?m)^(.+?) (\d+(?:/\+1 bonus)?) ([\d,]+) (\d+) (\d+)$" cell-value)))

(defn armor-items
  {:db/ident :swn.table/armor-items
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [65 65] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :armor}
  [db]
  (resource #'armor-items (index-table (armor-items-source db) :row/armor)))

(defn armor-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [64 64] :query/kind :entities
   :resource/kind :rule :resource/entity :armor :resource/name "Armor"}
  [db]
  (resource #'armor-rules
    (d/q '[:find ?rule .
           :in ?section
           :where
           [(get ?section :rule/description) ?text]
           [(re-find (re-pattern "base Armor Class of ([0-9]+)") ?text) [_ ?digits]]
           [(parse-long ?digits) ?base]
           [(clojure.string/includes? ?text "Dexterity modifiers")]
           [(assoc ?section :db/ident :swn.rule/armor
                   :armor/unarmored-ac ?base :armor/attribute :attribute/dexterity
                   :encumbrance/rule :swn.rule/encumbrance) ?rule]]
         (rule-prose db 64 "Armor"))))

(defn armor-categories
  {:db/ident :swn.catalog/armor-categories
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [64 64] :query/kind :entities
   :resource/kind :collection :resource/entity :armor-category :resource/name "Types of Armor"}
  [db]
  (resource #'armor-categories :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?section ...] ?heading
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Types of Armor")]
           [(get ?section :section/paragraphs) [?text ...]]
           [(re-find ?heading ?text) [_ ?name]]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "armor-category" ?name) ?id]
           (or-join [?id ?facts]
             (and [(= ?id :armor-category/primitive-armor)]
                  [(hash-map :primitive/firearms-ignore? true :primitive/advanced-melee-ignore? true
                             :primitive/ignored-ac 10 :primitive/native-materials-may-resist? true) ?facts])
             (and [(= ?id :armor-category/street-armor)] [(hash-map :armor/disguisable? true) ?facts])
             (and [(= ?id :armor-category/combat-armor)] [(hash-map :armor/disguisable? false) ?facts])
             (and [(= ?id :armor-category/powered-armor)]
                  [(hash-map :powered/usual-training-months 1 :powered/experienced-exempt? true
                             :powered/immune-primitive-melee? true :powered/immune-unarmed? true
                             :powered/immune-firearm-and-grenade-max-tl 3) ?facts]))
           [(assoc ?facts :db/ident ?id :armor-category/name ?name :armor-category/description ?text
                   :armor/rule :swn.rule/armor :section/page 64) ?entry]]
         (equipment-sections db) #"^(\w+ armor) is ")))

(defn shield-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [64 64] :query/kind :entities
   :resource/kind :rule :resource/entity :armor :resource/name "Common Armor Varieties"}
  [db]
  (resource #'shield-rules
    (d/q '[:find ?rule .
           :in ?section
           :where
           [(get ?section :rule/description) ?text]
           [(clojure.string/includes? ?text "one free hand")]
           [(clojure.string/includes? ?text "first instance of melee Shock")]
           [(assoc ?section :db/ident :swn.rule/shield
                   :shield/free-hands 1 :shield/bonus-if-ac-at-least-base? true
                   :shield/ignored-shock-per-round 1 :shield/requires-effective-shield? true
                   :shock/rule :swn.rule/shock) ?rule]]
         (rule-prose db 64 "Common Armor Varieties"))))

(defn armor-effects
  "Shield and Force Pavis share the shield rules. Primitive suits have only a category description."
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [64 65] :query/kind :entities
   :resource/kind :collection :resource/entity :armor :resource/name "Armor Type"}
  [db]
  (resource #'armor-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] [?section ...] ?article ?shield
           :where
           [(get ?row :row/armor) ?id]
           [(get ?row :armor/name) ?name]
           [(get ?row :armor/category-label) ?category]
           [(get ?section :section/title) ?title]
           [(contains? #{"Common Armor Varieties" "Types of Armor" "Armor"} ?title)]
           [(get ?section :section/page) ?page]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "armor-category" ?category) ?class]
           (or-join [?row ?category ?name ?title ?paragraphs ?article ?shield ?details]
             (and [(contains? #{"Shield" "Force Pavis"} ?name)]
                  [(= ?title "Common Armor Varieties")]
                  [(get ?row :armor/ac) ?printed]
                  [(re-matches ?shield ?printed) [_ ?base ?bonus]]
                  [(parse-long ?base) ?ac]
                  [(parse-long ?bonus) ?modifier]
                  [(hash-map :shield/base-ac ?ac :shield/ac-bonus ?modifier :shield/rule :swn.rule/shield) ?details])
             (and [(= ?category "Primitive Armor")] [(not= ?name "Shield")]
                  [(= ?title "Types of Armor")]
                  [(hash-map) ?details])
             (and [(contains? #{"Common Armor Varieties" "Armor"} ?title)]
                  [(not= ?category "Primitive Armor")] [(not= ?name "Force Pavis")]
                  [(identity ?paragraphs) [?description ...]]
                  [(clojure.string/replace ?description ?article "") ?start]
                  [(clojure.string/lower-case ?start) ?line]
                  [(clojure.string/lower-case ?name) ?label]
                  [(clojure.string/starts-with? ?line ?label)]
                  [(not (re-find (re-pattern " [0-9]+ [0-9,]+ [0-9]+ [0-9]+$") ?description))]
                  [(hash-map :armor/description ?description) ?details]))
           (or-join [?id ?benefits]
             (and [(= ?id :armor/warpaint)]
                  [(hash-map :morale/rule :swn.rule/morale :morale/bonus 1 :warpaint/meaningful-to-npc? true) ?benefits])
             (and [(= ?id :armor/armored-vacc-suit)]
                  [(hash-map :armor/vacc-suit :equipment/vacc-suit :vacc/edge-or-ripper-tear-divisor 2) ?benefits])
             (and [(= ?id :armor/icarus-harness)]
                  [(hash-map :armor/vacc-suit :equipment/vacc-suit :vacc/refresh-minutes 30
                             :falling/rule :swn.rule/falling :falling/unlimited-safe-distance? true
                             :falling/drain-above-meters 3 :falling/cell :equipment/power-cell-type-a) ?benefits])
             (and [(= ?id :armor/assault-suit)]
                  [(hash-map :armor/vacc-suit :equipment/vacc-suit :vacc/edge-tear? false
                             :armor/power-cell :equipment/power-cell-type-b :armor/hours-per-cell 24
                             :armor/low-light? true :armor/infrared? true :armor/encrypted-comms? true
                             :feed/compatible-cell :equipment/power-cell-type-a :feed/connect-action :action/main
                             :feed/maximum-devices 1 :feed/unlimited-while-connected? true) ?benefits])
             (and [(= ?id :armor/storm-armor)]
                  [(hash-map :armor/inherits :armor/assault-suit :encumbrance/strength-bonus 4
                             :leap/action :action/move :leap/meters 20 :falling/rule :swn.rule/falling
                             :falling/safe-meters 40 :injury/rule :swn.rule/injury
                             :stabilize/last-chance-save :save/physical) ?benefits])
             (and [(= ?id :armor/field-emitter-panoply)]
                  [(hash-map :armor/inherits :armor/storm-armor :armor/power-required? false
                             :radiation/rule :swn.rule/radiation :radiation/immune-unless-lethal-in-seconds? true) ?benefits])
             (and [(not (contains? #{:armor/warpaint :armor/armored-vacc-suit :armor/icarus-harness
                                     :armor/assault-suit :armor/storm-armor :armor/field-emitter-panoply} ?id))]
                  [(hash-map) ?benefits]))
           [(dissoc ?row :row/armor :armor/category-label) ?stats]
           [(merge ?stats ?details ?benefits) ?armor]
           [(assoc ?armor :db/ident ?id :section/page ?page :armor/category ?class) ?entry]]
         (:table/rows (armor-items-source db)) (equipment-sections db)
         #"^(?:An? |The )?“?" #"(\d+)/\+(\d+) bonus")))

(defn ranged-weapon-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [66 66] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Ranged Weapons"}
  [db]
  (resource #'ranged-weapon-rules
    (d/q '[:find ?rule .
           :in ?section
           :where
           [(get ?section :rule/description) ?text]
           [(re-find (re-pattern "beyond normal range take a (-[0-9]+)") ?text) [_ ?n]]
           [(parse-long ?n) ?penalty]
           [(assoc ?section :db/ident :swn.rule/ranged-weapons
                   :weapon/skill :skill/shoot :range/beyond-normal-modifier ?penalty :attack/rule :swn.rule/attack) ?rule]]
         (rule-prose db 66 "Ranged Weapons"))))

(defn- ranged-weapons-source [db]
  (stat-table db :reference ["Ranged Weapon" "Dmg." "Range" "Cost" "Magazine" "Attr." "Enc" "TL"]
              #"(?m)^(.+?) (\dd\S+) ([\d,]+/[\d,]+) ([\d,]+) (\S+) (\w+) (\d+) (\d+)\h*$"
              [:weapon/name :weapon/damage :weapon/range :weapon/cost :weapon/magazine :weapon/attribute :weapon/enc :weapon/tl]
              :reference [:row/weapon "weapon"]))

(defn ranged-weapons
  {:db/ident :swn.table/ranged-weapons
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [67 67] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :weapon}
  [db]
  (resource #'ranged-weapons (index-table (ranged-weapons-source db) :row/weapon)))

(def ^:private family-heading
  #"^(Bows|Crude pistols and muskets|Mag weaponry|Laser pistols and laser rifles|Thermal pistols|Small weapons|Medium weapons|Large weapons) ")

(defn weapon-families
  "One paragraph per shared weapon description. Individual weapon rows own their stats."
  {:db/ident :swn.catalog/weapon-families
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [66 68] :query/kind :entities
   :resource/kind :collection :resource/entity :weapon-family :resource/name "Weapon Families"}
  [db]
  (resource #'weapon-families :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?section ...] ?heading
           :where
           [(get ?section :section/page) ?page]
           [(<= 66 ?page 68)]
           [(get ?section :section/paragraphs) [?text ...]]
           [(re-find ?heading ?text) [_ ?title]]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "weapon-family" ?title) ?id]
           (or-join [?id ?facts]
             (and [(= ?id :weapon-family/bows)]
                  [(hash-map :reload/combat-action :combat-action/reload-a-weapon
                             :reload/exception :ability/gunslinger-2-reload) ?facts])
             (and [(= ?id :weapon-family/crude-pistols-and-muskets)]
                  [(hash-map :reload/main-actions 2) ?facts])
             (and [(= ?id :weapon-family/mag-weaponry)]
                  [(hash-map :mag/integral-power? true) ?facts])
             (and [(= ?id :weapon-family/laser-pistols-and-laser-rifles)]
                  [(hash-map :laser/heavy-particulates-hit-penalty-limit -4
                             :laser/heavy-particulates-range-divisor 2) ?facts])
             (and [(= ?id :weapon-family/thermal-pistols)]
                  [(hash-map :plasma/affected-by-particulates? false) ?facts])
             (and [(= ?id :weapon-family/small-weapons)]
                  [(hash-map :weapon/hands 1 :thrown/possible-range-meters 10) ?facts])
             (and [(= ?id :weapon-family/medium-weapons)]
                  [(hash-map :weapon/hands 1 :thrown/aerodynamic-range-meters 30) ?facts])
             (and [(= ?id :weapon-family/large-weapons)]
                  [(hash-map :weapon/hands 2) ?facts]))
           [(assoc ?facts :db/ident ?id :weapon-family/name ?title :weapon-family/description ?text
                   :section/page ?page) ?entry]]
         (equipment-sections db) family-heading)))

(defn- weapon-descriptions
  "Some printed paragraphs cover several weapons. The melee sizes apply to both tech levels."
  [rows sections]
  (d/q '[:find ?row ?page ?source
         :in [?row ...] [?section ...] ?size ?aliases ?family
         :where
         [(get ?section :section/page) ?page]
         [(<= 66 ?page)] [(<= ?page 69)]
         [(get ?section :section/paragraphs) [?description ...]]
         [(clojure.string/lower-case ?description) ?text]
         [(get ?row :weapon/name) ?label]
         [(clojure.string/lower-case ?label) ?name]
         [(clojure.string/replace ?name ?size " ") ?generic]
         [(str ?generic "s ") ?plural]
         [(get ?aliases ?name ?plural) ?prefix]
         [(clojure.string/starts-with? ?text ?prefix)]
         (or-join [?description ?family ?source]
           (and [(re-find ?family ?description) [_ ?heading]]
                [(com.shc.stars-without-numbers.chapters.shared/label-ident "weapon-family" ?heading) ?id]
                [(hash-map :weapon/family ?id) ?source])
           (and [(not (re-find ?family ?description))]
                [(hash-map :weapon/description ?description) ?source]))]
       rows sections #" (?:primitive|advanced) "
       {"primitive bow" "bows " "advanced bow" "bows " "conversion bow" "bows "
        "grenade" "grenade users " "musket" "crude pistols and muskets "
        "semi-auto pistol" "semi-automatic pistols "
        "mag rifle" "mag weaponry " "mag pistol" "mag weaponry " "spike thrower" "mag weaponry "
        "laser rifle" "laser pistols and laser rifles " "plasma projector" "thermal pistols "} family-heading))

(defn ranged-weapon-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [66 67] :query/kind :entities
   :resource/kind :collection :resource/entity :weapon :resource/name "Ranged Weapon"}
  [db]
  (resource #'ranged-weapon-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [[?catalog-row ?page ?source]] ?ranges ?damage ?number
           :where
           [(get ?catalog-row :row/weapon) ?id]
           [(dissoc ?catalog-row :row/weapon) ?row]
           [(get ?row :weapon/range) ?range]
           [(re-matches ?ranges ?range) [_ ?short ?long]]
           [(?number ?short) ?normal]
           [(?number ?long) ?maximum]
           [(get ?row :weapon/damage) ?raw]
           [(re-matches ?damage ?raw) [_ ?dice ?flag]]
           (or-join [?flag ?burst]
             (and [(= ?flag "*")] [(hash-map :burst/rule :swn.rule/burst) ?burst])
             (and [(not= ?flag "*")] [(hash-map) ?burst]))
           (or-join [?page ?energy]
             (and [(= ?page 67)] [(hash-map :energy/rule :swn.rule/energy-weapon) ?energy])
             (and [(= ?page 66)] [(hash-map) ?energy]))
           (or-join [?id ?facts]
             (and [(= ?id :weapon/grenade)] [(hash-map :grenade/rule :swn.rule/grenade) ?facts])
             (and [(contains? #{:weapon/shotgun :weapon/combat-shotgun} ?id)]
                  [(hash-map :slug/rule :swn.rule/shotgun-slug) ?facts])
             (and [(= ?id :weapon/sniper-rifle)] [(hash-map :sniper/rule :swn.rule/sniper-rifle) ?facts])
             (and [(= ?id :weapon/void-carbine)] [(hash-map :void/penetrates-ship-plating? false) ?facts])
             (and [(= ?id :weapon/shear-rifle)] [(hash-map :weapon/silent? true) ?facts])
             (and [(= ?id :weapon/thunder-gun)]
                  [(hash-map :weapon/hands 2 :thunder/minimum-natural-hit 16 :thunder/extra-damage "1d10"
                             :thunder/always-against-inanimate? true) ?facts])
             (and [(= ?id :weapon/plasma-projector)] [(hash-map :weapon/hands 2) ?facts])
             (and [(= ?id :weapon/distortion-cannon)]
                  [(hash-map :weapon/hands 2 :distortion/ignore-cover-meters 1
                             :distortion/visible-or-located-within-meters 1) ?facts])
             (and [(not (contains? #{:weapon/grenade :weapon/shotgun :weapon/combat-shotgun
                                     :weapon/sniper-rifle :weapon/void-carbine :weapon/shear-rifle
                                     :weapon/thunder-gun :weapon/plasma-projector :weapon/distortion-cannon} ?id))]
                  [(hash-map) ?facts]))
           [(get ?row :weapon/magazine) ?magazine]
           (or-join [?row ?magazine ?weapon]
             (and [(= ?magazine "1@")]
                  [(assoc ?row :magazine/rounds 1) ?weapon])
             (and [(number? ?magazine)] [(assoc ?row :magazine/rounds ?magazine) ?weapon])
             (and [(= ?magazine "N/A")] [(identity ?row) ?weapon]))
           [(merge ?weapon ?burst ?energy ?facts ?source) ?item]
           [(assoc ?item :db/ident ?id :section/page ?page :range/rule :swn.rule/ranged-weapons
                   :weapon/type :weapon/ranged :weapon/attributes #{:attribute/dexterity} :range/normal-meters ?normal :range/maximum-meters ?maximum
                   :damage/dice ?dice) ?entry]]
         (weapon-descriptions (:table/rows (ranged-weapons-source db))
                              (equipment-sections db))
         #"([\d,]+)/([\d,]+)" #"(\d+d\d+(?:\+\d+)?)([*]?)" cell-value)))

(defn- melee-weapons-source [db]
  (stat-table db :reference ["Weapon" "Damage" "Shock" "Attribute" "Cost" "Enc." "TL"]
              #"(?m)^(.+?) (\dd\S+) (.+) (Str(?:/Dex)?) (\S+) (\S+) (\S+)\h*$"
              [:weapon/name :weapon/damage :weapon/shock :weapon/attribute :weapon/cost :weapon/enc :weapon/tl]
              :reference [:row/weapon "weapon"]))

(defn melee-weapons
  {:db/ident :swn.table/melee-weapons
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [68 68] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :weapon}
  [db]
  (resource #'melee-weapons (index-table (melee-weapons-source db) :row/weapon)))

(defn melee-weapon-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [68 68] :query/kind :entities
   :resource/kind :collection :resource/entity :weapon :resource/name "Weapon"}
  [db]
  (resource #'melee-weapon-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [[?catalog-row ?page ?source]] ?pattern
           :where
           [(get ?catalog-row :row/weapon) ?id]
           [(dissoc ?catalog-row :row/weapon) ?row]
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
                  [(hash-map :shock/rule :swn.rule/shock :shock/damage ?damage :shock/maximum-ac ?limit) ?facts]))
           (or-join [?id ?row ?special]
             (and [(= ?id :weapon/stun-baton)]
                  [(hash-map :weapon/skill :skill/stab :stun-baton/lethal? false :injury/rule :swn.rule/injury
                             :stun-baton/trickle-charge? true) ?special])
             (and [(= ?id :weapon/suit-ripper)]
                  [(hash-map :weapon/skill :skill/stab :suit-ripper/tears-per-hit 1 :suit-ripper/target :equipment/vacc-suit
                             :suit-ripper/illegal-in-space? true) ?special])
             (and [(= ?id :weapon/unarmed-attack)]
                  [(hash-map :weapon/skill :skill/punch :unarmed/rule :swn.rule/other-melee) ?special])
             (and [(not (contains? #{:weapon/stun-baton :weapon/suit-ripper :weapon/unarmed-attack} ?id))]
                  [(get ?row :weapon/tl) ?tl]
                  [(>= ?tl 4) ?advanced]
                  [(hash-map :weapon/advanced? ?advanced :weapon/skill :skill/stab) ?special]))
           [(merge ?row ?facts ?source ?special) ?weapon]
           [(get ?row :weapon/damage) ?dice]
           [(assoc ?weapon :db/ident ?id :section/page ?page :attack/rule :swn.rule/attack
                   :weapon/type (get {:weapon/unarmed-attack :weapon/unarmed} ?id :weapon/melee)
                   :weapon/attributes ?options :damage/dice ?dice) ?entry]]
         (weapon-descriptions (:table/rows (melee-weapons-source db))
                              (equipment-sections db))
         #"(\d+) points?/AC (\d+)")))

(defn heavy-weapon-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [69 69] :query/kind :entities
   :resource/kind :rule :resource/entity :weapon :resource/name "Heavy Weapons"}
  [db]
  (resource #'heavy-weapon-rules
    (d/q '[:find ?rule .
           :in ?section
           :where
           [(get ?section :rule/description) ?text]
           [(clojure.string/includes? ?text "Shoot skill")]
           [(clojure.string/includes? ?text "Type B power cells")]
           [(assoc ?section :db/ident :swn.rule/heavy-weapons
                   :weapon/skill :skill/shoot :heavy/support-by-default? true
                   :heavy/energy-cell :equipment/power-cell-type-b
                   :heavy/tl3-usually-penetrates-tl4-military? false
                   :heavy/explosives-exempt? true :attack/rule :swn.rule/attack) ?rule]]
         (rule-prose db 69 "Heavy Weapons"))))

(defn- heavy-weapons-source [db]
  (stat-table db :reference ["Heavy Weapon" "Dmg." "Range" "Cost" "Mag" "Enc." "Attr." "TL"]
              #"(?m)^(.+?) (\dd\S+) ([\d,]+/[\d,]+) ([\d,]+) (\S+) (\S+) (\S+) (\d+)\h*$"
              [:weapon/name :weapon/damage :weapon/range :weapon/cost :weapon/magazine :weapon/enc :weapon/attribute :weapon/tl]
              :reference [:row/weapon "weapon"]))

(defn heavy-weapons
  {:db/ident :swn.table/heavy-weapons
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [69 69] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :weapon}
  [db]
  (resource #'heavy-weapons (index-table (heavy-weapons-source db) :row/weapon)))

(defn heavy-weapon-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [69 69] :query/kind :entities
   :resource/kind :collection :resource/entity :weapon :resource/name "Heavy Weapon"}
  [db]
  (resource #'heavy-weapon-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [[?catalog-row ?page ?source]] ?ranges ?damage ?number
           :where
           [(get ?catalog-row :row/weapon) ?id]
           [(dissoc ?catalog-row :row/weapon) ?row]
           [(get ?row :weapon/range) ?range]
           [(re-matches ?ranges ?range) [_ ?short ?long]]
           [(?number ?short) ?normal]
           [(?number ?long) ?maximum]
           [(get ?row :weapon/damage) ?raw]
           [(re-matches ?damage ?raw) [_ ?dice ?flag]]
           (or-join [?flag ?mode]
             (and [(= ?flag "#")] [(hash-map :suppression/rule :swn.rule/suppression) ?mode])
             (and [(not= ?flag "#")] [(hash-map) ?mode]))
           [(get ?row :weapon/magazine) ?magazine]
           (or-join [?magazine ?stats]
             (and [(number? ?magazine)]
                  [(hash-map :magazine/rounds ?magazine :weapon/attributes #{:attribute/dexterity}) ?stats])
             (and [(= ?magazine "-")] [(hash-map) ?stats]))
           (or-join [?id ?facts]
             (and [(= ?id :weapon/heavy-machine-gun)]
                  [(hash-map :ammo/credits-per-round 25 :ammo/item :equipment/ammo-20-rounds) ?facts])
             (and [(= ?id :weapon/rocket-launcher)]
                  [(hash-map :ammo/item :equipment/ammo-missile :rocket/human-size-or-smaller-penalty -4
                             :rocket/shoulder-fired? true) ?facts])
             (and [(= ?id :weapon/demo-charge)]
                  [(hash-map :blast/save :save/evasion :blast/inner-damage-divisor 1
                             :blast/inner-save-divisor 2 :blast/outer-damage-divisor 2 :blast/outer-saved-damage 0
                             :blast/breach-meters 4 :blast/reinforced-wall-excluded? true
                             :blast/shape-skill :skill/fix :blast/shape-minimum-level 0
                             :blast/demolitions-background-alternative? true :blast/shaped-backwash-meters 2) ?facts])
             (and [(= ?id :weapon/railgun)] [(hash-map :ammo/credits-per-round 50) ?facts])
             (and [(= ?id :weapon/anti-vehicle-laser)]
                  [(hash-map :weapon/energy? true :laser/hard-target-damage-rolls 2
                             :laser/keep-best? true) ?facts])
             (and [(= ?id :weapon/hydra-array)]
                  [(hash-map :ammo/item :equipment/ammo-missile :hydra/maximum-targets 3
                             :hydra/hit-rolls 3 :hydra/best-damage-per-target? true
                             :hydra/volley-credits 150) ?facts])
             (and [(= ?id :weapon/wheatcutter-belt)]
                  [(hash-map :blast/save :save/evasion :blast/inner-damage-divisor 1
                             :blast/inner-save-divisor 2 :blast/outer-damage-divisor 2 :blast/outer-saved-damage 0
                             :blast/one-side? true :ammo/credits-per-round 200
                             :ammo/item :equipment/ammo-20-rounds :heavy/ignores-vehicle-armor? false) ?facts])
             (and [(= ?id :weapon/vortex-cannon)]
                  [(hash-map :weapon/silent? true :vortex/dedicated-fighting-vehicle-only? true) ?facts]))
           (or-join [?id ?normal ?maximum ?distance]
             (and [(contains? #{:weapon/demo-charge :weapon/wheatcutter-belt} ?id)]
                  [(hash-map :blast/inner-radius-meters ?normal :blast/outer-radius-meters ?maximum) ?distance])
             (and [(not (contains? #{:weapon/demo-charge :weapon/wheatcutter-belt} ?id))]
                  [(hash-map :range/normal-meters ?normal :range/maximum-meters ?maximum) ?distance]))
           [(merge ?row ?mode ?stats ?facts ?source ?distance) ?weapon]
           [(assoc ?weapon :db/ident ?id :section/page ?page :heavy/rule :swn.rule/heavy-weapons
                   :weapon/type :weapon/heavy :damage/dice ?dice) ?entry]]
         (weapon-descriptions (:table/rows (heavy-weapons-source db))
                              (equipment-sections db))
         #"([\d,]+)/([\d,]+)" #"(\d+d\d+(?:\+\d+)?)([#]?)" cell-value)))

(defn- general-equipment-source [db]
  (into #{}
        (map (fn [[category cost-label rows]]
               (table :reference [category cost-label "Enc." "TL"] rows)))
        (d/q '[:find ?category ?cost-label (distinct ?entry)
               :in $ ?scope ?tables ?row ?value
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?scope ?text) [_ ?page]]
               [(re-seq ?tables ?page) [[_ ?category ?cost-label ?body]]]
               [(re-seq ?row ?body) [[_ ?name ?price ?weight ?tech]]]
               [(?value ?price) ?cost]
               [(?value ?weight) ?enc]
               [(?value ?tech) ?tl]
               [(get {"Pharmaceuticals" "pharmaceutical"} ?category "equipment") ?domain]
               [(com.shc.stars-without-numbers.chapters.shared/label-ident ?domain ?name) ?id]
               (or-join [?weight ?packing]
                 (and [(clojure.string/ends-with? ?weight "#")]
                      [(hash-map :equipment/packing-rule :swn.rule/equipment-packing :equipment/packable? true) ?packing])
                 (and [(= ?weight "*")]
                      [(hash-map :equipment/packing-rule :swn.rule/equipment-packing :equipment/negligible? true) ?packing])
                 (and [(not= ?weight "*")] [(not (clojure.string/ends-with? ?weight "#"))]
                      [(hash-map) ?packing]))
               [(assoc ?packing :row/equipment ?id :equipment/category ?category :equipment/name ?name
                          :equipment/cost ?cost :equipment/enc ?enc :equipment/tl ?tl) ?entry]]
             db #"(?ms)^70• General Equipment(.*?)^General Equipment •71"
             #"(?m)^([A-Za-z ]+) (Cost(?:/Dose)?) Enc\. TL\n((?:.+ [\d/]+\n)+)"
             #"(?m)^(.+) (\S+) (\S+) (\S+)$" cell-value)))

(defn general-equipment
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [70 70] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :equipment
   :resource/name "General Equipment"}
  [db]
  (resource #'general-equipment
    (merge (rule-prose db 70 "General Equipment")
           {:db/ident :swn.rule/equipment-packing :packing/items-per-slot 3
            :packing/loaded-magazine-count 1 :packing/open-action :action/main :packing/ready-action :action/main
            :equipment/open-market-tl5-gm-approval? true
            :table/tables (into #{} (map #(assoc (index-table % :row/equipment)
                                                   :db/ident (label-ident "swn.table" (:table/name %)))) (general-equipment-source db))})))

(defn equipment-effects
  "Non-pharmaceutical catalog definitions. Paired tech levels share one printed description.
   The nine drugs have their own definitions in pharmaceutical-effects."
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [70 76] :query/kind :entities
   :resource/kind :collection :resource/entity :equipment :resource/name "General Equipment"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
           :in [?table ...] ?sections ?pattern ?aliases ?separator ?value ?cell
           :where
           [(get ?table :table/name) ?category]
           [(not= ?category "Pharmaceuticals")]
           [(get ?table :table/rows) [?row ...]]
           [(get ?row :row/equipment) ?id]
           [(get ?row :equipment/name) ?name]
           [(get ?aliases ?name ?name) ?label]
           ;; Page 76 resumes the scanner after the Local Brands sidebar.
           [(q [:find ?printed-page ?printed-heading ?prose
                :in [?section ...] ?heading-pattern
                :where
                [(get ?section :section/page) ?printed-page]
                [(<= 71 ?printed-page)] [(<= ?printed-page 76)]
                [(get ?section :section/paragraphs) ?paragraphs]
                [(clojure.string/join " " ?paragraphs) ?text]
                [(re-seq ?heading-pattern ?text) [[_ ?printed-heading ?prose]]]]
               ?sections ?pattern) [[?page ?heading ?body]]]
           [(= ?label ?heading)]
           (or-join [?name ?body ?sections ?description]
             (and [(= ?name "Survey scanner")]
                  [(identity ?sections) [?sidebar ...]]
                  [(get ?sidebar :section/page) ?next-page]
                  [(= ?next-page 76)]
                  [(get ?sidebar :section/paragraphs) [?end ...]]
                  [(clojure.string/starts-with? ?end "amount of audio.")]
                  [(str ?body " " ?end) ?description])
             (and [(not= ?name "Survey scanner")] [(identity ?body) ?description]))
           [(dissoc ?row :row/equipment) ?stats]
           [(get ?stats :equipment/tl) ?tl]
           (or-join [?stats ?tl ?separator ?value ?id ?gear]
             (and [(number? ?tl)] [(identity ?stats) ?gear])
             (and [(string? ?tl)]
                  [(clojure.string/split ?tl ?separator) ?levels]
                  [(get ?stats :equipment/cost) ?prices]
                  [(clojure.string/split ?prices ?separator) ?costs]
                  [(get ?stats :equipment/enc) ?enc]
                  [(str ?enc) ?printed]
                  [(clojure.string/split ?printed ?separator) ?weights]
                  [(q [:find (distinct ?variant) .
                       :in ?technologies ?amounts ?encumbrances ?number ?item
                       :where
                       [(count ?technologies) ?n]
                       [(range ?n) [?i ...]]
                       [(nth ?technologies ?i) ?tech]
                       [(parse-long ?tech) ?level]
                       [(nth ?amounts ?i) ?price]
                       [(?number ?price) ?cost]
                       [(first ?encumbrances) ?shared]
                       [(get ?encumbrances ?i ?shared) ?weight]
                       [(?number ?weight) ?load]
                       (or-join [?item ?level ?load ?extras]
                         (and [(= ?item :equipment/binoculars)] [(= ?level 4)]
                              [(hash-map :equipment/power-cell :equipment/power-cell-type-a) ?extras])
                         (and [(= ?load "*")]
                              [(hash-map :equipment/packing-rule :swn.rule/equipment-packing :equipment/negligible? true) ?extras])
                         (and [(not= ?load "*")] [(not (and (= ?item :equipment/binoculars) (= ?level 4)))]
                              [(hash-map) ?extras]))
                       [(assoc ?extras :variant/tl ?level :variant/cost ?cost :variant/enc ?load) ?variant]]
                      ?levels ?costs ?weights ?value ?id) ?variants]
                  [(assoc ?stats :equipment/variants ?variants) ?gear]))
           (or-join [?id ?facts]
             (and [(= ?id :equipment/lazarus-patch)]
                  [(hash-map :injury/rule :swn.rule/injury :patch/maximum-per-victim 1
                             :patch/excludes #{:cause/disease :cause/poison :cause/irreparable-trauma}
                             :patch/retries-per-round 1) ?facts])
             (and [(= ?id :equipment/medkit)]
                  [(hash-map :injury/rule :swn.rule/injury :medkit/depletion-roll "2d6"
                             :medkit/depleted-on 12 :medkit/per-patient-per-care-day? true) ?facts])
             (and [(= ?id :equipment/black-slab)]
                  [(hash-map :hacking/rule :swn.rule/program-check :check/bonus 1) ?facts])
             (and [(= ?id :equipment/remote-link-unit)]
                  [(hash-map :hacking/rule :swn.rule/program-check :check/bonus -2) ?facts])
             (and [(= ?id :equipment/stiletto-charge)]
                  [(hash-map :hacking/rule :swn.rule/program-check :hacking/automatic-success-tl 4
                             :equipment/single-use? true) ?facts])
             (and [(= ?id :equipment/data-protocol)]
                  [(hash-map :hacking/protocols :swn.rule/data-protocols) ?facts])
             (and [(= ?id :equipment/line-shunt)]
                  [(hash-map :hacking/line-shunts :swn.rule/line-shunts :equipment/single-use? true) ?facts])
             (and [(= ?id :equipment/power-cell-type-a)] [(hash-map :power/recharge-minutes 30) ?facts])
             (and [(= ?id :equipment/power-cell-type-b)] [(hash-map :power/recharge-minutes 1440) ?facts])
             (and [(= ?id :equipment/grav-harness)]
                  [(hash-map :power/minutes-per-cell 5
                             :movement/meters 20 :cargo/kilograms 200 :equipment/action :action/main) ?facts])
             (and [(= ?id :equipment/vacc-suit)]
                  [(hash-map :armor/base-ac 13 :armor/stacks-with-armor? false
                             :power/minutes-per-cell 720 :vacc/oxygen-hours 6 :vacc/movement-penalty -2 :vacc/experience-months-to-waive 1
                             :vacc/edged-tear-at-most-hp 10 :vacc/tear-percent 50 :equipment/action :action/main) ?facts])
             (and [(= ?id :equipment/vacc-skin)]
                  [(hash-map :equipment/variant-of :equipment/vacc-suit :vacc/movement-penalty 0
                             :vacc/uses-parent-tear-rule? true
                             :power/minutes-per-cell 1440) ?facts])
             (and [(not (contains? #{:equipment/lazarus-patch :equipment/medkit :equipment/black-slab
                                     :equipment/remote-link-unit :equipment/stiletto-charge :equipment/data-protocol
                                     :equipment/line-shunt :equipment/power-cell-type-a :equipment/power-cell-type-b
                                     :equipment/grav-harness :equipment/vacc-suit :equipment/vacc-skin} ?id))]
                  [(hash-map) ?facts]))
           (or-join [?id ?description ?cell ?power]
             (and [(re-find ?cell ?description) [_ ?type]]
                  [(not (contains? #{:equipment/power-cell-type-a :equipment/power-cell-type-b
                                     :equipment/binoculars} ?id))]
                  [(clojure.string/lower-case ?type) ?letter]
                  [(keyword "equipment" (str "power-cell-type-" ?letter)) ?ref]
                  [(hash-map :equipment/power-cell ?ref) ?power])
             (and [(not (re-find ?cell ?description))] [(hash-map) ?power])
             (and [(contains? #{:equipment/power-cell-type-a :equipment/power-cell-type-b
                                :equipment/binoculars} ?id)]
                  [(hash-map) ?power]))
           [(merge ?gear ?facts ?power) ?catalog]
           [(clojure.string/replace ?description (re-pattern "  +") " ") ?clean]
           [(assoc ?catalog :db/ident ?id :section/page ?page :equipment/heading ?heading
                   :equipment/description ?clean) ?entry]]
         (general-equipment-source db) (equipment-sections db)
         #"([A-Z][a-zA-Z, -]+): (.*?)(?= [A-Z][a-zA-Z, -]+: |\z)"
         {"Ammo, 20 rounds" "Ammunition" "Ammo, missile" "Ammunition, missile"
          "Power cell, type A" "Power cells" "Power cell, type B" "Power cells"
          "Field radio" "Field Radio" "Tailored antiallergens" "Tailored Antiallergens"
          "Toolkit/Postech" "Toolkits" "Toolkit/Pretech" "Toolkits"
          "Rations, 1 day" "Rations" "Rope, 20 meters" "Rope"}
         #"/" cell-value #"(?i)type ([ab]) (?:power )?cell")
        shared #{"Power cells" "Toolkits"}]
    (resource #'equipment-effects
      {:equipment/descriptions
       (d/q '[:find (distinct ?family) .
              :in [?item ...] ?shared
              :where
              [(get ?item :equipment/heading) ?heading]
              [(contains? ?shared ?heading)]
              [(com.shc.stars-without-numbers.chapters.shared/label-ident "equipment-description" ?heading) ?id]
              [(select-keys ?item [:equipment/heading :equipment/description :section/page]) ?text]
              [(assoc ?text :db/ident ?id) ?family]]
            items shared)
       :collection/items
       (d/q '[:find (distinct ?entry) .
              :in [?item ...] ?shared
              :where
              [(get ?item :equipment/heading) ?heading]
              (or-join [?item ?shared ?heading ?entry]
                (and [(contains? ?shared ?heading)]
                     [(com.shc.stars-without-numbers.chapters.shared/label-ident "equipment-description" ?heading) ?id]
                     [(dissoc ?item :equipment/description :equipment/heading) ?stats]
                     [(assoc ?stats :equipment/common-description ?id) ?entry])
                (and [(not (contains? ?shared ?heading))] [(identity ?item) ?entry]))]
            items shared)})))

(defn lifestyle-costs
  {:db/ident :swn.table/lifestyle-costs
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :lifestyle}
  [db]
  (resource #'lifestyle-costs
      (stat-table db :lookup ["Lifestyle" "Cost/day"] #"(?m)^(\w+) ([\d,]+)$"
                  [:lifestyle/name :lifestyle/cost-per-day])))

(defn employee-wages
  {:db/ident :swn.table/employee-wages
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :employee}
  [db]
  (let [source (stat-table db :lookup ["Employee" "Wage/day"] #"(?m)^([\w ]+) (\d+/\d+/\d+|Special)$"
                           [:employee/name :employee/printed-wage]
                           :note-pattern #"(?s)The prices to the right reflect daily\s+wages for NPCs.*?professional skills\.")]
    (resource #'employee-wages
      (assoc source :table/rows
        (d/q '[:find (distinct ?entry) .
               :in $ [?row ...] ?rate ?separator
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?rate ?text) [_ ?amount]]
               [(parse-long ?amount) ?floor]
               [(get ?row :employee/printed-wage) ?printed]
               (or-join [?row ?printed ?floor ?separator ?entry]
                 (and [(= ?printed "Special")]
                      [(assoc ?row :employee/usual-minimum-per-psychic-level-per-day ?floor) ?entry])
                 (and [(not= ?printed "Special")]
                      [(clojure.string/split ?printed ?separator) ?prices]
                      [(q [:find (distinct ?wage) .
                           :in ?amounts
                           :where
                           [(range (count ?amounts)) [?level ...]]
                           [(nth ?amounts ?level) ?raw]
                           [(parse-long ?raw) ?credits]
                           [(hash-map :employee/skill-level ?level :employee/credits-per-day ?credits) ?wage]]
                          ?prices) ?wages]
                      [(assoc ?row :employee/wages ?wages) ?entry]))]
             db (:table/rows source) #"less than (\d+)\s+credits per day per psychic skill level" #"/")))))

(defn service-costs
  {:db/ident :swn.table/service-costs
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :service}
  [db]
  (let [source (stat-table db :lookup ["Service" "Cost"] #"(?m)^(.+) ([\d,]+(?:/\w+)?)$"
                           [:service/name :service/credits])]
    (resource #'service-costs
      (assoc source :table/rows
        (d/q '[:find (distinct ?entry) .
               :in [?row ...] ?rate ?value
               :where
               [(get ?row :service/credits) ?price]
               [(get ?row :service/name) ?name]
               (or-join [?price ?rate ?value ?facts]
                 (and [(integer? ?price)] [(hash-map) ?facts])
                 (and [(string? ?price)]
                      [(re-matches ?rate ?price) [_ ?amount ?unit]]
                      [(?value ?amount) ?cost]
                      [(keyword "unit" ?unit) ?basis]
                      [(hash-map :service/credits ?cost :service/per ?basis) ?facts]))
               (or-join [?name ?extra]
                 (and [(= ?name "Rent a groundcar")] [(hash-map :service/vehicle :vehicle/groundcar) ?extra])
                 (and [(clojure.string/ends-with? ?name "per kilo")] [(hash-map :service/per-kilogram? true) ?extra])
                 (and [(not= ?name "Rent a groundcar")] [(not (clojure.string/ends-with? ?name "per kilo"))]
                      [(hash-map) ?extra]))
               [(merge ?row ?facts ?extra) ?entry]]
             (:table/rows source) #"([\d,]+)/(\w+)" cell-value)))))

(defn- vehicles-source [db]
  (stat-table db :reference ["Vehicle" "Cost" "Speed" "Armor" "HP" "Crew" "Tonnage" "TL"]
              #"(?m)^(.+) ([\d,]+) (\d+) (\S+) (\d+) (\d+) (\d+) (\d+)\h*$"
              [:vehicle/name :vehicle/cost :vehicle/speed :vehicle/armor :vehicle/hp :vehicle/crew :vehicle/tonnage :vehicle/tl]
              :reference [:row/vehicle "vehicle"]))

(defn vehicles
  {:db/ident :swn.table/vehicles
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [78 78] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :vehicle}
  [db]
  (resource #'vehicles (index-table (vehicles-source db) :row/vehicle)))

(defn vehicle-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [78 79] :query/kind :entities
   :resource/kind :collection :resource/entity :vehicle :resource/name "Types of Vehicles"}
  [db]
  (resource #'vehicle-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] [?section ...] ?cycles
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Types of Vehicles")]
           [(get ?section :section/paragraphs) [?paragraph ...]]
           [(clojure.string/split ?paragraph ?cycles) [?description ...]]
           [(get ?row :vehicle/name) ?name]
           [(clojure.string/starts-with? ?description ?name)]
           [(get ?row :row/vehicle) ?id]
           [(dissoc ?row :row/vehicle) ?stats]
           (or-join [?id ?facts]
             (and [(= ?id :vehicle/gravtank)]
                  [(hash-map :vehicle/minimum-heavy-tl 4 :vehicle/demolition-charge :weapon/demo-charge
                             :vehicle/demolition-requires-placement? true) ?facts])
             (and [(= ?id :vehicle/hovercycle)] [(hash-map :vehicle/boost-meters 10) ?facts])
             (and [(not (contains? #{:vehicle/hovercycle :vehicle/gravtank} ?id))] [(hash-map) ?facts]))
           [(merge ?stats ?facts) ?model]
           [(assoc ?model :db/ident ?id :vehicle/description ?description
                   :vehicle/combat-rule :swn.rule/vehicle-combat :section/page 79) ?entry]]
         (:table/rows (vehicles-source db)) (equipment-sections db)
         #" (?=Hovercycles are)")))

(defn- drones-source [db]
  (stat-table db :reference ["Drone Model" "Cost" "Fittings" "AC" "Enc" "HP" "Range" "TL"]
              #"(?m)^(.+) ([\d,]+) (\d+) (\d+) (\d+) (\d+) (\d+ k?m) (\d+)\h*$"
              [:drone/model :drone/cost :drone/fittings :drone/ac :drone/enc :drone/hp :drone/range :drone/tl]
              :reference [:row/drone "drone"]))

(defn drones
  {:db/ident :swn.table/drones
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [80 80] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :drone}
  [db]
  (resource #'drones (index-table (drones-source db) :row/drone)))

(defn- drone-fittings-source [db]
  (stat-table db :reference ["Drone Fittings" "Cost" "TL"]
              #"(?m)^(.+) ([\d,]+) (\d+)\h*$"
              [:drone-fitting/name :drone-fitting/cost :drone-fitting/tl]
              :reference [:row/drone-fitting "drone-fitting"]))

(defn drone-fittings
  {:db/ident :swn.table/drone-fittings
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [81 81] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :drone-fitting}
  [db]
  (resource #'drone-fittings (index-table (drone-fittings-source db) :row/drone-fitting)))

(defn- cyberware-source [db]
  (stat-table db :reference ["Cyberware" "Cost" "Strain" "TL"]
              #"(?m)^(.+?) ([\d,]+) (\S+) (\d+) (.+)\h*$"
              [:cyberware/name :cyberware/cost :cyberware/strain :cyberware/tl :cyberware/effect]
              :reference [:row/cyberware "cyberware"]))

(defn cyberware
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [83 83] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :cyberware}
  [db]
  (resource #'cyberware (assoc (index-table (cyberware-source db) :row/cyberware)
                              :db/ident :swn.table/cyberware)))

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
                          :vehicle/power-cell :equipment/power-cell-type-b :vehicle/hours-per-refuel 6
                          :vehicle/chase-skill :skill/pilot :vehicle/chase-penalty-opposing-speed? true
                          :vehicle/minimum-drivers 1 :vehicle/armor-subtracts-damage? true
                          :vehicle/half-hp-aircraft-must-land? true
                          :vehicle/subtract-moving-speeds? true :vehicle/heavy-ignores-armor? true
                          :vehicle/half-hp-speed-divisor 2 :vehicle/destruction-save :save/physical
                          :vehicle/destruction-damage :vehicle/hp :vehicle/saved-damage-divisor 2) ?rule]]
             (equipment-sections db)
             #"stationary and within (\d+) feet.*?against AC (\d+)")]
    (when-not rule (throw (ex-info "Missing Vehicle Statistics and Combat" {:page 78})))
    (resource #'vehicle-combat-rules (merge (rule-prose db 78 "Vehicle Statistics and Combat") rule))))

(defn vehicle-mounts
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [78 78] :query/kind :entities
   :resource/kind :collection :resource/entity :vehicle :resource/name "Vehicle Weaponry"}
  [db]
  (resource #'vehicle-mounts
    (assoc (rule-prose db 78 "Vehicle Weaponry")
           :db/ident :swn.rule/vehicle-weaponry :mount/heavy-slots 2 :mount/skill :skill/shoot
           :mount/nose-skill-with-approval :skill/pilot :mount/gunners-per-weapon 1
           :collection/items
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
           [(get ?row :row/vehicle) ?vehicle]
           [(hash-map :mount/vehicle ?vehicle :mount/slots ?slots
                      :mount/single-gunner-for-all? ?single) ?entry]]
         (:table/rows (vehicles-source db)) (equipment-sections db)))))

(defn drone-piloting-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [80 80] :query/kind :entities
   :resource/kind :rule :resource/entity :drone :resource/name "Piloting a Drone"}
  [db]
  (resource #'drone-piloting-rules
    (d/q '[:find ?rule .
           :in ?base ?crash ?speed ?spot
           :where
           [(get ?base :rule/description) ?text]
           [(re-find ?crash ?text) [_ ?risk ?sides]]
           [(re-find ?speed ?text) [_ ?movement ?flight]]
           [(re-find ?spot ?text) [_ ?observation ?engaged]]
           [(assoc ?base :db/ident :swn.rule/drone-piloting
                   :drone/control-link :cyberware/drone-control-link :drone/handheld-limit 1
                   :drone/command-action :action/main :drone/move-or-shoot? true
                   :drone/power-cell :equipment/power-cell-type-a :flight/hours-per-cell 1
                   :drone/uncommanded-link-stationary? true
                   :drone/handheld-crash-chances (parse-long ?risk) :drone/handheld-crash-out-of (parse-long ?sides)
                   :movement/meters (parse-long ?movement) :flight/kph (parse-long ?flight)
                   :drone/spot-attribute :attribute/wisdom :drone/spot-skill :skill/notice
                   :spot/observation-difficulty (parse-long ?observation)
                   :spot/weapons-difficulty (parse-long ?engaged)) ?rule]]
         (rule-prose db 80 "Piloting a Drone")
         #"(\d+)-in-(\d+) chance" #"(?s)fly at (\d+) meters.*?up to (\d+) kilometers"
         #"(?s)Notice skill check at difficulty (\d+).*?spotted at difficulty (\d+)")))

(defn drone-ranges
  "Each drone model with its printed description, converted range and built-in fittings."
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [80 80] :query/kind :entities
   :resource/kind :collection :resource/entity :drone :resource/name "Drone Types and Statistics"}
  [db]
  (resource #'drone-ranges :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] [?section ...] ?range ?labels
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Drone Types and Statistics")]
           [(get ?section :section/paragraphs) [?description ...]]
           [(get ?row :drone/model) ?model]
           [(get ?labels ?model ?model) ?prefix]
           [(clojure.string/starts-with? ?description ?prefix)]
           [(get ?row :drone/range) ?label]
           [(re-matches ?range ?label) [_ ?digits ?unit]]
           [(parse-long ?digits) ?n]
           [(get {"m" 1 "km" 1000} ?unit) ?factor]
           [(* ?n ?factor) ?meters]
           [(get ?row :row/drone) ?drone]
           [(dissoc ?row :row/drone) ?source]
           (or-join [?drone ?facts]
             (and [(= ?drone :drone/ghostwalker)]
                  [(hash-map :drone/integral-fitting :drone-fitting/sensor-transparency
                             :sensor/military-difficulty 11) ?facts])
             (and [(= ?drone :drone/sleeper)]
                  [(hash-map :drone/integral-fitting :drone-fitting/stationkeeping
                             :flight/power-minutes-per-hover-day 5) ?facts])
             (and [(= ?drone :drone/cuttlefish)] [(hash-map :drone/liquid-only? true) ?facts])
             (and [(= ?drone :drone/void-hawk)] [(hash-map :drone/space-capable? true) ?facts])
             (and [(= ?drone :drone/alecto)] [(hash-map :drone/autonomous-under-quantum-ecm? true) ?facts])
             (and [(contains? #{:drone/primitive-drone :drone/stalker :drone/pax} ?drone)] [(hash-map) ?facts]))
           [(merge ?source ?facts) ?model-stats]
           [(assoc ?model-stats :db/ident ?drone :range/meters ?meters :section/page 80
                   :drone/description ?description :drone/piloting :swn.rule/drone-piloting
                   :drone/combat-rule :swn.rule/drone-combat :drone/repair-rule :swn.rule/drone-repair) ?entry]]
         (:table/rows (drones-source db)) (equipment-sections db)
         #"(\d+) (km|m)" {"Primitive Drone" "Primitive drones" "Alecto" "The Alecto"})))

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
                          :drone/weapons-per-action 1 :drone/piloting :swn.rule/drone-piloting
                          :drone/attribute :attribute/intelligence :drone/pilot-attack-bonus? true
                          :drone/best-skill-from #{:skill/pilot :skill/program}) ?rule]]
             (equipment-sections db))]
    (when-not rule (throw (ex-info "Missing Drone Combat" {:page 80})))
    (resource #'drone-combat-rules (merge (rule-prose db 80 "Drone Combat") rule))))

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
                          :repair/parts :equipment/spare-parts :repair/hp-per-part 5 :repair/hours 1 :repair/skill :skill/fix
                          :repair/minimum-level 0 :drone/destruction-loses-fittings? true
                          :drone/removal-damages-structure? true) ?rule]]
             (equipment-sections db))]
    (when-not rule (throw (ex-info "Missing Drone Fittings and Repair" {:page 81})))
    (resource #'drone-repair-rules (merge (rule-prose db 81 "Drone Fittings and Repair") rule))))

(defn drone-fitting-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [81 81] :query/kind :entities
   :resource/kind :collection :resource/entity :drone-fitting :resource/name "Drone Fittings and Repair"}
  [db]
  (resource #'drone-fitting-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?catalog-row ...] [?section ...] ?pattern
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Drone Fittings and Repair")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join " " ?paragraphs) ?text]
           [(re-seq ?pattern ?text) [[_ ?name ?description]]]
           [(get ?catalog-row :row/drone-fitting) ?id]
           [(dissoc ?catalog-row :row/drone-fitting) ?row]
           [(get ?row :drone-fitting/name) ?name]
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
                  [(hash-map :drone/power-cell :equipment/power-cell-type-a :flight/extra-type-a-cells 1 :fitting/repeatable? true) ?facts])
             (and [(= ?name "Grav Muffles")]
                  [(hash-map :sound/inaudible-beyond-meters 5) ?facts])
             (and [(= ?name "Heavy Lift")]
                  [(hash-map :cargo/kilograms 20 :fitting/repeatable? true) ?facts])
             (and [(= ?name "Holoskin")]
                  [(hash-map :spot/weapons-difficulty 10 :spot/observation-difficulty 12) ?facts])
             (and [(= ?name "Medical Support")]
                  [(hash-map :medical/patch :equipment/lazarus-patch :medical/skill :skill/heal
                             :medical/better-of-pilot-or-minimum? true :medical/hostile-hit-roll? true
                             :medical/doses 12 :range/meters 10 :medical/minimum-heal 0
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
           [(assoc ?fitting :db/ident ?id :drone-fitting/description ?description :section/page 81) ?entry]]
         (:table/rows (drone-fittings-source db)) (equipment-sections db)
         #"([A-Z]\w+(?: [A-Z]\w+)*): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)*: | Drone Fittings Cost|\z)")))

(defn cyberware-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [82 82] :query/kind :entities
   :resource/kind :rule :resource/entity :cyberware :resource/name "Cyberware"}
  [db]
  (resource #'cyberware-rules
    (d/q '[:find ?rule .
           :in [?section ...] ?boundary
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Cyberware")]
           [(= (get ?section :section/page) 82)]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join "\n\n" ?paragraphs) ?body]
           [(clojure.string/split ?body ?boundary 2) [?text]]
           [(clojure.string/includes? ?text "unless the system is surgically removed")]
           [(clojure.string/includes? ?text "above their Constitution score")]
           [(hash-map :db/ident :swn.rule/cyberware :section/page 82 :rule/name ?title
                      :rule/description ?text :strain/rule :swn.rule/system-strain
                      :strain/until-surgical-removal? true :strain/activation-blocked-above-maximum? true) ?rule]]
         (equipment-sections db) #"\n\nAdrenal Suppression Pump:")))

(defn- cyberware-profiles [db]
  (d/q '[:find (distinct ?entry) .
         :in [?catalog-row ...] ?sections ?catalog ?pattern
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
         [(str ?heading ": ") ?label]
         [(seq ?ordered) [[?page-number ?page-text]]]
         [(clojure.string/includes? ?page-text ?label)]
         ;; Two prose headings differ in number from the catalog on page 83.
         [(get {"Holoskin Emitter" "Holoskin Emitters"
                "Immunofiltration Systems" "Immunofiltration System"} ?heading ?heading) ?name]
         [(get ?catalog-row :row/cyberware) ?id]
         [(dissoc ?catalog-row :row/cyberware) ?row]
         [(get ?row :cyberware/name) ?name]
         (or-join [?name ?settings]
           (and [(= ?name "Twitchlock Actuators")]
                [(hash-map :implant/toggle-action :action/main) ?settings])
           (and [(= ?name "Adrenal Suppression Pump")]
                [(hash-map :implant/toggle-rounds 5 :implant/daily-minutes 60) ?settings])
           (and [(not= ?name "Twitchlock Actuators")] [(not= ?name "Adrenal Suppression Pump")]
                [(identity {}) ?settings]))
         (or-join [?heading ?name ?alias]
           (and [(= ?heading ?name)] [(identity {}) ?alias])
           (and [(not= ?heading ?name)] [(hash-map :cyberware/heading ?heading) ?alias]))
         [(merge ?row ?settings ?alias) ?implant]
         [(assoc ?implant :db/ident ?id :cyberware/rule :swn.rule/cyberware
                 :section/page ?page-number :cyberware/description ?description) ?entry]]
       (:table/rows (cyberware-source db)) (equipment-sections db)
       #"^Cyberware Cost .*?hyper-precise accuracy "
       #"([A-Z]\w+(?: [A-Z]\w+)*): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)*: |\z)"))

(defn cyberware-abilities
  "Upgrades require the stated technology and a separate choice. Their multipliers
   apply to the catalog price of the implant, not to each of its ordinary grants."
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [82 85] :query/kind :entities
   :resource/kind :collection :resource/entity :ability :resource/name "Cyberware"}
  [db]
  (resource #'cyberware-abilities :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?profile ...] ?upgrade ?multipliers
           :where
           [(get ?profile :db/ident) ?id]
           [(get ?profile :cyberware/name) ?name]
           [(get ?profile :cyberware/description) ?text]
           (or-join [?name ?text ?upgrade ?multipliers ?grants]
             (and [(= ?name "Adrenal Suppression Pump")]
                  [(clojure.string/split ?text (re-pattern " (?=The user takes)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/initiative :ability/description ?part0
                                     :initiative/bonus 2 :implant/requires-active? true)
                           (hash-map :ability/type :ability/social-penalty :ability/description ?part1
                                     :social/check-modifier -2 :implant/requires-active? true)) ?grants])
             (and [(= ?name "Bioadaptation Augments")]
                  [(clojure.string/split ?text (re-pattern " (?=They can also)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/environment :ability/description ?part0
                                     :survival/thin-atmosphere? true
                                     :survival/extreme-temperatures? true)
                           (hash-map :ability/type :ability/diet :ability/description ?part1
                                     :survival/native-food-compatible? true)) ?grants])
             (and [(= ?name "Body Arsenal Array")]
                  [(clojure.string/split ?text (re-pattern " (?=and at least one|Retracted body)")) [?part0 ?part1 ?part2]]
                  [(vector (hash-map :ability/type :ability/melee :ability/description ?part0
                                     :action/skills #{:skill/punch :skill/stab}
                                     :weapon/advanced-medium? true)
                           (hash-map :ability/type :ability/projector :ability/description ?part1
                                     :weapon/integral-projector :weapon/laser-rifle
                                     :power/cell :cell/type-a)
                           (hash-map :ability/type :ability/concealment :ability/description ?part2
                                     :conceal/medical-exam-required? true
                                     :conceal/when-retracted? true)) ?grants])
             (and [(= ?name "Body Sculpting")]
                  [(clojure.string/split ?text (re-pattern " (?=A TL[0-9]+ version)")) [?part0 ?part1]]
                  [(re-find ?upgrade ?part1) [_ ?level ?word]]
                  [(parse-long ?level) ?tl]
                  [(get ?multipliers ?word) ?factor]
                  [(vector (hash-map :ability/type :ability/appearance :ability/description ?part0
                                     :implant/treatment-days 7 :disguise/biometrics? true)
                           (hash-map :ability/type :ability/heritable :ability/description ?part1
                                     :ability/optional? true :ability/minimum-tl ?tl
                                     :ability/cost-multiplier ?factor
                                     :implant/heritable-reversible? false
                                     :strain/rule :swn.rule/system-strain
                                     :strain/further-major-alterations-permanent? true)) ?grants])
             (and [(= ?name "Dermal Armor")]
                  [(clojure.string/split ?text (re-pattern " (?=and is immune|A TL[0-9]+ version)"))
                   [?part0 ?part1 ?part2]]
                  [(re-find (re-pattern "AC ([0-9]+)") ?part0) [_ ?digits]]
                  [(parse-long ?digits) ?ac]
                  [(re-find ?upgrade ?part2) [_ ?level ?word]]
                  [(parse-long ?level) ?tl]
                  [(get ?multipliers ?word) ?factor]
                  [(vector (hash-map :ability/type :ability/armor :ability/description ?part0
                                     :armor/base-ac ?ac)
                           (hash-map :ability/type :ability/shock-immunity :ability/description ?part1
                                     :melee/shock-immunity? true :shock/immune-to :weapon/primitive-melee)
                           (hash-map :ability/type :ability/primitive-immunity :ability/description ?part2
                                     :ability/optional? true :ability/minimum-tl ?tl
                                     :ability/cost-multiplier ?factor
                                     :armor/primitive-immunity? true)) ?grants])
             (and [(= ?name "Drone Control Link")]
                  [(clojure.string/split ?text (re-pattern " (?=Aside from this|and a drone is|A link can maintain)")) [?part0 ?part1 ?part2 ?part3]]
                  [(vector (hash-map :ability/type :ability/command :ability/description ?part0
                                     :ability/action :action/move
                                     :drone/commands-per-drone-per-round 1)
                           (hash-map :ability/type :ability/sensors :ability/description ?part1
                                     :ability/action :action/instant :drone/sensor-access? true)
                           (hash-map :ability/type :ability/control :ability/description ?part2
                                     :drone/maintains-control? true)
                           (hash-map :ability/type :ability/links :ability/description ?part3
                                     :drone/base-links 1 :drone/additional-links-skill :skill/program)) ?grants])
             (and [(= ?name "Eelskin Capacitor Mesh")]
                  [(clojure.string/split ?text (re-pattern " (?=In its intended)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/shock :ability/description ?part0
                                     :ability/action :action/instant :punch/nonlethal-bonus "2d4"
                                     :punch/requires-hit? true
                                     :strain/rule :swn.rule/system-strain :strain/per-use 1)
                           (hash-map :ability/type :ability/override :ability/description ?part1
                                     :action/skills #{:skill/sneak :skill/fix}
                                     :strain/rule :swn.rule/system-strain :strain/per-use 1
                                     :override/requires-success? true)) ?grants])
             (and [(= ?name "Gecko Anchors")]
                  [(vector (hash-map :ability/type :ability/climbing
                                     :movement/sheer-surfaces? true
                                     :movement/normal-encumbrance-only? true)) ?grants])
             (and [(= ?name "Ghost Talker Transceiver")]
                  [(clojure.string/split ?text (re-pattern " (?=If the unit is)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/compad :ability/description ?part0
                                     :implant/built-in-equipment :equipment/compad)
                           (hash-map :ability/type :ability/off-grid :ability/description ?part1
                                     :transmit/meters 20000 :receive/meters 100000)) ?grants])
             (and [(= ?name "Holdout Cavity")]
                  [(vector (hash-map :ability/type :ability/concealment
                                     :conceal/automatic-below-tl 4)) ?grants])
             (and [(= ?name "Holoskin Emitters")]
                  [(vector (hash-map :ability/type :ability/disguise
                                     :ability/action :action/main :disguise/size-must-match? true
                                     :disguise/study-minutes 5)) ?grants])
             (and [(= ?name "Identity Submersion Trigger")]
                  [(clojure.string/split ?text (re-pattern " (?=When active)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/concealment :ability/description ?part0
                                     :detect/medical-tl 5 :detect/surgical-tl 4)
                           (hash-map :ability/type :ability/persona :ability/description ?part1
                                     :implant/requires-active? true :persona/preset-trigger? true)) ?grants])
             (and [(= ?name "Immunofiltration System")]
                  [(clojure.string/split ?text (re-pattern " (?=Most of these systems)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/resistance :ability/description ?part0
                                     :strain/rule :swn.rule/system-strain :strain/to-resist 1 :resist/automatic? true
                                     :implant/condition-rules #{:swn.rule/disease :swn.rule/poison}
                                     :resist/exceptional-threat? false)
                           (hash-map :ability/type :ability/extra-save :ability/description ?part1
                                     :implant/condition-rules #{:swn.rule/disease :swn.rule/poison}
                                     :resist/exceptional-threat? true
                                     :resist/exceptional-threat-extra-save? true
                                     :resist/save-if-none? true)) ?grants])
             (and [(= ?name "Induced Coma Trigger")]
                  [(vector (hash-map :ability/type :ability/coma
                                     :coma/maximum-weeks 2 :coma/equal-recovery-time? true
                                     :coma/halts-healing? true
                                     :implant/condition-rules #{:swn.rule/disease :swn.rule/poison})) ?grants])
             (and [(= ?name "Neurointruder Alert")]
                  [(clojure.string/split ?text (re-pattern " (?=Even if such)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/resistance :ability/description ?part0
                                     :save/against :skill/telepathy :save/bonus 3)
                           (hash-map :ability/type :ability/warning :ability/description ?part1
                                     :alert/on-failed-save? true :save/against :skill/telepathy)) ?grants])
             (and [(= ?name "Panspectral Optics")]
                  [(clojure.string/split ?text (re-pattern " (?=Dangerous radiation|Nearby radio)")) [?part0 ?part1 ?part2]]
                  [(vector (hash-map :ability/type :ability/vision :ability/description ?part0
                                     :vision/modes #{:vision/low-light :vision/thermal})
                           (hash-map :ability/type :ability/radiation :ability/description ?part1
                                     :vision/radiation? true :vision/invisible-lasers? true)
                           (hash-map :ability/type :ability/radio :ability/description ?part2
                                     :vision/radio-alert? true)) ?grants])
             (and [(= ?name "Pressure Sheathing")]
                  [(clojure.string/split ?text (re-pattern " (?=A pressure sheath can be)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/vacc-suit :ability/description ?part0
                                     :protection/equipment :equipment/vacc-suit
                                     :protection/minutes 30 :implant/recharge-hours 48)
                           (hash-map :ability/type :ability/concealment :ability/description ?part1
                                     :conceal/medical-exam-required? true)) ?grants])
             (and [(= ?name "Prosthetic Limb")]
                  [(vector (hash-map :ability/type :ability/prosthesis
                                     :implant/replaces-limb? true)) ?grants])
             (and [(= ?name "Revenant Wiring")]
                  [(clojure.string/split ?text (re-pattern " (?=The stress produced)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/combat :ability/description ?part0
                                     :revenant/maximum-targets 6 :revenant/duration-rounds "3d4"
                                     :revenant/damage-limit 25
                                     :revenant/on-death-or-unconsciousness? true)
                           (hash-map :ability/type :ability/revival-penalty :ability/description ?part1
                                     :revival/chance-divisor 2)) ?grants])
             (and [(= ?name "Slowtime Window")]
                  [(vector (hash-map :ability/type :ability/surprise-immunity
                                     :initiative/surprise-immunity? true
                                     :initiative/requires-activation? true
                                     :strain/rule :swn.rule/system-strain :strain/per-activation 1)) ?grants])
             (and [(= ?name "Stabilization Overrides")]
                  [(clojure.string/split ?text (re-pattern " (?=Stabilization overrides tend)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/stabilization :ability/description ?part0
                                     :stabilize/automatic-at-hp 0
                                     :stabilize/equipment :equipment/lazarus-patch :injury/rule :swn.rule/injury
                                     :stabilize/requires-patch-eligibility? true)
                           (hash-map :ability/type :ability/constitution-penalty :ability/description ?part1
                                     :attribute/target :attribute/constitution
                                     :attribute/modifier-change -1)) ?grants])
             (and [(= ?name "Tagger Nanites")]
                  [(clojure.string/split ?text (re-pattern " (?=The dust can be pinged)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/trail :ability/description ?part0
                                     :tag/duration-hours 48 :tag/requires-touch? true
                                     :strain/rule :swn.rule/system-strain :strain/per-tag 1)
                           (hash-map :ability/type :ability/ping :ability/description ?part1
                                     :transmit/meters 5000)) ?grants])
             (and [(= ?name "Toxin Injector")]
                  [(vector (hash-map :ability/type :ability/poison
                                     :toxin/save :save/physical :save/modifier -2
                                     :strain/rule :swn.rule/system-strain :strain/per-attack 2
                                     :toxin/automatic-on-unsuspecting-contact? true
                                     :toxin/otherwise-requires-unarmored? true
                                     :check/skill :skill/punch :toxin/outcome-picks 1
                                     :toxin/outcomes #{{:toxin/lethal-rounds "1d6"} {:toxin/incapacitated-hours "1d6"}})) ?grants])
             (and [(= ?name "Twitchlock Actuators")]
                  [(clojure.string/split ?text (re-pattern " (?=While the twitchlock)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/reroll :ability/description ?part0
                                     :reroll/maximum 1
                                     :strain/rule :swn.rule/system-strain :strain/per-reroll 2
                                     :implant/requires-active? true
                                     :reroll/requires-manual-dexterity-or-aim? true
                                     :reroll/rolls #{:roll/attack :roll/skill-check})
                           (hash-map :ability/type :ability/dexterity-penalty :ability/description ?part1
                                     :attribute/target :attribute/dexterity
                                     :attribute/modifier-change -1 :implant/requires-active? true)) ?grants]))
           [(count ?grants) ?n]
           [(range ?n) [?i ...]]
           [(inc ?i) ?order]
           [(nth ?grants ?i) ?grant]
           [(get ?grant :ability/type) ?type]
           [(name ?id) ?owner]
           [(name ?type) ?kind]
           [(str "cyberware-" ?owner "-" ?kind) ?slug]
           [(keyword "ability" ?slug) ?ident]
           [(assoc ?grant :db/ident ?ident :ability/cyberware ?id :ability/order ?order) ?entry]]
         (cyberware-profiles db)
         #"A TL(\d+) version of this (?:treatment|implant) that costs (\w+) times as much"
         {"five" 5 "ten" 10})))

(defn cyberware-effects
  {:db/ident :swn.catalog/cyberware
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [82 85] :query/kind :entities
   :resource/kind :collection :resource/entity :cyberware :resource/name "Cyberware"}
  [db]
  (resource #'cyberware-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?profile ...] ?abilities
           :where
           [(get ?profile :db/ident) ?id]
           [(q [:find ?owner (distinct ?ref)
                :in [?ability ...]
                :where
                [(get ?ability :ability/cyberware) ?owner]
                [(get ?ability :db/ident) ?ref]]
               ?abilities) ?pairs]
           [(into {} ?pairs) ?index]
           [(get ?index ?id #{}) ?links]
           [(assoc ?profile :cyberware/abilities ?links
                            :strain/rule :swn.rule/system-strain) ?entry]]
         (cyberware-profiles db) (:collection/items (cyberware-abilities db)))))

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
                          :grenade/radius-meters ?meters :grenade/scatter-random-direction? true
                          :grenade/explodes-on-miss? true :grenade/damage-reduction-per-point 1
                          :grenade/save :save/evasion :grenade/saved-damage-divisor 2
                          :grenade/reduce-damage-per-ac-above ?limit :grenade/skills #{:skill/exert :skill/shoot}) ?rule]]
             (equipment-sections db)
             #"attack AC (\d+).*?lands (\dd\d+) meters.*?for (\dd\d+) damage.*?within (\d+) meters.*?Evasion save for half damage.*?AC above (\d+)")]
    (when-not rule (throw (ex-info "Missing Projectile Weaponry" {:page 66})))
    (resource #'grenade-rules rule)))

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
                          :damage/dice ?dice
                          :range/normal-meters ?normal :range/maximum-meters ?maximum) ?rule]]
             (equipment-sections db)
             #"Slug rounds do (\dd\d+) damage and have ranges of (\d+)/(\d+) meters")]
    (when-not rule (throw (ex-info "Missing Projectile Weaponry" {:page 66})))
    (resource #'shotgun-slug-rules rule)))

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
                          :execution/rule :swn.rule/execution-attack :execution/mortal-wound-kills? true
                          :execution/allow-stabilization? false) ?rule]]
             (equipment-sections db))]
    (when-not rule (throw (ex-info "Missing Projectile Weaponry" {:page 66})))
    (resource #'sniper-rifle-rules rule)))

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
                          :energy/recharge-cell :equipment/power-cell-type-a :weapon/heavy-excluded? true :attack/modifier ?modifier) ?rule]]
             (equipment-sections db)
             #"non-Heavy energy weapons.*?\+(\d+) bonus to hit")]
    (when-not rule (throw (ex-info "Missing Energy Weaponry" {:page 66})))
    (resource #'energy-weapon-rules (merge (rule-prose db 66 "Energy Weaponry") rule))))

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
                          :shock/add-damage-bonuses? true :shock/add-attribute-modifier? true :shock/minimum-hit-damage? true) ?rule]]
             (equipment-sections db))]
    (when-not rule (throw (ex-info "Missing Shock" {:page 68})))
    (resource #'shock-rules (merge (rule-prose db 68 "Shock") rule))))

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
                          :fist-weapon/options #{:weapon/small-primitive-weapon :weapon/small-advanced-weapon}
                          :fist-weapon/skill :skill/punch :fist-weapon/add-skill-to-shock? false
                          :fist-weapon/incompatible-focus :focus/unarmed-combatant) ?rule]]
             (equipment-sections db))]
    (when-not rule (throw (ex-info "Missing Other Melee Weapons" {:page 68})))
    (resource #'other-melee-rules rule)))

(defn- equipment-mod-profiles [db]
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
         (or-join [?name ?price ?mod]
           (and [(= ?name "Customized")]
                [(assoc ?price :mod/excludes-shields? true) ?mod])
           (and [(not= ?name "Customized")] [(identity ?price) ?mod]))
         [(assoc ?mod :mod/name ?name :db/ident ?id :mod/description ?text
                 :mod/minimum-fix ?fix :mod/components ?parts
                 :mod/limits :swn.rule/equipment-mod-limits
                 :mod/installation :swn.rule/installing-mods :mod/maintenance :swn.rule/equipment-mod-maintenance) ?entry]]
       (equipment-sections db)
       #"([A-Z]\w+(?: [A-Z]\w+)*) \(Fix-(\d+)\): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)* \(Fix-|\z)"
       #"Costs ([\d,]+) credits" #"Costs (\w+) times" #"and (\w+) units? of pretech salvage" cell-value))

(defn equipment-mod-abilities
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [91 91] :query/kind :entities
   :resource/kind :collection :resource/entity :ability :resource/name "Sample Mods"}
  [db]
  (resource #'equipment-mod-abilities :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?profile ...]
           :where
           [(get ?profile :db/ident) ?id]
           [(get ?profile :mod/name) ?name]
           [(get ?profile :mod/description) ?text]
           (or-join [?name ?text ?grants]
             (and [(= ?name "Autotargeting")]
                  [(vector (hash-map :ability/type :ability/accuracy
                                     :mod/target :item/weapon :attack/modifier 1)) ?grants])
             (and [(= ?name "Boosted")]
                  [(vector (hash-map :ability/type :ability/damage
                                     :mod/target :item/weapon :damage/bonus 2)) ?grants])
             (and [(= ?name "Bubbleseal")]
                  [(vector (hash-map :ability/type :ability/vacc-suit
                                     :mod/target :item/armor :protection/minutes 60
                                     :protection/equipment :equipment/vacc-suit
                                     :protection/automatic-low-pressure? true :protection/manual? true)) ?grants])
             (and [(= ?name "Concealed")]
                  [(vector (hash-map :ability/type :ability/concealment
                                     :mod/target :item/device :conceal/defeats-tl 4
                                     :conceal/defeats-physical-inspection? false)) ?grants])
             (and [(= ?name "Customized")]
                  [(clojure.string/split ?text (re-pattern " (?=or a [+]1 Armor)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/accuracy :ability/description ?part0
                                     :mod/target :item/weapon :mod/designated-user? true
                                     :attack/modifier 1)
                           (hash-map :ability/type :ability/armor :ability/description ?part1
                                     :mod/target :item/armor :mod/designated-user? true
                                     :armor/ac-bonus 1)) ?grants])
             (and [(= ?name "Extended Magazine")]
                  [(vector (hash-map :ability/type :ability/capacity
                                     :mod/target :item/firearm :magazine/multiplier 2)) ?grants])
             (and [(= ?name "Flexible")]
                  [(clojure.string/split ?text (re-pattern " (?=and increased)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/wearer :ability/description ?part0
                                     :mod/target :item/armor :mod/designated-user? true
                                     :encumbrance/change -1)
                           (hash-map :ability/type :ability/others :ability/description ?part1
                                     :mod/target :item/armor :mod/designated-user? false
                                     :encumbrance/change 1)) ?grants])
             (and [(= ?name "High Efficiency")]
                  [(vector (hash-map :ability/type :ability/duration
                                     :mod/target :item/device :duration/increase-percent 50
                                     :mod/requires-duration? true)) ?grants])
             (and [(= ?name "Infinite Magazine")]
                  [(vector (hash-map :ability/type :ability/ammunition
                                     :mod/target :item/firearm :magazine/self-replenishing? true)) ?grants])
             (and [(= ?name "Infinite Power")]
                  [(vector (hash-map :ability/type :ability/power
                                     :mod/target :item/device :power/unlimited-cell :cell/type-a)) ?grants])
             (and [(= ?name "Phasing")]
                  [(vector (hash-map :ability/type :ability/accuracy
                                     :mod/target :item/weapon :attack/modifier 1)) ?grants])
             (and [(= ?name "Polymorphic Blending")]
                  [(vector (hash-map :ability/type :ability/disguise
                                     :mod/target :item/armor :armor/disguisable? true
                                     :armor/retains-encumbrance? true)) ?grants]))
           [(count ?grants) ?n]
           [(range ?n) [?i ...]]
           [(inc ?i) ?order]
           [(nth ?grants ?i) ?grant]
           [(get ?grant :ability/type) ?type]
           [(name ?id) ?owner]
           [(name ?type) ?kind]
           [(str "equipment-mod-" ?owner "-" ?kind) ?slug]
           [(keyword "ability" ?slug) ?ident]
           [(assoc ?grant :db/ident ?ident :ability/equipment-mod ?id :ability/order ?order) ?entry]]
         (equipment-mod-profiles db))))

(defn equipment-mods
  {:db/ident :swn.catalog/equipment-mods
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [91 91] :query/kind :entities
   :resource/kind :collection :resource/entity :equipment-mod :resource/name "Sample Mods"}
  [db]
  (resource #'equipment-mods :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?profile ...] ?abilities
           :where
           [(get ?profile :db/ident) ?id]
           [(q [:find ?owner (distinct ?ref)
                :in [?ability ...]
                :where
                [(get ?ability :ability/equipment-mod) ?owner]
                [(get ?ability :db/ident) ?ref]]
               ?abilities) ?pairs]
           [(into {} ?pairs) ?index]
           [(get ?index ?id #{}) ?links]
           [(assoc ?profile :mod/abilities ?links) ?entry]]
         (equipment-mod-profiles db) (:collection/items (equipment-mod-abilities db)))))

(defn stim-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [73 73] :query/kind :entities
   :resource/kind :rule :resource/entity :pharmaceutical :resource/name "Pharmaceuticals"}
  [db]
  (resource #'stim-rules
    (assoc (rule-prose db 73 "Pharmaceuticals")
           :db/ident :swn.rule/stims :stim/skill :skill/heal :strain/rule :swn.rule/system-strain
           :stim/no-benefit-over-strain-limit? true :stim/medical-ports-allowed? true)))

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
           [(get ?row :row/equipment) ?id]
           [(dissoc ?row :row/equipment) ?stats]
           [(get ?section :section/page) ?page]
           (or-join [?level ?requirements]
             (and [(= ?level "None")] [(hash-map :stim/requires-heal? false) ?requirements])
             (and [(not= ?level "None")] [(parse-long ?level) ?n]
                  [(hash-map :stim/requires-heal? true :stim/minimum-heal ?n) ?requirements]))
           (or-join [?name ?facts]
             (and [(= ?name "Bezoar")]
                  [(hash-map :treatment/dice "1d6" :treatment/failure 1 :treatment/cure-hours 24
                             :treatment/exclusions #{:disease/cancer :disease/bioweapon :disease/congenital}
                             :strain/rule :swn.rule/system-strain :strain/per-use 1) ?facts])
             (and [(= ?name "Brainwave")]
                  [(hash-map :stim/effort-rule :swn.rule/effort :stim/psychic-only? true
                             :effort/maximum-bonus 2 :duration/minutes 60
                             :strain/rule :swn.rule/system-strain :strain/at-end 4
                             :stim/maximum-active-doses 1 :stim/unconscious-at-max-strain-minutes 60) ?facts])
             (and [(= ?name "Hush")]
                  [(hash-map :duration/base-minutes 60 :duration/minutes-per-heal 180
                             :stim/willing-or-immobilized? true :stim/memory-retained? false
                             :stim/prevents-combat? true :stim/prevents-communication? true) ?facts])
             (and [(= ?name "Lift")]
                  [(hash-map :healing/dice "1d8" :healing/add-skill :skill/heal :healing/rest-minutes 5
                             :injury/rule :swn.rule/injury :healing/mortal-requires-stabilization? true
                             :strain/rule :swn.rule/system-strain :strain/per-use 1 :stim/minimum-heal-increase-per-prior-dose-today 1) ?facts])
             (and [(= ?name "Pretech Cosmetic")]
                  [(hash-map :healing/dice "1d6"
                             :strain/rule :swn.rule/system-strain :strain/per-use 1) ?facts])
             (and [(= ?name "Psych")]
                  [(hash-map :morale/score 12 :check/bonus 1 :duration/minutes 15
                             :strain/rule :swn.rule/system-strain :strain/per-use 1
                             :stim/morale-rule :swn.rule/morale :stim/ignores-cover? true
                             :stim/cannot-decline-after-difficulty? true :stim/addictive? true) ?facts])
             (and [(= ?name "Reverie")]
                  [(hash-map :duration/minutes 10
                             :strain/rule :swn.rule/system-strain :strain/per-use 2 :stim/point-blank-difficulty 7
                             :stim/even-rounds-only? true :stim/damage-taken-multiplier 2
                             :stim/attack-rule :swn.rule/attack :stim/shoot-skill :skill/shoot
                             :stim/shoot-attribute :attribute/dexterity :stim/shoot-check-ignores-ac? true
                             :stim/melee-auto-hit? true :stim/normal-difficulty 9 :stim/long-difficulty 11) ?facts])
             (and [(= ?name "Squeal")]
                  [(hash-map :duration/minutes 5 :stim/unwilling-save :save/physical
                             :stim/willing-or-immobilized? true :stim/save-exempts-topics 1
                             :stim/factual-answers-only? true :stim/immunity-days 7 :stim/unconscious-hours "1d6") ?facts])
             (and [(= ?name "Tsunami")]
                  [(hash-map :stim/morale-rule :swn.rule/morale :morale/score 12 :hp/temporary 10
                             :stim/lose-granted-hp-on-expiry? true :stim/expiry-can-mortally-wound? true :duration/minutes 10
                             :attack/modifier 2
                             :strain/rule :swn.rule/system-strain :strain/per-use 2) ?facts]))
           [(merge ?stats ?requirements ?facts) ?stim]
           [(assoc ?stim :db/ident ?id :stim/rule :swn.rule/stims :section/page ?page :stim/description ?text) ?entry]]
         (equipment-sections db) (general-equipment-source db)
         #"([A-Z]\w+(?: [A-Z]\w+)*) \((?:Heal-)?(\d+|None)\): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)* \((?:Heal-|None)|\z)")))

(defn installing-mods-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [90 90] :query/kind :entities
   :resource/kind :rule :resource/entity :equipment-mod :resource/name "Installing Mods"}
  [db]
  (resource #'installing-mods-rules
    (d/q '[:find ?rule .
           :in [?section ...] ?shop ?number
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Installing Mods")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join "\n\n" ?paragraphs) ?text]
           [(re-find ?shop ?text) [_ ?tl ?daily ?purchase]]
           [(?number ?daily) ?rent]
           [(?number ?purchase) ?cost]
           [(parse-long ?tl) ?level]
           [(clojure.string/includes? ?text "one week per minimum skill level")]
           [(clojure.string/includes? ?text "assistant with at least Fix-0")]
           [(hash-map :db/ident :swn.rule/installing-mods :rule/name ?title
                      :section/page 90 :rule/description ?text
                      :mod/workshop-fitting :ship-fitting/workshop :mod/workshop-tl ?level
                      :mod/workshop-daily-credits ?rent :mod/workshop-purchase-credits ?cost
                      :mod/skill :skill/fix :mod/weeks-per-minimum-level 1
                      :mod/full-time-divisor 2 :mod/assistant-divisor 2 :mod/assistant-minimum-fix 0
                      :mod/item-specific? true :mod/salvage-interchangeable? true) ?rule]]
         (equipment-sections db)
         #"TL(\d+) workshop.*?rented for ([\d,]+) credits.*?for ([\d,]+) credits" cell-value)))

(defn equipment-mod-maintenance-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [90 90] :query/kind :entities
   :resource/kind :rule :resource/entity :equipment-mod :resource/name "Mods and Maintenance"}
  [db]
  (resource #'equipment-mod-maintenance-rules
    (d/q '[:find ?rule .
           :in [?section ...] ?failure
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Mods and Maintenance")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join "\n\n" ?paragraphs) ?text]
           [(clojure.string/includes? ?text "Intelligence and Constitution modifiers plus three times their Fix skill level")]
           [(clojure.string/includes? ?text "sixteen-hour workdays")]
           [(re-find ?failure ?text) [_ ?hours]]
           [(parse-long ?hours) ?delay]
           [(hash-map :db/ident :swn.rule/equipment-mod-maintenance :rule/name ?title
                      :section/page 90 :rule/description ?text
                      :maintenance/skill :skill/fix :maintenance/toolbox :equipment/toolkit-postech
                      :maintenance/attributes #{:attribute/intelligence :attribute/constitution}
                      :maintenance/skill-multiplier 3 :maintenance/dedicated-hours-per-day 16
                      :maintenance/dedicated-multiplier 2 :maintenance/mod-fails-hours ?delay
                      :maintenance/device-fails-weeks 1 :maintenance/clear-backlog-hours 1) ?rule]]
         (equipment-sections db)
         #"without maintenance for (\d+) hours")))

(defn building-conventional-gear-rules
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [90 91] :query/kind :entities
   :resource/kind :rule :resource/entity :equipment :resource/name "Building Conventional Gear"}
  [db]
  (resource #'building-conventional-gear-rules
    (d/q '[:find ?rule .
           :in [?start ...] [?end ...]
           :where
           [(get ?start :section/title) ?title]
           [(= ?title "Building Conventional Gear")]
           [(= (get ?end :section/page) 91)]
           [(= (get ?end :section/title) "Modding and Building Equipment")]
           [(get ?start :section/paragraphs) ?first]
           [(get ?end :section/paragraphs) ?last]
           [(clojure.string/join "\n\n" ?first) ?before]
           [(clojure.string/join "\n\n" ?last) ?after]
           [(str ?before " " ?after) ?text]
           [(clojure.string/includes? ?text "one month for a vehicle and one week")]
           [(clojure.string/includes? ?text "one-quarter as much")]
           [(clojure.string/includes? ?text "first mod installed in the device requires no maintenance")]
           [(hash-map :building/quality :quality/jury-rigged :building/cost-divisor 4
                      :building/time-divisor 2 :building/scrap-cost 0 :building/scrap-time-multiplier 2
                      :building/moddable? false :building/counts-as-mod? true
                      :mod/minimum-fix 0 :mod/maintenance :swn.rule/equipment-mod-maintenance) ?jury]
           [(hash-map :building/quality :quality/normal :building/cost-multiplier 2
                      :building/time-multiplier 1 :building/scrap-gm-approval? true) ?normal]
           [(hash-map :building/quality :quality/mastercrafted :building/cost-multiplier 10
                      :building/time-multiplier 2 :building/first-mod-maintenance-free? true) ?master]
           [(vector ?jury ?normal ?master) ?qualities]
           [(hash-map :db/ident :swn.rule/building-conventional-gear :rule/name ?title
                      :section/page 90 :rule/description ?text :building/qualities ?qualities
                      :building/consumables-normal-only? true :building/workshop-refit-cost-divisor 2
                      :building/vehicle-months 1 :building/portable-weeks 1 :building/assistant-time-divisor 2
                      :building/assistant-minimum-fix 0 :mod/skill :skill/fix
                      :mod/workshop-fitting :ship-fitting/workshop :building/usual-workshop-tl 4) ?rule]]
         (equipment-sections db)
         (equipment-sections db))))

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
           [(first ?paragraphs) ?description]
           [(re-find ?pattern ?body) [_ ?cap ?bonus]]
           [(parse-long ?cap) ?max]
           [(parse-long ?bonus) ?skill]
           [(hash-map :db/ident :swn.rule/equipment-mod-limits :section/page 91
                      :rule/name ?title :rule/description ?description :mod/maximum-ac-bonus ?max
                      :mod/maximum-attack-bonus ?max :mod/maximum-damage-bonus ?max
                      :mod/maximum-check-bonus ?skill :mod/installations-per-item 1) ?rule]]
         (equipment-sections db)
         #"stack beyond a \+(\d+) bonus to AC, hit rolls or damage rolls.*?more than \+(\d+).*?installed once")))

;; Page 88 continues Artifact Weaponry under the running head "Artifacts".
(def ^:private artifact-query
  '[:find (distinct ?item) .
    :in [?section ...] ?from ?to ?entry
    :where
    [(get ?section :section/page) ?page]
    [(<= ?from ?page ?to)]
    [(get ?section :section/paragraphs) [?text ...]]
    [(re-matches ?entry ?text) [_ ?name ?description]]
    [(com.shc.stars-without-numbers.chapters.shared/label-ident "artifact" ?name) ?id]
    [(hash-map :db/ident ?id :artifact/name ?name :artifact/description ?description
               :section/page ?page) ?item]])

(def ^:private artifact-entry #"(?s)([^:]+): (.+)")

(defn artifact-armor
  {:db/ident :swn.catalog/artifact-armor
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [86 86] :query/kind :entities
   :resource/kind :collection :resource/entity :artifact :resource/name "Artifact Armor"}
  [db]
  (resource #'artifact-armor :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?item ...] ?ac
           :where
           [(get ?item :db/ident) ?id]
           [(get ?item :artifact/description) ?text]
           (or-join [?text ?ac ?armor]
             (and [(re-find ?ac ?text) [_ ?score]]
                  [(parse-long ?score) ?n]
                  [(hash-map :armor/base-ac ?n) ?armor])
             (and [(not (re-find ?ac ?text))] [(identity {}) ?armor]))
           (or-join [?id ?facts]
             (and [(= ?id :artifact/executive-security-suit)]
                  [(hash-map :disguise/minutes 1 :armor/enc 0 :injury/rule :swn.rule/injury
                             :stabilize/automatic-if-revivable? true) ?facts])
             (and [(= ?id :artifact/ghost-mantle)]
                  [(hash-map :disguise/minutes 1 :check/skill :skill/sneak
                             :check/bonus 2 :disguise/stealth-mode-only? true
                             :conceal/defeats-tl 4) ?facts])
             (and [(= ?id :artifact/polyplast-carapace)]
                  [(hash-map :artifact/base-armor :armor/assault-suit :armor/enc 1
                             :armor/requires-practice? false :power/requires-cell? false) ?facts])
             (and [(= ?id :artifact/psitech-combat-suit)]
                  [(hash-map :artifact/action :action/instant :effort/commitment :effort/day
                             :artifact/psychic-only-defense? true :damage/maximum-physical-negated 15
                             :artifact/save :save/mental :artifact/failure-blocks-psionics-through-next-turn? true) ?facts])
             (and [(= ?id :artifact/stutterjump-suit)]
                  [(hash-map :artifact/base-armor :armor/deflector-array :artifact/action :action/instant
                             :artifact/teleport-meters 100 :artifact/line-of-sight? true
                             :artifact/recharge-hours 12 :power/requires-cell? false) ?facts])
             (and [(= ?id :artifact/titan-powered-armor)]
                  [(hash-map :artifact/base-armor :armor/storm-armor :damage/reduction-per-instance 2) ?facts])
             (and [(= ?id :artifact/tempest-assault-array)]
                  [(hash-map :artifact/base-armor :armor/field-emitter-panoply
                             :artifact/after-melee-attack-damage "1d6" :shock/immune? true
                             :power/requires-cell? false) ?facts]))
           [(merge ?item ?armor ?facts) ?entry]]
         (d/q artifact-query (equipment-sections db) 86 86 artifact-entry)
         #"AC (?:of )?(\d+)")))

(defn artifact-weaponry
  {:db/ident :swn.catalog/artifact-weaponry
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [87 88] :query/kind :entities
   :resource/kind :collection :resource/entity :artifact :resource/name "Artifact Weaponry"}
  [db]
  (resource #'artifact-weaponry :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?item ...] ?bonus
           :where
           [(get ?item :db/ident) ?id]
           [(get ?item :artifact/description) ?text]
           ;; Convergence stacks per wielder, never as a fixed bonus.
           (or-join [?id ?text ?bonus ?modifiers]
             (and [(= ?id :artifact/convergence-weaponry)]
                  [(hash-map :artifact/action :action/instant :artifact/nominate-start-of-round? true
                             :artifact/attack-per-wielder 1 :artifact/damage-per-wielder 1
                             :artifact/includes-self? true) ?modifiers])
             (and [(not= ?id :artifact/convergence-weaponry)]
                  [(re-find ?bonus ?text) [_ ?digits]]
                  [(parse-long ?digits) ?hit]
                  [(get {:artifact/absolution-armaments 2} ?id ?hit) ?damage]
                  [(hash-map :attack/modifier ?hit :damage/bonus ?damage) ?modifiers]))
           (or-join [?id ?facts]
             (and [(= ?id :artifact/absolution-armaments)]
                  [(hash-map :artifact/lasers-ignore-particulates? true) ?facts])
             (and [(= ?id :artifact/colonial-arms)]
                  [(hash-map :artifact/self-repairing? true :artifact/adaptive-projectile-ammo? true) ?facts])
             (and [(= ?id :artifact/imperial-arms)]
                  [(hash-map :artifact/unlimited-projectile-ammo? true) ?facts])
             (and [(= ?id :artifact/omnipresence-ltd)]
                  [(hash-map :artifact/alternate-shapes 1 :artifact/same-mass? true
                             :conceal/defeats-tl 4) ?facts])
             (and [(= ?id :artifact/polygaia-defense)]
                  [(hash-map :artifact/melee-weapon :weapon/medium-advanced-weapon
                             :artifact/integral-monoblade? true) ?facts])
             (and [(= ?id :artifact/samaeltech)]
                  [(hash-map :artifact/nanotech-attack-instead 2 :artifact/nanotech-damage-instead 2) ?facts])
             (and [(= ?id :artifact/stardust-micropellet-system)]
                  [(hash-map :artifact/unlimited-projectile-ammo? true :weapon/burst? false) ?facts])
             (and [(= ?id :artifact/tempus-fugit)]
                  [(hash-map :artifact/action :action/instant :artifact/extra-rounds 1
                             :strain/rule :swn.rule/system-strain
                             :strain/after-bonus-action-dice "1d4" :strain/per-prior-use 1
                             :strain/prior-use-hours 24 :strain/unconscious-at-maximum-minutes 60) ?facts])
             (and [(= ?id :artifact/terminus-est)]
                  [(hash-map :artifact/action :action/instant :artifact/nominate-start-of-round? true
                             :artifact/skill :skill/stab :artifact/target-count-bonus 2
                             :artifact/same-roll-all-targets? true :strain/rule :swn.rule/system-strain
                             :strain/per-multiple-nomination-round 2) ?facts])
             (and [(= ?id :artifact/tools-of-ill-omen)]
                  [(hash-map :artifact/crossbow-variant
                             (hash-map :artifact/base-weapon :weapon/mag-rifle
                                       :artifact/unlimited-projectile-ammo? true)) ?facts])
             (and [(= ?id :artifact/windcutter)]
                  [(hash-map :artifact/shock-effective-ac 10 :artifact/full-vehicle-damage? true) ?facts])
             (and [(= ?id :artifact/valiance-arms)]
                  [(hash-map :artifact/weapon-types #{:weapon-type/projectile}) ?facts])
             (and [(= ?id :artifact/fiat-lux)]
                  [(hash-map :artifact/weapon-types #{:weapon-type/laser :weapon-type/plasma}) ?facts])
             (and [(contains? #{:artifact/nightfall-combine :artifact/convergence-weaponry} ?id)]
                  [(identity {}) ?facts]))
           [(merge ?item ?modifiers ?facts) ?entry]]
         (d/q artifact-query (equipment-sections db) 87 88 artifact-entry)
         #"\+(\d+)")))

(defn artifact-equipment
  {:db/ident :swn.catalog/artifact-equipment
   :query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [89 89] :query/kind :entities
   :resource/kind :collection :resource/entity :artifact :resource/name "Artifact Equipment"}
  [db]
  (resource #'artifact-equipment :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?item ...]
           :where
           [(get ?item :db/ident) ?id]
           (or-join [?id ?facts]
             (and [(= ?id :artifact/ai-companion)]
                  [(hash-map :artifact/skills #{:skill/program :skill/fix} :artifact/minimum-level 3) ?facts])
             (and [(= ?id :artifact/integrity-stims)]
                  [(hash-map :healing/dice "2d6+2" :strain/rule :swn.rule/system-strain
                             :strain/per-use 1 :strain/extra-after-first-dose-in-round 1) ?facts])
             (and [(= ?id :artifact/juggernaut-stims)]
                  [(hash-map :hp/temporary-dice "3d6" :attack/modifier 2 :duration/rounds 10
                             :artifact/afterward-attack-modifier -2 :artifact/afterward-minutes 60
                             :strain/rule :swn.rule/system-strain :strain/per-use 1) ?facts])
             (and [(= ?id :artifact/micropurgator-stims)]
                  [(hash-map :strain/rule :swn.rule/system-strain
                             :strain/recovery-dice "1d4" :strain/minimum-dose-interval-hours 24) ?facts])
             (and [(= ?id :artifact/mindwall-helmet)]
                  [(hash-map :save/bonus 2 :artifact/mind-affecting-psionics-only? true
                             :artifact/telepathy-alert? true) ?facts])
             (and [(= ?id :artifact/polymorphic-nanites)]
                  [(hash-map :artifact/kilograms-per-cylinder 2 :artifact/maximum-tl 4
                             :artifact/single-use? true :artifact/linkable? true) ?facts])
             (and [(= ?id :artifact/pseudonuke)]
                  [(hash-map :artifact/bypasses-tl4-defenses? true) ?facts])
             (and [(= ?id :artifact/redivivus-sheath)]
                  [(hash-map :artifact/single-use? true :revival/maximum-minutes-dead 5
                             :revival/human-only? true :revival/requires-intact-head? true
                             :revival/requires-most-mass? true :injury/rule :swn.rule/injury
                             :strain/rule :swn.rule/system-strain :strain/maximum-on-revival? true) ?facts])
             (and [(= ?id :artifact/system-reset-inductor)]
                  [(hash-map :strain/rule :swn.rule/system-strain
                             :strain/clears-nonpermanent? true :strain/maximum-after-hours 48
                             :strain/coma-hours 48 :artifact/coma-hp 1
                             :artifact/overdose-fatal-within-rounds 5) ?facts])
             (and [(= ?id :artifact/wideawake-serum)]
                  [(hash-map :strain/rule :swn.rule/system-strain
                             :strain/blocks-recovery-while-active? true :duration/maximum-days 7
                             :check/skill :skill/heal :check/difficulty 10
                             :artifact/flush-attempts-per-day 1) ?facts]))
           [(merge ?item ?facts) ?entry]]
         (d/q artifact-query (equipment-sections db) 89 89 artifact-entry))))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (equipment-sections db)

  (rule-prose db 61 "Encumbrance")

  (credits-and-money db)

  (equipment-legality db)

  (technology-levels db)

  (equipment-and-vehicles-rules db)

  (encumbrance-rules db)

  (burst-rules db)

  (suppression-rules db)

  (armor-items-source db)

  (armor-items db)

  (armor-rules db)

  (armor-categories db)

  (shield-rules db)

  (armor-effects db)

  (ranged-weapon-rules db)

  (ranged-weapons-source db)

  (ranged-weapons db)

  (weapon-families db)

  (weapon-descriptions (:table/rows (ranged-weapons-source db)) (equipment-sections db))

  (ranged-weapon-effects db)

  (melee-weapons-source db)

  (melee-weapons db)

  (melee-weapon-effects db)

  (heavy-weapon-rules db)

  (heavy-weapons-source db)

  (heavy-weapons db)

  (heavy-weapon-effects db)

  (general-equipment-source db)

  (general-equipment db)

  (equipment-effects db)

  (lifestyle-costs db)

  (employee-wages db)

  (service-costs db)

  (vehicles-source db)

  (vehicles db)

  (vehicle-effects db)

  (drones-source db)

  (drones db)

  (drone-fittings-source db)

  (drone-fittings db)

  (cyberware-source db)

  (cyberware db)

  (vehicle-combat-rules db)

  (vehicle-mounts db)

  (drone-piloting-rules db)

  (drone-ranges db)

  (drone-combat-rules db)

  (drone-repair-rules db)

  (drone-fitting-effects db)

  (cyberware-rules db)

  (cyberware-profiles db)

  (cyberware-abilities db)

  (cyberware-effects db)

  (grenade-rules db)

  (shotgun-slug-rules db)

  (sniper-rifle-rules db)

  (energy-weapon-rules db)

  (shock-rules db)

  (other-melee-rules db)

  (equipment-mod-profiles db)

  (equipment-mod-abilities db)

  (equipment-mods db)

  (stim-rules db)

  (pharmaceutical-effects db)

  (installing-mods-rules db)

  (equipment-mod-maintenance-rules db)

  (building-conventional-gear-rules db)

  (equipment-mod-limits db)

  (artifact-armor db)

  (artifact-weaponry db)

  (artifact-equipment db)

  (d/close conn))
