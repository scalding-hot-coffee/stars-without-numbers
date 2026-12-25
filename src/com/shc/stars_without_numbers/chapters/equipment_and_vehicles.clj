(ns com.shc.stars-without-numbers.chapters.equipment-and-vehicles
  (:require [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource index-table prose table cell-value chapter-rules stat-table]]))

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
           [(hash-map :row/armor ?id :armor/name ?name :armor/category ?type :armor/ac ?ac
                      :armor/cost ?cost :armor/enc ?enc :armor/tl ?tl) ?entry]]
         db #"(?ms)^Armor Type Armor Class Cost Enc. Tech Level\n(.*?)^66•"
         #"(?ms)^(\w+ Armor)\n(.*?)(?=^\w+ Armor$|\z)"
         #"(?m)^(.+?) (\d+(?:/\+1 bonus)?) ([\d,]+) (\d+) (\d+)$" cell-value)))

(defn armor-items
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [65 65] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :armor}
  [db]
  (resource #'armor-items (index-table (armor-items-source db) :row/armor)))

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
           [(get ?row :armor/category) ?category]
           [(get ?section :section/title) ?title]
           [(contains? #{"Common Armor Varieties" "Types of Armor" "Armor"} ?title)]
           [(get ?section :section/page) ?page]
           [(get ?section :section/paragraphs) ?paragraphs]
           (or-join [?row ?category ?name ?title ?paragraphs ?article ?shield ?description ?facts]
             (and [(contains? #{"Shield" "Force Pavis"} ?name)]
                  [(= ?title "Common Armor Varieties")]
                  [(take 3 ?paragraphs) ?rules]
                  [(clojure.string/join " " ?rules) ?description]
                  [(get ?row :armor/ac) ?printed]
                  [(re-matches ?shield ?printed) [_ ?base ?bonus]]
                  [(parse-long ?base) ?ac]
                  [(parse-long ?bonus) ?modifier]
                  [(hash-map :shield/base-ac ?ac :shield/ac-bonus ?modifier
                             :shield/free-hands 1 :shield/ignored-shock-per-round 1) ?facts])
             (and [(= ?category "Primitive Armor")] [(not= ?name "Shield")]
                  [(= ?title "Types of Armor")]
                  [(identity ?paragraphs) [?description ...]]
                  [(clojure.string/starts-with? ?description "Primitive armor ")]
                  [(hash-map :armor/category-description? true) ?facts])
             (and [(contains? #{"Common Armor Varieties" "Armor"} ?title)]
                  [(not= ?category "Primitive Armor")] [(not= ?name "Force Pavis")]
                  [(identity ?paragraphs) [?description ...]]
                  [(clojure.string/replace ?description ?article "") ?start]
                  [(clojure.string/lower-case ?start) ?line]
                  [(clojure.string/lower-case ?name) ?label]
                  [(clojure.string/starts-with? ?line ?label)]
                  [(not (re-find (re-pattern " [0-9]+ [0-9,]+ [0-9]+ [0-9]+$") ?description))]
                  [(identity {}) ?facts]))
           [(dissoc ?row :row/armor) ?stats]
           [(merge ?stats ?facts) ?armor]
           [(assoc ?armor :db/ident ?id :section/page ?page :armor/description ?description) ?entry]]
         (:table/rows (armor-items-source db)) (:sections/items (equipment-and-vehicles-rules db))
         #"^(?:An? |The )?“?" #"(\d+)/\+(\d+) bonus")))

(defn- ranged-weapons-source [db]
  (stat-table db :reference ["Ranged Weapon" "Dmg." "Range" "Cost" "Magazine" "Attr." "Enc" "TL"]
              #"(?m)^(.+?) (\dd\S+) ([\d,]+/[\d,]+) ([\d,]+) (\S+) (\w+) (\d+) (\d+)\h*$"
              [:weapon/name :weapon/damage :weapon/range :weapon/cost :weapon/magazine :weapon/attribute :weapon/enc :weapon/tl]
              :reference [:row/weapon "weapon"]))

(defn ranged-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [67 67] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :weapon}
  [db]
  (resource #'ranged-weapons (index-table (ranged-weapons-source db) :row/weapon)))

(defn- weapon-descriptions
  "Some printed paragraphs cover several weapons. The melee sizes apply to both tech levels."
  [rows sections]
  (d/q '[:find ?row ?page ?description
         :in [?row ...] [?section ...] ?size ?aliases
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
         [(clojure.string/starts-with? ?text ?prefix)]]
       rows sections #" (?:primitive|advanced) "
       {"primitive bow" "bows " "advanced bow" "bows " "conversion bow" "bows "
        "grenade" "grenade users " "musket" "crude pistols and muskets "
        "semi-auto pistol" "semi-automatic pistols "
        "mag rifle" "mag weaponry " "mag pistol" "mag weaponry " "spike thrower" "mag weaponry "
        "laser rifle" "laser pistols and laser rifles " "plasma projector" "thermal pistols "}))

(defn ranged-weapon-effects
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [66 67] :query/kind :entities
   :resource/kind :collection :resource/entity :weapon :resource/name "Ranged Weapon"}
  [db]
  (resource #'ranged-weapon-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [[?catalog-row ?page ?description]] ?ranges ?damage ?number
           :where
           [(get ?catalog-row :row/weapon) ?id]
           [(dissoc ?catalog-row :row/weapon) ?row]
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
           [(assoc ?weapon :db/ident ?id :section/page ?page :weapon/description ?description
                   :range/normal-meters ?normal :range/maximum-meters ?maximum
                   :damage/dice ?dice :weapon/burst? ?enabled) ?entry]]
         (weapon-descriptions (:table/rows (ranged-weapons-source db))
                              (:sections/items (equipment-and-vehicles-rules db)))
         #"([\d,]+)/([\d,]+)" #"(\d+d\d+(?:\+\d+)?)([*]?)" cell-value)))

(defn- melee-weapons-source [db]
  (stat-table db :reference ["Weapon" "Damage" "Shock" "Attribute" "Cost" "Enc." "TL"]
              #"(?m)^(.+?) (\dd\S+) (.+) (Str(?:/Dex)?) (\S+) (\S+) (\S+)\h*$"
              [:weapon/name :weapon/damage :weapon/shock :weapon/attribute :weapon/cost :weapon/enc :weapon/tl]
              :reference [:row/weapon "weapon"]))

(defn melee-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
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
           :in [[?catalog-row ?page ?description]] ?pattern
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
                  [(hash-map :shock/applies? true :shock/damage ?damage :shock/maximum-ac ?limit) ?facts]))
           [(merge ?row ?facts) ?weapon]
           [(get ?row :weapon/damage) ?dice]
           [(assoc ?weapon :db/ident ?id :section/page ?page :weapon/description ?description
                   :weapon/attributes ?options :damage/dice ?dice) ?entry]]
         (weapon-descriptions (:table/rows (melee-weapons-source db))
                              (:sections/items (equipment-and-vehicles-rules db)))
         #"(\d+) points?/AC (\d+)")))

(defn- heavy-weapons-source [db]
  (stat-table db :reference ["Heavy Weapon" "Dmg." "Range" "Cost" "Mag" "Enc." "Attr." "TL"]
              #"(?m)^(.+?) (\dd\S+) ([\d,]+/[\d,]+) ([\d,]+) (\S+) (\S+) (\S+) (\d+)\h*$"
              [:weapon/name :weapon/damage :weapon/range :weapon/cost :weapon/magazine :weapon/enc :weapon/attribute :weapon/tl]
              :reference [:row/weapon "weapon"]))

(defn heavy-weapons
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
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
           :in [[?catalog-row ?page ?description]] ?ranges ?damage ?number
           :where
           [(get ?catalog-row :row/weapon) ?id]
           [(dissoc ?catalog-row :row/weapon) ?row]
           [(get ?row :weapon/range) ?range]
           [(re-matches ?ranges ?range) [_ ?short ?long]]
           [(?number ?short) ?normal]
           [(?number ?long) ?maximum]
           [(get ?row :weapon/damage) ?raw]
           [(re-matches ?damage ?raw) [_ ?dice ?flag]]
           [(= ?flag "#") ?enabled]
           [(assoc ?row :db/ident ?id :section/page ?page :weapon/description ?description
                   :range/normal-meters ?normal :range/maximum-meters ?maximum
                   :damage/dice ?dice :weapon/suppress? ?enabled) ?entry]]
         (weapon-descriptions (:table/rows (heavy-weapons-source db))
                              (:sections/items (equipment-and-vehicles-rules db)))
         #"([\d,]+)/([\d,]+)" #"(\d+d\d+(?:\+\d+)?)([#]?)" cell-value)))

(defn- general-equipment-source [db]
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
               [(get {"Pharmaceuticals" "pharmaceutical"} ?category "equipment") ?domain]
               [(com.shc.stars-without-numbers.chapters.shared/label-ident ?domain ?name) ?id]
               [(hash-map :row/equipment ?id :equipment/category ?category :equipment/name ?name
                          :equipment/cost ?cost :equipment/enc ?enc :equipment/tl ?tl) ?entry]]
             db #"(?ms)^70• General Equipment(.*?)^General Equipment •71"
             #"(?m)^([A-Za-z ]+) (Cost(?:/Dose)?) Enc\. TL\n((?:.+ [\d/]+\n)+)"
             #"(?m)^(.+) (\S+) (\S+) (\S+)$" cell-value
             #(mapv prose (re-seq #"(?ms)^(?:Some encumbrance entries.*?hindrance\.|Other entries are marked.*?another Main Action\.)" %)))))

(defn general-equipment
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [70 70] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :equipment
   :resource/name "General Equipment"}
  [db]
  (resource #'general-equipment :table/tables
    (into #{} (map #(index-table % :row/equipment)) (general-equipment-source db))))

(defn equipment-effects
  "Non-pharmaceutical catalog definitions. Paired tech levels share one printed description.
   The nine drugs have their own definitions in pharmaceutical-effects."
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [70 76] :query/kind :entities
   :resource/kind :collection :resource/entity :equipment :resource/name "General Equipment"}
  [db]
  (resource #'equipment-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?table ...] ?sections ?pattern ?aliases ?separator ?value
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
           (or-join [?stats ?tl ?separator ?value ?gear]
             (and [(number? ?tl)] [(identity ?stats) ?gear])
             (and [(string? ?tl)]
                  [(clojure.string/split ?tl ?separator) ?levels]
                  [(get ?stats :equipment/cost) ?prices]
                  [(clojure.string/split ?prices ?separator) ?costs]
                  [(get ?stats :equipment/enc) ?enc]
                  [(str ?enc) ?printed]
                  [(clojure.string/split ?printed ?separator) ?weights]
                  [(q [:find (distinct ?variant) .
                       :in ?technologies ?amounts ?encumbrances ?number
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
                       [(hash-map :variant/tl ?level :variant/cost ?cost :variant/enc ?load) ?variant]]
                      ?levels ?costs ?weights ?value) ?variants]
                  [(assoc ?stats :equipment/variants ?variants) ?gear]))
           [(assoc ?gear :db/ident ?id :section/page ?page :equipment/heading ?heading
                   :equipment/description ?description) ?entry]]
         (general-equipment-source db) (:sections/items (equipment-and-vehicles-rules db))
         #"([A-Z][a-zA-Z, -]+): (.*?)(?= [A-Z][a-zA-Z, -]+: |\z)"
         {"Ammo, 20 rounds" "Ammunition" "Ammo, missile" "Ammunition, missile"
          "Power cell, type A" "Power cells" "Power cell, type B" "Power cells"
          "Field radio" "Field Radio" "Tailored antiallergens" "Tailored Antiallergens"
          "Toolkit/Postech" "Toolkits" "Toolkit/Pretech" "Toolkits"
          "Rations, 1 day" "Rations" "Rope, 20 meters" "Rope"}
         #"/" cell-value)))

(defn lifestyle-costs
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :lifestyle}
  [db]
  (resource #'lifestyle-costs
      (stat-table db :lookup ["Lifestyle" "Cost/day"] #"(?m)^(\w+) ([\d,]+)$"
                  [:lifestyle/name :lifestyle/cost-per-day])))

(defn employee-wages
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :employee}
  [db]
  (resource #'employee-wages
      (stat-table db :lookup ["Employee" "Wage/day"] #"(?m)^([\w ]+) (\d+/\d+/\d+|Special)$"
                  [:employee/name :employee/wage-per-day]
                  :note-pattern #"(?s)The prices to the right reflect daily\s+wages for NPCs.*?professional skills\.")))

(defn service-costs
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [77 77] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :service}
  [db]
  (resource #'service-costs
      (stat-table db :lookup ["Service" "Cost"] #"(?m)^(.+) ([\d,]+(?:/\w+)?)$"
                  [:service/name :service/cost])))

(defn vehicles
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [78 78] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :vehicle}
  [db]
  (resource #'vehicles
      (stat-table db :reference ["Vehicle" "Cost" "Speed" "Armor" "HP" "Crew" "Tonnage" "TL"]
                  #"(?m)^(.+) ([\d,]+) (\d+) (\S+) (\d+) (\d+) (\d+) (\d+)\h*$"
                  [:vehicle/name :vehicle/cost :vehicle/speed :vehicle/armor :vehicle/hp :vehicle/crew :vehicle/tonnage :vehicle/tl]
                  :reference [:db/ident "vehicle"])))

(defn- drones-source [db]
  (stat-table db :reference ["Drone Model" "Cost" "Fittings" "AC" "Enc" "HP" "Range" "TL"]
              #"(?m)^(.+) ([\d,]+) (\d+) (\d+) (\d+) (\d+) (\d+ k?m) (\d+)\h*$"
              [:drone/model :drone/cost :drone/fittings :drone/ac :drone/enc :drone/hp :drone/range :drone/tl]
              :reference [:row/drone "drone"]))

(defn drones
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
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
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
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
  (resource #'cyberware (index-table (cyberware-source db) :row/cyberware)))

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
           [(get ?row :db/ident) ?vehicle]
           [(hash-map :vehicle/ref ?vehicle :mount/slots ?slots :mount/heavy-slots 2 :mount/skill :skill/shoot
                   :mount/single-gunner-for-all? ?single :mount/nose-skill-with-approval :skill/pilot) ?entry]]
         (:table/rows (vehicles db)) (:sections/items (equipment-and-vehicles-rules db)))))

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
           [(get ?row :row/drone) ?drone]
           [(dissoc ?row :row/drone) ?source]
           [(assoc ?source :db/ident ?drone :range/meters ?meters) ?entry]]
         (:table/rows (drones-source db)) #"(\d+) (km|m)")))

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
         (:table/rows (drone-fittings-source db)) (:sections/items (equipment-and-vehicles-rules db))
         #"([A-Z]\w+(?: [A-Z]\w+)*): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)*: | Drone Fittings Cost|\z)")))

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
         [(merge ?row ?settings) ?implant]
         [(assoc ?implant :db/ident ?id :cyberware/heading ?heading
                 :cyberware/description ?description) ?entry]]
       (:table/rows (cyberware-source db)) (:sections/items (equipment-and-vehicles-rules db))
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
                  [(vector (hash-map :ability/type :ability/climbing :ability/description ?text
                                     :movement/sheer-surfaces? true
                                     :movement/normal-encumbrance-only? true)) ?grants])
             (and [(= ?name "Ghost Talker Transceiver")]
                  [(clojure.string/split ?text (re-pattern " (?=If the unit is)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/compad :ability/description ?part0
                                     :implant/built-in-compad? true)
                           (hash-map :ability/type :ability/off-grid :ability/description ?part1
                                     :transmit/meters 20000 :receive/meters 100000)) ?grants])
             (and [(= ?name "Holdout Cavity")]
                  [(vector (hash-map :ability/type :ability/concealment :ability/description ?text
                                     :conceal/automatic-below-tl 4)) ?grants])
             (and [(= ?name "Holoskin Emitters")]
                  [(vector (hash-map :ability/type :ability/disguise :ability/description ?text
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
                                     :resist/exceptional-threat? false)
                           (hash-map :ability/type :ability/extra-save :ability/description ?part1
                                     :resist/exceptional-threat? true
                                     :resist/exceptional-threat-extra-save? true
                                     :resist/save-if-none? true)) ?grants])
             (and [(= ?name "Induced Coma Trigger")]
                  [(vector (hash-map :ability/type :ability/coma :ability/description ?text
                                     :coma/maximum-weeks 2 :coma/equal-recovery-time? true
                                     :coma/halts-healing? true :coma/halts-disease? true
                                     :coma/halts-poison? true)) ?grants])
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
                                     :protection/minutes 30 :implant/recharge-hours 48)
                           (hash-map :ability/type :ability/concealment :ability/description ?part1
                                     :conceal/medical-exam-required? true)) ?grants])
             (and [(= ?name "Prosthetic Limb")]
                  [(vector (hash-map :ability/type :ability/prosthesis :ability/description ?text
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
                  [(vector (hash-map :ability/type :ability/surprise-immunity :ability/description ?text
                                     :initiative/surprise-immunity? true
                                     :initiative/requires-activation? true
                                     :strain/rule :swn.rule/system-strain :strain/per-activation 1)) ?grants])
             (and [(= ?name "Stabilization Overrides")]
                  [(clojure.string/split ?text (re-pattern " (?=Stabilization overrides tend)")) [?part0 ?part1]]
                  [(vector (hash-map :ability/type :ability/stabilization :ability/description ?part0
                                     :stabilize/automatic-at-hp 0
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
                  [(vector (hash-map :ability/type :ability/poison :ability/description ?text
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
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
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
                            :strain/rule :swn.rule/system-strain :strain/until-surgical-removal? true) ?entry]]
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
                          :grenade/radius-meters ?meters :damage/dice ?damage
                          :grenade/save :save/evasion :grenade/saved-damage-divisor 2
                          :grenade/reduce-damage-per-ac-above ?limit :grenade/skills #{:skill/exert :skill/shoot}) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db))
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
                          :slug/weapons #{"Shotgun" "Combat Shotgun"} :damage/dice ?dice
                          :range/normal-meters ?normal :range/maximum-meters ?maximum) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db))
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
                          :weapon/name "Sniper Rifle" :execution/mortal-wound-kills? true
                          :execution/allow-stabilization? false) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db)))]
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
                          :weapon/heavy-excluded? true :attack/modifier ?modifier) ?rule]]
             (:sections/items (equipment-and-vehicles-rules db))
             #"non-Heavy energy weapons.*?\+(\d+) bonus to hit")]
    (when-not rule (throw (ex-info "Missing Energy Weaponry" {:page 66})))
    (resource #'energy-weapon-rules rule)))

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
                 :mod/minimum-fix ?fix :mod/components ?parts :mod/repeatable? false) ?entry]]
       (:sections/items (equipment-and-vehicles-rules db))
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
                  [(vector (hash-map :ability/type :ability/accuracy :ability/description ?text
                                     :mod/target :item/weapon :attack/modifier 1)) ?grants])
             (and [(= ?name "Boosted")]
                  [(vector (hash-map :ability/type :ability/damage :ability/description ?text
                                     :mod/target :item/weapon :damage/bonus 2)) ?grants])
             (and [(= ?name "Bubbleseal")]
                  [(vector (hash-map :ability/type :ability/vacc-suit :ability/description ?text
                                     :mod/target :item/armor :protection/minutes 60
                                     :protection/automatic-low-pressure? true :protection/manual? true)) ?grants])
             (and [(= ?name "Concealed")]
                  [(vector (hash-map :ability/type :ability/concealment :ability/description ?text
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
                  [(vector (hash-map :ability/type :ability/capacity :ability/description ?text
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
                  [(vector (hash-map :ability/type :ability/duration :ability/description ?text
                                     :mod/target :item/device :duration/increase-percent 50
                                     :mod/requires-duration? true)) ?grants])
             (and [(= ?name "Infinite Magazine")]
                  [(vector (hash-map :ability/type :ability/ammunition :ability/description ?text
                                     :mod/target :item/firearm :magazine/self-replenishing? true)) ?grants])
             (and [(= ?name "Infinite Power")]
                  [(vector (hash-map :ability/type :ability/power :ability/description ?text
                                     :mod/target :item/device :power/unlimited-cell :cell/type-a)) ?grants])
             (and [(= ?name "Phasing")]
                  [(vector (hash-map :ability/type :ability/accuracy :ability/description ?text
                                     :mod/target :item/weapon :attack/modifier 1)) ?grants])
             (and [(= ?name "Polymorphic Blending")]
                  [(vector (hash-map :ability/type :ability/disguise :ability/description ?text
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
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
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
                             :strain/rule :swn.rule/system-strain :strain/per-use 1) ?facts])
             (and [(= ?name "Brainwave")]
                  [(hash-map :effort/maximum-bonus 2 :duration/minutes 60
                             :strain/rule :swn.rule/system-strain :strain/at-end 4
                             :stim/maximum-active-doses 1 :stim/unconscious-at-max-strain-minutes 60) ?facts])
             (and [(= ?name "Hush")]
                  [(hash-map :duration/base-minutes 60 :duration/minutes-per-heal 180
                             :stim/prevents-combat? true :stim/prevents-communication? true) ?facts])
             (and [(= ?name "Lift")]
                  [(hash-map :healing/dice "1d8" :healing/add-skill :skill/heal :healing/rest-minutes 5
                             :healing/requires-stabilization? true
                             :strain/rule :swn.rule/system-strain :strain/per-use 1 :stim/extra-heal-per-prior-dose-today 1) ?facts])
             (and [(= ?name "Pretech Cosmetic")]
                  [(hash-map :healing/dice "1d6"
                             :strain/rule :swn.rule/system-strain :strain/per-use 1) ?facts])
             (and [(= ?name "Psych")]
                  [(hash-map :morale/score 12 :check/bonus 1 :duration/minutes 15
                             :strain/rule :swn.rule/system-strain :strain/per-use 1
                             :stim/ignores-cover? true) ?facts])
             (and [(= ?name "Reverie")]
                  [(hash-map :duration/minutes 10
                             :strain/rule :swn.rule/system-strain :strain/per-use 2 :stim/point-blank-difficulty 7
                             :stim/normal-difficulty 9 :stim/long-difficulty 11) ?facts])
             (and [(= ?name "Squeal")]
                  [(hash-map :duration/minutes 5 :stim/unwilling-save :save/physical
                             :stim/unconscious-hours "1d6") ?facts])
             (and [(= ?name "Tsunami")]
                  [(hash-map :morale/score 12 :hp/temporary 10 :duration/minutes 10
                             :attack/modifier 2
                             :strain/rule :swn.rule/system-strain :strain/per-use 2) ?facts]))
           [(merge ?stats ?requirements ?facts) ?stim]
           [(assoc ?stim :db/ident ?id :section/page ?page :stim/description ?text) ?entry]]
         (:sections/items (equipment-and-vehicles-rules db)) (general-equipment-source db)
         #"([A-Z]\w+(?: [A-Z]\w+)*) \((?:Heal-)?(\d+|None)\): (.*?)(?= [A-Z]\w+(?: [A-Z]\w+)* \((?:Heal-|None)|\z)")))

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

(defn artifact-strain-effects
  "Artifact rules that add, remove or prevent recovery of System Strain."
  {:query/book :stars-without-number :query/chapter :equipment-and-vehicles
   :query/pages [88 89] :query/kind :entities
   :resource/kind :collection :resource/entity :artifact :resource/name "Artifact System Strain"}
  [db]
  (resource #'artifact-strain-effects :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?section ...] ?pattern
           :where
           [(get ?section :section/page) ?page]
           [(<= 88 ?page 89)]
           [(get ?section :section/paragraphs) [?text ...]]
           [(clojure.string/includes? ?text "System Strain")]
           [(re-matches ?pattern ?text) [_ ?name ?description]]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "artifact" ?name) ?id]
           (or-join [?id ?facts]
             (and [(= ?id :artifact/tempus-fugit)]
                  [(hash-map :strain/after-bonus-action-dice "1d4" :strain/per-prior-use 1
                             :strain/prior-use-hours 24 :strain/unconscious-at-maximum-minutes 60) ?facts])
             (and [(= ?id :artifact/terminus-est)]
                  [(hash-map :strain/per-multiple-nomination-round 2) ?facts])
             (and [(= ?id :artifact/integrity-stims)]
                  [(hash-map :strain/per-use 1 :strain/extra-after-first-dose-in-round 1) ?facts])
             (and [(= ?id :artifact/juggernaut-stims)]
                  [(hash-map :strain/per-use 1) ?facts])
             (and [(= ?id :artifact/micropurgator-stims)]
                  [(hash-map :strain/recovery-dice "1d4" :strain/minimum-dose-interval-hours 24) ?facts])
             (and [(= ?id :artifact/redivivus-sheath)]
                  [(hash-map :strain/maximum-on-revival? true) ?facts])
             (and [(= ?id :artifact/system-reset-inductor)]
                  [(hash-map :strain/clears-nonpermanent? true :strain/maximum-after-hours 48
                             :strain/coma-hours 48) ?facts])
             (and [(= ?id :artifact/wideawake-serum)]
                  [(hash-map :strain/blocks-recovery-while-active? true :duration/maximum-days 7) ?facts]))
           [(assoc ?facts :db/ident ?id :artifact/name ?name :artifact/description ?description
                   :section/page ?page :strain/rule :swn.rule/system-strain) ?entry]]
         (:sections/items (equipment-and-vehicles-rules db)) #"(?s)([^:]+): (.+)")))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (equipment-and-vehicles-rules db)

  (encumbrance-rules db)

  (burst-rules db)

  (suppression-rules db)

  (armor-items-source db)

  (armor-items db)

  (armor-effects db)

  (ranged-weapons-source db)

  (ranged-weapons db)

  (weapon-descriptions (:table/rows (ranged-weapons-source db)) (:sections/items (equipment-and-vehicles-rules db)))

  (ranged-weapon-effects db)

  (melee-weapons-source db)

  (melee-weapons db)

  (melee-weapon-effects db)

  (heavy-weapons-source db)

  (heavy-weapons db)

  (heavy-weapon-effects db)

  (general-equipment-source db)

  (general-equipment db)

  (equipment-effects db)

  (lifestyle-costs db)

  (employee-wages db)

  (service-costs db)

  (vehicles db)

  (drones-source db)

  (drones db)

  (drone-fittings-source db)

  (drone-fittings db)

  (cyberware-source db)

  (cyberware db)

  (vehicle-combat-rules db)

  (vehicle-mounts db)

  (drone-ranges db)

  (drone-combat-rules db)

  (drone-repair-rules db)

  (drone-fitting-effects db)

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

  (pharmaceutical-effects db)

  (equipment-mod-limits db)

  (artifact-strain-effects db)

  (d/close conn))
