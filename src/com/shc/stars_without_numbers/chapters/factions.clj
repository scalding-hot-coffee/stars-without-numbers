(ns com.shc.stars-without-numbers.chapters.factions
  (:require [clojure.string]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource prose table label-ident cell-value running-head chapter-rules
                     stat-table]]))

;;; Factions

(defn- faction-sections [db]
  (chapter-rules db #"(?ms)^(FACTIONS\n.*?)^GAME MASTER RESOURCES$" 211
                           (str "FACTIONS|Using Factions in Your Game|Factions, Assets, and Turns|Defining a Faction|"
                                "Faction Assets|The Faction Turn|Acting During A Turn|Faction Actions|"
                                "Handling Special Cases|Buying and Using Assets|Using Faction Assets|Bases of Influence|"
                                "Faction Goals|Raising Faction Stats|Cunning Assets|Force Assets|"
                                "Eliminating Force Assets|Wealth Assets|Faction Tags|Factions In Your Campaign|"
                                "Creating PC Factions|Adventures and Factions|Example Factions|An Example of Faction Play|"
                                "Turn One|Turn Two|Turn Three")))

(defn- faction-prose [sections page title limit]
  (let [parts (some #(when (= [page title] [(:section/page %) (:section/title %)])
                       (:section/paragraphs %)) sections)]
    {:section/page page :rule/name title
     :rule/description (clojure.string/join "\n\n" (if limit (take limit parts) parts))}))

(defn factions-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [211 229] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Factions"}
  [db]
  (let [sections (faction-sections db)
        continuation (:section/paragraphs (some #(when (= "Example of Faction Play" (:section/title %)) %) sections))]
    (resource #'factions-rules :sections/items
      (d/q '[:find (distinct ?entry) .
             :in [?section ...] ?layouts ?continuation
             :where
             [(get ?section :section/page) ?page]
             [(get ?section :section/index) ?index]
             [(get ?section :section/title) ?title]
             [(get ?section :section/paragraphs) ?parts]
             [(vector ?page ?title) ?key]
             [(get ?layouts ?key [-1]) ?layout]
             [(first ?layout) ?n]
             [(rest ?layout) ?links]
             (or-join [?title ?parts ?continuation ?n ?primary]
               (and [(zero? ?n)] [(identity []) ?primary])
               (and [(= ?title "Turn One")]
                    [(str (last ?parts) " " (first ?continuation)) ?line]
                    [(concat (butlast ?parts) (vector ?line) (rest ?continuation)) ?body]
                    [(vector (hash-map :section/title ?title :section/paragraphs (vec ?body))) ?primary])
               (and [(not= ?title "Turn One")] [(not= ?n 0)]
                    [(take (max 0 ?n) ?parts) ?prefix]
                    [(get (hash-map -1 ?parts) ?n ?prefix) ?body]
                    [(vector (hash-map :section/title ?title :section/paragraphs (vec ?body))) ?primary]))
             [(into ?primary ?links) ?entries]
             [(range (count ?entries)) [?i ...]]
             [(nth ?entries ?i) ?item]
             [(get {[217 1] 2} (vector ?page ?index) ?index) ?start]
             [(+ ?start ?i) ?position]
             [(assoc ?item :section/page ?page :section/index ?position) ?entry]]
           sections
           {[213 "Faction Assets"] [0 {:section/rule :swn.rule/faction-asset}]
            [213 "The Faction Turn"] [0 {:section/rule :swn.rule/faction-turn}]
            [214 "Faction Actions"] [1 {:section/catalog :swn.catalog/faction-actions}]
            [215 "Faction Actions"] [0 {:section/catalog :swn.catalog/faction-actions}]
            [215 "Handling Special Cases"] [0 {:section/rule :swn.rule/faction-special-cases}]
            [216 "Bases of Influence"] [0 {:section/rule :swn.rule/bases-of-influence}]
            [216 "Buying and Using Assets"] [0 {:section/rule :swn.rule/buying-assets}]
            [216 "Using Faction Assets"] [0 {:section/rule :swn.rule/using-assets}]
            [217 "Faction Goals"] [0 {:section/rule :swn.rule/faction-goal} {:section/catalog :swn.catalog/faction-goals}]
            [217 "Raising Faction Stats"] [0 {:section/rule :swn.rule/faction-advancement} {:section/table :swn.table/faction-ratings}]
            [218 "Cunning Assets"] [0 {:section/catalog :swn.catalog/faction-assets}]
            [219 "Cunning Assets"] [0 {:section/catalog :swn.catalog/faction-assets} {:section/table :swn.table/faction-assets}]
            [220 "Force Assets"] [0 {:section/catalog :swn.catalog/faction-assets}]
            [221 "Eliminating Force Assets"] [1 {:section/catalog :swn.catalog/faction-assets} {:section/table :swn.table/faction-assets}]
            [222 "Wealth Assets"] [0 {:section/catalog :swn.catalog/faction-assets}]
            [223 "Wealth Assets"] [0 {:section/catalog :swn.catalog/faction-assets} {:section/table :swn.table/faction-assets}]
            [224 "Faction Tags"] [2 {:section/catalog :swn.catalog/faction-tags}]
            [225 "Faction Tags"] [0 {:section/catalog :swn.catalog/faction-tags}]
            [226 "Adventures and Factions"] [0 {:section/rule :swn.rule/faction-adventures}]
            [226 "Creating PC Factions"] [0 {:section/rule :swn.rule/pc-faction}]
            [226 "Factions In Your Campaign"] [0 {:section/rule :swn.rule/faction-creation}]
            [227 "Example Factions"] [1 {:section/catalog :swn.catalog/example-factions} {:section/catalog :swn.catalog/example-faction-assets}]
            [229 "Example of Faction Play"] [0]}
           continuation))))

(defn faction-asset-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [213 213] :query/kind :entities
   :resource/kind :rule :resource/entity :faction :resource/name "Faction Assets"}
  [db]
  (resource #'faction-asset-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "additional FacCred")]
           [(assoc ?source :db/ident :swn.rule/faction-asset
                   :asset/limit-equals-rating? true :asset/excess-maintenance 1
                   :asset/base-exception :swn.rule/bases-of-influence
                   :asset/table :swn.table/faction-assets) ?rule]]
         (faction-prose (faction-sections db) 213 "Faction Assets" nil))))

(defn faction-special-cases-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [215 215] :query/kind :entities
   :resource/kind :rule :resource/entity :faction :resource/name "Handling Special Cases"}
  [db]
  (resource #'faction-special-cases-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "compatibility check")]
           [(assoc ?source :db/ident :swn.rule/faction-special-cases
                   :faction/location-by-system? true :faction/adventure-overrides-roll? true
                   :merger/die "1d10" :merger/minimum 1 :merger/average 6 :merger/maximum 9
                   :merger/success-at-or-below? true :merger/success-higher-rating? true
                   :merger/failure-lower-rating? true :merger/sell-failed-assets? true
                   :merger/combine-bases? true :merger/combine-faccreds? true
                   :merger/repair-unsupported? false) ?rule]]
         (faction-prose (faction-sections db) 215 "Handling Special Cases" nil))))

(defn buying-assets-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [216 216] :query/kind :entities
   :resource/kind :rule :resource/entity :faction :resource/name "Buying and Using Assets"}
  [db]
  (resource #'buying-assets-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "1d4 FacCreds")]
           [(assoc ?source :db/ident :swn.rule/buying-assets
                   :purchase/action :faction-action/buy-asset :purchase/base :swn.rule/bases-of-influence
                   :purchase/permission :faction-tag/planetary-government
                   :purchase/possible-bribe "1d4" :purchase/starship-outside-support-exception? true) ?rule]]
         (faction-prose (faction-sections db) 216 "Buying and Using Assets" nil))))

(defn using-assets-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [216 216] :query/kind :entities
   :resource/kind :rule :resource/entity :faction :resource/name "Using Faction Assets"}
  [db]
  (resource #'using-assets-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "highest d10")]
           [(assoc ?source :db/ident :swn.rule/using-assets
                   :asset/action :faction-action/use-asset-ability :asset/group-by-form? true
                   :asset/same-system-by-default? true :asset-test/die "1d10"
                   :asset-test/keep-highest? true :asset-test/actor-wins-tie? false
                   :asset-test/damage? false :asset-test/counter? false) ?rule]]
         (faction-prose (faction-sections db) 216 "Using Faction Assets" nil))))

(defn bases-of-influence-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [216 216] :query/kind :entities
   :resource/kind :rule :resource/entity :faction :resource/name "Bases of Influence"}
  [db]
  (resource #'bases-of-influence-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "sale value of zero")]
           [(assoc ?source :db/ident :swn.rule/bases-of-influence
                   :base/action :faction-action/expand-influence :base/per-world 1 :base/movable? false
                   :base/sale 0 :base/cost-per-hp 1 :base/limited-by-faction-hp? true
                   :base/damage-transfers? true :base/transfer-overflow? false
                   :base/homeworld-full-hp? true :base/swap-hp-on-relocation? true
                   :base/homeworld-purchase-if-other-base? true) ?rule]]
         (faction-prose (faction-sections db) 216 "Bases of Influence" nil))))

(defn faction-goal-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [217 217] :query/kind :entities
   :resource/kind :rule :resource/entity :faction :resource/name "Faction Goals"}
  [db]
  (resource #'faction-goal-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "one goal at a time")]
           [(assoc ?source :db/ident :swn.rule/faction-goal
                   :goal/active-limit 1 :goal/xp-equals-difficulty? true :goal/replace-next-turn? true
                   :goal/abandon-forfeits #{:turn/actions :turn/income}
                   :goal/options :swn.catalog/faction-goals) ?rule]]
         (faction-prose (faction-sections db) 217 "Faction Goals" 4))))

(defn faction-advancement-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [217 217] :query/kind :entities
   :resource/kind :rule :resource/entity :faction :resource/name "Raising Faction Stats"}
  [db]
  (resource #'faction-advancement-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "equal to 4 plus")]
           [(assoc ?source :db/ident :swn.rule/faction-advancement
                   :advancement/base-hp 4 :advancement/add-rating-hp? true :advancement/spend-xp? true
                   :advancement/turn-start? true :advancement/ratings :swn.table/faction-ratings) ?rule]]
         (faction-prose (faction-sections db) 217 "Raising Faction Stats" 3))))

(defn faction-creation-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [226 226] :query/kind :entities
   :resource/kind :rule :resource/entity :faction :resource/name "Factions In Your Campaign"}
  [db]
  (resource #'faction-creation-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "regional hegemons")]
           [(assoc ?source :db/ident :swn.rule/faction-creation
                   :faction/secondary-offset -1 :faction/tertiary-offset -3
                   :faction/offworld-base-hp-divisor 2 :faction/government :faction-tag/planetary-government
                   :faction/scales #{{:scale/name "Minor" :scale/primary 4 :scale/hp 15
                                      :scale/primary-assets 1 :scale/other-assets 1}
                                     {:scale/name "Major" :scale/primary 6 :scale/hp 29
                                      :scale/primary-assets 2 :scale/other-assets 2}
                                     {:scale/name "Regional hegemon" :scale/primary 8 :scale/hp 49
                                      :scale/primary-assets 4 :scale/other-assets 4}}) ?rule]]
         (faction-prose (faction-sections db) 226 "Factions In Your Campaign" nil))))

(defn pc-faction-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [226 226] :query/kind :entities
   :resource/kind :rule :resource/entity :faction :resource/name "Creating PC Factions"}
  [db]
  (resource #'pc-faction-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "8 hit points")]
           [(assoc ?source :db/ident :swn.rule/pc-faction
                   :faction/typical-pc-level 9 :faction/initial-primary 2 :faction/initial-other 1
                   :faction/initial-hp 8 :faction/initial-primary-assets 1 :faction/optional-tags 1) ?rule]]
         (faction-prose (faction-sections db) 226 "Creating PC Factions" nil))))

(defn faction-adventures-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [226 226] :query/kind :entities
   :resource/kind :rule :resource/entity :faction :resource/name "Adventures and Factions"}
  [db]
  (resource #'faction-adventures-rules
    (d/q '[:find ?rule .
           :in ?source
           :where
           [(get ?source :rule/description) ?text]
           [(clojure.string/includes? ?text "1d4 x 100,000")]
           [(assoc ?source :db/ident :swn.rule/faction-adventures
                   :faccred/typical-cash-value 100000 :faccred/donation-credits-per-point 100000
                   :faccred/donation-limit-per-turn "1d4" :faccred/processing-turns 1
                   :faccred/excess-wasted? true) ?rule]]
         (faction-prose (faction-sections db) 226 "Adventures and Factions" nil))))

(defn faction-goals
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [217 217] :query/kind :entities
   :resource/kind :collection :resource/entity :faction-goal :resource/name "Faction Goals"}
  [db]
  (resource #'faction-goals
    {:db/ident :swn.catalog/faction-goals
     :collection/items
     (d/q '[:find (distinct ?entry) .
            :in [?section ...] ?pattern ?destruction ?fixed ?ident
            :where
            [(get ?section :section/title) ?title]
            [(= ?title "Faction Goals")]
            [(get ?section :section/paragraphs) [?paragraph ...]]
            [(re-matches ?pattern ?paragraph) [_ ?name ?description]]
            [(?ident "faction-goal" ?name) ?id]
            (or-join [?name ?description ?destruction ?ident ?fixed ?facts]
              (and [(re-find ?destruction ?description) [_ ?attribute]]
                   [(?ident "faction" ?attribute) ?rating]
                   [(hash-map :goal/destroy-category ?rating :goal/count-equals-rating? true
                              :goal/rival-only? true :goal/destroyed-divisor 2) ?facts])
              (and [(= ?name "Planetary Seizure")]
                   [(hash-map :goal/action :faction-action/seize-planet :goal/ruler-average-divisor 2
                              :goal/unopposed-difficulty 1) ?facts])
              (and [(= ?name "Destroy the Foe")]
                   [(hash-map :goal/destroy-faction? true :goal/add-rival-average? true :goal/base-difficulty 1) ?facts])
              (and [(re-find ?fixed ?description) [_ ?amount]]
                   [(parse-long ?amount) ?difficulty]
                   (or-join [?name ?requirements]
                     (and [(= ?name "Expand Influence")]
                          [(hash-map :goal/action :faction-action/expand-influence :goal/contested-increase 1) ?requirements])
                     (and [(= ?name "Blood the Enemy")]
                          [(hash-map :goal/damage-equals-rating-sum? true) ?requirements])
                     (and [(= ?name "Peaceable Kingdom")]
                          [(hash-map :goal/forbidden-action :faction-action/attack :goal/turns 4) ?requirements])
                     (and [(= ?name "Inside Enemy Territory")]
                          [(hash-map :goal/quality :asset/cunning-stealth :goal/new-only? true
                                     :goal/count-rating :faction/cunning :goal/foreign-governments? true) ?requirements])
                     (and [(= ?name "Invincible Valor")]
                          [(hash-map :goal/destroy-category :faction/force :goal/above-own-rating? true) ?requirements])
                     (and [(= ?name "Wealth of Worlds")]
                          [(hash-map :goal/spend-wealth-multiple 4 :goal/raise-wealth-to-repeat? true) ?requirements]))
                   [(assoc ?requirements :goal/base-difficulty ?difficulty) ?facts]))
            [(assoc ?facts :db/ident ?id :faction-goal/name ?name :faction-goal/description ?description) ?entry]]
          (faction-sections db) #"([^:]+): (.*)" #"Destroy a number of (\w+) assets of rival factions" #"Difficulty (\d+)" label-ident)}))

(defn faction-ratings
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [217 217] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :faction}
  [db]
  (assoc (resource #'faction-ratings
      (stat-table db :lookup ["Rating" "XP Cost" "Hit Point Value"]
                  #"(?m)^(\d+) (\S+) (\d+)\h*$"
                  [:faction/rating :faction/xp-cost :faction/hit-point-value]))
         :db/ident :swn.table/faction-ratings))

(defn- faction-assets-source [db]
  (table :reference ["Asset" "HP" "Cost" "TL" "Type" "Attack" "Counter" "Note"]
    (d/q '[:find (distinct ?entry) .
           :in $ ?group ?row ?value
           :where
           [_ :PDFTextStripper/getText ?text]
           [(re-seq ?group ?text) [[_ ?category ?level ?body]]]
           [(parse-long ?level) ?rating]
           [(re-seq ?row ?body) [[_ ?name ?health ?price ?tech ?type ?attack ?counter ?note]]]
           [(?value ?health) ?hp]
           [(?value ?price) ?cost]
           [(parse-long ?tech) ?tl]
           [(clojure.string/trim ?note) ?code]
           (or-join [?category ?name ?label]
             (and [(= ?name "Base of Influence")] [(identity ?name) ?label])
             (and [(not= ?name "Base of Influence")] [(str ?category " " ?name) ?label]))
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "asset" ?label) ?ident]
           [(hash-map :row/asset ?ident :asset/category ?category :asset/rating ?rating :asset/name ?name
                      :asset/hp ?hp :asset/cost ?cost :asset/tl ?tl :asset/type ?type
                      :asset/attack ?attack :asset/counter ?counter :asset/note ?code) ?entry]]
         db #"(?m)^(Cunning|Force|Wealth) (\d)\n((?:.+ [\d*-]+ [\d*]+ \d .+\n)+)"
         #"(?m)^(.+?) ([\d*-]+) ([\d*]+) (\d) (Special Forces|Logistics Facility|Special|Facility|Starship|Spaceship|Military Unit|Tactic|Vehicle|Extended Theater) (.+?) (None|Special|\dd\d+(?:[+-]\d)?(?: damage\.?)?(?: \*)?)([ ASP,-]*)$"
         cell-value)))

(defn faction-assets
  "All three asset categories. Keep unpriced and exceptional assets."
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [219 223] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :asset}
  [db]
  (let [table (faction-assets-source db)]
    (resource #'faction-assets
      (assoc table
             :table/rows
             (d/q '[:find (distinct ?placement) .
                    :in [?row ...] ?ident
                    :where
                    [(get ?row :row/asset) ?asset]
                    [(get ?row :asset/category) ?label]
                    [(?ident "faction" ?label) ?category]
                    [(get {"Cunning" 219 "Force" 221 "Wealth" 223} ?label) ?page]
                    [(hash-map :row/asset ?asset :row/category ?category :section/page ?page) ?placement]]
                  (:table/rows table) label-ident)
             :db/ident :swn.table/faction-assets
             :asset/categories
             (d/q '[:find (distinct ?group) .
                    :in [?row ...] ?ident
                    :where
                    [(get ?row :asset/category) ?label]
                    [(?ident "faction" ?label) ?key]
                    [(hash-map :category/key ?key :category/label ?label) ?group]]
                  (:table/rows table) label-ident)))))

(defn asset-combat
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [218 223] :query/kind :entities
   :resource/kind :collection :resource/entity :asset :resource/name "Asset"}
  [db]
  (let [sections (faction-sections db)
        continuation (some #(when (= 223 (:section/page %)) (nth (:section/paragraphs %) 35)) sections)]
    (assoc (resource #'asset-combat :collection/items
    (d/q '[:find (distinct ?entry) .
            :in [?row ...] ?contest ?damage ?id [?section ...] ?scope ?heading-pattern ?aliases ?continuation
           :where
           [(get ?section :section/page) ?page]
           [(get ?scope ?page) [?category ?skip ?limit]]
           [(get ?section :section/paragraphs) ?parts]
           [(clojure.string/join " " (take ?limit (drop ?skip ?parts))) ?text]
           [(re-seq ?heading-pattern ?text) [[_ ?heading ?body]]]
           [(get ?aliases ?heading ?heading) ?name]
           [(get ?row :asset/name) ?name]
           [(get ?row :asset/category) ?category]
           ;; The full definition appears twice. Wealth redirects to the same rule.
           [(or (not= ?name "Base of Influence") (= ?page 218))]
           (or-join [?name ?body ?continuation ?description]
             (and [(= ?name "Scavenger Fleet")] [(str ?body " " ?continuation) ?description])
             (and [(not= ?name "Scavenger Fleet")] [(identity ?body) ?description]))
           [(get ?row :asset/note) ?codes]
           [(clojure.string/includes? ?codes "A") ?action]
           [(clojure.string/includes? ?codes "P") ?movement]
           [(contains? #{"Capital Fleet"} ?name) ?raise-only]
           [(or ?movement ?raise-only) ?permission]
           [(clojure.string/includes? ?codes "S") ?special]
           [(get ?row :asset/attack) ?attack]
           [(get ?row :asset/counter) ?counter]
           (or-join [?attack ?contest ?id ?offense]
             (and [(= ?attack "None")] [(hash-map :asset/can-attack? false) ?offense])
             (and [(re-matches ?contest ?attack) [_ ?left ?right ?result]]
                  [(?id "faction" ?left) ?attacker]
                  [(?id "faction" ?right) ?defender]
                  [(clojure.string/lower-case ?result) ?outcome]
                  (or-join [?outcome ?effect]
                    (and [(= ?outcome "special")] [(hash-map :attack/special? true) ?effect])
                    (and [(not= ?outcome "special")] [(hash-map :damage/dice ?outcome) ?effect]))
                  [(assoc ?effect :asset/can-attack? true :attack/rating ?attacker
                          :defense/rating ?defender) ?offense]))
           (or-join [?counter ?damage ?response]
             (and [(= ?counter "None")] [(hash-map :asset/can-counter? false) ?response])
             (and [(= ?counter "Special")] [(hash-map :asset/can-counter? true :counter/special? true) ?response])
             (and [(re-find ?damage ?counter) [_ ?dice]]
                  [(hash-map :asset/can-counter? true :counter/dice ?dice) ?response]))
           [(get ?row :row/asset) ?ident]
           [(dissoc ?row :row/asset :asset/note :asset/category) ?stats]
           (or-join [?stats ?codes ?base]
             (and [(contains? #{"" "-"} ?codes)] [(identity ?stats) ?base])
             (and [(not (contains? #{"" "-"} ?codes))] [(assoc ?stats :asset/note ?codes) ?base]))
           (or-join [?name ?facts]
             (and [(= ?name "Base of Influence")]
                  [(hash-map :asset/base-rule :swn.rule/bases-of-influence) ?facts])
             (and [(= ?name "Blackmail")]
                  [(hash-map :asset/negates-tag-dice? true) ?facts])
             (and [(= ?name "Boltholes")]
                  [(hash-map :asset/shelter-types #{"Special Forces" "Military Unit"} :asset/sheltered-hp 0 :asset/full-repair-required? true) ?facts])
             (and [(= ?name "Book of Secrets")]
                  [(hash-map :reroll/uses-per-turn 1 :reroll/own-or-enemy? true :reroll/same-world? true) ?facts])
             (and [(= ?name "Covert Shipping")]
                  [(hash-map :move/hexes 3 :move/cost 1 :move/maximum-assets 1 :move/types #{"Special Forces"}) ?facts])
             (and [(= ?name "Covert Transit Net")]
                  [(hash-map :move/hexes 3 :move/unlimited-assets? true :move/types #{"Special Forces"}) ?facts])
             (and [(= ?name "Cracked Comms")]
                  [(hash-map :defense/redirect-attack-to-self? true) ?facts])
             (and [(= ?name "False Front")]
                  [(hash-map :asset/sacrifice-to-prevent-destruction? true) ?facts])
             (and [(= ?name "Panopticon Matrix")]
                  [(hash-map :detection/turn-start? true :detection/all-rival-stealthed? true :asset/cunning-extra-dice 1) ?facts])
             (and [(= ?name "Party Machine")]
                  [(hash-map :income/per-turn 1) ?facts])
             (and [(= ?name "Popular Movement")]
                  [(hash-map :permission/always-granted? true) ?facts])
             (and [(= ?name "Saboteurs")]
                  [(hash-map :attack/blocks-asset-action-on-miss? true :attack/blocks-until-next-turn? true) ?facts])
             (and [(= ?name "Seditionists")]
                  [(hash-map :asset/attachment-cost "1d4" :asset/blocks-attack-while-attached? true) ?facts])
             (and [(= ?name "Smugglers")]
                  [(hash-map :move/hexes 2 :move/cost 1 :move/self-and-unit? true :move/types #{"Special Forces"}) ?facts])
             (and [(= ?name "Stealth")]
                  [(hash-map :asset/quality-only? true :asset/applies-to "Special Forces" :asset/ignore-entry-permission? true :asset/lost-on-attack-or-defense? true) ?facts])
             (and [(= ?name "Tripwire Cells")]
                  [(hash-map :detection/on-arrival-or-purchase? true :detection/reveal-on-success? true) ?facts])
             (and [(= ?name "Beachhead Landers")]
                  [(hash-map :move/hexes 1 :move/cost-per-asset 1 :move/unlimited-assets? true) ?facts])
             (and [(= ?name "Blockade Fleet")]
                  [(hash-map :move/hexes 1 :attack/theft "1d4" :attack/thefts-per-victim-per-turn 1) ?facts])
             (and [(= ?name "Capital Fleet")]
                  [(hash-map :move/hexes 3 :asset/maintenance 2) ?facts])
             (and [(= ?name "Deep Strike Landers")]
                  [(hash-map :move/hexes 3 :move/cost 2 :move/maximum-assets 1 :move/excludes-starships? true :move/bypass-permission? true) ?facts])
             (and [(= ?name "Extended Theater")]
                  [(hash-map :move/hexes 2 :move/cost 1 :move/maximum-assets 1 :move/excludes-starships? true) ?facts])
             (and [(= ?name "Heavy Drop Assets")]
                  [(hash-map :move/hexes 1 :move/cost 1 :move/maximum-assets 1 :move/excludes-starships? true) ?facts])
             (and [(= ?name "Integral Protocols")]
                  [(hash-map :defense/only-against :faction/cunning :defense/extra-dice 1) ?facts])
             (and [(= ?name "Planetary Defenses")]
                  [(hash-map :defense/allowed-attacker-type "Starship") ?facts])
             (and [(= ?name "Pretech Logistics")]
                  [(hash-map :purchase/force-max-tl 5 :purchase/percent 150 :purchase/rounding :rounding/up) ?facts])
             (and [(= ?name "Psychic Assassins")]
                  [(hash-map :asset/quality :asset/cunning-stealth) ?facts])
             (and [(= ?name "Space Marines")]
                  [(hash-map :move/hexes 1 :move/bypass-permission? true) ?facts])
             (and [(= ?name "Strike Fleet")]
                  [(hash-map :move/hexes 1) ?facts])
             (and [(= ?name "Zealots")]
                  [(hash-map :attack/self-damage-on-hit-or-counter "1d4") ?facts])
             (and [(= ?name "Bank")]
                  [(hash-map :asset/ignore-imposed-losses-per-turn 1 :asset/stacks? true) ?facts])
             (and [(= ?name "Blockade Runners")]
                  [(hash-map :move/hexes 3 :move/cost 2 :move/maximum-assets 1 :move/bypass-permission? true :move/types #{"Special Forces" "Military Unit"} :move/self-instead? true) ?facts])
             (and [(= ?name "Commodities Broker")]
                  [(hash-map :purchase/discount-die "1d8" :purchase/floor-divisor 2 :purchase/rounding :rounding/down) ?facts])
             (and [(= ?name "Franchise")]
                  [(hash-map :attack/theft-faccreds 1 :attack/thefts-per-turn 1) ?facts])
             (and [(= ?name "Freighter Contract")]
                  [(hash-map :move/hexes 2 :move/cost 1 :move/maximum-assets 1 :move/non-force-only? true) ?facts])
             (and [(= ?name "Harvesters")]
                  [(hash-map :income/die "1d6" :income/minimum-roll 3 :income/on-success 1) ?facts])
             (and [(= ?name "Hostile Takeover")]
                  [(hash-map :attack/capture-instead-of-destroy? true :attack/captured-hp 1) ?facts])
             (and [(= ?name "Laboratory")]
                  [(hash-map :purchase/effective-tl 4) ?facts])
             (and [(= ?name "Lawyers")]
                  [(hash-map :asset/attack-counter-excluded :faction/force) ?facts])
             (and [(= ?name "Local Investments")]
                  [(hash-map :purchase/other-faction-surcharge 1 :asset/stacks? false) ?facts])
             (and [(= ?name "Marketers")]
                  [(hash-map :asset-test/actor :faction/cunning :asset-test/target :faction/wealth :asset-test/fee-divisor 2 :asset-test/rounding :rounding/down :asset-test/disabled-until-paid? true) ?facts])
             (and [(= ?name "Medical Center")]
                  [(hash-map :asset/rescue-between-turns 1 :asset/rescue-cost-divisor 2 :asset/rescue-hp 1 :asset/repair-discount 1 :asset/rescue-types #{"Military Unit" "Special Forces"}) ?facts])
             (and [(= ?name "Mercenaries")]
                  [(hash-map :asset/maintenance 1 :move/hexes 1) ?facts])
             (and [(= ?name "Monopoly")]
                  [(hash-map :asset/levy 1 :asset/unpaid-forfeit-assets 1) ?facts])
             (and [(= ?name "Postech Industry")]
                  [(hash-map :income/die "1d6" :income/by-roll [-1 1 1 1 2 2] :income/destroy-if-unpaid? true) ?facts])
             (and [(= ?name "Pretech Manufactory")]
                  [(hash-map :income/die "1d8" :income/divisor 2 :income/rounding :rounding/up) ?facts])
             (and [(= ?name "Pretech Researchers")]
                  [(hash-map :purchase/effective-tl 5 :purchase/categories #{:faction/cunning :faction/wealth} :asset/maintenance 1) ?facts])
             (and [(= ?name "R&D Department")]
                  [(hash-map :purchase/effective-tl 4 :purchase/categories #{:faction/wealth} :purchase/all-worlds? true) ?facts])
             (and [(= ?name "Scavenger Fleet")]
                  [(hash-map :move/hexes 3 :asset/maintenance 2) ?facts])
             (and [(= ?name "Shipping Combine")]
                  [(hash-map :move/hexes 2 :move/cost-per-asset 1 :move/non-force-only? true :move/unlimited-assets? true) ?facts])
             (and [(= ?name "Surveyors")]
                  [(hash-map :move/hexes 2 :expand/extra-dice 1) ?facts])
             (and [(= ?name "Transit Web")]
                  [(hash-map :move/hexes 3 :move/cost 1 :move/unlimited-assets? true :move/excludes-starships? true :move/non-force-only? true :move/uses-action? false) ?facts])
             (and [(= ?name "Venture Capital")]
                  [(hash-map :income/die "1d8" :income/by-roll [0 1 1 2 2 2 2 3] :income/destroy-on 1) ?facts])
             (and [(contains? #{"Cyberninjas" "Demagogue" "Organization Moles" "Vanguard Cadres"
                                "Counterintel Unit" "Cunning Trap" "Elite Skirmishers" "Gravtank Formation"
                                "Guerrilla Populace" "Hardened Personnel" "Hitmen" "Militia Unit"
                                "Postech Infantry" "Pretech Infantry" "Security Personnel" "Union Toughs"
                                "Informers" "Lobbyists" "Seductress" "Transport Lockdown" "Treachery"} ?name)]
                  [(identity {}) ?facts]))
           [(merge ?base ?offense ?response ?facts) ?asset]
           [(assoc ?asset :db/ident ?ident
                   :section/page ?page :asset/description ?description
                   :asset/heading ?heading :asset/move-permission-required? ?movement
                   :asset/rule :swn.rule/faction-asset :asset/special-action? ?action :asset/permission-required? ?permission
                   :asset/special-feature-or-cost? ?special) ?entry]]
         (:table/rows (faction-assets-source db))
         #"(?i)(\w+) vs\.? (\w+),? (\d+d\d+(?:[+-]\d+)?|special)(?: damage)?(?: \*)?"
         #"^(\d+d\d+(?:[+-]\d+)?)" label-ident sections
         ;; On 221 the force list ends above its table. On 223 a sentence resumes below it.
         {218 ["Cunning" 0 17] 219 ["Cunning" 32 6] 220 ["Force" 0 22]
          221 ["Force" 1 3] 222 ["Wealth" 0 20] 223 ["Wealth" 36 5]}
         #"([A-Z][\w&]*(?: (?:[A-Z]\w+|of))*) ?: (.*?)(?= [A-Z][\w&]*(?: (?:[A-Z]\w+|of))* ?: |\z)"
         {"Demagogues" "Demagogue" "Party Machines" "Party Machine" "Popular Movements" "Popular Movement"
          "Seductresses" "Seductress" "Blockade Fleets" "Blockade Fleet" "Capital Fleets" "Capital Fleet"
          "Counterintel Units" "Counterintel Unit" "Cunning Traps" "Cunning Trap" "Gravtank Formations" "Gravtank Formation"
          "Militia Units" "Militia Unit" "Strike Fleets" "Strike Fleet" "Bank Assets" "Bank"
          "Commodities Brokers" "Commodities Broker" "Pretech Manufactories" "Pretech Manufactory"
          "R&D Departments" "R&D Department" "Scavenger Fleets" "Scavenger Fleet"}
         continuation))
         :db/ident :swn.catalog/faction-assets)))

(defn faction-tags
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [224 225] :query/kind :entities
   :resource/kind :collection :resource/entity :faction-tag
   :resource/name "Faction Tags"}
  [db]
  (assoc (resource #'faction-tags :collection/items
      (d/q '[:find (distinct ?entry) .
             :in $ ?scope ?header ?tag ?clean
             :where
             [_ :PDFTextStripper/getText ?text]
             [(re-find ?scope ?text) [_ ?pages]]
             [(clojure.string/replace ?pages ?header "") ?body]
             [(re-seq ?tag ?body) [[_ ?name ?intro ?raw]]]
             [(?clean ?intro) ?description]
             [(?clean ?raw) ?effect]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "faction-tag" ?name) ?id]
             (or-join [?name ?facts]
               (and [(= ?name "Secretive")]
                    [(hash-map :purchase/starts-stealthed? true :asset/quality :asset/cunning-stealth) ?facts])
               (and [(= ?name "Theocratic")]
                    [(hash-map :defense/against :faction/cunning :defense/extra-die "d10" :defense/uses-per-turn 1) ?facts])
               (and [(= ?name "Technical Expertise")]
                    [(hash-map :base/minimum-tl 4 :starship/minimum-population 10000) ?facts])
               (and [(= ?name "Psychic Academy")]
                    [(hash-map :training/psychic-mentor? true :reroll/rival-die "d10" :reroll/uses-per-turn 1) ?facts])
               (and [(= ?name "Eugenics Cult")]
                    [(hash-map :purchase/granted-asset :asset/force-gengineered-slaves) ?facts])
               (and [(= ?name "Perimeter Agency")]
                    [(hash-map :attack/target-tl 5 :attack/extra-die "d10" :attack/uses-per-turn 1
                               :detection/extra-dice 1) ?facts])
               (and [(= ?name "Savage")]
                    [(hash-map :defense/own-asset-tl 0 :defense/extra-dice 1 :defense/uses-per-turn 1) ?facts])
               (and [(= ?name "Imperialists")]
                    [(hash-map :attack/during :faction-action/seize-planet :attack/extra-die "d10") ?facts])
               (and [(= ?name "Machiavellian")]
                    [(hash-map :attack/with :faction/cunning :attack/extra-die "d10" :attack/uses-per-turn 1) ?facts])
               (and [(= ?name "Colonists")]
                    [(hash-map :homeworld/inherits :faction-tag/planetary-government :homeworld/minimum-tl 4
                               :spaceship/minimum-population 100000) ?facts])
               (and [(= ?name "Exchange Consulate")]
                    [(hash-map :faction-tag/goal :faction-goal/peaceable-kingdom :goal/dice "1d6" :goal/minimum-roll 4 :goal/bonus-xp 1
                               :defense/against :faction/wealth :defense/extra-die "d10" :defense/uses-per-turn 1) ?facts])
               (and [(= ?name "Preceptor Archive")]
                    [(hash-map :purchase/minimum-tl-for-discount 4 :purchase/discount 1
                               :teach/cost 2 :teach/dice "1d12" :teach/required-roll 12 :teach/faction-tl 4) ?facts])
               (and [(= ?name "Planetary Government")]
                    [(hash-map :permission/grants-authority? true :tag/once-per-planet? true) ?facts])
               (and [(= ?name "Mercenary Group")]
                    [(hash-map :move/hexes 1 :move/uses-action? true) ?facts])
               (and [(= ?name "Warlike")]
                    [(hash-map :attack/with :faction/force :attack/extra-die "d10" :attack/uses-per-turn 1) ?facts])
               (and [(= ?name "Scavengers")]
                    [(hash-map :income/per-asset-destroyed 1 :income/per-own-asset-lost 1) ?facts])
               (and [(= ?name "Deep Rooted")]
                    [(hash-map :defense/homeworld-extra-die "d10" :tag/lost-on-relocation? true) ?facts])
               (and [(= ?name "Pirates")]
                    [(hash-map :move/fee-at-base 1 :move/fee-paid-to-base-owner? true) ?facts])
               (and [(= ?name "Plutocratic")]
                    [(hash-map :attack/with :faction/wealth :attack/extra-die "d10" :attack/uses-per-turn 1) ?facts])
               (and [(= ?name "Fanatical")]
                    [(hash-map :reroll/always-on 1 :attack/loses-ties? true) ?facts]))
             [(assoc ?facts :db/ident ?id :faction-tag/name ?name :faction-tag/description ?description
                        :faction-tag/effect ?effect) ?entry]]
           db #"(?ms)^Faction Tags\n(.*?)^226•" running-head
           #"(?ms)^([A-Z]\w*(?: [A-Z]\w+)*)\n(.*?)^Effect: (.*?)(?=^[A-Z]\w*(?: [A-Z]\w+)*$|\z)" prose))
         :db/ident :swn.catalog/faction-tags))

(defn- example-factions-source [db]
  (d/q '[:find (distinct ?entry) .
             :in $ ?scope ?faction ?clean
             :where
             [_ :PDFTextStripper/getText ?text]
             [(re-find ?scope ?text) [_ ?body]]
             [(re-seq ?faction ?body) [[_ ?name ?intro ?a ?b ?c ?hp ?raw ?tags]]]
             [(?clean ?intro) ?description]
             [(?clean ?raw) ?assets]
             [(parse-long ?a) ?force]
             [(parse-long ?b) ?cunning]
             [(parse-long ?c) ?wealth]
             [(parse-long ?hp) ?health]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "faction" ?name) ?id]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "faction-tag" ?tags) ?tag]
             [(hash-map :db/ident ?id :faction/tag ?tag :faction/name ?name :faction/description ?description
                        :faction/force ?force :faction/cunning ?cunning :faction/wealth ?wealth
                        :faction/hit-points ?health :faction/assets ?assets) ?entry]]
           db #"(?ms)^Example Factions\n(.*?)^228•"
           #"(?ms)^([A-Z][A-Za-z ]+)\n(.*?)^Attributes: Force (\d+), Cunning (\d+), Wealth (\d+)\nHit Points: (\d+)\nAssets: (.*?)^Tags: ([^\n]+)" prose))

(defn example-factions
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [227 227] :query/kind :entities
   :resource/kind :collection :resource/entity :faction
   :resource/name "Example Factions"}
  [db]
  (assoc (resource #'example-factions :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?source ...]
           :where
           [(dissoc ?source :faction/assets) ?entry]]
         (example-factions-source db)))
         :db/ident :swn.catalog/example-factions))

(defn faction-turn-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [213 213] :query/kind :entities
   :resource/kind :rule :resource/entity :faction :resource/name "The Faction Turn"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in [?section ...]
               :where
               [(get ?section :section/page) ?page]
               [(= ?page 213)]
               [(get ?section :section/title) ?title]
               [(= ?title "The Faction Turn")]
               [(get ?section :section/paragraphs) ?paragraphs]
               [(clojure.string/join " " ?paragraphs) ?text]
               [(clojure.string/includes? ?text "one action per turn")]
               [(clojure.string/includes? ?text "half their Wealth rating rounded up")]
               [(clojure.string/includes? ?text "one-quarter of their total Force and Cunning ratings, rounded down")]
               [(clojure.string/includes? ?text "two consecutive rounds is lost")]
               [(clojure.string/includes? ?text "costs them that turn’s FacCred income")]
               [(clojure.string/includes? ?text "no other action that turn")]
               [(hash-map :db/ident :swn.rule/faction-turn
                          :turn/actions 1 :turn/typical-frequency #{:turn/month :turn/adventure}
                          :income/wealth-divisor 2 :income/wealth-rounding :rounding/up
                          :income/combined-ratings #{:faction/force :faction/cunning}
                          :income/combined-divisor 4 :income/combined-rounding :rounding/down
                          :maintenance/unpaid-usable? false :maintenance/consecutive-misses-to-lose 2
                          :turn/goals :swn.rule/faction-goal :turn/actions-catalog :swn.catalog/faction-actions) ?rule]]
             (faction-sections db))]
    (when-not rule (throw (ex-info "Missing The Faction Turn" {:page 213})))
    (resource #'faction-turn-rules
              (merge (faction-prose (faction-sections db) 213 "The Faction Turn" nil) rule))))

(defn faction-actions
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [214 215] :query/kind :entities
   :resource/kind :collection :resource/entity :faction-action :resource/name "Faction Actions"}
  [db]
  (assoc (resource #'faction-actions :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?section ...] ?pattern
           :where
           [(get ?section :section/title) ?title]
           [(= ?title "Faction Actions")]
           [(get ?section :section/page) ?page]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join " " ?paragraphs) ?text]
           [(re-seq ?pattern ?text) [[_ ?name ?description]]]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "faction-action" ?name) ?id]
           (or-join [?name ?facts]
             (and [(= ?name "Attack")]
                  [(hash-map :faction-action/base-rule :swn.rule/bases-of-influence
                             :faction-action/special-cases :swn.rule/faction-special-cases
                             :attack/defender-chooses? true :attack/unlimited-defenses? true
                             :attack/divert-to-base? true :attack/known-target? true :attack/same-world? true
                             :attack/per-asset-per-turn 1 :attack/dice "1d10" :defense/dice "1d10"
                             :attack/tie #{:attack/damage :counter/damage}) ?facts])
             (and [(= ?name "Buy Asset")]
                  [(hash-map :faction-action/purchase-rule :swn.rule/buying-assets
                             :purchase/requires-rating? true :purchase/requires-tl? true :purchase/quantity 1 :purchase/locations #{:location/homeworld :location/base}
                             :purchase/active-next-turn? true) ?facts])
             (and [(= ?name "Change Homeworld")]
                  [(hash-map :faction-action/base-rule :swn.rule/bases-of-influence :move/requires-base? true :move/base-turns 1 :move/turns-per-hex 1
                             :move/blocks-other-actions? true) ?facts])
             (and [(= ?name "Expand Influence")]
                  [(hash-map :faction-action/base-rule :swn.rule/bases-of-influence
                             :expand/free-attack :faction-action/attack :expand/homeworld-shrink? false
                             :expand/shrink-refund? false :expand/active-next-turn? true :expand/minimum-other-assets 1 :expand/dice "1d10" :expand/rating :faction/cunning
                             :expand/free-attack-on-tie-or-loss? true) ?facts])
             (and [(= ?name "Refit Asset")]
                  [(hash-map :faction-action/purchase-rule :swn.rule/buying-assets :refit/same-type? true :refit/pay-positive-difference? true
                             :refit/combat-next-turn? true) ?facts])
             (and [(= ?name "Repair Asset/Faction")]
                  [(hash-map :repair/faction-accelerate? false :repair/multiple-assets? true :repair/first-cost 1 :repair/additional-cost-per-step 1
                             :repair/asset-uses-ruling-rating? true :repair/faction-average-extremes? true) ?facts])
             (and [(= ?name "Sell Asset")]
                  [(hash-map :sale/divisor 2 :sale/rounding :rounding/down) ?facts])
             (and [(= ?name "Seize Planet")]
                  [(hash-map :seize/grants :faction-tag/planetary-government :seize/occupation-turns 3
                             :seize/minimum-visible-assets 1 :seize/blocks-other-actions? true
                             :seize/destroy-unstealthed-opposition? true :seize/continue-next-turn? true) ?facts])
             (and [(= ?name "Use Asset Ability")]
                  [(hash-map :faction-action/use-rule :swn.rule/using-assets :ability/minimum-assets 1) ?facts]))
           [(assoc ?facts :db/ident ?id :faction-action/name ?name :section/page ?page :faction-action/turn :swn.rule/faction-turn
                   :faction-action/description ?description) ?entry]]
         (faction-sections db)
         #"([A-Z][a-z]+(?: [A-Z][A-Za-z/]+)*): (.*?)(?= [A-Z][a-z]+(?: [A-Z][A-Za-z/]+)*: |\z)"))
         :db/ident :swn.catalog/faction-actions))

(defn special-asset-attacks
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [218 219] :query/kind :entities
   :resource/kind :collection :resource/entity :asset :resource/name "Cunning Assets"}
  [db]
  (resource #'special-asset-attacks :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...]
           :where
           [(get ?row :attack/special?) ?special]
           [(true? ?special)]
           [(get ?row :asset/name) ?name]
           (or-join [?name ?facts]
             (and [(= ?name "Informers")]
                  [(hash-map :attack/target-asset-required? false :attack/reveal-stealthed-on-world? true) ?facts])
             (and [(= ?name "Lobbyists")]
                  [(hash-map :permission/withdraw-on-success? true :permission/retry-next-turn? true) ?facts])
             (and [(= ?name "Seductress")]
                  [(hash-map :move/hexes 1 :attack/damage 0 :attack/reveal-other-stealthed-on-world? true
                             :defense/allowed-attacker-type "Special Forces") ?facts])
             (and [(= ?name "Transport Lockdown")]
                  [(hash-map :transport/extra-cost "1d4" :transport/wait-turns 1) ?facts])
             (and [(= ?name "Treachery")]
                  [(hash-map :attack/lose-attacker? true :attack/gain-credits 5
                             :attack/capture-target? true :attack/ignore-rating-requirement? true) ?facts]))
           [(get ?row :db/ident) ?id]
           [(assoc ?facts :attack/asset ?id) ?entry]]
         (:collection/items (asset-combat db)))))

(defn faction-tag-assets
  "Assets granted outside the ordinary rating tables."
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [224 225] :query/kind :entities
   :resource/kind :collection :resource/entity :asset :resource/name "Faction Tags"}
  [db]
  (resource #'faction-tag-assets :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?tag ...] ?stats ?ability ?id
           :where
           [(get ?tag :db/ident) ?tag-id]
           [(get ?tag :faction-tag/effect) ?text]
           [(re-find ?stats ?text) [_ ?name ?category ?rating ?hp ?cost ?tl ?attack ?defense ?damage ?counter]]
           [(re-find ?ability ?text) [_ ?extra ?first ?second]]
           [(str ?category " " ?name) ?label]
           [(?id "asset" ?label) ?key]
           [(?id "faction" ?attack) ?attacker]
           [(?id "faction" ?defense) ?defender]
           [(parse-long ?rating) ?level]
           [(parse-long ?hp) ?health]
           [(parse-long ?cost) ?price]
           [(parse-long ?tl) ?tech]
           [(hash-set ?first ?second) ?types]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "faction" ?category) ?rating-key]
           [(hash-map :db/ident ?key :asset/name ?name :asset/category ?rating-key
                      :asset/requires-tag ?tag-id :asset/type-options ?types :asset/rating ?level
                      :asset/hp ?health :asset/cost ?price :asset/tl ?tech
                      :asset/can-attack? true :asset/can-counter? true
                      :attack/rating ?attacker :defense/rating ?defender
                      :damage/dice ?damage :counter/dice ?counter
                      :asset/extra-die ?extra :asset/extra-die-per-turn 1
                      :asset/extra-die-uses #{:roll/attack :roll/defense}) ?entry]]
         (:collection/items (faction-tags db))
         #"(?s)can buy the (.*?) asset.*?requiring (\w+) (\d+) .*?of (\d+) HP, (\d+) FacCred cost, tech level (\d+).*?Attack of (\w+) vs\. (\w+)/(\dd\d+) damage and a Counterattack of (\dd\d+)"
         #"(?s)Once per turn.*?extra (d\d+) on an attack or defense.*?either a (.*?) or (.*?), determined"
         label-ident)))

(defn example-faction-assets
  "Join the printed holdings to an asset by name, department and rating."
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [227 227] :query/kind :entities
   :resource/kind :collection :resource/entity :holding :resource/name "Example Factions"}
  [db]
  (assoc (resource #'example-faction-assets :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?example ...] [?asset ...] ?split ?line
           :where
           [(get ?example :db/ident) ?owner]
           [(get ?example :faction/tag) ?tag-id]
           [(get ?example :faction/assets) ?raw]
           [(clojure.string/split ?raw ?split) [?label ...]]
           [(re-matches ?line ?label) [_ ?name ?printed ?n]]
           [(get {"Forces" "Force"} ?printed ?printed) ?category-label]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "faction" ?category-label) ?category]
           [(parse-long ?n) ?rating]
           [(get ?asset :asset/category) ?category]
           [(get ?asset :asset/name) ?name]
           [(get ?asset :asset/rating) ?rating]
           [(get ?asset :db/ident) ?id]
           [(get ?asset :asset/requires-tag ?tag-id) ?required]
           [(= ?tag-id ?required)]
           [(hash-map :holding/faction ?owner :holding/label ?label
                      :holding/asset ?id) ?entry]]
         (example-factions-source db)
         (concat (for [row (:table/rows (faction-assets-source db))]
                   (assoc row :db/ident (:row/asset row)
                              :asset/category (label-ident "faction" (:asset/category row))))
                 (:collection/items (faction-tag-assets db)))
         #", | and " #"(.+?)/\s*(\w+) (\d+)"))
         :db/ident :swn.catalog/example-faction-assets))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (faction-sections db)

  (faction-prose (faction-sections db) 217 "Faction Goals" 4)

  (factions-rules db)

  (faction-asset-rules db)

  (faction-special-cases-rules db)

  (buying-assets-rules db)

  (using-assets-rules db)

  (bases-of-influence-rules db)

  (faction-goal-rules db)

  (faction-advancement-rules db)

  (faction-creation-rules db)

  (pc-faction-rules db)

  (faction-adventures-rules db)

  (faction-goals db)

  (faction-ratings db)

  (faction-assets-source db)

  (faction-assets db)

  (asset-combat db)

  (faction-tags db)

  (example-factions-source db)

  (example-factions db)

  (faction-turn-rules db)

  (faction-actions db)

  (special-asset-attacks db)

  (faction-tag-assets db)

  (example-faction-assets db)

  (d/close conn))
