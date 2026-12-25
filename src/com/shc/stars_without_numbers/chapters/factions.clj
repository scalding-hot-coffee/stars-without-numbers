(ns com.shc.stars-without-numbers.chapters.factions
  (:require [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource prose table label-ident cell-value running-head chapter-rules
                     stat-table]]))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn))))

;;; Factions

(defn factions-rules
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [211 229] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Factions"}
  [db]
  (resource #'factions-rules :sections/items
            (chapter-rules db #"(?ms)^(FACTIONS\n.*?)^GAME MASTER RESOURCES$" 211
                           (str "FACTIONS|Using Factions in Your Game|Factions, Assets, and Turns|Defining a Faction|"
                                "Faction Assets|The Faction Turn|Acting During A Turn|Faction Actions|"
                                "Handling Special Cases|Buying and Using Assets|Using Faction Assets|Bases of Influence|"
                                "Faction Goals|Raising Faction Stats|Cunning Assets|Force Assets|"
                                "Eliminating Force Assets|Wealth Assets|Faction Tags|Factions In Your Campaign|"
                                "Creating PC Factions|Adventures and Factions|Example Factions|An Example of Faction Play|"
                                "Turn One|Turn Two|Turn Three"))))

(comment
  (factions-rules db))

(defn faction-ratings
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [217 217] :query/kind :table
   :resource/kind :table :table/kind :lookup :resource/entity :faction}
  [db]
  (resource #'faction-ratings
      (stat-table db :lookup ["Rating" "XP Cost" "Hit Point Value"]
                  #"(?m)^(\d+) (\S+) (\d+)\h*$"
                  [:faction/rating :faction/xp-cost :faction/hit-point-value])))

(comment
  (faction-ratings db))

(defn faction-assets
  "All three asset categories. Keep unpriced and exceptional assets."
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [219 223] :query/kind :table
   :resource/kind :table :table/kind :reference :resource/entity :asset}
  [db]
  (resource #'faction-assets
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
               [(str ?category " " ?name) ?label]
               [(com.shc.stars-without-numbers.chapters.shared/label-ident "asset" ?label) ?ident]
               [(hash-map :asset/ref ?ident :asset/category ?category :asset/rating ?rating :asset/name ?name
                          :asset/hp ?hp :asset/cost ?cost :asset/tl ?tl :asset/type ?type
                          :asset/attack ?attack :asset/counter ?counter :asset/note ?code) ?entry]]
             db #"(?m)^(Cunning|Force|Wealth) (\d)\n((?:.+ [\d*-]+ [\d*]+ \d .+\n)+)"
             #"(?m)^(.+?) ([\d*-]+) ([\d*]+) (\d) (Special Forces|Logistics Facility|Special|Facility|Starship|Spaceship|Military Unit|Tactic|Vehicle|Extended Theater) (.+?) (None|Special|\dd\d+(?:[+-]\d)?(?: damage\.?)?(?: \*)?)([ ASP,-]*)$"
             cell-value))))

(comment
  (faction-assets db))

(defn asset-combat
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [219 223] :query/kind :entities
   :resource/kind :collection :resource/entity :asset :resource/name "Asset"}
  [db]
  (resource #'asset-combat :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] ?contest ?damage ?id
           :where
           [(get ?row :asset/note) ?codes]
           [(clojure.string/includes? ?codes "A") ?action]
           [(clojure.string/includes? ?codes "P") ?permission]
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
           [(get ?row :asset/ref) ?ident]
           [(dissoc ?row :asset/ref) ?base]
           [(merge ?base ?offense ?response) ?asset]
           [(assoc ?asset :db/ident ?ident :asset/special-action? ?action :asset/permission-required? ?permission
                   :asset/special-feature-or-cost? ?special) ?entry]]
         (:table/rows (faction-assets db))
         #"(?i)(\w+) vs\.? (\w+),? (\d+d\d+(?:[+-]\d+)?|special)(?: damage)?(?: \*)?"
         #"^(\d+d\d+(?:[+-]\d+)?)" label-ident)))

(comment
  (asset-combat db))

(defn faction-tags
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [224 225] :query/kind :entities
   :resource/kind :collection :resource/entity :faction-tag
   :resource/name "Faction Tags"}
  [db]
  (resource #'faction-tags :collection/items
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
                    [(hash-map :purchase/starts-stealthed? true) ?facts])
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
                    [(hash-map :goal/name "Peaceable Kingdom" :goal/dice "1d6" :goal/minimum-roll 4 :goal/bonus-xp 1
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
           #"(?ms)^([A-Z]\w*(?: [A-Z]\w+)*)\n(.*?)^Effect: (.*?)(?=^[A-Z]\w*(?: [A-Z]\w+)*$|\z)" prose)))

(comment
  (faction-tags db))

(defn example-factions
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [227 227] :query/kind :entities
   :resource/kind :collection :resource/entity :faction
   :resource/name "Example Factions"}
  [db]
  (resource #'example-factions :collection/items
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
                        :faction/hit-points ?health :faction/assets ?assets :faction/tags ?tags) ?entry]]
           db #"(?ms)^Example Factions\n(.*?)^228•"
           #"(?ms)^([A-Z][A-Za-z ]+)\n(.*?)^Attributes: Force (\d+), Cunning (\d+), Wealth (\d+)\nHit Points: (\d+)\nAssets: (.*?)^Tags: ([^\n]+)" prose)))

(comment
  (example-factions db))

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
                          :goal/abandon-forfeits #{:turn/actions :turn/income}) ?rule]]
             (:sections/items (factions-rules db)))]
    (when-not rule (throw (ex-info "Missing The Faction Turn" {:page 213})))
    (resource #'faction-turn-rules rule)))

(comment
  (faction-turn-rules db))

(defn faction-actions
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [214 215] :query/kind :entities
   :resource/kind :collection :resource/entity :faction-action :resource/name "Faction Actions"}
  [db]
  (resource #'faction-actions :collection/items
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
                  [(hash-map :attack/known-target? true :attack/same-world? true
                             :attack/per-asset-per-turn 1 :attack/dice "1d10" :defense/dice "1d10"
                             :attack/tie #{:attack/damage :counter/damage}) ?facts])
             (and [(= ?name "Buy Asset")]
                  [(hash-map :purchase/quantity 1 :purchase/locations #{:location/homeworld :location/base}
                             :purchase/active-next-turn? true) ?facts])
             (and [(= ?name "Change Homeworld")]
                  [(hash-map :move/requires-base? true :move/base-turns 1 :move/turns-per-hex 1
                             :move/blocks-other-actions? true) ?facts])
             (and [(= ?name "Expand Influence")]
                  [(hash-map :expand/minimum-other-assets 1 :expand/dice "1d10" :expand/rating :faction/cunning
                             :expand/free-attack-on-tie-or-loss? true) ?facts])
             (and [(= ?name "Refit Asset")]
                  [(hash-map :refit/same-type? true :refit/pay-positive-difference? true
                             :refit/combat-next-turn? true) ?facts])
             (and [(= ?name "Repair Asset/Faction")]
                  [(hash-map :repair/first-cost 1 :repair/additional-cost-per-step 1
                             :repair/asset-uses-ruling-rating? true :repair/faction-average-extremes? true) ?facts])
             (and [(= ?name "Sell Asset")]
                  [(hash-map :sale/divisor 2 :sale/rounding :rounding/down) ?facts])
             (and [(= ?name "Seize Planet")]
                  [(hash-map :seize/destroy-unstealthed-opposition? true :seize/continue-next-turn? true) ?facts])
             (and [(= ?name "Use Asset Ability")]
                  [(hash-map :ability/minimum-assets 1) ?facts]))
           [(assoc ?facts :db/ident ?id :faction-action/name ?name :source/page ?page
                   :faction-action/description ?description) ?entry]]
         (:sections/items (factions-rules db))
         #"([A-Z][a-z]+(?: [A-Z][A-Za-z/]+)*): (.*?)(?= [A-Z][a-z]+(?: [A-Z][A-Za-z/]+)*: |\z)")))

(comment
  (faction-actions db))

(defn special-asset-attacks
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [218 219] :query/kind :entities
   :resource/kind :collection :resource/entity :asset :resource/name "Cunning Assets"}
  [db]
  (resource #'special-asset-attacks :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?row ...] [?section ...] ?pattern
           :where
           [(get ?row :attack/special?) ?special]
           [(true? ?special)]
           [(get ?section :section/title) ?title]
           [(= ?title "Cunning Assets")]
           [(get ?section :section/paragraphs) ?paragraphs]
           [(clojure.string/join " " ?paragraphs) ?text]
           [(re-seq ?pattern ?text) [[_ ?heading ?description]]]
           [(get {"Seductresses" "Seductress"} ?heading ?heading) ?name]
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
           [(merge ?row ?facts) ?asset]
           [(get ?row :db/ident) ?id]
           [(dissoc ?asset :db/ident) ?details]
           [(assoc ?details :asset/ref ?id :asset/heading ?heading :asset/description ?description) ?entry]]
         (:collection/items (asset-combat db)) (:sections/items (factions-rules db))
         #"([A-Z][a-z]+(?: [A-Z][a-z]+)*) ?: (.*?)(?= [A-Z][a-z]+(?: [A-Z][a-z]+)* ?: |\z)")))

(comment
  (special-asset-attacks db))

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
           [(hash-map :db/ident ?key :asset/name ?name :asset/category ?category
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

(comment
  (faction-tag-assets db))

(defn example-faction-assets
  "Join the printed holdings to an asset by name, department and rating."
  {:query/book :stars-without-number :query/chapter :factions
   :query/pages [227 227] :query/kind :entities
   :resource/kind :collection :resource/entity :holding :resource/name "Example Factions"}
  [db]
  (resource #'example-faction-assets :collection/items
    (d/q '[:find (distinct ?entry) .
           :in [?example ...] [?asset ...] [?tag ...] ?split ?line
           :where
           [(get ?example :db/ident) ?owner]
           [(get ?example :faction/name) ?faction]
           [(get ?example :faction/tags) ?tag-name]
           [(get ?tag :faction-tag/name) ?tag-name]
           [(get ?tag :db/ident) ?tag-id]
           [(get ?example :faction/assets) ?raw]
           [(clojure.string/split ?raw ?split) [?label ...]]
           [(re-matches ?line ?label) [_ ?name ?printed ?n]]
           [(get {"Forces" "Force"} ?printed ?printed) ?category]
           [(parse-long ?n) ?rating]
           [(get ?asset :asset/category) ?category]
           [(get ?asset :asset/name) ?name]
           [(get ?asset :asset/rating) ?rating]
           [(get ?asset :db/ident) ?id]
           [(get ?asset :asset/requires-tag ?tag-id) ?required]
           [(= ?tag-id ?required)]
           [(hash-map :holding/faction ?owner :faction/name ?faction :holding/tag ?tag-id :holding/label ?label
                      :holding/asset ?id) ?entry]]
         (:collection/items (example-factions db))
         (concat (:collection/items (asset-combat db)) (:collection/items (faction-tag-assets db)))
         (:collection/items (faction-tags db)) #", | and " #"(.+?)/\s*(\w+) (\d+)")))

(comment
  (example-faction-assets db))

(comment
  (d/close conn))
