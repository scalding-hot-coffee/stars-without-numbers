(ns com.shc.stars-without-numbers.resources
  "Project a single PDF snapshot into a complete, queryable edition."
  (:require [datalevin.core :as d]
            [com.shc.edn-schema.core :as schema]
            [com.shc.stars-without-numbers.chapters :as chapters]))

(defn extract [db]
  (mapv #(% db) (chapters/query-vars {})))

;; These fields name entities. Other keywords can be units, field names or
;; categories. Ordered vectors (including quick actions) keep their positions.
(def reference-attributes
  #{:ability/action :ability/advancement-rule :ability/class :ability/combat-action
    :ability/creation-rule :ability/cyberware :ability/eligible-skills :ability/equipment-mod
    :ability/focus :ability/partial-classes :ability/requires-ability :ability/technique
    :action/attribute :action/attribute-group :action/exchange-for :action/ref :action/rule
    :action/skills :adaptation/disciplines :advancement/modifier-per-die
    :advancement/psychic-classes :ambush/attacker-attribute :ambush/attacker-skill
    :ambush/defender-attribute :ambush/defender-skill :ambush/surprised-actions
    :ammunition/weapon :apportation/accompany-with :apportation/extra-action
    :apportation/hit-bonus-skill :apportation/resisting-target-hit-skill
    :apportation/save-penalty-skill :armor/bonus-skill :armory/attack-skill :armory/modifiers
    :asset/ref :asset/requires-tag :attack/action :attack/bonus-skill :attack/during
    :attack/options :attack/requires :attribute-group/attributes :attribute/target
    :background/free-action :bay/ship :check/attribute :check/skill :class/abilities
    :class/hp-modifier :class/ref :cloak/attribute :cloak/opposed-skill
    :combat-action/abilities :combat-action/summary-action :combat-action/type
    :command/gain-skill :command/next-turn-penalty-skill :conversion/luck-save
    :conversion/monoblade :crew/no-npc-save :crisis/accept :crisis/save
    :cyberware/abilities :damage/default-bonus-skills :damage/skill :disarm/action
    :disarm/attributes :discipline/core :discipline/rule :discipline/skill :dislocation/locations :drone/action
    :drone/additional-links-skill :drone/alert-requires :drone/attribute :drone/best-skill-from
    :drone/charge :drone/command-action :dual-wield/skills :encumbrance/attribute
    :execution/attribute :execution/save :execution/skill :faction/tag :first-aid/skill
    :focus-choice/focus :focus-choice/ref :focus-choice/skill :focus/abilities :focus/excluded-classes
    :focus/required-classes :follower/hit-bonus-skill :follower/morale-skill :grenade/save
    :grenade/skills :hack/duration-skill :hacking/control-bonus-skill :hacking/prepared-action
    :hazard/attribute :hazard/save :hazard/skill :healing/add-skill :holding/asset
    :holding/faction :homeworld/inherits :implant/toggle-action
    :initiative/attribute :initiative/exception-focus :installation/component :item/ref
    :maintenance/modifiers :maintenance/skill :mishap/recheck :miss/excluded-skill :miss/skill
    :mod/abilities :mod/action :mount/nose-skill-with-approval :mount/requires :mount/skill
    :movement/possible-check :optimization/attributes :poison/treatment-attribute
    :poison/treatment-skill :poison/usual-save :psychic/best-modifier-from :psychic/selection
    :purchase/granted-asset :purification/attribute :purification/resistance-check
    :radiation/attribute :receipt/replacement :reconstruction/choice
    :recovery/tl2-or-lower-save :reload/action :reload/arrow-action :repair/hp-per-day-skill
    :repair/skill :request/attribute :request/skill :row/armor :row/asset :row/background
    :row/class :row/crisis :row/cyberware :row/drone :row/drone-fitting :row/equipment
    :row/hull :row/npc :row/ship-defense :row/ship-fitting :row/ship-weapon :row/skill
    :row/weapon :row/world-tag :save/against :save/best-modifier-from :save/default
    :sensor/add-skill :sensor/attribute :sensor/skill :ship-action/timing :ship/hull
    :shock/bonus-skill :shock/skill :shove/gm-alternative :shove/hit-skill
    :shove/opposed-skills :slip/driver-attribute :slip/driver-difficulty-skill
    :slip/driver-skill :stabilize/action :stabilize/automatic :stabilize/best-modifier-from
    :stabilize/skill :stim/unwilling-save :stowed/retrieve-action :strain/maximum-attribute :strain/rule :section/rule
    :suppression/save :surge/save-penalty-skill :suspension/release
    :suspension/release-with-save :table/action :technique/action :technique/augments
    :technique/discipline-ref :technique/required-skill-options :technique/requires
    :technique/save :thermokinesis/lift-limit :thrown/incompatible-focus :torching/action
    :torching/consequences :torching/feral-attribute :toxin/save :trade/bargainer
    :trade/opponent :trade/skill :training/advancement-rule :training/excluded-picks
    :travel/opposing-attribute :travel/opposing-skill :travel/wanted-check-attribute
    :travel/wanted-check-skill :unarmed/add-damage-skill :vacuum/rounds-modifier
    :vehicle/destruction-save :vehicle/ref :weapon/attributes :weapon/integral-projector})

(defn prepare [records]
  (let [names (map :resource/query records)]
    (when-not (and (vector? records) (seq records) (every? symbol? names) (apply distinct? names))
      (throw (ex-info "Expected a vector of resources with distinct query symbols" {})))
    (schema/prepare records {:identity-key :db/ident
                             :reference-attributes reference-attributes})))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (def records (extract db))

  (update-vals (prepare records) count)

  (d/close conn))
