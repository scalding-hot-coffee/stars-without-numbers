(ns com.shc.stars-without-numbers.resources
  "Project a single PDF snapshot into a complete, queryable edition."
  (:require [com.shc.edn-schema.core :as schema]
            [com.shc.stars-without-numbers.chapters :as chapters]))

(defn extract [db]
  (mapv #(% db) (chapters/query-vars {})))

;; These fields name entities. Other keywords can be units, field names or
;; categories. Ordered vectors (including quick actions) keep their positions.
(def reference-attributes
  #{:ability/class :ability/eligible-skills :action/attribute :action/attribute-group
    :action/exchange-for :action/rule :action/skills :adaptation/disciplines
    :advancement/modifier-per-die :advancement/psychic-classes :ambush/attacker-attribute
    :ambush/attacker-skill :ambush/defender-attribute :ambush/defender-skill
    :ambush/surprised-actions :apportation/accompany-with :apportation/extra-action
    :apportation/hit-bonus-skill :apportation/resisting-target-hit-skill
    :apportation/save-penalty-skill :armor/bonus-skill :armory/attack-skill :armory/modifiers
    :asset/ref :asset/requires-tag :attack/action :attack/bonus-skill :attack/requires
    :attribute-group/attributes :attribute/target :background/free-action :check/attribute
    :check/skill :class/hp-modifier :cloak/attribute :cloak/opposed-skill
    :combat-action/summary-action :combat-action/type :command/gain-skill
    :command/next-turn-penalty-skill :concealment/draw-action :conversion/luck-save
    :conversion/monoblade :crisis/accept :damage/default-bonus-skills :damage/skill
    :disarm/action :disarm/attributes :discipline/core :discipline/skill :dislocation/locations
    :drone/action :drone/additional-links-skill :drone/alert-requires :drone/attribute
    :drone/best-skill-from :drone/charge :drone/command-action :dual-wield/skills
    :encumbrance/attribute :execution/attribute :execution/save :execution/skill
    :first-aid/skill :focus-benefit/focus :focus-bonus/advancement-rule
    :focus-bonus/creation-rule :focus-bonus/focus :focus-bonus/skills :focus-choice/focus
    :focus-choice/skill :focus/excluded-classes :focus/required-classes
    :follower/hit-bonus-skill :follower/morale-skill :grenade/save :grenade/skills
    :hack/duration-skill :hacking/control-bonus-skill :hacking/prepared-action
    :hazard/attribute :hazard/save :hazard/skill :holding/asset :holding/tag :implant/action
    :implant/toggle-action :initiative/attribute :initiative/exception-focus
    :maintenance/modifiers :maintenance/skill :miss/excluded-skill :miss/skill :mod/action
    :mount/nose-skill-with-approval :mount/requires :mount/skill :movement/possible-check
    :optimization/attributes :pavis/allies-action :poison/treatment-attribute
    :poison/treatment-skill :poison/usual-save :psychic/best-modifier-from
    :puppetry/control-action :purification/attribute :purification/resistance-check
    :radiation/attribute :receipt/replacement :reconstruction/choice
    :recovery/tl2-or-lower-save :reload/action :reload/arrow-action :repair/hp-per-day-skill
    :repair/skill :request/attribute :request/skill :save/against :save/best-modifier-from
    :save/default :sensor/add-skill :sensor/attribute :sensor/skill :ship-action/timing
    :ship/crisis-action :shock/bonus-skill :shock/skill :shove/gm-alternative :shove/hit-skill
    :shove/opposed-skills :slip/driver-attribute :slip/driver-difficulty-skill
    :slip/driver-skill :stabilize/action :stabilize/automatic :stabilize/best-modifier-from
    :stabilize/skill :stowed/retrieve-action :strain/maximum-attribute
    :stutterjump/negation-action :suppression/save :surge/save-penalty-skill
    :suspension/release :suspension/release-with-save :table/action :technique-effect/technique
    :technique-level/technique :technique/action :technique/augments :technique/discipline-ref
    :technique/required-skill-options :technique/requires :technique/save
    :thermokinesis/lift-limit :thrown/incompatible-focus :torching/action
    :torching/consequences :torching/feral-attribute :toxin/save :trade/bargainer
    :trade/opponent :trade/skill :training/advancement-rule :training/excluded-picks
    :travel/opposing-attribute :travel/opposing-skill :travel/wanted-check-attribute
    :travel/wanted-check-skill :unarmed/add-damage-skill :vacuum/rounds-modifier
    :vehicle/destruction-save :warrior/action :weapon/attributes :weapon/draw-action
    :weapon/holster-action :weapon/integral-projector :weapon/sheathe-action :withdrawal/action})

(defn prepare [records]
  (let [names (map :resource/query records)]
    (when-not (and (vector? records) (seq records) (every? symbol? names) (apply distinct? names))
      (throw (ex-info "Expected a vector of resources with distinct query symbols" {})))
    (schema/prepare records {:identity-key :db/ident
                             :reference-attributes reference-attributes})))
