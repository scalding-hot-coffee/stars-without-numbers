(ns com.shc.stars-without-numbers.resources
  "Project a single PDF snapshot into a complete, queryable edition."
  (:require [datalevin.core :as d]
            [com.shc.edn-schema.core :as schema]
            [com.shc.stars-without-numbers.chapters :as chapters]))

(defn extract [db]
  (mapv #(% db) (chapters/query-vars {})))

(defn chapter-loaders
  "Group only query Vars. Each zero-argument function extracts a fresh chapter
   from the same PDF snapshot. Book and chapter together define the batch."
  ([db] (chapter-loaders db {}))
  ([db criteria]
   (let [group #(mapv (meta %) [:query/book :query/chapter])]
     (mapv (fn [queries] (fn [] (mapv #(% db) queries)))
           (partition-by group (sort-by group (chapters/query-vars criteria)))))))

;; These fields name entities. Other keywords can be units, field names or
;; categories. Ordered vectors (including quick actions) keep their positions.
(def reference-attributes
  #{:step/equipment :step/selection :row/focus-table :training/action :training/quick-alternative
    :mod/redesign
    :ability/action :ability/advancement-rule :ability/class :ability/combat-action
    :ability/creation-rule :ability/cyberware :ability/eligible-skills :ability/equipment-mod
    :ability/focus :ability/partial-classes :ability/requires-ability :ability/technique
    :ac/bonus-skill :action/attribute :action/attribute-group :action/exchange-for :action/rule
    :action/skills :adaptation/disciplines :advancement/modifier-per-die
    :advancement/psychic-classes :advancement/ratings :advancement/rule :advancement/save-rule
    :ambush/attacker-attribute :ambush/attacker-skill :ambush/defender-attribute
    :ambush/defender-skill :ambush/surprised-actions :ammo/item :ammunition/weapon
    :apportation/accompany-with :apportation/extra-action :apportation/hit-bonus-skill
    :apportation/resisting-target-hit-skill :apportation/save-penalty-skill :armor/attribute
    :armor/bonus-skill :armor/category :armor/improvement-skill :armor/inherits
    :armor/power-cell :armor/rule :armor/vacc-suit :armory/attack-skill :armory/modifiers
    :artifact/action :artifact/base-armor :artifact/base-weapon :artifact/melee-weapon
    :artifact/save :artifact/skill :artifact/skills :asset/action :asset/base-exception
    :asset/base-rule :asset/quality :asset/requires-tag :asset/rule :asset/table :attack/action
    :attack/asset :attack/bonus-skill :attack/during :attack/modifiers :attack/options
    :attack/requires :attack/rule :attribute-group/attributes :attribute/target
    :background/free-action :base/action :bay/ship :blast/save :blast/shape-skill
    :bundle/example-cell :burst/rule :check/attribute :check/attributes :check/difficulties
    :check/rule :check/skill :class/abilities :class/hp-modifier :cloak/attribute
    :cloak/opposed-skill :club-up/pistol-weapon :club-up/rifle-weapon :combat-action/abilities
    :combat-action/cost :combat-action/summary-action :combat-action/timing :command/gain-skill
    :command/next-turn-penalty-skill :command/round :command/rule :construction/defenses
    :construction/fittings :construction/hulls :construction/maintenance :construction/weapons
    :conversion/effort-rule :conversion/focus-rule :conversion/luck-save
    :conversion/maintenance-rule :conversion/monoblade :conversion/skill
    :crew/excluded-life-support :crew/medbay :crew/no-npc-save :crisis/accept
    :crisis/exceptions :crisis/response :crisis/rule :crisis/save :crisis/table
    :cyberware/abilities :cyberware/rule :damage/default-bonus-skills :damage/skill
    :detection/modifiers :disarm/action :disarm/attributes :discipline/core :discipline/rule
    :discipline/skill :dislocation/locations :drill/mishaps :drill/modifiers :drill/transit
    :drone/additional-links-skill :drone/alert-requires :drone/attribute :drone/best-skill-from
    :drone/charge :drone/combat-rule :drone/command-action :drone/control-link
    :drone/integral-fitting :drone/piloting :drone/power-cell :drone/repair-rule
    :drone/spot-attribute :drone/spot-skill :dual-wield/skills :encumbrance/attribute
    :encumbrance/move :encumbrance/rule :energy/recharge-cell :energy/rule :equipment/action
    :equipment/common-description :equipment/packing-rule :equipment/power-cell
    :equipment/variant-of :execution/attribute :execution/rule :execution/save :execution/skill
    :expand/free-attack :experience/thresholds :expert-system/fix-skill :expert-system/table
    :faction-action/base-rule :faction-action/purchase-rule :faction-action/special-cases
    :faction-action/turn :faction-action/use-rule :faction-tag/goal :faction/government
    :faction/tag :falling/cell :falling/rule :feed/compatible-cell :feed/connect-action
    :first-aid/skill :fist-weapon/incompatible-focus :fist-weapon/options :fist-weapon/skill
    :fitting/rule :focus-choice/focus :focus-choice/skill :focus/abilities
    :focus/excluded-classes :focus/origin-rule :focus/required-classes
    :follower/hit-bonus-skill :follower/morale-skill :goal/action :goal/forbidden-action
    :goal/options :goal/quality :grenade/rule :grenade/save :grenade/skills
    :hacking/control-action :hacking/control-bonus-skill :hacking/environment
    :hacking/line-shunts :hacking/prepared-action :hacking/probe :hacking/protocol-skill
    :hacking/protocols :hacking/repeat-modifier :hacking/rule :hacking/rush-modifier
    :hacking/rushed-action :hacking/shunt-item :hacking/terminal-action :hazard/attribute
    :hazard/equipment :hazard/save :hazard/skill :healing/add-skill :heavy/energy-cell
    :heavy/rule :hold/release-action :holding/asset :holding/faction :homeworld/inherits
    :hull/common-description :hull/demo-charge-exception :hull/rule :hull/speed-check-skill
    :implant/built-in-equipment :implant/condition-rules :implant/toggle-action
    :improvement/rule :initiative/attribute :initiative/exception-focus :injury/rule
    :installation/component :item/definition :leap/action :legality/report :legality/skills
    :maintenance/attributes :maintenance/score-rule :maintenance/skill :maintenance/toolbox
    :medical/patch :medical/skill :mishap/disabled-drive-outcome :mishap/recheck
    :miss/excluded-skill :miss/skill :mod/abilities :mod/action :mod/installation :mod/limits
    :mod/maintenance :mod/skill :mod/workshop-fitting :morale/rule
    :mount/nose-skill-with-approval :mount/requires :mount/skill :mount/vehicle
    :movement/possible-check :movement/withdrawal :npc/armor-category :npc/save-rule
    :optimization/attributes :origin/required-classes :packing/open-action
    :packing/ready-action :person/default-deal-outcome :person/hook :person/initial-manner
    :person/motivation :person/power :person/want :place/civilized-ongoings :place/hazard
    :place/reward :place/wilderness-ongoings :poison/base-rule :poison/revival-rule
    :poison/table :problem/conflict :problem/restraint :problem/twist :prone/modifiers
    :protection/equipment :psychic/best-modifier-from :psychic/selection :purchase/action
    :purchase/base :purchase/granted-asset :purchase/permission :purification/attribute
    :purification/condition-rules :purification/resistance-check :pursuit/lock :pursuit/travel
    :radiation/attribute :radiation/rule :radiation/weak-source-protection :range/rule
    :receipt/replacement :reconstruction/choice :recovery/low-tech-bonus-skill
    :recovery/tl2-or-lower-save :reload/action :reload/arrow-action :reload/combat-action
    :reload/exception :repair/hp-per-day-skill :repair/parts :repair/skill :request/attribute
    :request/skill :reward/base-award :row/armor :row/asset :row/background :row/class
    :row/crisis :row/cyberware :row/drone :row/drone-fitting :row/duration :row/equipment
    :row/hacking-action :row/hull :row/lens :row/mishap :row/npc :row/onset :row/poison-effect
    :row/rule :row/ship-defense :row/ship-fitting :row/ship-weapon :row/skill :row/table
    :row/vehicle :row/weapon :row/world-tag :row/world-type :save/against
    :save/best-modifier-from :save/default :scanning/upgrade :score/attribute :section/action
    :section/alien-origin :section/background :section/catalog :section/class
    :section/combat-action :section/discipline :section/focus :section/lens :section/rule
    :section/sequence :section/table :section/technique :section/world-tag
    :sector/faction-creation-rule :sector/placement-rule :seize/grants :sensor/add-skill
    :sheet/attribute :sheet/rule :sheet/save :sheet/sequence :sheet/skill
    :sensor/attribute :sensor/skill :service/vehicle :shield/rule :ship-action/timing
    :ship-attack/best-attribute :ship-attack/fighter-alternative :ship-attack/luck
    :ship-attack/qualities :ship-attack/rule :ship-attack/skill
    :ship-fitting/common-description :ship-round/attributes :ship-round/limited-abilities
    :ship-weapon/rule :ship/hull :ship/maintenance :shock/bonus-skill :shock/rule :shock/skill
    :shove/gm-alternative :shove/hit-skill :shove/opposed-skills :slip/driver-attribute
    :slip/driver-difficulty-skill :slip/driver-skill :slot/focus-choice :slot/training
    :slug/rule :sniper/rule :spending/base-rule :stabilize/action :stabilize/automatic
    :stabilize/best-modifier-from :stabilize/equipment :stabilize/last-chance-save
    :stabilize/skill :stim/attack-rule :stim/effort-rule :stim/morale-rule :stim/rule
    :stim/shoot-attribute :stim/shoot-skill :stim/skill :stim/unwilling-save :stowed/retrieval
    :strain/maximum-attribute :strain/rule :suit-ripper/target :suppression/rule
    :suppression/save :surge/save-penalty-skill :suspension/release
    :suspension/release-with-save :table/action :table/class :technique/action
    :technique/augments :technique/discipline :technique/required-skill-options
    :technique/requires :technique/save :thermokinesis/lift-limit :thrown/incompatible-focus
    :torching/action :torching/consequences :torching/feral-attribute :torching/table
    :toxin/save :trade/bargainer :trade/opponent :trade/skill :training/advancement-rule
    :training/excluded-picks :travel/opposing-attribute :travel/opposing-skill
    :travel/wanted-check-attribute :travel/wanted-check-skill :turn/actions-catalog :turn/goals
    :unarmed/rule :vacuum/rounds-modifier :vehicle/chase-skill :vehicle/combat-rule
    :vehicle/demolition-charge :vehicle/destruction-save :vehicle/power-cell
    :vi/excluded-classes :vi/fix-skill :vi/graft-attribute :vi/power-cell :vi/program-skill
    :vi/repair-parts :vi/repeat-zero-save :weapon/attributes :weapon/family
    :weapon/integral-projector :weapon/skill :world-type/shared-description
    :world-type/technology :world/points-table :world/table :world/tag-rule :world/tag-table})

(def options {:identity-key :db/ident :reference-attributes reference-attributes})

(defn prepare [records]
  (let [names (map :resource/query records)]
    (when-not (and (vector? records) (seq records) (every? symbol? names) (apply distinct? names))
      (throw (ex-info "Expected a vector of resources with distinct query symbols" {})))
    (schema/prepare records options)))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  ((first (chapter-loaders db)))

  (def records (extract db))

  (update-vals (prepare records) count)

  (d/close conn))
