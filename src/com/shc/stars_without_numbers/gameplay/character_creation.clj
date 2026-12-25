(ns com.shc.stars-without-numbers.gameplay.character-creation
  "Read published rules with a character in progress. Pass {} before making choices.
   Attributes and skills are maps from their canonical idents to numeric scores.
   Missing prerequisites can leave a question unanswered. Invalid levels, gear and
   over-budget selections throw ExceptionInfo when a query uses them."
  (:require [datalevin.core :as d]))

(defn attribute-generation
  "The replacement applies only to rolled scores. The array may be assigned freely."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 1
   :query/kind :gameplay :query/pages [4 6]}
  [db _character]
  (let [[die replacements value freely? order array]
        (d/q '[:find [?die ?count ?value ?freely (distinct ?slot) (distinct ?option)]
               :where
               [?rule :generation/roll ?die]
               [?rule :generation/optional-replacements ?count]
               [?rule :generation/replacement ?value]
               [?rule :generation/array-any-order? ?freely]
               [?rule :generation/roll-order ?pos]
               [?pos :schema/index ?index]
               [?pos :score/attribute ?attr]
               [?attr :db/ident ?id]
               [?rule :generation/array ?cell]
               [?cell :schema/index ?index]
               [?cell :schema/value ?score]
               [(vector ?index ?id) ?slot]
               [(vector ?index ?score) ?option]]
             db)]
    (when die
      {:generation/roll die
       :generation/roll-order (mapv second (sort order))
       :generation/optional-replacements replacements
       :generation/replacement value
       :generation/array (mapv second (sort array))
       :generation/array-any-order? freely?})))

(defn attribute-modifiers
  "Resolve the scores assigned so far. Reject unknown attributes and out-of-table scores."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 2
   :query/kind :gameplay :query/pages [4 6]}
  [db character]
  (let [scores (:character/attributes character {})
        modifiers (into {}
                        (d/q '[:find ?id ?modifier
                               :in $ [[?id ?score]]
                               :where
                               [?a :db/ident ?id]
                               [?a :attributes/attribute _]
                               [?t :db/ident :swn.table/attribute-modifier]
                               [?t :table/rows ?row]
                               [?row :attributes/attribute-score ?score]
                               [?row :attributes/modifier ?modifier]]
                             db scores))]
    (when-not (= (count scores) (count modifiers))
      (throw (ex-info "Unknown attribute or score" {:character/attributes scores})))
    {:character/modifiers modifiers}))

(defn available-backgrounds
  "Each free action grants one skill. Multiple eligible skills are alternatives."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 3
   :query/kind :gameplay :query/pages [9 16]}
  [db _character]
  (let [[die custom fits? rows]
        (d/q '[:find [?die ?picks ?fits (distinct ?row)]
               :where
               [?rules :training/custom-background ?custom]
               [?custom :training/pick-count ?picks]
               [?custom :training/must-fit-past? ?fits]
               [?table :db/ident :swn.table/background]
               [?table :table/die ?die]
               [?table :table/rows ?rows]
               [?rows :schema/items ?entry]
               [?entry :table/roll ?roll]
               [?entry :row/background ?b]
               [?b :db/ident ?id]
               [?b :background/name ?name]
               [?b :background/free-level ?level]
               [?b :background/free-action ?action]
               [?action :db/ident ?free]
               [(q [:find (distinct ?skill) . :in $ ?action
                    :where [?action :action/skills ?s] [?s :db/ident ?skill]]
                   $ ?action) ?skills]
               [(hash-map :table/roll ?roll :row/background ?id :background/name ?name
                          :background/free-action ?free :background/free-level ?level
                          :action/skills ?skills) ?row]]
             db)]
    (when die
      {:table/die die :table/rows rows
       :training/custom-background {:training/pick-count custom :training/must-fit-past? fits?}})))

(defn quick-skills
  "Ordered quick slots for the selected background, including the free skill."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 4
   :query/kind :gameplay :query/pages [9 16]}
  [db character]
  (when-let [background (:character/background character)]
    (let [[includes? slots]
          (d/q '[:find [?includes (distinct ?pair)]
                 :in $ ?background
                 :where
                 [_ :training/quick-includes-free? ?includes]
                 [?b :db/ident ?background]
                 [?b :background/quick-actions ?slot]
                 [?slot :schema/index ?i]
                 [?slot :skill/level ?level]
                 [?slot :slot/training ?a]
                 [?a :db/ident ?action]
                 [(q [:find (distinct ?id) . :in $ ?a
                      :where [?a :action/skills ?s] [?s :db/ident ?id]] $ ?a) ?skills]
                 [(hash-map :slot/training ?action :skill/level ?level :action/skills ?skills) ?choice]
                 [(vector ?i ?choice) ?pair]]
               db background)]
      (when (seq slots)
        {:training/quick-includes-free? includes?
         :background/quick-actions (mapv second (sort-by first slots))}))))

(defn learning-options
  "Deliberate picks follow the allowed tables and exclusions, independent of roll frequency."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 4
   :query/kind :gameplay :query/pages [9 16]}
  [db character]
  (when-let [background (:character/background character)]
    (d/q '[:find ?result .
           :in $ ?background
           :where
           [?rules :training/pick-count ?count]
           [?rules :training/repeat-pick? ?repeat]
           [?rules :training/pick-from ?sources]
           [?b :db/ident ?background]
           [(q [:find (distinct ?id) . :in $ ?rules ?sources ?b
                :where
                [?sources :schema/items ?item]
                [?item :schema/value ?field]
                [?b ?field ?table]
                [?table :table/rows ?rows]
                [?rows :schema/items ?row]
                [?row :table/action ?action]
                (not [?rules :training/excluded-picks ?action])
                [?action :action/skills ?s]
                [?s :db/ident ?id]]
               $ ?rules ?sources ?b) ?skills]
           [(hash-map :training/pick-count ?count :training/repeat-pick? ?repeat
                      :action/skills ?skills) ?result]]
         db background)))

(defn training-rolls
  "All outcomes, including repeated faces. Both tables draw on the same roll allowance."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 5
   :query/kind :gameplay :query/pages [9 16]}
  [db character]
  (when-let [background (:character/background character)]
    (let [tables
          (d/q '[:find ?limit ?field ?die (distinct ?outcome)
                 :in $ ?background
                 :where
                 [?rules :training/maximum-rolls ?limit]
                 [?rules :training/roll-from ?sources]
                 [?sources :schema/items ?source]
                 [?source :schema/value ?field]
                 [?b :db/ident ?background]
                 [?b ?field ?table]
                 [?table :table/die ?die]
                 [?table :table/rows ?rows]
                 [?rows :schema/items ?row]
                 [?row :table/roll ?roll]
                 [?row :table/action ?action]
                 [?action :db/ident ?id]
                 [?action :action/type ?type]
                 [?action :action/rule ?rule]
                 [(q [:find ?effect . :in $ ?action ?rule :where
                     (or-join [?action ?rule ?effect]
                       (and [?action :action/attribute-group ?group]
                            [?action :action/points ?points]
                            [?rule :growth/maximum ?max]
                            [?rule :growth/split-bonus ?split]
                            [(q [:find (distinct ?id) . :in $ ?group
                                 :where [?group :attribute-group/attributes ?a] [?a :db/ident ?id]]
                                $ ?group) ?attributes]
                            [(hash-map :action/points ?points :attribute-group/attributes ?attributes
                                       :growth/maximum ?max :growth/split-bonus ?split) ?effect])
                       (and [?rule :training/maximum ?cap]
                            [(q [:find (distinct ?id) . :in $ ?action
                                 :where [?action :action/skills ?s] [?s :db/ident ?id]]
                                $ ?action) ?skills]
                            [(hash-map :action/skills ?skills :training/maximum ?cap) ?effect]))]
                     $ ?action ?rule) ?effect]
                 [(assoc ?effect :table/roll ?roll :table/action ?id :action/type ?type) ?outcome]]
               db background)]
      (when (seq tables)
        (into {:training/maximum-rolls (ffirst tables)}
              (for [[_ field die rows] tables]
                [field {:table/die die :table/rows rows}]))))))

(defn available-classes
  "Only full classes are starting options. An Adventurer chooses partials separately."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 6
   :query/kind :gameplay :query/pages [17 18]}
  [db _character]
  {:collection/items
   (d/q '[:find (distinct ?option) .
          :where
          [?c :class/name ?name]
          [?c :db/ident ?id]
          (not [_ :ability/partial-classes ?c])
          [(q [:find (distinct ?id) . :in $ ?c
               :where [?c :class/abilities ?a] [?a :db/ident ?id]] $ ?c) ?abilities]
          [(hash-map :db/ident ?id :class/name ?name :class/abilities ?abilities) ?option]]
        db)})

(defn partial-class-options
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 6
   :query/kind :gameplay :query/pages [17 18]}
  [db character]
  (when-let [class (:character/class character)]
    (d/q '[:find ?result .
           :in $ ?class
           :where
           [?c :db/ident ?class]
           [?c :class/abilities ?a]
           [?a :ability/picks ?count]
           [(q [:find (distinct ?id) . :in $ ?a
                :where [?a :ability/partial-classes ?option] [?option :db/ident ?id]]
               $ ?a) ?options]
           [(seq ?options)]
           [(hash-map :ability/picks ?count :ability/partial-classes ?options) ?result]]
         db class)))

(defn- checked-partials [db character]
  (let [partials (:character/partial-classes character #{})]
    (when (seq partials)
      (when-let [{:ability/keys [picks partial-classes]} (partial-class-options db character)]
        (when-not (and (set? partials) (<= (count partials) picks) (every? partial-classes partials))
          (throw (ex-info "Invalid partial class selection"
                          {:character/partial-classes partials :ability/picks picks})))))
    partials))

(def ^:private selected-classes
  '[:find (distinct ?member) .
    :in $ ?class ?partials
    :where
    [?c :db/ident ?class]
    [?c :class/name _]
    (not [_ :ability/partial-classes ?c])
    (or-join [?c ?partials ?member]
      (and [?c :class/name _] [(identity ?c) ?member])
      (and [?c :class/abilities ?choice]
           [?choice :ability/partial-classes ?member]
           [?member :db/ident ?id]
           [(contains? ?partials ?id)]))])

(defn focus-allowances
  "The general level and restricted extra levels are separate grants."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 7
   :query/kind :gameplay :query/pages [17 23]}
  [db character]
  (when-let [class (:character/class character)]
    (d/q '[:find ?result .
           :in $ ?selected ?class ?partials
           :where
           [(q ?selected $ ?class ?partials) ?classes]
           [(seq ?classes)]
           [?rule :focus/starting-levels ?levels]
           [?rule :focus/extra-pick-can-upgrade? ?upgrade]
           [?rule :focus/levels-stack? ?stack]
           [(q [:find [?grant ...] :in $ [?c ...]
                :where
                [?c :class/abilities ?a]
                [?a :db/ident ?ability]
                [?a :ability/extra-focus-levels ?extra]
                [?a :ability/focus-category ?category]
                [?a :ability/background-related? ?related]
                [(hash-map :db/ident ?ability :ability/extra-focus-levels ?extra
                           :ability/focus-category ?category :ability/background-related? ?related) ?grant]]
               $ ?classes) ?bonuses]
           [(hash-map :focus/starting-levels ?levels :focus/levels-stack? ?stack
                      :focus/extra-pick-can-upgrade? ?upgrade :class/abilities (set ?bonuses)) ?result]]
         db selected-classes class (checked-partials db character))))

(defn available-foci
  "Ordinary first picks after class restrictions. The GM adjudicates bonus category and background fit."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 7
   :query/kind :gameplay :query/pages [17 23]}
  [db character]
  (when-let [class (:character/class character)]
    (when-let [items
               (d/q '[:find (distinct ?option) .
                      :in $ ?selected ?class ?partials
                      :where
                      [(q ?selected $ ?class ?partials) ?classes]
                      [(seq ?classes)]
                      [?f :focus/name ?name]
                      [?f :db/ident ?id]
                      (not [?f :focus/origin-rule _])
                      (not-join [?f ?classes]
                        [?f :focus/excluded-classes ?excluded]
                        [(contains? ?classes ?excluded)])
                      (or-join [?f ?classes]
                        (and [?f :focus/name _] (not [?f :focus/required-classes _]))
                        (and [?f :focus/required-classes ?required]
                             [(contains? ?classes ?required)]))
                      [(hash-map :db/ident ?id :focus/name ?name) ?option]]
                    db selected-classes class (checked-partials db character))]
      {:collection/items items})))

(defn origin-options
  "Optional GM-approved material. VI foci and alien construction options are distinct."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 8
   :query/kind :gameplay :query/pages [199 209]}
  [db _character]
  (d/q '[:find ?result .
         :where
         [?r :origin/initial-focus-picks ?cost]
         [?r :origin/typical-benefits ?benefits]
         [?r :origin/benefits-with-two-minor-perks ?minor]
         [(q [:find (distinct ?id) . :where [?o :origin/name _] [?o :db/ident ?id]] $) ?aliens]
         [(q [:find (distinct ?id) . :where
              [?f :focus/origin-rule ?rule] [?rule :db/ident :swn.rule/special-vi-rules]
              [?f :db/ident ?id]] $) ?vis]
         [(hash-map :origin/initial-focus-picks ?cost :origin/typical-benefits ?benefits
                    :origin/benefits-with-two-minor-perks ?minor :origin/options ?aliens
                    :vi/origin-foci ?vis) ?result]]
       db))

(defn hobby-skill-options
  "Return the pick count and resulting levels. Exhausted choices yield an empty skills map."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 9
   :query/kind :gameplay :query/pages [24 27]}
  [db character]
  (let [[picks options]
        (d/q '[:find [?picks ?options]
               :in $ ?input
               :where
               [?step :step/selection ?choice]
               [?choice :training/pick-count ?picks]
               [?choice :receipt/below-level ?limit]
               [(q [:find ?id ?level
                    :in $ ?choice ?limit ?known
                    :where
                    [?choice :training/action ?action]
                    [?action :action/skills ?s]
                    [?s :db/ident ?id]
                    [(get ?known ?id -1) ?current]
                    [(< ?current ?limit)]
                    [?choice :action/rule ?rule]
                    [?rule :training/receipts ?receipts]
                    [?receipts :schema/items ?receipt]
                    [?receipt :receipt/number ?number]
                    [?receipt :receipt/level ?level]
                    (or-join [?known ?id ?receipts ?current ?number]
                      (and [(not (contains? ?known ?id))] [(= ?number 1)])
                      (and [?receipts :schema/items ?previous]
                           [?previous :receipt/level ?current]
                           [?previous :receipt/number ?prior]
                           [(= ?number (inc ?prior))]))]
                   $ ?choice ?limit ?input) ?options]]
             db (:character/skills character {}))]
    (when picks
      {:training/pick-count picks :character/skills (into {} options)})))

(defn psychic-skill-options
  "Follow the chosen class or an allowed partial selected by this Adventurer."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 10
   :query/kind :gameplay :query/pages [17 18]}
  [db character]
  (when-let [class (:character/class character)]
    (let [[selection skills]
          (d/q '[:find [(pull ?a [:psychic/skill-picks :psychic/starting-level :psychic/repeat-level
                                 :psychic/free-technique-level-on-repeat :psychic/restricted?])
                         (distinct ?skill)]
                 :in $ ?selected ?class ?partials
                 :where
                 [(q ?selected $ ?class ?partials) ?classes]
                 [(seq ?classes)]
                 [(identity ?classes) [?c ...]]
                 [?c :class/abilities ?a]
                 [?a :psychic/skill-picks ?count]
                 [?a :psychic/starting-level ?level]
                 [?a :ability/eligible-skills ?s]
                 [?s :db/ident ?skill]]
               db selected-classes class (checked-partials db character))]
      (when selection
        (assoc selection :ability/eligible-skills skills)))))

(defn- character-level [character]
  (let [level (:character/level character 1)]
    (when-not (pos-int? level)
      (throw (ex-info "Expected a positive character level" {:character/level level})))
    level))

;; Check the total and printed ranks. The GM decides whether an extra
;; pick fits the category and background, and whether to allow an origin.
(defn- checked-foci [db character]
  (let [level (character-level character)
        ranks (:character/foci character {})]
    (when (seq ranks)
      (let [{:keys [focus/starting-levels class/abilities]} (focus-allowances db character)
            extra (reduce + 0 (map :ability/extra-focus-levels abilities))
            earned (d/q '[:find [?at ...]
                          :in $ ?level
                          :where
                          [_ :focus-advancement/character-levels ?entry]
                          [?entry :schema/value ?at]
                          [(<= ?at ?level)]]
                        db level)
            limit (when starting-levels (+ starting-levels extra (count earned)))
            choices (into (:vi/origin-foci (origin-options db character))
                          (map :db/ident) (:collection/items (available-foci db character)))
            legal (d/q '[:find [?id ...]
                         :in $ [[?id ?rank]]
                         :where
                         [?f :db/ident ?id]
                         (or-join [?f ?rank]
                           (and [?f :focus/levels ?levels]
                                [?levels :schema/items ?pair]
                                [?pair :schema/items ?key]
                                [?key :schema/index 0]
                                [?key :schema/value ?rank])
                           (and [?f :focus/gm-defined? true]
                                [_ :focus/default-picks-per-focus ?rank]))]
                       db ranks)]
        (when-not (and limit (every? pos-int? (vals ranks))
                       (<= (reduce + (vals ranks)) limit)
                       (every? choices (keys ranks)) (= (set legal) (set (keys ranks))))
          (throw (ex-info "Invalid focus selection" {:character/foci ranks :focus/limit limit})))))
    ranks))

(defn maximum-hit-points
  "Starting HP. Apply the minimum to the modified die, then add the class and focus grants."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 11
   :query/kind :gameplay :query/pages [17 24]}
  [db character]
  (when-let [class (:character/class character)]
    (d/q '[:find ?result .
           :in $ ?selected ?class ?partials ?mods ?foci
           :where
           [?c :db/ident ?class]
           [?c :class/starting-hp-roll ?die]
           [?c :class/hp-minimum ?floor]
           [?c :class/hp-modifier ?attribute]
           [?attribute :db/ident ?id]
           [(get ?mods ?id) ?modifier]
           [(q ?selected $ ?class ?partials) ?classes]
           [(q [:find [?bonus ...] :in $ [?member ...]
                :where [?member :class/abilities ?a] [?a :ability/hp-per-level ?bonus]]
               $ ?classes) ?class-bonuses]
           [(q [:find [?bonus ...] :in $ ?levels
                :where
                [?f :focus/abilities ?a] [?f :db/ident ?focus]
                [?a :ability/hp-per-level ?bonus] [?a :ability/level ?required]
                [(get ?levels ?focus 0) ?level] [(>= ?level ?required)]]
               $ ?foci) ?focus-bonuses]
           [(hash-map :class/starting-hp-roll ?die :hp/modifier ?modifier :class/hp-minimum ?floor
                      :hp/class-bonus (reduce + 0 ?class-bonuses)
                      :hp/focus-bonus (reduce + 0 ?focus-bonuses)) ?result]]
         db selected-classes class (checked-partials db character)
         (:character/modifiers (attribute-modifiers db character)) (checked-foci db character))))

(defn base-attack-bonus
  "Default to first level. Count only partial class bonuses earned by this level."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 12
   :query/kind :gameplay :query/pages [17 24]}
  [db character]
  (when-let [class (:character/class character)]
    (d/q '[:find ?result .
           :in $ ?selected ?class ?partials ?level
           :where
           [?c :db/ident ?class]
           [?c :class/attack-level-divisor ?divisor]
           [?c :class/attack-rounding :rounding/down]
           [(q ?selected $ ?class ?partials) ?classes]
           [(q [:find ?at ?bonus :in $ [?member ...] ?current
                :where
                [?member :class/abilities ?a]
                [?a :ability/attack-bonus ?bonus]
                [?a :ability/attack-levels ?levels]
                [?levels :schema/items ?entry]
                [?entry :schema/value ?at]
                [(<= ?at ?current)]]
               $ ?classes ?level) ?earned]
           [(quot ?level ?divisor) ?base]
           [(reduce + ?base (map second ?earned)) ?total]
           [(hash-map :attack/base-bonus ?total) ?result]]
         db selected-classes class (checked-partials db character)
         (character-level character))))

(defn starting-equipment
  "Choose a package or roll credits. Preserve each package's quantities, order and cash."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 13
   :query/kind :gameplay :query/pages [24 25]}
  [db _character]
  (let [[dice multiplier packages]
        (d/q '[:find [?dice ?multiplier (distinct ?package)]
               :where
               [?step :step/equipment ?catalog]
               [?step :credits/dice ?dice]
               [?step :credits/multiplier ?multiplier]
               [?catalog :collection/items ?items]
               [?items :schema/items ?p]
               [?p :db/ident ?id]
               [?p :equipment-package/name ?name]
               [?p :equipment-package/credits ?credits]
               [(q [:find ?i ?item :in $ ?p
                    :where
                    [?p :equipment-package/items ?slot]
                    [?slot :schema/index ?i]
                    [?slot :item/definition ?definition]
                    [?definition :db/ident ?ref]
                    [?slot :item/count ?count]
                    [?slot :item/unit ?unit]
                    [?slot :item/label ?label]
                    [(get-else $ ?slot :item/tl -1) ?tl]
                    [(hash-map :item/definition ?ref :item/count ?count :item/unit ?unit
                               :item/label ?label) ?base]
                    (or-join [?tl ?base ?item]
                      (and [(neg? ?tl)] [(identity ?base) ?item])
                      (and [(<= 0 ?tl)] [(assoc ?base :item/tl ?tl) ?item]))]
                   $ ?p) ?entries]
               [(mapv second (sort-by first ?entries)) ?gear]
               [(hash-map :db/ident ?id :equipment-package/name ?name
                          :equipment-package/credits ?credits :equipment-package/items ?gear) ?package]]
             db)]
    (when dice
      {:credits/dice dice :credits/multiplier multiplier :collection/items packages})))

;; A weapon can offer several skills (grenades) or several attributes.
;; Keep the skill alternatives separate, taking the best modifier only.
(def ^:private weapon-options
  '[:find ?id ?w ?type ?skill (max ?modifier)
    :in $ [?id ...] ?mods
    :where
    [?w :db/ident ?id]
    [?w :weapon/type ?type]
    (not [?w :blast/save _])
    (or-join [?w ?s]
      [?w :weapon/skill ?s]
      (and [?w :range/rule ?rule] [?rule :weapon/skill ?s] (not [?w :grenade/rule _]))
      (and [?w :grenade/rule ?rule] [?rule :grenade/skills ?s])
      (and [?w :heavy/rule ?rule] [?rule :weapon/skill ?s]))
    [?s :db/ident ?skill]
    [?w :weapon/attributes ?a]
    [?a :db/ident ?attribute]
    [(get ?mods ?attribute) ?modifier]
    (not-join [?w ?mods]
      [?w :weapon/attributes ?other]
      [?other :db/ident ?required]
      [(not (contains? ?mods ?required))])])

(defn- checked-weapons [db character]
  (let [weapons (:character/weapons character #{})
        unknown (d/q '[:find [?id ...]
                       :in $ [?id ...]
                       :where
                       (not-join [?id] [?w :db/ident ?id] [?w :weapon/type _])]
                     db weapons)]
    (when (seq unknown)
      (throw (ex-info "Unknown weapon" {:character/weapons (set unknown)})))
    weapons))

(defn weapon-attack-bonuses
  "Normal attacks with equipped weapons. Return both legal skills for grenades."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 14
   :query/kind :gameplay :query/pages [49 69]}
  [db character]
  (when-let [base (:attack/base-bonus (base-attack-bonus db character))]
    {:collection/items
     (or (d/q '[:find (distinct ?entry) .
                :in $ ?options ?weapons ?mods ?skills ?base
                :where
                [?rule :db/ident :swn.rule/attack]
                [?rule :attack/untrained-penalty ?penalty]
                [?rule :attack/pc-add-skill? true]
                [?rule :attack/pc-add-modifier? true]
                [(q ?options $ ?weapons ?mods) [[?id ?w ?type ?skill ?mod]]]
                [(get ?skills ?skill ?penalty) ?training]
                [(q [:find [?bonus ...] :in $ ?w
                     :where [?w :energy/rule ?rule] [?rule :attack/modifier ?bonus]]
                    $ ?w) ?energy]
                [(reduce + 0 ?energy) ?accuracy]
                [(+ ?base ?training ?mod ?accuracy) ?total]
                [(hash-map :db/ident ?id :weapon/skill ?skill :attack/base-bonus ?base
                           :attack/skill-modifier ?training :attack/attribute-modifier ?mod
                           :attack/weapon-modifier ?accuracy :attack/bonus ?total) ?entry]]
              db weapon-options (checked-weapons db character)
              (:character/modifiers (attribute-modifiers db character))
              (:character/skills character {}) base)
         #{})}))

(defn weapon-damage
  "Damage on a normal hit, before target defenses. Include eligible optional skill bonuses."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 15
   :query/kind :gameplay :query/pages [20 69]}
  [db character]
  {:collection/items
   (or (d/q '[:find (distinct ?entry) .
              :in $ ?options ?weapons ?mods ?skills ?foci
              :where
              [?rule :db/ident :swn.rule/attack]
              [?rule :damage/pc-add-modifier? true]
              (or-join [?weapons ?options ?mods ?skills ?foci ?rule ?entry]
                (and [(identity ?weapons) [?id ...]]
                     [?w :db/ident ?id]
                     [?w :damage/dice ?dice]
                     (or-join [?w ?save]
                       [?w :blast/save ?save]
                       (and [?w :grenade/rule ?grenade] [?grenade :grenade/save ?save]))
                     [?save :db/ident ?saving-throw]
                     [(hash-map :db/ident ?id :damage/dice ?dice :damage/modifier 0
                                :damage/save ?saving-throw) ?entry])
                (and [(q ?options $ ?weapons ?mods) [[?id ?w ?type ?skill ?mod]]]
                     (not [?w :grenade/rule _])
                     [?w :damage/dice ?base]
                     [(get ?skills ?skill 0) ?level]
                     [(q [:find [?id ...] :in $ ?rule
                          :where [?rule :damage/default-bonus-skills ?s] [?s :db/ident ?id]]
                         $ ?rule) ?defaults]
                     [(q [:find [?id ...] :in $ ?type ?ranks
                          :where
                          [?f :focus/abilities ?a] [?f :db/ident ?focus]
                          [?a :damage/skill ?s] [?a :ability/level ?min]
                          [(>= (get ?ranks ?focus 0) ?min)]
                          [?a :damage/weapon-types ?types]
                          [?types :schema/items ?slot] [?slot :schema/value ?type]
                          [?s :db/ident ?id]]
                         $ ?type ?foci) ?optional]
                     [(select-keys ?skills (concat ?defaults ?optional)) ?bonuses]
                     [(get ?bonuses ?skill 0) ?bonus]
                     [(q [:find [?dice ...] :in $ ?w ?level ?ranks
                          :where
                          [?w :unarmed/rule _]
                          [?f :focus/abilities ?a] [?f :db/ident ?focus]
                          [?a :ability/level ?min] [(>= (get ?ranks ?focus 0) ?min)]
                          [?a :unarmed/damage-by-level ?table] [?table :schema/items ?row]
                          [?row :skill/level ?level] [?row :unarmed/damage ?dice]]
                         $ ?w ?level ?foci) ?overrides]
                     [(get (vec ?overrides) 0 ?base) ?dice]
                     [(hash-map :db/ident ?id :damage/dice ?dice :damage/attribute-modifier ?mod
                                :damage/skill-bonus ?bonus :damage/modifier (+ ?mod ?bonus)) ?entry]))]
            db weapon-options (checked-weapons db character)
            (:character/modifiers (attribute-modifiers db character))
            (:character/skills character {}) (checked-foci db character))
       #{})})

(defn armor-class
  "Compare armor and Ironhide before applying an effective shield and Dexterity."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 16
   :query/kind :gameplay :query/pages [22 65]}
  [db character]
  (let [[attr base effective]
        (d/q '[:find [?attr ?base ?effective]
               :in $ ?character ?level ?foci
               :where
               [?rule :db/ident :swn.rule/armor]
               [?rule :armor/unarmored-ac ?unarmored]
               [?rule :armor/attribute ?a]
               [?a :db/ident ?attr]
               [(q [:find [?ac ...]
                    :in $ ?ranks ?lvl
                    :where
                    [?focus :focus/abilities ?grant] [?focus :db/ident ?id]
                    [?grant :ability/level ?required]
                    [(>= (get ?ranks ?id 0) ?required)]
                    [?grant :armor/stacks-with-armor? false]
                    [?grant :armor/dexterity-applies? true]
                    [?grant :armor/base-ac ?start]
                    [?grant :armor/level-divisor ?divisor]
                    [?grant :armor/rounding :rounding/up]
                    [(quot (+ ?lvl (dec ?divisor)) ?divisor) ?increase]
                    [(+ ?start ?increase) ?ac]]
                   $ ?foci ?level) ?innate]
               (or-join [?character ?unarmored ?worn]
                 (and [(not (contains? ?character :character/armor))] [(identity ?unarmored) ?worn])
                 (and [(get ?character :character/armor) ?id]
                      [?armor :db/ident ?id]
                      (or [?armor :armor/ac ?worn]
                          (and [?armor :armor/base-ac ?worn] (not [?armor :ability/type _])))
                      [(number? ?worn)]))
               [(reduce max ?worn ?innate) ?base]
               (or-join [?character ?base ?effective]
                 (and [(not (contains? ?character :character/shield))] [(identity ?base) ?effective])
                 (and [(get ?character :character/shield) ?shield]
                      [?s :db/ident ?shield]
                      [?s :shield/rule ?rule]
                      [?rule :shield/bonus-if-ac-at-least-base? true]
                      [?s :shield/base-ac ?minimum]
                      [?s :shield/ac-bonus ?bonus]
                      (or-join [?base ?minimum ?bonus ?effective]
                        (and [(>= ?base ?minimum)] [(+ ?base ?bonus) ?effective])
                        (and [(< ?base ?minimum)] [(identity ?minimum) ?effective]))))]
             db character (character-level character) (checked-foci db character))]
    (when-not attr
      (throw (ex-info "Unknown or misplaced armor"
                      (select-keys character [:character/armor :character/shield]))))
    (when-let [dex (get (:character/modifiers (attribute-modifiers db character)) attr)]
      {:armor/base-ac base :armor/shield-modifier (- effective base)
       :armor/attribute-modifier dex :armor/ac (+ effective dex)})))

(defn saving-throws
  "Only report a save when both candidate scores are known."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 17
   :query/kind :gameplay :query/pages [24 46]}
  [db character]
  {:character/saves
   (into {}
         (d/q '[:find ?id (min ?target)
                :in $ ?level ?mods
                :where
                [?rule :db/ident :swn.rule/saving-throws]
                [?rule :collection/items ?saves]
                [?saves :schema/items ?save]
                [?save :db/ident ?id]
                [?rule :save/initial ?base]
                [?rule :save/initial-level ?first]
                [?rule :save/decrease-per-level ?decrease]
                [?rule :save/subtract-best-modifier? true]
                [(>= ?level ?first)]
                [?save :save/best-modifier-from ?a]
                [?a :db/ident ?attr]
                [(get ?mods ?attr) ?mod]
                (not-join [?save]
                  [?save :save/best-modifier-from ?other]
                  [?other :db/ident ?required]
                  [(not (contains? ?mods ?required))])
                [(- ?base ?mod (* ?decrease (- ?level ?first))) ?target]]
              db (character-level character) (:character/modifiers (attribute-modifiers db character))))})

(defn character-goals
  "Report which narrative choices still need nonblank text."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 18
   :query/kind :gameplay :query/pages [5 5]}
  [db character]
  (d/q '[:find ?result .
         :in $ ?character
         :where
         [?step :step/required-fields ?fields]
         [?step :goal/changeable? ?changeable]
         [(q [:find [?field ...] :in $ ?fields ?input
              :where
              [?fields :schema/items ?item] [?item :schema/value ?field]
              [(clojure.string/blank? (get ?input ?field ""))]]
             $ ?fields ?character) ?missing]
         [(hash-map :character/missing (set ?missing) :goal/changeable? ?changeable) ?result]]
       db character))

(comment
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn))
    (def hero {:character/attributes {:attribute/strength 12 :attribute/dexterity 14
                                       :attribute/constitution 10 :attribute/wisdom 7
                                       :attribute/intelligence 11 :attribute/charisma 9}
               :character/level 1
               :character/name "Rin"
               :character/armor :armor/woven-body-armor
               :character/weapons #{:weapon/laser-rifle :weapon/medium-primitive-weapon}
               :character/foci {:focus/gunslinger 1}
               :character/background :background/pilot
               :character/class :class/adventurer
               :character/partial-classes #{:class/partial-expert :class/partial-psychic}
               :character/skills {:skill/pilot 0 :skill/fix 1 :skill/shoot 0}}))

  ;; Run once on a PDF-only or older publication to refresh the rules.
  (do
    ((requiring-resolve 'com.shc.stars-without-numbers.db/transact-resources!) conn)
    (def db (d/db conn)))

  (attribute-generation db {})

  (attribute-modifiers db hero)

  (available-backgrounds db {})

  (quick-skills db hero)

  (learning-options db hero)

  (training-rolls db hero)

  (available-classes db {})

  (partial-class-options db hero)

  (focus-allowances db hero)

  (available-foci db hero)

  (origin-options db {})

  (hobby-skill-options db hero)

  (psychic-skill-options db hero)

  (maximum-hit-points db hero)

  (base-attack-bonus db hero)

  (starting-equipment db hero)

  (weapon-attack-bonuses db hero)

  (weapon-damage db hero)

  (armor-class db hero)

  (saving-throws db hero)

  (character-goals db hero)

  (d/close conn))
