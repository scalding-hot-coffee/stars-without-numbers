(ns com.shc.stars-without-numbers.gameplay.character-creation
  "Read published rules with a character in progress. Pass {} before making choices.
   Attributes and skills are maps from their canonical idents to numeric scores."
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
         db selected-classes class (:character/partial-classes character #{}))))

(defn available-foci
  "Ordinary first picks after class restrictions. The GM adjudicates bonus category and background fit."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 7
   :query/kind :gameplay :query/pages [17 23]}
  [db character]
  (when-let [class (:character/class character)]
    {:collection/items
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
          db selected-classes class (:character/partial-classes character #{}))}))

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
  "Return legal choices and the resulting level. Missing skills have no map entry."
  {:query/book :stars-without-number :query/chapter :character-creation :query/step 9
   :query/kind :gameplay :query/pages [24 27]}
  [db character]
  (let [[count options]
        (d/q '[:find [?picks (distinct ?pair)]
               :in $ ?known
               :where
               [?step :step/selection ?choice]
               [?choice :training/pick-count ?picks]
               [?choice :receipt/below-level ?limit]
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
                      [(= ?number (inc ?prior))]))
               [(vector ?id ?level) ?pair]]
             db (:character/skills character {}))]
    (when count
      {:training/pick-count count :character/skills (into {} options)})))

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
               db selected-classes class (:character/partial-classes character #{}))]
      (when selection
        (assoc selection :ability/eligible-skills skills)))))

(comment
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn))
    (def hero {:character/attributes {:attribute/dexterity 14 :attribute/wisdom 7}
               :character/background :background/pilot
               :character/class :class/adventurer
               :character/partial-classes #{:class/partial-expert :class/partial-psychic}
               :character/skills {:skill/pilot 0 :skill/fix 1}}))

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

  (d/close conn))
