(ns com.shc.stars-without-numbers.chapters.psionics
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [datalevin.core :as d]
            [com.shc.stars-without-numbers.chapters.shared
             :refer [resource paragraphs prose dice-table label-ident level-query
                     level-pattern cell-value section-query]]))

;;; Psionics

(def ^:private discipline-pattern
  #"(?ms)^(3[2468]|4[02])• (\w+)\n\2\n(.*?)^Core Technique- ([^\n]+)\n(.*?)(?=^[^\n]+ Level-[1-4]\h*$)")

(def ^:private discipline-heading
  #"(?m)^(?:System Strain|Bending the Future|Using and Detecting Telepathy)$")

(defn disciplines
  "The six disciplines with introductions and references to skills, core techniques and introductory rules."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities
   :resource/kind :collection :resource/entity :discipline
   :resource/name "Psionic Disciplines"}
  [db]
  (resource #'disciplines :collection/items
      (d/q '[:find (distinct ?entry) .
             :in $ ?pattern ?subheading ?clean
             :where
             [_ :PDFTextStripper/getText ?text]
             [(re-seq ?pattern ?text) [[_ ?number ?name ?intro ?core _]]]
             [(parse-long ?number) ?page]
             [(clojure.string/split ?intro ?subheading 2) [?body]]
             (or-join [?intro ?subheading ?links]
               (and [(re-find ?subheading ?intro) ?title]
                    [(com.shc.stars-without-numbers.chapters.shared/label-ident "swn.rule" ?title) ?rule]
                    [(hash-map :discipline/rule ?rule) ?links])
               (and [(not (re-find ?subheading ?intro))]
                    [(hash-map) ?links]))
             [(?clean ?body) ?description]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "discipline" ?name) ?id]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "skill" ?name) ?skill]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "technique" ?core) ?core-id]
             [(assoc ?links :db/ident ?id :discipline/skill ?skill :discipline/core ?core-id
                        :discipline/name ?name :discipline/description ?description
                        :section/page ?page) ?entry]]
           db discipline-pattern
           discipline-heading prose)))

(defn core-techniques
  "Each discipline's core technique with integer levels 0 through 4."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities
   :resource/kind :collection :resource/entity :technique
   :resource/name "Core Technique"}
  [db]
  (resource #'core-techniques :collection/items
      (d/q '[:find (distinct ?entry) .
             :in $ ?pattern ?level-start ?levels-query ?levels-pattern ?clean ?motion
             :where
             [_ :PDFTextStripper/getText ?text]
             [(re-seq ?pattern ?text) [[_ ?number ?discipline _ ?name ?body]]]
             [(parse-long ?number) ?page]
             [(clojure.string/split ?body ?level-start 2) [?intro]]
             [(?clean ?intro) ?description]
             [(q ?levels-query ?body ?levels-pattern ?clean) ?pairs]
             [(into (sorted-map) ?pairs) ?levels]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "technique" ?name) ?id]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "discipline" ?discipline) ?ref]
             (or-join [?id ?description ?base]
               (and [(= ?id :technique/psychic-succor)]
                    [(clojure.string/includes? ?description "one point of System Strain to the target, or two points if they were mortally wounded")]
                    [(clojure.string/includes? ?description "for the rest of that scene") ?repeat]
                    [(hash-map :technique/action :action/main :effort/commitment :effort/day
                               :succor/reuse-within-scene? ?repeat :technique/touch? true
                               :strain/rule :swn.rule/system-strain :strain/target 1 :strain/mortally-wounded 2) ?base])
               (and [(= ?id :technique/psychic-refinement)]
                    [(hash-map :technique/passive? true) ?base])
               (and [(= ?id :technique/oracle)]
                    [(clojure.string/includes? ?description "a week goes by")]
                    [(hash-map :technique/action :action/main :effort/commitment :effort/day
                               :oracle/vision-seconds 60 :oracle/repeat-days 7
                               :oracle/substantial-change-resets? true) ?base])
               (and [(= ?id :technique/telekinetic-manipulation)]
                    [(re-find ?motion ?description) [_ ?die ?digits]]
                    [(parse-long ?digits) ?speed]
                    [(hash-map :technique/action :action/main :effort/commitment :effort/scene
                               :telekinesis/meters-per-round ?speed :telekinesis/object-damage-per-level ?die
                               :telekinesis/damage-immobile-unliving-only? true
                               :telekinesis/touch-or-unaided-vision? true) ?base])
               (and [(= ?id :technique/telepathic-contact)]
                    [(hash-map :technique/action :action/main :effort/commitment :effort/day
                               :technique/duration :duration/scene :contact/unaided-senses? true
                               :contact/success-blocks-saveable-probes-for-scene? true) ?base])
               (and [(= ?id :technique/personal-apportation)]
                    [(clojure.string/includes? ?description "occupied before or can see")]
                    [(hash-map :technique/action :action/main :effort/commitment :effort/scene
                               :apportation/visited-or-visible? true :apportation/natural-carry-limit? true
                               :apportation/passengers-willing-and-touched? true
                               :apportation/abort-unsafe? true :apportation/abort-spends-action-and-effort? true) ?base]))
             [(assoc ?base :db/ident ?id :technique/discipline ?ref
                        :technique/name ?name
                        :technique/description ?description :technique/levels ?levels
                        :section/page ?page) ?entry]]
           db discipline-pattern #"(?m)^Level-0:" level-query level-pattern prose
           #"does (\d+d\d+) damage per skill level .*?Objects move at (\d+) meters")))

(defn techniques
  "Optional techniques by discipline, printed page and required level."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities
   :resource/kind :collection :resource/entity :technique
   :resource/name "Psionic Powers and Techniques"}
  [db]
  (resource #'techniques :collection/items
      (d/q '[:find (distinct ?entry) .
             :in $ ?section ?odd-header ?pages ?technique ?clean
             :where
             [_ :PDFTextStripper/getText ?text]
             [(re-find ?section ?text) [_ ?chapter]]
             ;; Recto and verso pages reverse the running head.
             [(clojure.string/replace ?chapter ?odd-header "$2• $1") ?normalized]
             [(re-seq ?pages ?normalized) [[_ ?number ?discipline ?body]]]
             [(parse-long ?number) ?page]
             [(re-seq ?technique ?body) [[_ ?name ?digits ?raw]]]
             [(parse-long ?digits) ?level]
             [(?clean ?raw) ?description]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "technique" ?name) ?id]
             [(com.shc.stars-without-numbers.chapters.shared/label-ident "discipline" ?discipline) ?ref]
             [(hash-map :db/ident ?id :technique/discipline ?ref
                        :technique/name ?name
                        :technique/level ?level :technique/description ?description
                        :section/page ?page) ?entry]]
           db #"(?ms)^(32• Biopsionics\n.*?)^SYSTEMS$"
           #"(?m)^(\w+) •(\d+)\h*$"
           #"(?ms)^(\d+)• (\w+)\n(.*?)(?=^\d+•|\z)"
           #"(?ms)^([^\n]+) Level-([1-4])\h*\n(.*?)(?=^(?:[^\n]+ Level-[1-4]\h*|Biopsionics and Hospitals|Bot Scrapping|Telepathic Control)$|\z)"
           prose)))

(defn core-technique-levels
  "The printed level text and the facts it introduces. Range comparisons use meters."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities
   :query/intermediate? true
   :resource/kind :collection :resource/entity :technique-level :resource/name "Core Technique"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in [?core ...] ?range ?value ?healing ?bonus ?horizon ?counts ?weights
               :where
               [(get ?core :db/ident) ?id]
               [(get ?core :technique/levels) [[?level ?text]]]
               [(get ?core :section/page) ?page]
               (or-join [?id ?level ?text ?facts]
                 (and [(= ?id :technique/personal-apportation)]
                      [(re-find ?range ?text) [_ ?digits ?unit]]
                      [(?value ?digits) ?distance]
                      [(get {"meters" 1 "kilometers" 1000} ?unit) ?factor]
                      [(* ?distance ?factor) ?meters]
                      [(hash-map :range/meters ?meters) ?facts])
                 (and [(= ?id :technique/personal-apportation)]
                      [(clojure.string/includes? ?text "planet’s surface or near orbit")]
                      [(hash-map :range/scope :range/planet-and-near-orbit) ?facts])
                 (and [(= ?id :technique/psychic-succor)]
                      [(= ?level 0)]
                      [(clojure.string/includes? ?text "within six rounds")]
                      [(hash-map :succor/stabilize? true :succor/rounds-after-collapse 6
                                 :succor/excludes-heavy-weapons? true :succor/excludes-decapitation? true) ?facts])
                 (and [(= ?id :technique/psychic-succor)]
                      [(re-find ?healing ?text) [_ ?prior ?roll]]
                      [(parse-long ?prior) ?inherits]
                      [(hash-map :technique/inherits-level ?inherits :succor/healing ?roll
                                 :succor/act-next-round-on-revival? true) ?facts])
                 (and [(= ?id :technique/oracle)]
                      [(re-find ?horizon ?text) [_ ?amount ?unit]]
                      [(get ?counts ?amount) ?n]
                      [(keyword "time" ?unit) ?period]
                      [(hash-map :oracle/horizon ?n :oracle/unit ?period) ?facts])
                 (and [(= ?id :technique/psychic-refinement)]
                      [(re-find ?bonus ?text) [_ ?digits]]
                      [(parse-long ?digits) ?save]
                      [(zero? ?level) ?detect]
                      [(hash-map :refinement/psionic-save-bonus ?save
                                 :refinement/detect-power-use? true) ?base]
                      (or-join [?detect ?base ?facts]
                        (and [(true? ?detect)] [(identity ?base) ?facts])
                        (and [(false? ?detect)] [(assoc ?base :refinement/inspection-rounds 1) ?facts])))
                 (and [(= ?id :technique/psychic-refinement)]
                      [(clojure.string/includes? ?text "maximum Effort increases by an additional point")]
                      [(hash-map :psychic/effort-bonus 1) ?facts])
                 (and [(= ?id :technique/psychic-refinement)]
                      [(clojure.string/includes? ?text "10 hit points of damage")]
                      [(hash-map :torching/replaces-roll? true :torching/hp-damage 10
                                 :torching/after-activation? true :torching/natural-rest-only? true) ?facts])
                 (and [(= ?id :technique/telekinetic-manipulation)]
                      [(zero? ?level)]
                      [(hash-map :telekinesis/hands 1 :telekinesis/own-strength? true) ?facts])
                 (and [(= ?id :technique/telekinetic-manipulation)]
                      [(re-find ?weights ?text) [_ ?mass]]
                      [(get ?counts ?mass) ?kg]
                      [(hash-map :telekinesis/lift-kg ?kg) ?lift]
                      (or-join [?level ?lift ?facts]
                        (and [(= ?level 1)] [(assoc ?lift :telekinesis/hands 2) ?facts])
                        (and [(= ?level 2)] [(assoc ?lift :telekinesis/breach "light wooden construction") ?facts])
                        (and [(= ?level 3)] [(assoc ?lift :telekinesis/objects-per-skill-level 1) ?facts])
                        (and [(= ?level 4)] [(assoc ?lift :telekinesis/breach "TL4 exterior walls or light stone") ?facts])))
                 (and [(= ?id :technique/telepathic-contact)]
                      [(zero? ?level)]
                      [(hash-map :contact/emotions? true :contact/intense-emotion-word-or-image? true) ?facts])
                 (and [(= ?id :technique/telepathic-contact)]
                      [(= ?level 1)]
                      [(hash-map :contact/language-understanding? true :contact/speech-requires-anatomy? true) ?facts])
                 (and [(= ?id :technique/telepathic-contact)]
                      [(clojure.string/includes? ?text "Mental saving throw")]
                      [(clojure.string/includes? ?text "automatically ended") ?ends]
                      [(get {2 :contact/current-thoughts 3 :contact/single-question 4 :contact/topic-memory}
                            ?level) ?depth]
                      [(hash-map :technique/save :save/mental :contact/depth ?depth
                                 :contact/ends-after-probe? ?ends) ?facts]))
               [(assoc ?facts :technique-level/technique ?id :technique/level ?level
                       :technique-level/text ?text :section/page ?page) ?entry]]
             (:collection/items (core-techniques db))
             #"up to ([\d,]+) (meters|kilometers)" cell-value
             #"As level-(\d+).*?(\d+d\d+\+\d+)" #"\+(\d+)"
             #"^(One|Three) (minute|day|week|month|year)s? into"
             {"One" 1 "Three" 3 "two hundred kilograms" 200 "four hundred kilograms" 400
              "eight hundred kilograms" 800 "a metric ton" 1000}
             #"(two hundred kilograms|four hundred kilograms|eight hundred kilograms|a metric ton)")]
    (when-not (= 30 (count items))
      (throw (ex-info "Incomplete core technique levels" {:counts (frequencies (map :technique-level/technique items))})))
    (resource #'core-technique-levels :collection/items items)))

(defn- matched-label [domain pattern text]
  (when-let [[_ label] (re-find pattern text)]
    (label-ident domain label)))

(defn technique-effects
  "Optional effects. Join to techniques for the full text and skill requirement.
   An augment's surcharge is independent of its underlying power's cost."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities
   :query/intermediate? true
   :resource/kind :collection :resource/entity :technique-effect
   :resource/name "Psionic Powers and Techniques"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in [?technique ...] ?label ?timing ?period ?die ?meters ?saving ?integer ?skill ?ac ?kilometers ?value
               :where
               [(get ?technique :db/ident) ?id]
               [(get ?technique :technique/description) ?text]
               [(get ?technique :section/page) ?page]
               (or-join [?id ?text ?facts]

                 ;; Biopsionics
                 (and [(= ?id :technique/mastered-succor)]
                      [(clojure.string/includes? ?text "no longer need to Commit Effort")]
                      [(hash-map :technique/augments :technique/psychic-succor
                                 :effort/waives-base? true :effort/waives-surcharges? false) ?facts])

                 (and [(= ?id :technique/organic-purification-protocols)]
                      [(clojure.string/includes? ?text "cannot cure congenital illnesses")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-seq ?integer ?text) [_ ?digits]]
                      [(parse-long ?digits) ?difficulty]
                      [(hash-map :technique/augments :technique/psychic-succor :effort/surcharge ?cost
                                 :purification/condition-rules #{:swn.rule/poison :swn.rule/disease} :purification/congenital? false
                                 :purification/resistance-check :skill/biopsionics
                                 :purification/attribute :attribute/wisdom :purification/minimum-difficulty ?difficulty) ?facts])

                 (and [(= ?id :technique/remote-repair)]
                      [(clojure.string/includes? ?text "unaided vision")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(hash-map :technique/augments :technique/psychic-succor :effort/surcharge ?cost
                                 :repair/other-touch-powers? true :range/meters ?range
                                 :repair/unaided-vision? true :repair/automatic-hit? true) ?facts])

                 (and [(= ?id :technique/invincible-stand)]
                      [(clojure.string/includes? ?text "once every round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :stand/active-at-zero-hp? true :stand/renew-each-round? true
                                 :stand/additional-commitment-on-damage :effort/scene
                                 :stand/heavy-weapon-lethal? true) ?facts])

                 (and [(= ?id :technique/major-organ-restoration)]
                      [(clojure.string/includes? ?text "one round per level")]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/augments :technique/psychic-succor
                                 :restoration/congenital? true :restoration/regrow-organs-and-limbs? true
                                 :restoration/severe-trauma-rounds-per-level 1
                                 :restoration/severe-trauma-stabilize-only? true :restoration/rest-hours ?n) ?facts])

                 (and [(= ?id :technique/tissue-integrity-field)]
                      [(clojure.string/includes? ?text "within ten meters")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/augments :technique/psychic-succor :effort/surcharge ?cost
                                 :field/radius-meters 10 :field/allies-may-decline? true) ?facts])

                 (and [(= ?id :technique/accelerated-succor)]
                      [(clojure.string/includes? ?text "once per round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/augments :technique/psychic-succor :technique/action ?action
                                 :technique/uses-per-round 1 :succor/instant-surcharge ?cost) ?facts])

                 (and [(= ?id :technique/metamorph)]
                      [(clojure.string/includes? ?text "willing target")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?ac ?text) [_ ?armor-text]]
                      [(parse-long ?armor-text) ?armor]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :technique/touch? true :metamorph/mass-variation-percent ?n
                                 :metamorph/armor-class ?armor :metamorph/flight? false
                                 :metamorph/other-target-limit-km 100
                                 :strain/rule :swn.rule/system-strain :strain/target 1
                                 :metamorph/strain-recovers-while-active? false) ?facts])

                 (and [(= ?id :technique/teratic-overload)]
                      [(clojure.string/includes? ?text "damage is tripled")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(re-find ?die ?text) ?roll]
                      [(re-seq ?die ?text) [_ ?months]]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/save ?save
                                 :technique/touch? true :technique/uses-per-target-per-scene 1
                                 :damage/per-skill-level ?roll :damage/failed-save-multiplier 3
                                 :overload/covert-commitment :effort/day :overload/covert-hp-damage 0
                                 :overload/untreated-months ?months :overload/treatment-months 1) ?facts])

                 (and [(= ?id :technique/holistic-optimization-patterning)]
                      [(clojure.string/includes? ?text "two points of System Strain")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-seq ?integer ?text) [?a ?b]]
                      [(parse-long ?a) ?bonus]
                      [(parse-long ?b) ?hp]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :strain/rule :swn.rule/system-strain :strain/target 2
                                 :technique/uses-per-target-per-scene 1 :technique/duration :duration/scene
                                 :optimization/bonus ?bonus :optimization/temporary-hp ?hp
                                 :optimization/attributes #{:attribute/strength :attribute/dexterity}
                                 :optimization/rolls #{:roll/skill :roll/hit :roll/damage}) ?facts])

                 (and [(= ?id :technique/quintessential-reconstruction)]
                      [(clojure.string/includes? ?text "permanent attribute loss")]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :reconstruction/regeneration-hours ?n :reconstruction/maximum-delay-days 7
                                 :strain/rule :swn.rule/system-strain :reconstruction/maximum-strain-days 7
                                 :reconstruction/zero-hp-fatal-during-recovery? true
                                 :reconstruction/permanent-loss 1 :reconstruction/choice :attribute-group/any-stat) ?facts])


                 ;; Metapsionics
                 (and [(= ?id :technique/cloak-powers)]
                      [(clojure.string/includes? ?text "equal or higher skill")]
                      [(hash-map :effort/commitment :effort/maintained :cloak/opposed-skill :skill/metapsionics
                                 :cloak/attribute :attribute/wisdom :cloak/detector-minimum-equals-user? true
                                 :cloak/refinement-levels #{0 2}) ?facts])

                 (and [(= ?id :technique/mindtracing)]
                      [(clojure.string/includes? ?text "only one round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :mindtracing/rounds 1
                                 :mindtracing/shared-senses #{:sight :hearing} :mindtracing/target-visible? true) ?facts])

                 (and [(= ?id :technique/synthetic-adaptation)]
                      [(clojure.string/includes? ?text "intelligent machines")]
                      [(re-find ?skill ?text) [_ _ ?digits]]
                      [(parse-long ?digits) ?minimum]
                      [(q [:find (distinct ?ref) .
                           :in ?source ?pattern
                           :where
                           [(re-seq ?pattern ?source) [[_ ?title _]]]
                           [(com.shc.stars-without-numbers.chapters.shared/label-ident "skill" ?title) ?ref]]
                          ?text ?skill) ?options]
                      [(hash-map :technique/required-skill-options ?options :technique/minimum-skill-level ?minimum
                                 :adaptation/disciplines #{:discipline/telepathy :discipline/biopsionics}
                                 :adaptation/intelligent-only? true
                                 :strain/rule :swn.rule/system-strain :strain/paid-by-user? true) ?facts])

                 (and [(= ?id :technique/neural-trap)]
                      [(clojure.string/includes? ?text "voluntarily fail")]
                      [(?label "action" ?timing ?text) ?action]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :trap/voluntary-save-failure? true :trap/next-power-denies-save? true
                                 :trap/maximum-per-assailant 1) ?facts])

                 (and [(= ?id :technique/psychic-static)]
                      [(clojure.string/includes? ?text "once per round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :static/uses-per-power-per-round 1 :static/resistance-commitment :effort/day
                                 :static/repeated-counterspending? true :static/reveals-position-to-target? true) ?facts])

                 (and [(= ?id :technique/suspended-manifestation)]
                      [(clojure.string/includes? ?text "Only one")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :effort/surcharge ?cost :suspension/maximum 1
                                 :suspension/holds-effort-until-release? true :suspension/release :action/instant
                                 :suspension/release-with-save :action/on-turn) ?facts])

                 (and [(= ?id :technique/concert-of-minds)]
                      [(clojure.string/includes? ?text "three meters")]
                      [(?label "action" ?timing ?text) ?action]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :concert/initial-meters 3 :concert/partners-per-level 1
                                 :concert/own-effort? true :concert/used-round-surcharge :effort/scene) ?facts])

                 (and [(= ?id :technique/metadimensional-friction)]
                      [(clojure.string/includes? ?text "suffer 1d8 damage")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(re-find ?die ?text) ?roll]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :range/meters ?range
                                 :technique/save ?save :damage/per-skill-level ?roll
                                 :friction/save-after-damage? true :friction/maximum-per-target 1) ?facts])

                 (and [(= ?id :technique/psychic-tutelage)]
                      [(clojure.string/includes? ?text "one hundred")]
                      [(hash-map :tutelage/pupils-at-level-three 10 :tutelage/pupils-at-level-four 100
                                 :tutelage/safety-weeks 1 :tutelage/minimum-years 1 :tutelage/maximum-years 4) ?facts])

                 (and [(= ?id :technique/surge-momentum)]
                      [(clojure.string/includes? ?text "less than half")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :effort/surcharge ?cost :surge/save-penalty-skill :skill/metapsionics
                                 :surge/automatic-failure-below-level-divisor 2 :surge/rounding :rounding/up) ?facts])

                 (and [(= ?id :technique/flawless-mastery)]
                      [(clojure.string/includes? ?text "month of meditation")]
                      [(hash-map :mastery/technique-picks 1 :mastery/retraining-months 1
                                 :effort/waives-base? true :effort/waives-surcharges? false) ?facts])

                 (and [(= ?id :technique/impervious-pavis-of-will)]
                      [(clojure.string/includes? ?text "may be learned more than once")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(hash-map :pavis/discipline-picks 1 :pavis/repeatable? true
                                 :pavis/allies-action ?action :pavis/allies-commitment ?cost
                                 :pavis/allies-radius-meters ?range :pavis/allies-duration :duration/scene) ?facts])


                 ;; Precognition
                 (and [(= ?id :technique/intuitive-response)]
                      [(clojure.string/includes? ?text "cannot be used if the precog has been surprised")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :initiative/above-highest 1 :initiative/normal-roll-breaks-ties? true
                                 :initiative/usable-when-surprised? false) ?facts])

                 (and [(= ?id :technique/sense-the-need)]
                      [(clojure.string/includes? ?text "reasonably acquired and carried")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :foresight/retroactive-items 1 :foresight/requires-plausibility? true) ?facts])

                 (and [(= ?id :technique/terminal-reflection)]
                      [(clojure.string/includes? ?text "rest of the day")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :technique/augments :technique/oracle
                                 :reflection/automatic-warning? true :reflection/negate-party-surprise? true
                                 :reflection/commitment-to-retain ?cost) ?facts])

                 (and [(= ?id :technique/alternate-outcome)]
                      [(clojure.string/includes? ?text "better of the two rolls")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :outcome/failed-rolls #{:roll/hit :roll/save :roll/skill}
                                 :outcome/keep-better? true :outcome/self-or-visible-ally? true
                                 :technique/uses-per-target-per-day 1) ?facts])

                 (and [(= ?id :technique/destiny-s-shield)]
                      [(clojure.string/includes? ?text "damage done is maximized")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :shield/reroll-successful-attack? true :shield/uses-per-attack 1
                                 :shield/maximize-second-hit? true :shield/vehicle-protected? false) ?facts])

                 (and [(= ?id :technique/anguished-vision)]
                      [(clojure.string/includes? ?text "six seconds earlier")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/uses-per-day 1
                                 :vision/rewind-seconds 6 :vision/combat-rewind :initiative/start-of-count) ?facts])

                 (and [(= ?id :technique/cursed-luck)]
                      [(clojure.string/includes? ?text "worst result")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/save ?save
                                 :luck/rolls 2 :luck/target-keeps-worst? true :luck/attackers-may-keep-best? true
                                 :luck/intelligent-only-save? true :luck/unpenalized-save-end-of-round? true) ?facts])

                 (and [(= ?id :technique/forced-outcome)]
                      [(clojure.string/includes? ?text "random mechanical outcome")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/duration :duration/scene
                                 :outcome/controls-mechanical-randomness? true :outcome/human-involvement? false
                                 :outcome/gm-judgment? true) ?facts])

                 (and [(= ?id :technique/not-my-time)]
                      [(clojure.string/includes? ?text "once per week")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :effort/commitment ?cost :survival/automatic-on-imminent-death? true
                                 :survival/uses-per-week 1 :survival/guarantees-intact-body? false) ?facts])

                 (and [(= ?id :technique/prophecy)]
                      [(clojure.string/includes? ?text "only one prophecy")]
                      [(?label "action" ?timing ?text) ?action]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :prophecy/maximum-active 1 :prophecy/uses-per-month 1 :prophecy/horizon-years 1
                                 :prophecy/released-on-fulfillment-or-abandonment? true) ?facts])


                 ;; Telekinesis
                 (and [(= ?id :technique/kinetic-transversal)]
                      [(clojure.string/includes? ?text "five kilos")]
                      [(?label "action" ?timing ?text) ?action]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :transversal/minimum-support-kg 5 :transversal/full-speed-on-liquids? true) ?facts])

                 (and [(= ?id :technique/pressure-field)]
                      [(clojure.string/includes? ?text "up to six comrades")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/action ?action :pressure/temperature-limit-celsius ?n
                                 :pressure/maximum-allies 6 :pressure/allies-commitment ?cost
                                 :pressure/vacc-suit-equivalent? true) ?facts])

                 (and [(= ?id :technique/telekinetic-armory)]
                      [(clojure.string/includes? ?text "does not stack with conventional armor")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?ac ?text) [_ ?armor-text]]
                      [(parse-long ?armor-text) ?armor]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :armor/base-ac ?armor :armor/bonus-skill :skill/telekinesis
                                 :armor/stacks-with-armor? false :armor/dexterity-applies? true :armor/shield-applies? true
                                 :armory/tech-level ?n :armory/attack-skill :skill/telekinesis
                                 :armory/modifiers #{:attribute/dexterity :attribute/wisdom :attribute/constitution}) ?facts])

                 (and [(= ?id :technique/impact-sump)]
                      [(clojure.string/includes? ?text "even after damage is rolled")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/uses-per-day 1
                                 :sump/negate-physical-damage? true :sump/after-roll? true) ?facts])

                 (and [(= ?id :technique/slip-field)]
                      [(clojure.string/includes? ?text "ten meters in diameter")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/save ?save
                                 :slip/diameter-meters 10 :slip/failed-save-prone? true :slip/meters-per-move 1
                                 :slip/driver-skill :skill/pilot :slip/driver-attribute :attribute/dexterity
                                 :slip/driver-difficulty-base ?n :slip/driver-difficulty-skill :skill/telekinesis) ?facts])

                 (and [(= ?id :technique/telekinetic-expertise)]
                      [(clojure.string/includes? ?text "without Committing Effort")]
                      [(hash-map :technique/augments :technique/telekinetic-manipulation :effort/waives-base? true) ?facts])

                 (and [(= ?id :technique/thermokinesis)]
                      [(clojure.string/includes? ?text "inanimate object")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?die ?text) ?roll]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :damage/per-skill-level ?roll
                                 :thermokinesis/lift-limit :technique/telekinetic-manipulation
                                 :thermokinesis/excludes-held-objects? true) ?facts])

                 (and [(= ?id :technique/reactive-telekinesis)]
                      [(clojure.string/includes? ?text "If both rolls hit")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/action ?action :effort/commitment ?cost
                                 :reflection/trigger :attack/physical-miss :reflection/rerolls-against-attacker 2
                                 :reflection/maximum-damage-on-two-hits? true) ?facts])

                 (and [(= ?id :technique/tangible-force-construct)]
                      [(clojure.string/includes? ?text "three-meter cube")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?ac ?text) [_ ?armor-text]]
                      [(parse-long ?armor-text) ?armor]
                      [(re-seq ?integer ?text) [?t ?h _]]
                      [(parse-long ?t) ?tech]
                      [(parse-long ?h) ?hp]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :construct/uses-per-turn 1
                                 :construct/cube-meters 3 :construct/tech-level ?tech :construct/hp ?hp :construct/ac ?armor) ?facts])

                 (and [(= ?id :technique/telekinetic-ram)]
                      [(clojure.string/includes? ?text "end of the next round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?die ?text) ?roll]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :damage/dice ?roll
                                 :ram/heavy-weapon? true :ram/disrupted-by-movement? true
                                 :ram/detonation :round/end-of-next :ram/breach-meters 5) ?facts])

                 (and [(= ?id :technique/force-puppetry)]
                      [(clojure.string/includes? ?text "no larger than a ground car")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(hash-map :technique/action ?action :effort/commitment ?cost :technique/save ?save
                                 :puppetry/sapient-only-save? true :puppetry/control-action :action/main
                                 :puppetry/maximum-size "ground car" :puppetry/requires-sight? true
                                 :puppetry/directly-suicidal? false :puppetry/controls-speech? false) ?facts])

                 (and [(= ?id :technique/telekinetic-flight)]
                      [(clojure.string/includes? ?text "twice their normal movement")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :flight/maximum-allies 6 :flight/ally-radius-meters ?range
                                 :flight/movement-multiplier 2 :flight/negates-falling-damage? true) ?facts])


                 ;; Telepathy
                 (and [(= ?id :technique/facile-mind)]
                      [(clojure.string/includes? ?text "at least a week")]
                      [(hash-map :technique/augments :technique/telepathic-contact :effort/replacement :effort/scene
                                 :contact/practice-weeks-for-free 1 :contact/instant-commitment :effort/day) ?facts])

                 (and [(= ?id :technique/transmit-thought)]
                      [(clojure.string/includes? ?text "willing target")]
                      [(?label "action" ?timing ?text) ?action]
                      [(hash-map :technique/augments :technique/telepathic-contact :technique/action ?action
                                 :contact/willing-only? true :contact/two-way? true) ?facts])

                 (and [(= ?id :technique/far-thought)]
                      [(re-seq ?kilometers ?text) [[_ ?near] [_ ?far]]]
                      [(?value ?near) ?min-km]
                      [(?value ?far) ?max-km]
                      [(* ?min-km 1000) ?min-m]
                      [(* ?max-km 1000) ?max-m]
                      [(hash-map :technique/level 2 :range/meters ?min-m) ?low]
                      [(hash-map :technique/level 3 :range/meters ?max-m) ?high]
                      [(hash-set ?low ?high) ?ranges]
                      [(hash-map :technique/augments :technique/telepathic-contact :contact/prior-contact? true
                                 :contact/allows-saveable-powers? false :contact/ranges ?ranges
                                 :contact/planetary-level 4) ?facts])

                 (and [(= ?id :technique/suppress-cognition)]
                      [(clojure.string/includes? ?text "block instantly dissolves")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(hash-map :technique/requires :technique/telepathic-contact :technique/action ?action
                                 :effort/commitment ?cost :technique/save ?save :technique/duration :duration/scene
                                 :suppression/ends-on-danger? true :suppression/immunity-after-save :duration/scene) ?facts])

                 (and [(= ?id :technique/reflex-response)]
                      [(clojure.string/includes? ?text "next available action")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(hash-map :technique/requires :technique/telepathic-contact :technique/action ?action
                                 :effort/commitment ?cost :technique/save ?save :impulse/next-action? true
                                 :impulse/self-injury? false :impulse/harm-loved-one? false) ?facts])

                 (and [(= ?id :technique/telepathic-assault)]
                      [(clojure.string/includes? ?text "halve the damage")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(re-seq ?die ?text) [?base ?high]]
                      [(hash-map :technique/requires :technique/telepathic-contact :technique/action ?action
                                 :effort/commitment ?cost :technique/save ?save :damage/dice ?base
                                 :assault/maximum-skill-dice ?high :damage/save-divisor 2 :damage/lethal? false
                                 :assault/unconscious-hours 1 :assault/waking-hp 1 :technique/uses-per-target-per-scene 1) ?facts])

                 (and [(= ?id :technique/memory-editing)]
                      [(clojure.string/includes? ?text "rest of the scene")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/requires :technique/telepathic-contact :technique/action ?action
                                 :effort/commitment ?cost :technique/save ?save :memory/maximum-hours ?n) ?facts])

                 (and [(= ?id :technique/unity-of-thought)]
                      [(clojure.string/includes? ?text "without further Effort")]
                      [(hash-map :technique/augments :technique/telepathic-contact :contact/maximum-willing-participants 6
                                 :contact/best-initiative? true :contact/discussion-minutes-per-round 5
                                 :contact/extra-rounds-per-turn 1 :contact/extra-round-for-caster? false
                                 :range/scope :range/solar-system) ?facts])


                 ;; Teleportation
                 (and [(= ?id :technique/proficient-apportation)]
                      [(clojure.string/includes? ?text "once per round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(hash-map :technique/augments :technique/personal-apportation :technique/action ?action
                                 :technique/uses-per-round 1 :apportation/free-through-meters ?range
                                 :effort/waives-surcharges? false) ?facts])

                 (and [(= ?id :technique/spatial-awareness)]
                      [(clojure.string/includes? ?text "blocked by solid objects")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(re-find ?integer ?text) ?n-text]
                      [(parse-long ?n-text) ?n]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained :range/meters ?range
                                 :awareness/degrees ?n :awareness/reads-text? false :awareness/colors? false
                                 :awareness/blocked-by-solid-objects? true) ?facts])

                 (and [(= ?id :technique/burdened-apportation)]
                      [(clojure.string/includes? ?text "three human-sized companions")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(re-find ?meters ?text) [_ ?range-text]]
                      [(parse-long ?range-text) ?range]
                      [(hash-map :technique/augments :technique/personal-apportation :effort/surcharge ?cost
                                 :apportation/allies-per-level 3 :apportation/ally-radius-meters ?range
                                 :apportation/inert-kg-per-level 200) ?facts])

                 (and [(= ?id :technique/perceptive-dislocation)]
                      [(clojure.string/includes? ?text "fifteen minutes")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :effort/commitment ?cost :dislocation/maximum-minutes 15
                                 :dislocation/locations :technique/personal-apportation) ?facts])

                 (and [(= ?id :technique/spatial-synchrony-mandala)]
                      [(clojure.string/includes? ?text "one kilogram")]
                      [(hash-map :technique/augments :technique/personal-apportation :mandala/maximum-imprints 1
                                 :mandala/meditation-hours 1 :mandala/arrival-meters 3
                                 :mandala/minimum-kg 1 :mandala/requires-willing-person? true) ?facts])

                 (and [(= ?id :technique/effortless-apportation)]
                      [(clojure.string/includes? ?text "extra cost must still be paid")]
                      [(hash-map :technique/augments :technique/personal-apportation
                                 :effort/waives-base? true :effort/waives-surcharges? false) ?facts])

                 (and [(= ?id :technique/rift-reduplication)]
                      [(clojure.string/includes? ?text "once per round")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/augments :technique/personal-apportation :technique/action ?action
                                 :effort/surcharge ?cost :apportation/extra-action :action/on-turn
                                 :technique/uses-per-round 1 :apportation/allows-execution? false) ?facts])

                 (and [(= ?id :technique/stutterjump)]
                      [(clojure.string/includes? ?text "not modified by armor")]
                      [(?label "action" ?timing ?text) ?action]
                      [(re-find ?ac ?text) [_ ?armor-text]]
                      [(parse-long ?armor-text) ?armor]
                      [(hash-map :technique/action ?action :effort/commitment :effort/maintained
                                 :armor/base-ac ?armor :armor/stacks-with-armor? false
                                 :armor/dexterity-applies? false :armor/shield-applies? false
                                 :stutterjump/negation-action :action/instant :stutterjump/negation-commitment :effort/day
                                 :stutterjump/negations-per-day 1 :stutterjump/after-damage-roll? true) ?facts])

                 (and [(= ?id :technique/deep-intrusion)]
                      [(clojure.string/includes? ?text "cannot control their precise destination")]
                      [(?label "effort" ?period ?text) ?cost]
                      [(hash-map :technique/augments :technique/personal-apportation :effort/surcharge ?cost
                                 :apportation/visible-structure? true :apportation/precise-arrival? false) ?facts])

                 (and [(= ?id :technique/offensive-apportation)]
                      [(clojure.string/includes? ?text "whether the touch hits or not")]
                      [(?label "action" ?timing ?text) ?action]
                      [(?label "effort" ?period ?text) ?cost]
                      [(?label "save" ?saving ?text) ?save]
                      [(hash-map :technique/augments :technique/personal-apportation :technique/action ?action
                                 :effort/surcharge ?cost :technique/save ?save :technique/touch? true
                                 :apportation/resisting-target-hit-skill :skill/punch :apportation/hit-bonus-skill :skill/teleportation
                                 :apportation/save-penalty-skill :skill/teleportation :apportation/pay-on-miss? true
                                 :apportation/accompany-with :technique/burdened-apportation) ?facts]))
               [(assoc ?facts :technique-effect/technique ?id :section/page ?page) ?entry]]
             (:collection/items (techniques db)) matched-label
             #"(?i)(Main|Instant|On Turn|Move) (?:action|power)"
             #"Effort(?: point| (?:must )?be Committed)? for the (scene|day)"
             #"\d+d\d+" #"(\d+) meters" #"(Mental|Evasion|Physical) saving throw"
             #"\d+" #"(\w+)-(\d+)" #"(?:AC|Armor Class (?:equal to|of)) (\d+)"
             #"([\d,]+) kilometers" cell-value)]
    (when-not (= 63 (count items))
      (throw (ex-info "Incomplete Free Edition technique effects"
                      {:pages (frequencies (map :section/page items))})))
    (resource #'technique-effects :collection/items items)))

(defn psionic-abilities
  "Independent grants at their printed skill levels. A cost applies once to
   the ability carrying it. Read shared wording from the technique or its
   level. Only clauses that stand on their own carry descriptions."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 43] :query/kind :entities
   :resource/kind :collection :resource/entity :ability
   :resource/name "Psionic Powers and Techniques"}
  [db]
  (let [items
        (d/q '[:find (distinct ?entry) .
               :in [?row ...] ?profiles ?refinement ?armory ?stutterjump ?rename
               :where
               [(get ?row :section/page) ?page]
               (or-join [?row ?profiles ?id ?level ?text ?facts]
                 (and [(get ?row :technique-level/technique) ?id]
                      [(get ?row :technique/level) ?level]
                      [(get ?row :technique-level/text) ?text]
                      [(dissoc ?row :technique-level/technique :technique-level/text :technique/level) ?facts])
                 (and [(get ?row :technique-effect/technique) ?id]
                      [(get ?profiles ?id) ?profile]
                      [(get ?profile :technique/level) ?level]
                      [(get ?profile :technique/description) ?text]
                      [(dissoc ?row :technique-effect/technique) ?facts]))
               [(name ?id) ?technique]
               [(str ?technique "-" ?level "-") ?prefix]
               (or-join [?id ?text ?level ?facts ?prefix ?grants]
                 (and [(= ?id :technique/psychic-refinement)]
                      [(get ?facts :refinement/psionic-save-bonus) ?bonus]
                      [(clojure.string/split ?text ?refinement) [?sense ?save]]
                      (or-join [?level ?facts ?detection]
                        (and [(zero? ?level)]
                             [(hash-map :ability/type :ability/detect-power-use
                                        :refinement/detect-power-use? true) ?detection])
                        (and [(= 2 ?level)]
                             [(get ?facts :refinement/inspection-rounds) ?rounds]
                             [(hash-map :ability/type :ability/inspection
                                        :refinement/inspection-rounds ?rounds) ?detection]))
                      [(vector (assoc ?detection :ability/description ?sense)
                               (hash-map :ability/type :ability/psionic-save :ability/description ?save
                                         :ability/cumulative? false :refinement/psionic-save-bonus ?bonus)) ?grants])
                 (and [(= ?id :technique/psychic-refinement)]
                      [(contains? ?facts :psychic/effort-bonus)]
                      [(vector (assoc ?facts :ability/type :ability/effort
                                      :ability/cumulative? true)) ?grants])
                 (and [(= ?id :technique/psychic-refinement)]
                      [(contains? ?facts :torching/replaces-roll?)]
                      [(vector (assoc ?facts :ability/type :ability/torching)) ?grants])

                 (and [(= ?id :technique/telekinetic-manipulation)]
                      [(zero? ?level)]
                      [(vector (assoc ?facts :ability/type :ability/hands)) ?grants])
                 (and [(= ?id :technique/telekinetic-manipulation)]
                      [(get ?facts :telekinesis/lift-kg) ?kg]
                      [(hash-map :ability/type :ability/lift :telekinesis/lift-kg ?kg) ?lift]
                      [(dissoc ?facts :telekinesis/lift-kg) ?other]
                      (or-join [?level ?lift ?other ?a ?b]
                        (and [(= ?level 1)] [(assoc ?other :ability/type :ability/hands) ?a]
                             [(identity ?lift) ?b])
                        (and [(contains? #{2 4} ?level)] [(identity ?lift) ?a]
                             [(assoc ?other :ability/type :ability/breach :technique/action :action/main) ?b])
                        (and [(= ?level 3)] [(identity ?lift) ?a]
                             [(assoc ?other :ability/type :ability/objects) ?b]))
                      [(vector ?a ?b) ?grants])

                 (and [(= ?id :technique/teratic-overload)]
                      [(select-keys ?facts [:effort/commitment :damage/per-skill-level
                                            :damage/failed-save-multiplier]) ?ordinary]
                      [(get ?facts :overload/covert-commitment) ?cost]
                      [(get ?facts :overload/covert-hp-damage) ?damage]
                      [(hash-map :effort/commitment ?cost :damage/hp ?damage :overload/covert? true) ?covert]
                      [(hash-set (assoc ?ordinary :overload/covert? false) ?covert) ?options]
                      [(dissoc ?facts :effort/commitment :damage/per-skill-level :damage/failed-save-multiplier
                               :overload/covert-commitment :overload/covert-hp-damage) ?shared]
                      [(vector (assoc ?shared :ability/type :ability/damage
                                      :ability/option-picks 1 :ability/options ?options)) ?grants])

                 (and [(= ?id :technique/telekinetic-armory)]
                      [(clojure.string/split ?text ?armory) [?weapons ?armor]]
                      [(select-keys ?facts [:armory/tech-level :armory/attack-skill :armory/modifiers
                                            :technique/action :effort/commitment]) ?gear]
                      [(dissoc ?facts :armory/tech-level :armory/attack-skill :armory/modifiers
                               :technique/action :effort/commitment) ?protection]
                      [(keyword "ability" (str ?prefix "weapons")) ?base]
                      [(vector (assoc ?gear :ability/type :ability/weapons :ability/description ?weapons)
                               (assoc ?protection :ability/type :ability/armor :ability/description ?armor
                                      :ability/optional? true :ability/requires-ability ?base)) ?grants])

                 (and [(= ?id :technique/stutterjump)]
                      [(clojure.string/split ?text ?stutterjump) [?active ?negate]]
                      [(dissoc ?facts :stutterjump/negation-commitment :stutterjump/negation-action
                               :stutterjump/negations-per-day :stutterjump/after-damage-roll?) ?armor]
                      [(keyword "ability" (str ?prefix "armor")) ?base]
                      [(vector (assoc ?armor :ability/type :ability/armor :ability/description ?active)
                               (hash-map :ability/type :ability/negate-hit :ability/description ?negate
                                         :ability/requires-ability ?base :ability/negate-hit? true
                                         :technique/action (get ?facts :stutterjump/negation-action)
                                         :effort/commitment (get ?facts :stutterjump/negation-commitment)
                                         :ability/uses-per-day (get ?facts :stutterjump/negations-per-day)
                                         :stutterjump/after-damage-roll? (get ?facts :stutterjump/after-damage-roll?))) ?grants])

                 ;; A single activation can grant several benefits or resolve
                 ;; differently for each target. Only the activation pays.
                 (and [(= ?id :technique/holistic-optimization-patterning)]
                      [(clojure.string/split ?text (re-pattern " (?=This boost lasts|along with 20 extra)"))
                       [?activation ?bonus ?hp]]
                      [(clojure.string/includes? ?text "temporary hit points first")]
                      [(dissoc ?facts :optimization/attributes :optimization/rolls :optimization/bonus
                               :optimization/temporary-hp) ?cost]
                      [(select-keys ?facts [:optimization/attributes :optimization/rolls :optimization/bonus]) ?rolls]
                      [(keyword "ability" (str ?prefix "augmentation")) ?base]
                      [(vector (assoc ?cost :ability/type :ability/augmentation :ability/description ?activation
                                      :optimization/self-or-touched-ally? true)
                               (assoc ?rolls :ability/type :ability/roll-bonus :ability/description ?bonus
                                      :ability/requires-ability ?base)
                               (hash-map :ability/type :ability/temporary-hp :ability/description ?hp
                                         :ability/requires-ability ?base :optimization/temporary-hp-spent-first? true
                                         :optimization/temporary-hp (get ?facts :optimization/temporary-hp))) ?grants])

                 (and [(= ?id :technique/slip-field)]
                      [(clojure.string/split ?text (re-pattern " (?=All chosen targets|If used against|Targets who save)"))
                       [?field ?fall ?vehicle ?immunity]]
                      [(clojure.string/includes? ?vehicle "driving directly forward for a round")]
                      [(clojure.string/includes? ?immunity "immune to this technique for the scene")]
                      [(select-keys ?facts [:technique/action :effort/commitment :slip/diameter-meters]) ?cost]
                      [(select-keys ?facts [:technique/save :slip/failed-save-prone? :slip/meters-per-move]) ?prone]
                      [(select-keys ?facts [:slip/driver-attribute :slip/driver-skill :slip/driver-difficulty-base
                                            :slip/driver-difficulty-skill]) ?driver]
                      [(keyword "ability" (str ?prefix "reduce-friction")) ?base]
                      [(vector (assoc ?cost :ability/type :ability/reduce-friction :ability/description ?field
                                      :slip/requires-sight? true)
                               (assoc ?prone :ability/type :ability/prone :ability/description ?fall
                                      :ability/requires-ability ?base :ability/condition :save/failure
                                      :slip/can-stand? false)
                               (assoc ?driver :ability/type :ability/lose-control :ability/description ?vehicle
                                      :ability/requires-ability ?base :ability/condition :check/failure
                                      :slip/ground-vehicle-only? true :slip/forward-rounds 1
                                      :slip/crashes-into-obstacles? true)
                               (hash-map :ability/type :ability/immunity :ability/description ?immunity
                                         :ability/requires-ability ?base :ability/condition :save/success
                                         :technique/save (get ?facts :technique/save)
                                         :ability/duration :duration/scene :slip/this-technique-only? true)) ?grants])

                 (and [(= ?id :technique/telekinetic-ram)]
                      [(clojure.string/split ?text (re-pattern " (?=Once the ram|create a five-meter|or inflict)"))
                       [?activation ?vehicle ?breach ?damage]]
                      [(clojure.string/includes? ?vehicle "destroy any immobile civilian vehicle")]
                      [(clojure.string/includes? ?breach "short of hardened military fortifications")]
                      [(dissoc ?facts :damage/dice :ram/heavy-weapon? :ram/breach-meters) ?cost]
                      [(keyword "ability" (str ?prefix "detonation")) ?base]
                      [(vector (assoc ?cost :ability/type :ability/detonation :ability/description ?activation
                                      :ram/requires-sight? true :ram/target-count 1)
                               (hash-map :ability/type :ability/destroy-vehicle :ability/description ?vehicle
                                         :ability/requires-ability ?base :ability/condition :ram/immobile-civilian-vehicle)
                               (hash-map :ability/type :ability/breach :ability/description ?breach
                                         :ability/requires-ability ?base :ability/condition :ram/below-hardened-fortification
                                         :ram/breach-meters (get ?facts :ram/breach-meters))
                               (hash-map :ability/type :ability/damage :ability/description ?damage
                                         :ability/requires-ability ?base :ability/condition :ram/other-target
                                         :damage/dice (get ?facts :damage/dice)
                                         :ram/heavy-weapon? (get ?facts :ram/heavy-weapon?))) ?grants])

                 (and [(= ?id :technique/impervious-pavis-of-will)]
                      [(clojure.string/split ?text (re-pattern " (?=By Committing Effort)")) [?self ?allies]]
                      [(keyword "ability" (str ?prefix "immunity")) ?base]
                      [(vector (hash-map :ability/type :ability/immunity :ability/description ?self
                                         :pavis/discipline-picks (get ?facts :pavis/discipline-picks)
                                         :pavis/repeatable? (get ?facts :pavis/repeatable?))
                               (hash-map :ability/type :ability/share-immunity :ability/description ?allies
                                         :ability/requires-ability ?base :pavis/all-negated-disciplines? true
                                         :ability/action (get ?facts :pavis/allies-action)
                                         :ability/duration (get ?facts :pavis/allies-duration)
                                         :effort/commitment (get ?facts :pavis/allies-commitment)
                                         :pavis/allies-radius-meters (get ?facts :pavis/allies-radius-meters))) ?grants])

                 (and [(= ?id :technique/pressure-field)]
                      [(clojure.string/split ?text (re-pattern " (?=By Committing Effort)")) [?self ?allies]]
                      [(dissoc ?facts :pressure/maximum-allies :pressure/allies-commitment) ?shield]
                      [(keyword "ability" (str ?prefix "vacuum-protection")) ?base]
                      [(vector (assoc ?shield :ability/type :ability/vacuum-protection :ability/description ?self)
                               (hash-map :ability/type :ability/share-protection :ability/description ?allies
                                         :ability/requires-ability ?base :ability/duration :duration/until-effort-reclaimed
                                         :effort/commitment (get ?facts :pressure/allies-commitment)
                                         :pressure/maximum-allies (get ?facts :pressure/maximum-allies))) ?grants])

                 (and [(= ?id :technique/major-organ-restoration)]
                      [(clojure.string/split ?text (re-pattern " (?=It can even be used)")) [?restore ?trauma]]
                      [(select-keys ?facts [:technique/augments :restoration/congenital?
                                            :restoration/regrow-organs-and-limbs?]) ?ordinary]
                      [(dissoc ?facts :restoration/congenital? :restoration/regrow-organs-and-limbs?) ?severe]
                      [(vector (assoc ?ordinary :ability/type :ability/restoration :ability/description ?restore)
                               (assoc ?severe :ability/type :ability/stabilization :ability/description ?trauma
                                      :ability/condition :restoration/severe-trauma)) ?grants])

                 (and [(= ?id :technique/force-puppetry)]
                      [(clojure.string/split ?text (re-pattern " (?=If the telekinetic spends)")) [?bind ?control]]
                      [(dissoc ?facts :puppetry/control-action :puppetry/directly-suicidal? :puppetry/controls-speech?) ?bind-facts]
                      [(keyword "ability" (str ?prefix "immobilize")) ?base]
                      [(vector (assoc ?bind-facts :ability/type :ability/immobilize :ability/description ?bind
                                      :ability/duration :duration/scene :puppetry/ends-on-loss-of-sight? true
                                      :puppetry/ends-on-perceived-mortal-danger? true)
                               (hash-map :ability/type :ability/control :ability/description ?control
                                         :ability/requires-ability ?base :ability/action (get ?facts :puppetry/control-action)
                                         :puppetry/directly-suicidal? (get ?facts :puppetry/directly-suicidal?)
                                         :puppetry/controls-speech? (get ?facts :puppetry/controls-speech?))) ?grants])

                 (and [(= ?id :technique/cursed-luck)]
                      [(clojure.string/split ?text (re-pattern " (?=The target must roll|Any attempts to hit)"))
                       [?curse ?target ?attackers]]
                      [(dissoc ?facts :luck/target-keeps-worst? :luck/attackers-may-keep-best? :luck/rolls) ?cost]
                      [(keyword "ability" (str ?prefix "curse")) ?base]
                      [(vector (assoc ?cost :ability/type :ability/curse :ability/description ?curse
                                      :luck/animate-only? true :luck/excludes-vehicles? true)
                               (hash-map :ability/type :ability/keep-worst :ability/description ?target
                                         :ability/requires-ability ?base :luck/rolls (get ?facts :luck/rolls)
                                         :luck/target-keeps-worst? (get ?facts :luck/target-keeps-worst?)
                                         :luck/affected-rolls #{:roll/hit :roll/damage :roll/skill :roll/save})
                               (hash-map :ability/type :ability/keep-best :ability/description ?attackers
                                         :ability/requires-ability ?base :luck/rolls (get ?facts :luck/rolls)
                                         :luck/attackers-may-keep-best? (get ?facts :luck/attackers-may-keep-best?)
                                         :luck/affected-rolls #{:roll/hit :roll/damage})) ?grants])

                 (and [(= ?id :technique/unity-of-thought)]
                      [(clojure.string/split ?text (re-pattern " (?=While under its effect|At the table|Every combat turn)"))
                       [?link ?initiative ?discussion ?extra]]
                      [(select-keys ?facts [:technique/augments :contact/maximum-willing-participants :range/scope]) ?group]
                      [(keyword "ability" (str ?prefix "group-contact")) ?base]
                      [(vector (assoc ?group :ability/type :ability/group-contact :ability/description ?link
                                      :contact/ends-on-new-contact? true :contact/additional-effort 0)
                               (hash-map :ability/type :ability/initiative :ability/description ?initiative
                                         :ability/requires-ability ?base :contact/shares-location-and-condition? true
                                         :contact/best-initiative? (get ?facts :contact/best-initiative?))
                               (hash-map :ability/type :ability/coordination :ability/description ?discussion
                                         :ability/requires-ability ?base
                                         :contact/discussion-minutes-per-round (get ?facts :contact/discussion-minutes-per-round))
                               (hash-map :ability/type :ability/extra-round :ability/description ?extra
                                         :ability/requires-ability ?base
                                         :contact/extra-rounds-per-turn (get ?facts :contact/extra-rounds-per-turn)
                                         :contact/extra-round-for-caster? (get ?facts :contact/extra-round-for-caster?))) ?grants])

                 (and [(= ?id :technique/telepathic-contact)]
                      [(get [:ability/emotions :ability/language :ability/read-thoughts
                             :ability/single-question :ability/topic-memory] ?level) ?kind]
                      [(vector (assoc ?facts :ability/type ?kind)) ?grants])
                 (and [(= ?id :technique/psychic-succor)]
                      [(get {0 :ability/stabilization} ?level :ability/healing) ?kind]
                      [(vector (assoc ?facts :ability/type ?kind)) ?grants])
                 (and [(get {:technique/oracle :ability/foresight
                             :technique/personal-apportation :ability/range
                             :technique/accelerated-succor :ability/healing
                             :technique/alternate-outcome :ability/reroll
                             :technique/anguished-vision :ability/rewind
                             :technique/burdened-apportation :ability/passengers
                             :technique/cloak-powers :ability/conceal
                             :technique/concert-of-minds :ability/shared-effort
                             :technique/deep-intrusion :ability/arrival
                             :technique/destiny-s-shield :ability/reroll
                             :technique/effortless-apportation :ability/effort-waiver
                             :technique/facile-mind :ability/effort
                             :technique/far-thought :ability/range
                             :technique/flawless-mastery :ability/effort-waiver
                             :technique/forced-outcome :ability/probability
                             :technique/impact-sump :ability/negate-damage
                             :technique/intuitive-response :ability/initiative
                             :technique/invincible-stand :ability/zero-hp
                             :technique/kinetic-transversal :ability/movement
                             :technique/mastered-succor :ability/effort-waiver
                             :technique/memory-editing :ability/alter-memory
                             :technique/metadimensional-friction :ability/damage
                             :technique/metamorph :ability/shapechange
                             :technique/mindtracing :ability/shared-senses
                             :technique/neural-trap :ability/deny-save
                             :technique/not-my-time :ability/escape-death
                             :technique/offensive-apportation :ability/teleport
                             :technique/organic-purification-protocols :ability/healing
                             :technique/perceptive-dislocation :ability/remote-senses
                             :technique/proficient-apportation :ability/teleport
                             :technique/prophecy :ability/foresight
                             :technique/psychic-static :ability/negate-power
                             :technique/psychic-tutelage :ability/training
                             :technique/quintessential-reconstruction :ability/regeneration
                             :technique/reactive-telekinesis :ability/reflect-attack
                             :technique/reflex-response :ability/compulsion
                             :technique/remote-repair :ability/range
                             :technique/rift-reduplication :ability/extra-action
                             :technique/sense-the-need :ability/retroactive-items
                             :technique/spatial-awareness :ability/senses
                             :technique/spatial-synchrony-mandala :ability/arrival
                             :technique/suppress-cognition :ability/conceal
                             :technique/surge-momentum :ability/save-penalty
                             :technique/suspended-manifestation :ability/suspend-power
                             :technique/synthetic-adaptation :ability/eligible-targets
                             :technique/tangible-force-construct :ability/construct
                             :technique/telekinetic-expertise :ability/effort-waiver
                             :technique/telekinetic-flight :ability/flight
                             :technique/telepathic-assault :ability/damage
                             :technique/terminal-reflection :ability/surprise
                             :technique/thermokinesis :ability/temperature
                             :technique/tissue-integrity-field :ability/area-healing
                             :technique/transmit-thought :ability/communication} ?id) ?kind]
                      [(vector (assoc ?facts :ability/type ?kind)) ?grants]))
               [(count ?grants) ?n]
               [(range ?n) [?i ...]]
               [(inc ?i) ?order]
               [(nth ?grants ?i) ?raw]
               [(?rename ?raw {:technique/action :ability/action :technique/duration :ability/duration}) ?grant]
               [(get ?grant :ability/type) ?type]
               [(keyword "ability" (str ?prefix (name ?type))) ?ident]
               [(assoc ?grant :db/ident ?ident :ability/technique ?id :ability/level ?level
                       :ability/order ?order :section/page ?page) ?entry]]
             (concat (:collection/items (core-technique-levels db))
                     (:collection/items (technique-effects db)))
             (into {} (map (juxt :db/ident identity)) (:collection/items (techniques db)))
             #" (?=They gain a|Their saving throw)"
             #"\n\n" #" (?=While Stutterjump is active)" set/rename-keys)]
    (when-not (and (= 93 (count (set (map (juxt :ability/technique :ability/level) items))))
                   (= (count items) (count (set (map :db/ident items)))))
      (throw (ex-info "Missing or duplicate psionic abilities" {:count (count items)})))
    (resource #'psionic-abilities :collection/items items)))

(defn torching-table
  "One result for every face, including the two printed ranges."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [31 31] :query/kind :table :db/ident :swn.table/torching
   :resource/kind :table :table/kind :dice}
  [db]
  (resource #'torching-table
      (dice-table "Torching Result"
              (d/q '[:find [?die (distinct ?entry)]
                     :in $ ?table ?row
                     :where
                     [_ :PDFTextStripper/getText ?text]
                     [(re-find ?table ?text) [_ ?die ?rows]]
                     [(re-seq ?row ?rows) [[_ ?range ?result]]]
                     [(com.shc.stars-without-numbers.chapters.shared/inclusive-range ?range) [?roll ...]]
                     [(com.shc.stars-without-numbers.chapters.shared/label-ident "torching" ?result) ?action]
                     [(hash-map :table/roll ?roll :table/action ?action :table/result ?result) ?entry]]
                   db #"(?m)^(d\d+) Torching Result\n((?:\d[^\n]+\n)+)" #"(?m)^([\d-]+) (.+)$"))))

(defn torching-actions
  "Permanent consequences of torching. The threshold applies after the loss."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [31 31] :query/kind :entities
   :resource/kind :collection :resource/entity :action :resource/name "Torching Result"}
  [db]
  (let [table (torching-table db)
        rows (:table/rows table)
        actions
        (d/q '[:find (distinct ?action) .
               :in [?row ...] ?loss ?choice
               :where
               [(get ?row :table/result) ?label]
               [(get ?row :table/action) ?id]
               (or-join [?label ?id ?action]
                 (and [(= ?label "No harm is done by the torching")]
                      [(hash-map :db/ident ?id :action/name ?label :action/type :action/no-harm) ?action])
                 (and [(re-matches ?loss ?label) [_ ?n ?name]]
                      [(parse-long ?n) ?points]
                      [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?name) ?attr]
                      [(hash-map :db/ident ?id :action/name ?label :action/type :action/lose-attribute
                                 :action/points ?points :action/attribute ?attr
                                 :action/rule :swn.rule/torching) ?action])
                 (and [(re-matches ?choice ?label) [_ ?n]]
                      [(parse-long ?n) ?points]
                      [(hash-map :db/ident ?id :action/name ?label :action/type :action/lose-attribute
                                 :action/points ?points :action/attribute-group :attribute-group/any-stat
                                 :action/rule :swn.rule/torching) ?action]))]
             rows #"Lose (\d+) point from your (\w+) score" #"Lose (\d+) point from an attribute you choose")]
    (when-not (= (set (map :table/result rows)) (set (map :action/name actions)))
      (throw (ex-info "Unrecognized torching outcome" {:rows rows})))
    (resource #'torching-actions
              {:collection/items actions
               :torching/rule {:db/ident :swn.rule/torching
                               :rule/name "Torching" :section/page 31
                               :rule/description
                               (d/q '[:find ?description .
                                      :in $ ?pattern ?clean
                                      :where
                                      [_ :PDFTextStripper/getText ?text]
                                      [(re-find ?pattern ?text) [_ ?body]]
                                      [(?clean ?body) ?description]]
                                    db #"(?ms)^Torching\n(.*?)^Attitudes Toward Psychics$"
                                    #(prose (str/replace % #"(?m)^d6 Torching Result\n(?:\d.+\n)+" "")))
                               :torching/table (:db/ident table)
                               :torching/permanent? true :torching/below 3
                               :torching/feral-attribute :attribute/wisdom
                               :torching/other-outcome :torching/dead-or-nonviable}})))

(defn psionics-rules
  "Chapter prose in printed positions. Named discipline rules appear as :section/rule references."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [29 43] :query/kind :rules
   :resource/kind :sections :resource/entity :section
   :resource/name "Psionics"}
  [db]
  (let [sections
        (d/q section-query db
             [[29 0 #"(?ms)^(PSIONICS)\n(.*?)^Psychic Characters and Training$"]
              [29 1 #"(?ms)^(Psychic Characters and Training)\n(.*?)^Psionic Skills$"]
              [30 0 #"(?ms)^(Psionic Skills)\n(.*?)^Psionic Powers and Techniques$"]
              [30 1 #"(?ms)^(Psionic Powers and Techniques)\n(.*?)^Psionics •31"]
              [31 0 #"(?ms)^(Effort and Psychic Abilities)\n(.*?)^Torching$"]
              [31 3 #"(?ms)^(Attitudes Toward Psychics)\n(.*?)^32•"]
              ;; These sidebars follow the techniques on their printed pages.
              [33 0 #"(?ms)^(Biopsionics and Hospitals)\n(.*?)^Biopsionics •33"]
              [39 0 #"(?ms)^(Bot Scrapping)\n(.*?)^Telekinesis •39"]
              [41 0 #"(?ms)^(Telepathic Control)\n(.*?)^Telepathy •41"]]
             #(paragraphs (str/replace % #"(?m)^30• Psionics\n" "")))
        ;; Collect headings in source order. Each discipline starts with its
        ;; own heading, an optional rules sidebar and its core technique.
        headings
        (d/q '[:find ?page ?index ?entry
               :in $ ?section ?odd-header ?pages ?titles ?rule ?identify
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?section ?text) [_ ?chapter]]
               [(clojure.string/replace ?chapter ?odd-header "$2• $1") ?normalized]
               [(re-seq ?pages ?normalized) [[_ ?number ?discipline ?body]]]
               [(parse-long ?number) ?page]
               [(re-seq ?titles ?body) ?names]
               [(map-indexed vector ?names) [[?index [_ ?title]]]]
               (or-join [?discipline ?title ?identify ?rule ?entry]
                 (and [(= ?discipline ?title)]
                      [(?identify "discipline" ?title) ?id]
                      [(hash-map :section/discipline ?id) ?entry])
                 (and [(re-matches ?rule ?title)]
                      [(?identify "swn.rule" ?title) ?id]
                      [(hash-map :section/rule ?id) ?entry])
                 (and [(not= ?discipline ?title)]
                      [(not (re-matches ?rule ?title))]
                      [(?identify "technique" ?title) ?id]
                      [(hash-map :section/technique ?id) ?entry]))]
             db #"(?ms)^(32• Biopsionics\n.*?)^SYSTEMS$"
             #"(?m)^(\w+) •(\d+)\h*$"
             #"(?ms)^(\d+)• (\w+)\n(.*?)(?=^\d+•|\z)"
             #"(?m)^(?=Core Technique- |[^\n]+ Level-[1-4]|\w+$|System Strain$|Bending the Future$|Using and Detecting Telepathy$)(?:Core Technique- )?([^\n]+?)(?: Level-[1-4])?\h*$"
             discipline-heading label-ident)]
    (resource #'psionics-rules :sections/items
      (set (for [page (range 29 44)
                 :let [links (map last (sort-by second (filter #(= page (first %)) headings)))
                       text (sort-by :section/index (filter #(= page (:section/page %)) sections))]
                 [i item] (map-indexed vector
                             (if (= page 31)
                               [(first text) {:section/rule :swn.rule/torching}
                                {:section/table :swn.table/torching} (last text)]
                               (concat links text)))]
             (assoc item :section/page page :section/index i))))))

(defn psionic-training-rules
  "Core access, additional purchases and retraining on printed page 30."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [30 30] :query/kind :entities
   :resource/kind :rule :resource/entity :technique :resource/name "Psionic Powers and Techniques"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean ?level
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?section ?text) [_ ?body]]
               [(?clean ?body) ?rules]
               [(re-find ?level ?rules) [_ ?digits]]
               [(parse-long ?digits) ?minimum]
               [(clojure.string/includes? ?rules "Core techniques improve naturally") ?automatic]
               [(clojure.string/includes? ?rules "paying one point per level")]
               [(clojure.string/includes? ?rules "at the GM’s discretion") ?permission]
               [(clojure.string/includes? ?rules "equal or lower required skill level") ?limited]
               [(hash-map :db/ident :swn.rule/psionic-training
                          :training/core-minimum-level ?minimum :training/core-automatic? ?automatic
                          :training/core-cost 0
                          :training/advancement-rule :swn.rule/class-advancement
                          :training/retraining-gm-approval? ?permission
                          :training/retraining-equal-or-lower? ?limited) ?rule]]
             db #"(?ms)^Psionic Powers and Techniques\n(.*?)^Psionics •31" prose
             #"obtains level-(\d+) proficiency")]
    (resource #'psionic-training-rules rule)))

(defn effort-rules
  "Commitment periods and recovery. The class abilities supply maximum Effort."
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [31 31] :query/kind :entities
   :resource/kind :rule :resource/entity :effort :resource/name "Effort and Psychic Abilities"}
  [db]
  (let [rule
        (d/q '[:find ?rule .
               :in $ ?section ?clean
               :where
               [_ :PDFTextStripper/getText ?text]
               [(re-find ?section ?text) [_ ?body]]
               [(?clean ?body) ?rules]
               [(clojure.string/includes? ?rules "commit only one point")]
               [(clojure.string/includes? ?rules "period is over, the Effort returns") ?returns]
               [(clojure.string/includes? ?rules "refreshed after a good night’s rest") ?rest]
               [(clojure.string/includes? ?rules "once per round") ?once]
               [(clojure.string/includes? ?rules "free point of Effort that lasts for the rest of the scene")]
               [(hash-map :db/ident :swn.rule/effort :effort/points-per-commitment 1
                          :effort/returns-on-expiry? ?returns :effort/rest-refreshes-all? ?rest
                          :torching/action :action/instant :torching/once-per-round? ?once
                          :torching/effort 1 :torching/duration :duration/scene
                          :torching/can-exceed-maximum? true :torching/consequences :swn.rule/torching) ?rule]]
             db #"(?ms)^Effort and Psychic Abilities\n(.*?)^d6 Torching Result$" prose)]
    (resource #'effort-rules rule)))

(def ^:private discipline-rule-query
  '[:find ?rule .
    :in $ ?pattern ?heading ?page ?clean
    :where
    [_ :PDFTextStripper/getText ?text]
    [(re-seq ?pattern ?text) [[_ ?number _ ?intro _ _]]]
    [(= (parse-long ?number) ?page)]
    [(re-find ?heading ?intro) ?title]
    [(clojure.string/split ?intro ?heading 2) [_ ?body]]
    [(?clean ?body) ?description]
    [(com.shc.stars-without-numbers.chapters.shared/label-ident "swn.rule" ?title) ?id]
    [(hash-map :db/ident ?id :rule/name ?title :rule/description ?description
               :section/page ?page) ?rule]])

(defn system-strain-rules
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [32 32] :query/kind :entities
   :resource/kind :rule :resource/entity :system-strain :resource/name "System Strain"}
  [db]
  (resource #'system-strain-rules
    (d/q '[:find ?rule .
           :in ?base ?limit
           :where
           [(get ?base :rule/description) ?rules]
           [(re-find ?limit ?rules) [_ ?name]]
           [(com.shc.stars-without-numbers.chapters.shared/label-ident "attribute" ?name) ?ref]
           [(clojure.string/includes? ?rules "one point after each night of rest")]
           [(clojure.string/includes? ?rules "not compromised by sickness or privation")]
           [(assoc ?base :strain/maximum-attribute ?ref
                   :strain/effect-fails-above-maximum? true :strain/recovery-per-night 1
                   :strain/requires-food? true :strain/blocked-by #{:strain/sickness :strain/privation}) ?rule]]
         (d/q discipline-rule-query db discipline-pattern discipline-heading 32 prose)
         #"exceed their (\w+) score, the effect fails")))

(defn bending-the-future-rules
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [36 36] :query/kind :entities
   :resource/kind :rule :resource/entity :bending-the-future :resource/name "Bending the Future"}
  [db]
  (resource #'bending-the-future-rules
    (d/q discipline-rule-query db discipline-pattern discipline-heading 36 prose)))

(defn using-and-detecting-telepathy-rules
  {:query/book :stars-without-number :query/chapter :psionics
   :query/pages [40 40] :query/kind :entities
   :resource/kind :rule :resource/entity :using-and-detecting-telepathy
   :resource/name "Using and Detecting Telepathy"}
  [db]
  (resource #'using-and-detecting-telepathy-rules
    (d/q discipline-rule-query db discipline-pattern discipline-heading 40 prose)))

(comment
  ;; Load this file, then evaluate the do form once in this namespace.
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect)))
    (def db (d/db conn)))

  (disciplines db)

  (core-techniques db)

  (techniques db)

  (core-technique-levels db)

  (matched-label "action" #"(On Turn|Main) action" "As an On Turn action")

  (technique-effects db)

  (psionic-abilities db)

  (torching-table db)

  (torching-actions db)

  (psionics-rules db)

  (psionic-training-rules db)

  (effort-rules db)

  (system-strain-rules db)

  (bending-the-future-rules db)

  (using-and-detecting-telepathy-rules db)

  (d/close conn))
