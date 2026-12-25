(ns com.shc.stars-without-numbers.chapters-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters :as ch]
            [com.shc.stars-without-numbers.resources :as resources]
            [com.shc.stars-without-numbers.chapters.character-creation :as character]
            [com.shc.stars-without-numbers.db :as db]
            [com.shc.stars-without-numbers.game-questions-test :as questions]
            [com.shc.stars-without-numbers.gameplay-test :as gameplay]
            [com.shc.stars-without-numbers.characters-test :as characters]
            [com.shc.stars-without-numbers.hazard-rules-test :as hazards]
            [com.shc.stars-without-numbers.psionic-abilities-test :as psionics]
            [datalevin.core :as d]))

(defn- temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory
            "swn-test-" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- delete-temp! [dir]
  (doseq [f (reverse (file-seq dir))]
    (io/delete-file f)))

(deftest resource-editions
  (let [dir (temp-dir)
        initial [{:resource/query 'one :db/ident :example/a :example/value 1}
                 {:resource/query 'two :table/action :example/a}]
        updated [{:resource/query 'one :db/ident :example/b :example/value 2}]]
    (try
      (is (thrown? clojure.lang.ExceptionInfo (db/connect-resources dir)))
      (let [first-edition (db/publish-resources! dir initial)
            old (db/connect-resources dir)]
        (try
          (is (= first-edition (db/publish-resources! dir initial)))
          (is (thrown? clojure.lang.ExceptionInfo (db/publish-resources! dir [(second initial)])))
          (is (= first-edition (db/publish-resources! dir initial)))
          (is (not= first-edition (db/publish-resources! dir updated)))
          (is (= 2 (count (d/datoms (d/db old) :ave :resource/query))))
          (let [new (db/connect-resources dir)]
            (try
              (is (= #{[:example/b 2]}
                     (d/q '[:find ?id ?value :where
                            [?e :db/ident ?id] [?e :example/value ?value]] (d/db new))))
              (is (empty? (d/datoms (d/db new) :ave :table/action)))
              (finally (d/close new))))
          (finally (d/close old))))
      (finally (delete-temp! dir)))))

(deftest rulebook-queries
  ;; Use a populated rulebook directory when supplied. The normal loader
  ;; imports the local Free Edition on first use.
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            queries (ch/query-vars {})
            by-var (into {} (map (juxt identity #(% snapshot))) queries)
            results (into {} (for [[v result] by-var] [(:name (meta v)) result]))]
        (testing "Every discoverable query returns a self-describing resource"
          (is (= 273 (count by-var)))
          (is (= results (edn/read-string (pr-str results))))
          (doseq [v queries
                  :let [{:keys [name query/book query/chapter query/pages] :as m} (meta v)
                        result (by-var v)
                        fields [:resource/kind :resource/entity :table/kind]]]
            (testing (str name)
              (is (= '([db]) (:arglists m)))
              (is (map? result))
              (is (= (symbol v) (:resource/query result)))
              (is (identical? v (requiring-resolve (:resource/query result))))
              (is (= [book chapter pages] ((juxt :source/book :source/chapter :source/pages) result)))
              (is (= (select-keys m fields) (select-keys result fields)))
              (is (not (str/blank? (:resource/name result))))
              (is (seq (case (:resource/kind result)
                         :collection (:collection/items result)
                         :sections (:sections/items result)
                         :sequence (or (:sequence/steps result) (:sequence/events result))
                         :rule (select-keys result [:db/ident])
                         :table (or (:table/rows result) (:table/tables result))))))))
        (testing "PDF outline and zero-based page navigation"
          (is (= 14 (count (ch/all-chapters snapshot))))
          (is (= "Character Creation" (:character-creation (ch/titles snapshot))))
          (is (= (range 6 32) (ch/page-numbers snapshot "Character Creation")))
          (is (= ["Expert" "Psychic" "Warrior" "Adventurer"]
                 (mapv :section/title (ch/subsections snapshot "Character Creation/Character Classes"))))
          (is (= 9 (:schema/index (ch/page snapshot 9))))
          (is (= [0.0 0.0 612.0 792.0] (ch/page-layout snapshot 9)))
          (is (str/includes? (ch/page-text snapshot 9) "ATTRIBUTES"))
          (is (= #{'attribute-effects-table 'attribute-modifier-table}
                 (set (map :table/query (ch/page-tables snapshot 9)))))
          (is (nil? (ch/page snapshot 261))))
        (testing "Discovery and section order"
          (is (= 12 (count (ch/query-vars {:query/kind :rules}))))
          (is (= 13 (count (set (map (comp :query/chapter meta) queries)))))
          (is (= #{'disciplines 'core-techniques 'techniques 'torching-table 'torching-actions 'psionics-rules
                   'psionic-training-rules 'effort-rules 'system-strain-rules
                   'bending-the-future-rules 'using-and-detecting-telepathy-rules 'psionic-abilities}
                 (set (map (comp :name meta) (ch/query-vars {:query/chapter :psionics})))))
          (is (= #{'core-technique-levels 'technique-effects}
                 (set (map (comp :name meta) (ch/query-vars {:query/intermediate? true})))))
          (doseq [v (ch/query-vars {:query/kind :rules})
                  :let [{:keys [name] [start end] :query/pages} (meta v)
                        rows (:sections/items (results name))]]
            (is (= (count rows) (count (set (map (juxt :section/page :section/index) rows)))) (str name))
            (is (every? #(and (<= start (:section/page %) end)
                              (if-let [link (some (set (keys %)) [:section/background :section/class :section/discipline :section/technique
                                                                :section/sequence :section/world-tag :section/catalog
                                                                :section/rule :section/table :section/action :section/combat-action
                                                                :section/lens :section/focus :section/alien-origin])]
                                (= #{:section/page :section/index link} (set (keys (dissoc % :section/title))))
                                (and (not (str/blank? (:section/title %)))
                                     (vector? (:section/paragraphs %))
                                     (seq (:section/paragraphs %))))) rows) (str name))))

        (testing "Character sheet labels retain their positions and links"
          (let [front (:collection/items (results 'character-sheet-front))
                back (:collection/items (results 'character-sheet-back))
                marks (results 'character-sheet-callouts)
                labels (frequencies (map :sheet/label front))]
            (is (= 3 (count (ch/query-vars {:query/chapter :character-sheet}))))
            (is (= [9 8 6 3] (mapv labels ["Name" "Mods" "Lvl" "AC"])))
            (is (= 9 (count (set (for [item front :when (= "Name" (:sheet/label item))]
                                   [(:sheet/x item) (:sheet/y item)])))))
            (is (= 25 (count (set (keep :sheet/skill front)))))
            (is (= 6 (count (set (keep :sheet/attribute front)))))
            (is (= #{:save/physical :save/evasion :save/mental} (set (keep :sheet/save front))))
            (is (= [:swn.rule/system-strain] (keep :sheet/rule front)))
            (is (= ["Administer" "Connect" "Exert" "Fix" "Heal" "Know" "Lead" "Notice" "Perform"]
                   (for [item front :when (and (:sheet/skill item) (< (:sheet/x item) 300))]
                     (:sheet/label item))))
            (is (labels "Max: +2 at lvl 3 | +3 at lvl 6 | +4 at lvl 9"))
            (is (labels "Weapons Range and Ammo Total Atk Bonus"))
            (is (= 13 (count back)))
            (is (every? (set (map :sheet/label back))
                        ["Current Goals" "Aliases / ID’s" "Stowed Equipment (Backpack)" "Starship Details"]))
            (is (every? #(and (< 0 (:sheet/x %) 792) (< 0 (:sheet/y %) 612)) (concat front back)))
            (is (= (:db/ident (results 'character-creation-steps)) (:sheet/sequence marks)))
            (is (= [[1 2] [3] [4 5 9] [6] [7 8] [10] [11] [12] [13] [14 15] [16] [17] [18]]
                   (mapv :sheet/steps (:collection/items marks))))))
        (testing "Character creation"
          (doseq [key '[character-creation-steps skills psychic-skills attribute-growth-rules
                        equipment-packages classes foci backgrounds]
                  :let [resource (results key)
                        section (some #(when (= (:resource/name resource) (:section/title %)) %)
                                      (:sections/items (results 'character-creation-rules)))]]
            (is (seq (:resource/description resource)) (str key))
            (is (= (:section/page section) (:source/description-page resource)) (str key))
            (is (= (str/join "\n\n" (:section/paragraphs section))
                   (:resource/description resource)) (str key)))
          (let [summary (results 'character-creation-steps)
                steps (:sequence/steps summary)]
            (is (= "A Summary of Character Creation" (:resource/name summary)))
            (is (str/starts-with? (:resource/description summary) "For your convenience"))
            (is (vector? steps))
            (is (= (range 1 19) (map :step/number steps)))
            (is (= [[9 :swn.rule/hobby-skill]]
                   (for [step steps :when (:step/selection step)]
                     [(:step/number step) (:step/selection step)])))
            (is (every? #(and (pos-int? (:step/number %)) (not (str/blank? (:step/description %)))) steps))
            (is (= [:swn.catalog/equipment-packages "2d6" 100]
                   ((juxt :step/equipment :credits/dice :credits/multiplier) (nth steps 12))))
            (is (= [#{:character/name :character/goal} true]
                   ((juxt :step/required-fields :goal/changeable?) (last steps))))
            (is (= ["3d6" [14 12 11 10 9 7] 14 1 true]
                   ((juxt :generation/roll :generation/array :generation/replacement
                          :generation/optional-replacements :generation/array-any-order?) (first steps))))
            (is (= [:attribute/strength :attribute/dexterity :attribute/constitution
                    :attribute/intelligence :attribute/wisdom :attribute/charisma]
                   (mapv :score/attribute (:generation/roll-order (first steps)))))
            (is (str/ends-with? (:step/description (nth steps 10)) "being defeated.")))
          (doseq [[key n] {'backgrounds 20 'classes 4 'foci 25 'equipment-packages 10}]
            (is (= n (count (:collection/items (results key)))) (str key)))
          (is (= 8 (count (:table/tables (results 'quick-focus-table)))))
          (is (= :character-creation/skill-list (:resource/key (results 'skills))))
          (is (= :character-creation/psychic-skills (:resource/key (results 'psychic-skills))))
          (let [standard (:collection/items (results 'skills))
                psychic (:collection/items (results 'psychic-skills))]
            (is (= 19 (count standard)))
            (is (= 6 (count psychic)))
            (is (every? #(= #{:db/ident :skill/name :skill/description :skill/summary} (set (keys %)))
                        (concat standard psychic))))
          (is (= {2 24 0 1} (frequencies (map (comp count :focus/levels) (:collection/items (results 'foci))))))
          (let [{:table/keys [die rows] :as table} (results 'background-table)]
            (is (= "d20" die))
            (is (set? rows))
            (is (= (range 1 21) (sort (map :table/roll rows))))
            (is (every? #(= #{:table/roll :row/background} (set (keys %))) rows))
            (is (= (set (map :db/ident (:collection/items (results 'backgrounds))))
                   (set (map :row/background rows))
                   (set (map :row/background (:table/rows (results 'background-skills-table))))))
            (is (some #{(assoc table :table/query 'background-table)}
                      (ch/page-tables snapshot 12))))
          (doseq [bg (:collection/items (results 'backgrounds))
                  table ((juxt :background/learning :background/growth) bg)]
            (is (set? (:table/rows table)))
            (is (= (range 1 (inc (parse-long (subs (:table/die table) 1))))
                   (sort (map :table/roll (:table/rows table)))))))

        (testing "Printed outcomes resolve to reusable actions and rules"
          (let [training (results 'training-actions)
                torching (results 'torching-actions)
                growth (results 'attribute-growth-rules)
                backgrounds (:collection/items (results 'backgrounds))
                rolls (for [bg backgrounds
                            table [(:background/growth bg) (:background/learning bg)]
                            row (:table/rows table)] row)
                actions (concat (:collection/items training) (:collection/items torching))
                by-id (into {} (map (juxt :db/ident identity)) actions)
                label (comp :action/name by-id)
                names (into {} (map (juxt :db/ident :skill/name))
                            (mapcat #(-> % results :collection/items) '[skills psychic-skills]))
                standard (set (map :db/ident (:collection/items (results 'skills))))
                skills (into standard (map :db/ident (:collection/items (results 'psychic-skills))))
                attributes (set (map :db/ident (:table/rows (results 'attribute-effects-table))))
                groups (into {} (map (juxt :db/ident :attribute-group/attributes)) (:growth/groups growth))
                rules (set (map :db/ident [growth (:training/rule training) (:torching/rule torching)]))]
            (is (= #{'training-actions 'torching-actions}
                   (set (map (comp :name meta) (ch/query-vars {:resource/entity :action})))))
            (is (= 54 (count actions) (count by-id)))
            (is (= 280 (count rolls)))
            (is (= 24 (count (set (map :table/action rolls)))))
            (is (= 25 (count skills)))
            (is (= 6 (count attributes)))
            (is (= attributes (groups :attribute-group/any-stat)))
            (is (every? attributes (mapcat val groups)))
            (is (every? attributes (keep :action/attribute actions)))
            (is (every? groups (keep :action/attribute-group actions)))
            (is (every? skills (mapcat :action/skills actions)))
            (is (every? rules (keep :action/rule actions)))
            (is (= (set (keys by-id))
                   (set (concat (map :table/action rolls)
                                (map :background/free-action backgrounds)
                                (mapcat #(map :slot/training (:background/quick-actions %)) backgrounds)
                                (for [q '[bonus-skill-table psychic-skill-table torching-table]
                                      row (:table/rows (results q))]
                                  (:table/action row))))))
            (doseq [row (concat rolls (:table/rows (results 'torching-table))
                                (:table/rows (results 'bonus-skill-table))
                                (:table/rows (results 'psychic-skill-table)))]
              (is (= (or (:table/result row) (names (:row/skill row)))
                     (label (:table/action row)))))
            (is (not-any? #(re-find #"\d" (name (:db/ident %))) (:collection/items training)))
            (is (every? #(zero? (:skill/level %)) (:table/rows (results 'psychic-skill-table))))
            (is (= [{:slot/training :training/start-telepathy :skill/level 0}
                    {:slot/training :training/start-telepathy :skill/level 5}]
                   (character/quick-skill-actions ["Telepathy-0" "Telepathy-5"])))
            (doseq [bg (concat backgrounds (:table/rows (results 'background-skills-table)))]
              (is (= (:background/quick-skills bg)
                     (mapv #(str (label (:slot/training %)) "-" (:skill/level %))
                           (:background/quick-actions bg)))))
            (doseq [bg backgrounds]
              (is (= (:background/free-skill bg)
                     (str (label (:background/free-action bg)) "-" (:background/free-level bg))))
              (is (some #{(:background/free-action bg)} (map :slot/training (:background/quick-actions bg)))))
            (is (= :training/start-work (:background/free-action (first (filter #(= "Worker" (:background/name %)) backgrounds)))))
            (is (= standard (:action/skills (by-id :training/any-skill))))
            (is (= #{:skill/stab :skill/punch :skill/shoot} (:action/skills (by-id :training/any-combat))))
            (is (= #{:skill/stab :skill/shoot} (:action/skills (by-id :training/stab-or-shoot))))
            (is (= #{:skill/shoot :skill/trade} (:action/skills (by-id :training/start-shoot-or-trade))))
            (is (= #{:training/any-skill} (:training/excluded-picks training)))
            (is (= #{:background/learning} (:training/pick-from training)))
            (is (= [2 3 true] ((juxt :training/pick-count :training/maximum-rolls :training/quick-includes-free?) training)))
            (is (= [[1 0 nil] [2 1 nil] [3 nil :training/any-skill]]
                   (mapv (juxt :receipt/number :receipt/level :receipt/replacement)
                         (sort-by :receipt/number (:training/receipts (:training/rule training))))))
            (is (= [:action/upgrade-skill 0 1]
                   ((juxt :action/type :action/required-level :action/level)
                    (by-id (:table/action (apply max-key :table/roll (:table/rows (results 'bonus-skill-table))))))))
            (is (= [:class/psychic :ability/psychic-bonus-skills]
                   ((juxt :table/class :psychic/selection)
                            (results 'psychic-skill-table))))
            (is (= [:attribute/wisdom :attribute/wisdom :attribute/constitution :attribute/constitution
                    :attribute-group/any-stat :action/no-harm]
                   (for [row (sort-by :table/roll (:table/rows (results 'torching-table)))
                         :let [a (by-id (:table/action row))]]
                     (or (:action/attribute a) (:action/attribute-group a) (:action/type a)))))
            (is (= #{[2 :attribute/intelligence 18] [2 :attribute/wisdom 18] [2 :attribute/charisma 18]}
                   (d/q '[:find ?points ?attribute ?maximum
                          :in [?row ...] [?action ...] [?group ...] ?rule
                          :where
                          [(get ?row :table/result) ?text]
                          [(= ?text "+2 Mental")]
                          [(get ?row :table/action) ?id]
                          [(get ?action :db/ident) ?id]
                          [(get ?action :action/points) ?points]
                          [(get ?action :action/rule) ?rule-id]
                          [(get ?rule :db/ident) ?rule-id]
                          [(get ?rule :growth/maximum) ?maximum]
                          [(get ?action :action/attribute-group) ?group-id]
                          [(get ?group :db/ident) ?group-id]
                          [(get ?group :attribute-group/attributes) [?attribute ...]]]
                        rolls (:collection/items training) (:growth/groups growth) growth)))))

        (testing "A valid skill cannot hide an unknown alternative"
          (let [focus {:db/ident :focus/alert :focus/description "Test"
                       :focus/levels {1 (str "Gain Shoot or Unknown as a bonus skill. You cannot be surprised. "
                                             "When you roll initiative, roll twice and take the best result.")
                                      2 "You always act first."}}]
            (with-redefs [character/focus-profiles (constantly #{focus})]
              (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unrecognized focus bonus"
                                    (ch/focus-benefits snapshot))))))

        (testing "Focus bonuses join to skills, creation receipts and advancement costs"
          (let [catalog (results 'focus-benefits)
                bonuses (filter #(= :ability/bonus-skill (:ability/type %)) (:collection/items catalog))
                foci (into {} (map (juxt :db/ident identity)) (:collection/items (results 'foci)))
                options (into {} (map (juxt :ability/focus :ability/eligible-skills)) bonuses)
                creation (:training/rule (results 'training-actions))
                advancement (results 'focus-advancement-rules)
                standard (set (map :db/ident (:collection/items (results 'skills))))
                psychic (set (map :db/ident (:collection/items (results 'psychic-skills))))
                combat #{:skill/punch :skill/shoot :skill/stab}]
            (is (= 25 (count foci)))
            (is (= 21 (count bonuses) (count options)))
            (is (= #{:skill/punch :skill/stab} (options :focus/shocking-assault)))
            (is (= combat (options :focus/close-combatant)))
            (is (= (apply disj standard combat) (options :focus/specialist)))
            (is (= psychic (options :focus/psychic-training)))
            (is (= #{:focus/unique-gift :focus/die-hard :focus/wild-psychic-talent :focus/ironhide}
                   (set (remove options (keys foci)))))
            (doseq [{:ability/keys [focus level eligible-skills description skill-picks
                                    creation-rule advancement-rule] :db/keys [ident]} bonuses]
              (is (contains? (:focus/abilities (foci focus)) ident))
              (is (= 1 level skill-picks))
              (is (str/starts-with? (get-in foci [focus :focus/levels level]) description))
              (is (every? (into standard psychic) eligible-skills))
              (is (= (:db/ident creation) creation-rule))
              (is (= (:db/ident advancement) advancement-rule)))
            (is (= [[2 5 7 10] 3 true true 4]
                   ((juxt :focus-advancement/character-levels :focus-advancement/skill-points
                          :focus-advancement/waives-minimum-level? :focus-advancement/carries-credit?
                          :focus-advancement/other-skill-at-level) advancement)))
            ;; The two fixed Shoot bonuses in the page 19 example give Shoot-1.
            (is (= #{[:skill/shoot 1]}
                   (d/q '[:find ?skill ?level
                          :in ?bonuses ?chosen ?training
                          :where
                          [(q [:find ?skill (count-distinct ?id)
                               :in [?bonus ...] ?ids
                               :where
                               [(get ?bonus :ability/focus) ?id]
                               [(contains? ?ids ?id)]
                               [(get ?bonus :ability/eligible-skills) [?skill ...]]]
                              ?bonuses ?chosen) [[?skill ?receipts]]]
                          [(get ?training :training/receipts) [?receipt ...]]
                          [(get ?receipt :receipt/number) ?receipts]
                          [(get ?receipt :receipt/level) ?level]]
                        bonuses #{:focus/sniper :focus/gunslinger} creation)))
            ;; At advancement the same bonus covers the cost of going from 1 to 2.
            (is (= #{[:skill/shoot 2 3]}
                   (d/q '[:find ?skill ?next ?points
                          :in ?catalog ?focus ?rule [?cost ...] ?current
                          :where
                          [(get ?catalog :collection/items) [?bonus ...]]
                          [(get ?bonus :ability/focus) ?ref]
                          [(= ?ref ?focus)]
                          [(get ?bonus :ability/eligible-skills) [?skill ...]]
                          [(get ?bonus :ability/advancement-rule) ?id]
                          [(get ?rule :db/ident) ?id]
                          [(get ?rule :focus-advancement/skill-points) ?points]
                          [(inc ?current) ?next]
                          [(get ?cost :skill/level) ?next]
                          [(get ?cost :skill/point-cost) ?points]]
                        catalog :focus/sniper advancement (:table/rows (results 'skill-point-costs)) 1)))))

        (testing "Full class progression and Adventurer options"
          (let [classes (into {} (map (juxt :db/ident identity)) (:collection/items (results 'classes)))
                abilities (:collection/items (results 'class-abilities))
                by-class (group-by :ability/class abilities)
                ability (into {} (map (juxt :db/ident identity)) abilities)
                adventurer (classes :class/adventurer)
                partials (set (map :db/ident (:collection/items (results 'partial-classes))))
                rules (results 'class-advancement-rules)]
            (is (= #{:class/expert :class/psychic :class/warrior :class/adventurer} (set (keys classes))))
            (is (= 2 (:ability/picks (ability :ability/adventurer-partial-classes))))
            (is (= #{:class/partial-expert :class/partial-psychic :class/partial-warrior} partials))
            (is (= 17 (count abilities) (count ability)))
            (is (= #{:ability/adventurer-partial-classes} (:class/abilities adventurer)))
            (doseq [profile (concat (vals classes)
                                    (:collection/items (results 'partial-classes)))
                    :let [entries (by-class (:db/ident profile))]]
              (is (= (:class/abilities profile) (set (map :db/ident entries))))
              (is (= (range 1 (inc (count entries))) (sort (map :ability/order entries))))
              (is (every? #(and (:ability/type %) (not (str/blank? (:ability/description %)))) entries)))
            (is (= (into partials (keys classes)) (set (keys by-class))))
            (doseq [[id c] classes]
              (is (= "1d6" (:class/starting-hp-roll c)))
              (is (= [1 :attribute/constitution] ((juxt :class/hp-minimum :class/hp-modifier) c)))
              (is (= (if (= id :class/warrior) ["1d6+2" 1 1] ["1d6" 0 2])
                     ((juxt :class/printed-hp-roll :class/starting-attack-bonus :class/attack-level-divisor) c))))
            (is (= ["d6" 1 1 3 1 4]
                   ((juxt :advancement/hit-die :advancement/minimum-per-die :advancement/minimum-hp-gain
                          :advancement/skill-points :advancement/reserved-psychic-points
                          :advancement/skill-maximum) rules)))
            (is (= #{:ability/warrior-combat-luck :ability/expert-skill-reroll}
                   (into #{} (comp (filter #(= 1 (:ability/uses-per-scene %))) (map :db/ident)) abilities)))
            (let [luck (ability :ability/warrior-combat-luck)]
              (is (= [:action/instant true true true]
                     ((juxt :ability/action :ability/negate-hit? :ability/convert-miss? :ability/after-roll?) luck)))
              (is (str/includes? (:ability/description luck) "hits on a vehicle"))
              (is (not (contains? luck :ability/hp-per-level))))
            (is (:ability/keep-better? (ability :ability/expert-skill-reroll)))
            (doseq [id [:class/warrior :class/partial-warrior]]
              (is (= [:focus/combat] (keep :ability/focus-category (by-class id))))
              (is (= [2] (keep :ability/hp-per-level (by-class id)))))
            (doseq [id [:class/expert :class/partial-expert]]
              (is (= [:focus/non-combat] (keep :ability/focus-category (by-class id))))
              (is (= [1] (keep :ability/extra-skill-points-per-level (by-class id))))
              (is (= [(disj (set (map :db/ident (:collection/items (results 'skills))))
                            :skill/stab :skill/punch :skill/shoot)]
                     (keep :ability/eligible-skills (by-class id)))))
            (is (false? (:psychic/restricted? (ability :ability/psychic-disciplines))))
            (is (= [2 1] ((juxt :psychic/skill-picks :psychic/free-technique-level-on-repeat)
                          (ability :ability/psychic-bonus-skills))))
            (is (= [1 true] ((juxt :psychic/skill-picks :psychic/restricted?)
                             (ability :ability/partial-psychic-bonus-skills))))
            (doseq [[id source] [[:ability/psychic-effort :psychic/highest]
                                 [:ability/partial-psychic-effort :psychic/initial-discipline]]]
              (is (= [1 1 #{:attribute/constitution :attribute/wisdom} source]
                     ((juxt :psychic/effort-base :psychic/effort-minimum :psychic/best-modifier-from
                            :psychic/effort-skill) (ability id)))))
            ;; Page 56. The Partial Warrior increments are cumulative.
            (is (= #{[1 1] [4 3] [5 4]}
                   (d/q '[:find ?level ?bonus
                          :in ?class ?ability [?level ...]
                          :where
                          [(get ?class :class/attack-level-divisor) ?divisor]
                          [(quot ?level ?divisor) ?base]
                          [(get ?ability :ability/attack-levels) ?levels]
                          [(q [:find (count ?threshold) .
                               :in [?threshold ...] ?current
                               :where [(<= ?threshold ?current)]]
                              ?levels ?level) ?increases]
                          [(get ?ability :ability/attack-bonus) ?increment]
                          [(* ?increases ?increment) ?extra]
                          [(+ ?base ?extra) ?bonus]]
                        adventurer (ability :ability/partial-warrior-attack-bonus) [1 4 5])))))

        (testing "Every printed focus level has a matching benefit"
          (let [foci (into {} (map (juxt :db/ident identity)) (:collection/items (results 'foci)))
                rules (results 'focus-selection-rules)
                benefits (:collection/items (results 'focus-benefits))
                grants (group-by (juxt :ability/focus :ability/level) benefits)
                by-level (update-vals grants #(apply merge %))
                training (foci :focus/psychic-training)
                wild (foci :focus/wild-psychic-talent)]
            (is (= [1 true true 1] ((juxt :focus/starting-levels :focus/levels-stack?
                                          :focus/extra-pick-can-upgrade? :focus/default-picks-per-focus) rules)))
            (is (= 48 (count grants)))
            (is (= 99 (count benefits) (count (set (map :db/ident benefits)))))
            (is (empty? (:focus/abilities (foci :focus/unique-gift))))
            (doseq [[id focus] foci]
              (is (= (:focus/abilities focus)
                     (into #{} (comp (filter #(= id (:ability/focus %))) (map :db/ident)) benefits))))
            (doseq [[id focus] foci [level text] (:focus/levels focus)
                    :let [xs (sort-by :ability/order (grants [id level]))]]
              (is (= (range 1 (inc (count xs))) (map :ability/order xs)))
              (is (every? :ability/type xs))
              (is (= text (str/join " " (map :ability/description xs))) (str id " " level)))
            (let [[reload miss] (sort-by :ability/order (grants [:focus/gunslinger 2]))]
              (is (= [:ability/reload :ability/miss-damage] (map :ability/type [reload miss])))
              (is (nil? (:miss/damage reload)))
              (is (nil? (:ability/uses-per-round miss)))
              (is (= "1d4" (:miss/damage miss))))
            (is (= :focus/gunslinger (:thrown/incompatible-focus (foci :focus/armsman))))
            (is (= :focus/armsman (:thrown/incompatible-focus (foci :focus/gunslinger))))
            (is (:focus/gm-defined? (foci :focus/unique-gift)))
            (is (:focus/repeatable-for-different-skills? (foci :focus/specialist)))
            (is (= #{:class/psychic :class/partial-psychic}
                   (:focus/required-classes training) (:focus/excluded-classes wild)))
            (is (false? (:focus/torching? wild)))
            (is (= [15 2 :rounding/up false]
                   ((juxt :armor/base-ac :armor/level-divisor :armor/rounding :armor/stacks-with-armor?)
                    (by-level [:focus/ironhide 1]))))
            (is (= [2 true true] ((juxt :ability/hp-per-level :hp/retroactive? :hp/excludes-heavy-weapons?)
                                  (by-level [:focus/die-hard 1]))))
            (is (= 1 (:hp/survivals-per-day (by-level [:focus/die-hard 2]))))
            (is (= [["3d6" 1] ["4d6" 2]]
                   (for [level [1 2]]
                     ((juxt :check/dice :check/drop-lowest) (by-level [:focus/specialist level])))))
            (is (= [10 10] (mapv #(get-in by-level [% :shock/effective-ac])
                                 [[:focus/shocking-assault 1] [:focus/close-combatant 2]])))
            (is (= -4 (:execution/physical-save-modifier (by-level [:focus/sniper 2]))))
            (is (= {0 "1d6" 1 "1d8" 2 "1d10" 3 "1d12" 4 "1d12+1"}
                   (into {} (map (juxt :skill/level :unarmed/damage))
                         (:unarmed/damage-by-level (by-level [:focus/unarmed-combatant 1])))))
            (doseq [[focus level field expected]
                    [[:focus/alert 1 :initiative/rolls 2]
                     [:focus/alert 2 :initiative/first? true]
                     [:focus/armsman 2 :miss/damage "1d4"]
                     [:focus/assassin 1 :surprise/automatic-hit-at-point-blank? true]
                     [:focus/assassin 2 :execution/split-move? true]
                     [:focus/authority 1 :request/difficulty :npc/morale]
                     [:focus/authority 2 :follower/check-bonus 1]
                     [:focus/close-combatant 1 :melee/shock-immunity? true]
                     [:focus/connected 1 :contacts/favors-per-day 1]
                     [:focus/connected 2 :contacts/meetings-per-session 1]
                     [:focus/diplomat 1 :check/reroll-face 1]
                     [:focus/diplomat 2 :reaction/minimum-seconds 30]
                     [:focus/gunslinger 2 :ability/uses-per-round 1]
                     [:focus/hacker 1 :check/dice "3d6"]
                     [:focus/hacker 2 :hacking/duration-die "1d4"]
                     [:focus/healer 1 :ability/action :action/on-turn]
                     [:focus/healer 2 :first-aid/die "1d6"]
                     [:focus/henchkeeper 1 :henchmen/levels-per-henchman 3]
                     [:focus/henchkeeper 2 :henchmen/profile "Martial Humans"]
                     [:focus/ironhide 2 :armor/immunities #{:weapon/unarmed :weapon/primitive}]
                     [:focus/psychic-training 1 :psychic/free-technique-level 1]
                     [:focus/psychic-training 2 :psychic/retroactive? true]
                     [:focus/savage-fray 1 :shock/only-unattacked? true]
                     [:focus/savage-fray 2 :melee/first-attacker-can-continue? true]
                     [:focus/shocking-assault 2 :shock/bonus 2]
                     [:focus/sniper 1 :check/drop-lowest 1]
                     [:focus/star-captain 1 :ship/extra-command-points-per-turn 2]
                     [:focus/star-captain 2 :ship/temporary-hp-percent 20]
                     [:focus/starfarer 1 :spike-drill/automatic-success-through 10]
                     [:focus/starfarer 2 :spike-drill/drive-maximum 7]
                     [:focus/tinker 1 :mods/credit-divisor 2]
                     [:focus/tinker 2 :mods/salvage-minimum 0]
                     [:focus/unarmed-combatant 2 :miss/damage "1d6"]
                     [:focus/wanderer 1 :travel/search-hours 1]
                     [:focus/wanderer 2 :travel/paperwork-hours-die "1d6"]
                     [:focus/wild-psychic-talent 1 :wild/technique-level 1]
                     [:focus/wild-psychic-talent 2 :wild/effort 2]]]
              (is (= expected (get-in by-level [[focus level] field])) (str focus " " level " " field)))
            ;; Join the printed candidate list to full and partial class eligibility.
            (is (= (conj (set (for [s (:collection/items (results 'psychic-skills))]
                                [:class/psychic (:db/ident s)]))
                         [:class/partial-psychic :skill/telepathy])
                   (d/q '[:find ?class ?skill
                          :in ?focus [?bonus ...] [?ability ...] ?initial
                          :where
                          [(get ?focus :db/ident) ?id]
                          [(get ?bonus :ability/focus) ?id]
                          [(get ?bonus :ability/eligible-skills) [?skill ...]]
                          [(get ?focus :focus/required-classes) [?class ...]]
                          [(get ?ability :ability/class) ?class]
                          [(get ?ability :psychic/restricted?) ?restricted]
                          [(get ?focus :focus/partial-psychic-initial-only?) ?limited]
                          (or-join [?restricted ?limited ?skill]
                            [(false? ?restricted)]
                            (and [(true? ?restricted)] [(true? ?limited)] [(= ?skill ?initial)]))]
                        training (:collection/items (results 'focus-benefits))
                        (:collection/items (results 'class-abilities)) :skill/telepathy)))))

        (testing "Psionic rules and technique identities"
          (let [training (results 'psionic-training-rules)
                effort (results 'effort-rules)
                strain (results 'system-strain-rules)
                disciplines (:collection/items (results 'disciplines))
                skills (set (map :db/ident (:collection/items (results 'psychic-skills))))
                cores (:collection/items (results 'core-techniques))
                powers (:collection/items (results 'techniques))
                levels (:collection/items (ch/core-technique-levels snapshot))
                effects (:collection/items (ch/technique-effects snapshot))
                by-id (into {} (map (juxt :technique-effect/technique identity)) effects)
                by-level (into {} (map (juxt (juxt :technique-level/technique :technique/level) identity)) levels)
                ids (set (map :db/ident (concat cores powers)))]
            (is (= [0 true 0 true true]
                   ((juxt :training/core-minimum-level :training/core-automatic? :training/core-cost
                          :training/retraining-gm-approval?
                          :training/retraining-equal-or-lower?) training)))
            (is (= (:db/ident (results 'class-advancement-rules)) (:training/advancement-rule training)))
            (is (= [1 true true true :duration/scene]
                   ((juxt :effort/points-per-commitment :effort/returns-on-expiry?
                          :effort/rest-refreshes-all? :torching/once-per-round? :torching/duration) effort)))
            (is (= (:db/ident (:torching/rule (results 'torching-actions))) (:torching/consequences effort)))
            (is (= [:attribute/constitution true 1]
                   ((juxt :strain/maximum-attribute :strain/effect-fails-above-maximum?
                          :strain/recovery-per-night) strain)))
            (is (= skills (set (map :discipline/skill disciplines))))
            (is (= 69 (count ids)))
            (is (= (set (map :discipline/core disciplines)) (set (map :db/ident cores))))
            (is (= (set (map :db/ident disciplines)) (set (map :technique/discipline powers))
                   (set (map :technique/discipline cores))))
            (is (= 30 (count levels) (count by-level)))
            (is (= 63 (count effects) (count by-id)))
            (is (= (set (map :db/ident powers)) (set (keys by-id))))
            (doseq [power powers]
              (is (= (:section/page power) (:section/page (by-id (:db/ident power))))))
            (doseq [k [:technique/requires :technique/augments :apportation/accompany-with]]
              (is (every? ids (keep k effects))))
            (doseq [core cores [level text] (:technique/levels core)]
              (is (= text (:technique-level/text (by-level [(:db/ident core) level])))))
            (is (= [10 100 10000 1000000 nil]
                   (mapv #(get-in by-level [[:technique/personal-apportation %] :range/meters]) (range 5))))
            (is (= :range/planet-and-near-orbit
                   (get-in by-level [[:technique/personal-apportation 4] :range/scope])))
            (is (= [nil "1d6+1" "2d6+2" "2d6+6" "3d6+8"]
                   (mapv #(get-in by-level [[:technique/psychic-succor %] :succor/healing]) (range 5))))
            (is (= [nil 200 400 800 1000]
                   (mapv #(get-in by-level [[:technique/telekinetic-manipulation %] :telekinesis/lift-kg])
                         (range 5))))
            (is (= [[1 :time/minute] [1 :time/day] [1 :time/week] [3 :time/month] [1 :time/year]]
                   (mapv #((juxt :oracle/horizon :oracle/unit) (by-level [:technique/oracle %])) (range 5))))
            (is (= [nil nil false true true]
                   (mapv #(get-in by-level [[:technique/telepathic-contact %] :contact/ends-after-probe?])
                         (range 5))))
            (is (= 10 (get-in by-level [[:technique/psychic-refinement 4] :torching/hp-damage])))
            (is (= {:effort/scene 13 :effort/day 13 :effort/maintained 10}
                   (frequencies (keep :effort/commitment effects))))
            (is (= {:effort/scene 1 :effort/day 8} (frequencies (keep :effort/surcharge effects))))
            (is (= #{:skill/program :skill/fix}
                   (:technique/required-skill-options (by-id :technique/synthetic-adaptation))))
            (is (= [100 :effort/scene] ((juxt :range/meters :effort/surcharge) (by-id :technique/remote-repair))))
            (is (= [:action/instant :effort/day :duration/scene 50]
                   ((juxt :pavis/allies-action :pavis/allies-commitment :pavis/allies-duration
                          :pavis/allies-radius-meters) (by-id :technique/impervious-pavis-of-will))))
            (is (= [:save/mental "6d6" "9d6" 2 false]
                   ((juxt :technique/save :damage/dice :assault/maximum-skill-dice
                          :damage/save-divisor :damage/lethal?) (by-id :technique/telepathic-assault))))
            (is (= [:action/on-turn :effort/maintained :effort/day]
                   ((juxt :technique/action :effort/commitment :stutterjump/negation-commitment)
                    (by-id :technique/stutterjump))))
            ;; Page 42. A distance check alone does not imply a legal destination.
            (is (= #{[2 10000]}
                   (d/q '[:find ?level ?distance
                          :in [?core ...] [?row ...] [?distance ...]
                          :where
                          [(get ?core :db/ident) ?id]
                          [(= ?id :technique/personal-apportation)]
                          [(get ?row :technique-level/technique) ?id]
                          [(get ?row :technique/level) ?level]
                          [(= ?level 2)]
                          [(get ?row :range/meters) ?maximum]
                          [(<= ?distance ?maximum)]]
                        cores levels [10000 10001])))
            ;; Page 43. Effortless Apportation waives the base cost only.
            (is (= #{[:effort/day 1]}
                   (d/q '[:find ?period ?points
                          :in [?effect ...] ?waiver ?rule
                          :where
                          [(get ?waiver :effort/waives-base?) ?free]
                          [(true? ?free)]
                          [(get ?waiver :effort/waives-surcharges?) ?included]
                          [(false? ?included)]
                          [(get ?waiver :technique/augments) ?base]
                          [(get ?effect :technique/augments) ?base]
                          [(get ?effect :technique-effect/technique) ?id]
                          [(= ?id :technique/burdened-apportation)]
                          [(get ?effect :effort/surcharge) ?period]
                          [(get ?rule :effort/points-per-commitment) ?points]]
                        effects (by-id :technique/effortless-apportation) effort)))))

        (testing "Psionics and repeated headings"
          (is (= 6 (count (:collection/items (results 'disciplines))) (count (:collection/items (results 'core-techniques)))))
          (is (= 63 (count (:collection/items (results 'techniques)))))
          (is (every? (comp qualified-keyword? :technique/discipline) (:collection/items (results 'techniques))))
          (is (not-any? :discipline/core-technique (:collection/items (results 'disciplines))))
          (is (every? #(= (range 5) (keys (:technique/levels %))) (:collection/items (results 'core-techniques))))
          (let [sections (:sections/items (results 'psionics-rules))
                rules (map results '[system-strain-rules bending-the-future-rules using-and-detecting-telepathy-rules])]
            (is (not-any? :db/ident sections))
            (is (= (conj (set (map (juxt :section/page :db/ident) rules)) [31 :swn.rule/torching])
                   (set (map (juxt :section/page :section/rule) (filter :section/rule sections)))))
            (doseq [[rule start] (map vector rules ["Many curative" "Everything a precog" "Telepathy operates"])]
              (is (str/starts-with? (:rule/description rule) start))
              (is (= (:resource/name rule) (:rule/name rule)))))
          (is (= #{6 8 10 12 14} (set (map :check/difficulty (:table/rows (results 'skill-check-difficulties)))))))

        (testing "Systems preserve the sources and resolve cross-chapter references"
          (let [saves (results 'saving-throws)
                actions (:collection/items (results 'combat-actions))
                types (set (map :db/ident (:collection/items (results 'action-types))))
                dropped (first (filter #(= :combat-action/drop-an-item (:db/ident %)) actions))
                injury (results 'injury-rules)]
            (is (= 3 (count (:collection/items saves))))
            (is (= [1 20] ((juxt :save/automatic-failure :save/automatic-success) saves)))
            (is (= #{[#{:attribute/wisdom :attribute/charisma}]}
                   (d/q '[:find ?pair
                          :in [?effect ...] [?save ...]
                          :where
                          [(get ?effect :ability/technique) ?technique]
                          [(= ?technique :technique/telepathic-assault)]
                          [(get ?effect :technique/save) ?id]
                          [(get ?save :db/ident) ?id]
                          [(get ?save :save/best-modifier-from) ?pair]]
                        (:collection/items (results 'psionic-abilities)) (:collection/items saves))))
            (is (= 4 (count types)))
            (let [sections (:sections/items (results 'systems-rules))
                  entries (filter :section/rule sections)
                  rules (into {} (map (juxt :db/ident identity)) (vals results))
                  rows (:table/rows (results 'skill-check-difficulties))]
              (is (= 25 (count entries)))
              (is (= #{[47 1] [49 2] [55 1] [55 2] [55 3] [56 2] [57 1] [57 4] [59 2]}
                     (set (map (juxt :section/page :section/index) (filter :section/table sections)))))
              (is (= [0 1 2 3] (sort (for [s sections :when (and (= 51 (:section/page s)) (:section/combat-action s))]
                                        (:section/index s)))))
              (doseq [{:section/keys [page rule]} entries]
                (is (= page (:section/page (rules rule))) (str rule))
                (is (seq (:rule/description (rules rule))) (str rule)))
              (is (= #{47 59} (set (for [s sections :when (= :swn.table/skill-check-difficulties (:section/table s))]
                                     (:section/page s)))))
              (is (= [14] (map :check/difficulty (filter :check/open-ended? rows))))
              (is (= (set (map :db/ident actions)) (set (keep :section/combat-action sections))))
              (is (not-any? #{"Skill Check Difficulties" "New Skill" "Common Hacking Actions Difficulty"
                              "Pick up an Item Move Action" "Circumstance Mod"}
                            (mapcat :section/paragraphs sections)))
              (is (str/includes? (:rule/description (results 'opposed-skill-checks)) "Str/Exert"))
              (is (not (str/includes? (:rule/description (results 'focus-advancement-rules)) "New Skill"))))
            (is (= 15 (count actions)))
            (is (every? types (map :combat-action/timing actions)))
            (is (= [:action/instant :action/on-turn 59]
                   ((juxt :combat-action/timing :combat-action/summary-action :source/summary-page) dropped)))
            (is (= 1 (:stabilize/difficulty-per-elapsed-round injury)))
            (is (= {nil 10 :equipment/medkit 8 :equipment/lazarus-patch 6}
                   (into {} (map (juxt :stabilize/equipment :stabilize/difficulty)) (:stabilize/options injury))))
            (is (= -1 (:check/untrained-penalty (results 'skill-check-rules))))
            (is (= 3 (:falling/full-meters-per-die (results 'falling-rules))))))

        (testing "Catalogs only point at the definitions that own the printed fields"
          (doseq [[source derived ref]
                  '[[melee-weapons melee-weapon-effects :row/weapon]
                    [ranged-weapons ranged-weapon-effects :row/weapon]
                    [heavy-weapons heavy-weapon-effects :row/weapon]
                    [armor-items armor-effects :row/armor]
                    [vehicles vehicle-effects :row/vehicle]
                    [drones drone-ranges :row/drone]
                    [cyberware cyberware-effects :row/cyberware]
                    [drone-fittings drone-fitting-effects :row/drone-fitting]
                    [hulls hull-crew :row/hull]
                    [ship-fittings ship-fitting-effects :row/ship-fitting]
                    [ship-defenses ship-defense-effects :row/ship-defense]
                    [ship-weapons ship-weapon-qualities :row/ship-weapon]
                    [npcs human-combat :row/npc]
                    [robots robot-combat :row/npc]
                    [beasts beast-combat :row/npc]]
                  :let [table (results source)
                        rows (or (:table/rows table) (mapcat :table/rows (:table/tables table)))
                        items (:collection/items (results derived))
                        index (into {} (map (juxt :db/ident identity)) items)]]
            (testing (str derived)
              (is (= (count rows) (count items) (count index)))
              (is (= (set (map ref rows)) (set (keys index))))
              (is (every? #(= #{ref} (set (keys %))) rows))
              (is (not-any? ref items))
              (doseq [item items
                      field (:table/fields table)]
                (is (contains? item field) (str derived " " field))))))
        (testing "Equipment, starships and opponents"
          (let [items (fn [k] (:collection/items (results k)))
                ranged (items 'ranged-weapon-effects)
                assets (items 'asset-combat)]
            (is (= #{"Musket" "Crude Pistol"}
                   (let [families (into {} (map (juxt :db/ident identity)) (items 'weapon-families))]
                     (set (for [w ranged :when (= 2 (:reload/main-actions (families (:weapon/family w))))]
                            (:weapon/name w))))))
            (is (every? #(= (boolean (:burst/rule %)) (str/ends-with? (:weapon/damage %) "*")) ranged))
            (is (= 3 (:burst/rounds (results 'burst-rules))))
            (is (= [:action/move 7 5] ((juxt :encumbrance/move :encumbrance/light-meters
                                   :encumbrance/heavy-meters) (results 'encumbrance-rules))))
            (is (= :save/evasion (:suppression/save (results 'suppression-rules))))
            (is (= 3 (count (filter :suppression/rule (items 'heavy-weapon-effects)))))
            (is (= [1 15] (some #(when (= "Small advanced weapon" (:weapon/name %))
                                   ((juxt :shock/damage :shock/maximum-ac) %)) (items 'melee-weapon-effects))))
            (is (= 1500 (apply max (map :crew/maximum (items 'hull-crew)))))
            (is (= [10 5 true] (some #(when (= "Mag Spike Array" (:ship-weapon/name %))
                                        ((juxt :ship-weapon/armor-piercing :ammo/rounds-per-mass
                                               :ship-weapon/flak?) %)) (items 'ship-weapon-qualities))))
            (is (= -4 (:clumsy/fighter-attack-modifier (results 'ship-weapon-rules))))
            (is (= [12 2 10] (some #(when (= "Legendary Fighter" (:npc/name %))
                                      ((juxt :attack/bonus :attack/count :save/target) %)) (items 'human-combat))))
            (is (some #(and (= "N/A" (:npc/attack %)) (zero? (:attack/count %))) (items 'robot-combat)))
            (is (= 4 (apply max (map :attack/count (items 'beast-combat)))))
            (is (= 5 (count (filter :attack/special? assets))))
            (is (= 37 (count (filter :damage/dice assets))))
            (is (= 31 (count (remove :asset/can-attack? assets))))))
        (testing "Sector, advancement and trade parameters"
          (is (= [8 10 "1d10" 20] ((juxt :sector/columns :sector/rows :sector/stars-dice :sector/stars-bonus)
                                    (results 'star-placement-rules))))
          (is (= 2 (:world/recommended-tags (results 'world-tag-rules))))
          (is (= 3 (:experience/basic-per-member (results 'experience-award-rules))))
          (let [trade (results 'quick-trade-rules)]
            (is (= 1000 (:trade/expensive-multiplier trade)))
            (is (= #{[:trade/purchase "2d6" -1] [:trade/sale "2d6+1" -1]}
                   (set (map (juxt :trade/type :trade/price-dice
                                   #(get-in % [:trade/risk :trade/bargaining-risk-modifier]))
                             (:trade/deals trade)))))))

        (testing "Discover the defining Vars once and retain metadata on qualified symbols"
          (let [symbols (ch/query-symbols {})]
            (is (= 13 (count (set (map namespace symbols)))))
            (is (= (count queries) (count (set symbols)) (count results)))
            (is (= queries (map resolve symbols)))
            (is (= (map meta queries) (map meta symbols)))
            (is (every? #(= (namespace %) (str "com.shc.stars-without-numbers.chapters."
                                              (name (:query/chapter (meta %))))) symbols))
            (is (= ['com.shc.stars-without-numbers.chapters.starships/ship-combat-actions]
                   (ch/query-symbols {:query/chapter :starships :resource/entity :ship-action})))
            (is (= (results 'background-table) (ch/background-table snapshot)))))
        (testing "Catalog effects preserve rows even when headings differ or cover several items"
          (doseq [[catalog effects field text] '[[cyberware cyberware-effects :cyberware/name :cyberware/description]
                                                 [drone-fittings drone-fitting-effects :drone-fitting/name :drone-fitting/description]
                                                 [ship-fittings ship-fitting-effects :ship-fitting/name :ship-fitting/description]]
                  :let [rows (:table/rows (results catalog))
                        items (:collection/items (results effects))]]
            (testing (str catalog)
              (is (= (count rows) (count items) (count (set (map field items)))))
              (let [shared (into {} (map (juxt :db/ident text)) (:catalog/descriptions (results effects)))]
                (is (every? #(not (str/blank? (or (text %) (shared (:ship-fitting/common-description %))))) items)))))
          (let [by-id (fn [query] (into {} (map (juxt :db/ident identity)) (:collection/items (results query))))
                implants (by-id 'cyberware-effects)
                grants (by-id 'cyberware-abilities)
                fittings (by-id 'drone-fitting-effects)
                ships (:collection/items (results 'ship-fitting-effects))]
            (is (= "Holoskin Emitter" (:cyberware/heading (implants :cyberware/holoskin-emitters))))
            (is (= "Immunofiltration Systems" (:cyberware/heading (implants :cyberware/immunofiltration-system))))
            (is (not (str/includes? (:cyberware/description (implants :cyberware/body-sculpting)) "Cost Strain")))
            (is (= [2 1] ((juxt :strain/per-reroll :reroll/maximum) (grants :ability/cyberware-twitchlock-actuators-reroll))))
            (is (= :action/move (:ability/action (grants :ability/cyberware-drone-control-link-command))))
            (is (= :action/main (:drone/command-action (results 'drone-piloting-rules))))
            (is (contains? fittings (:mount/requires (fittings :drone-fitting/weapon-fitting))))
            (is (= #{2 3 4 5 6} (set (keep :drive/rating ships))))
            (is (= 2 (count (filter :bay/ships ships))))))
        (testing "Combat thresholds, actions and costs"
          (let [items (fn [q] (:collection/items (results q)))
                mods (items 'starship-mods)
                actions (items 'ship-combat-actions)
                attacks (items 'special-asset-attacks)
                intervals (items 'poison-intervals)]
            (is (= [10 "1d10" 5 :save/evasion]
                   ((juxt :grenade/target-ac :grenade/miss-scatter-meters :grenade/radius-meters :grenade/save)
                    (results 'grenade-rules))))
            (is (= [500 5000000] ((juxt first last) (sort (map :range/meters (items 'drone-ranges))))))
            (is (= {1 2 2 4 6 1} (frequencies (map :mount/slots (items 'vehicle-mounts)))))
            (is (= [7 6 30] ((juxt :check/base-difficulty :check/automatic-at-or-below :drill/minutes)
                             (results 'spike-drill-rules))))
            (is (= 1000 (:repair/credits-per-hp (results 'hull-repair-rules))))
            (is (= 18 (count (set (map :db/ident mods)))))
            (is (= {1 9 2 6 3 3} (frequencies (map :mod/minimum-fix mods))))
            (is (= 18 (count (set (map :db/ident actions)))))
            (is (= 3 (count (filter :ship-action/exclusive? actions))))
            (is (= #{[3 -4]}
                   (d/q '[:find ?total ?penalty
                          :in [?target ...] [?required ...]
                          :where
                          [(get ?target :attack/requires) ?id]
                          [(get ?required :db/ident) ?id]
                          [(get ?target :attack/modifier) ?penalty]
                          [(get ?target :ship-action/command-points) ?a]
                          [(get ?required :ship-action/command-points) ?b]
                          [(+ ?a ?b) ?total]]
                        actions actions)))
            (is (= (set (map :db/ident (:table/tables (results 'world-generation-tables))))
                   (set (map :world/table (:world/table-order (results 'primary-world-rules))))))
            (is (= 5000 (:loot/credits-for-second-level (results 'loot-advancement-rules))))
            (is (= 9 (count (set (map :db/ident intervals)))))
            (is (= 1 (count (filter :interval/instant? intervals))))
            (is (= 9 (:hazard/typical-difficulty (results 'creature-poison-rules))))
            (is (= 9 (count (items 'faction-actions))))
            (is (= #{:attack/damage :counter/damage} (some :attack/tie (items 'faction-actions))))
            (is (= (set (map :db/ident (filter :attack/special? (items 'asset-combat))))
                   (set (map :attack/asset attacks))))
            (is (= 5 (some :attack/gain-credits attacks)))
            (is (= 2 (:maintenance/consecutive-misses-to-lose (results 'faction-turn-rules))))
            (is (= [:rounding/up :rounding/down]
                   ((juxt :conversion/primary-rounding :conversion/secondary-rounding)
                    (results 'psionic-conversion-rules))))
            (is (= 50 (:salvage/typical-quick-sale-percent (results 'salvage-rules))))))

        (testing "Catalog links preserve exceptional labels and one-to-many choices"
          (let [items (fn [k] (:collection/items (results k)))
                choices (items 'quick-focus-choices)
                holdings (items 'example-faction-assets)
                assets (items 'asset-combat)]
            (let [tables (:table/tables (results 'quick-focus-table))
                  rows (mapcat :table/rows tables)
                  slots (mapcat :row/focus-choices rows)]
              (is (= 30 (count choices)))
              (is (= 84 (count slots)))
              (is (= (set (map :db/ident choices)) (set (map :slot/focus-choice slots))))
              (is (every? #(= #{:table/roll :row/focus-choices} (set (keys %))) rows))
              (doseq [table tables]
                (is (every? #(= (if (= :class/psychic (:table/class table)) 1 2)
                                (count (:row/focus-choices %)))
                            (:table/rows table)))))
            (is (= :focus/close-combatant (some #(when (= "Close Combat" (:focus-choice/label %))
                                                  (:focus-choice/focus %)) choices)))
            (is (= :skill/perform (some #(when (= "Specialist/Entertain" (:focus-choice/label %))
                                           (:focus-choice/skill %)) choices)))
            (is (= 30 (count holdings)))
            (is (= 73 (count (set (map :db/ident assets)))))
            (is (= 1 (count (filter #(= "Base of Influence" (:asset/name %)) assets))))
            (is (some #(= :asset/force-gengineered-slaves (:holding/asset %)) holdings))
            (is (= 9 (count (items 'pharmaceutical-effects))))
            (is (= 12 (count (items 'equipment-mods))))
            (is (= 3 (:mod/maximum-damage-bonus (results 'equipment-mod-limits))))
            (is (= 9 (count (items 'ship-defense-effects))))
            (is (= 10 (count (items 'ship-crisis-effects))))
            (is (= 7 (count (items 'spike-drill-outcomes))))
            (is (= 2 (count (set (keep #(when (= 16 (:table/roll %)) (:row/mishap %))
                                      (:table/rows (results 'spike-drill-mishaps)))))))
            (is (every? :damage/dice (items 'melee-weapon-effects)))
            (is (= (set (range 5)) (set (map :skill/level (:table/rows (results 'skill-level-table))))))))

        (testing "Hacking outcomes, modifiers and advancement schedules"
          (let [index (:table/rows (results 'hacking-actions))
                actions (:collection/items (results 'example-hacking-actions))
                by-id (into {} (map (juxt :db/ident identity)) actions)
                modifiers (mapcat :table/rows (:table/tables (results 'hacking-modifiers)))
                xp (:table/rows (results 'experience-table))
                extension (first (filter :experience/from-level xp))
                totals (into {} (keep #(when (:experience/level %)
                                        [(:experience/level %) (:experience/total-required %)])) xp)]
            (is (= 6 (count actions) (count index)))
            (is (= (set (map :row/hacking-action index)) (set (keys by-id))))
            (is (every? #(= #{:row/hacking-action} (set (keys %))) index))
            (is (every? #(not (str/includes? (:hacking/description %) "(Difficulty ")) actions))
            (is (:hacking/alerts-overseers? (by-id :hacking-action/sabotage-a-system)))
            (is (not-any? :table/name modifiers))
            (is (= [1 24] ((juxt :hacking/modifier :hacking/repeat-window-hours)
                           (first (filter :hacking/per-prior-attempt? modifiers)))))
            (is (= [11 24 true] ((juxt :experience/from-level :experience/points-per-level
                                      :experience/gm-discretion?) extension)))
            (is (every? (fn [row] (every? #(some? (get row %))
                                          (or (:table/fields row) (:table/fields (results 'experience-table))))) xp))
            (is (= [117 141] (mapv #(+ (totals 10) (* % (:experience/points-per-level extension))) [1 2])))
            (is (= [[1 1 1] [2 2 1] [3 3 3] [4 4 6] [5 5 9]]
                   (sort (map (juxt :attribute/purchase-number :attribute/skill-point-cost
                                    :attribute/minimum-character-level)
                              (:table/rows (results 'attribute-boost-costs))))))))

        (testing "The complete game database can be reopened and queried without the PDF"
          (let [dir (temp-dir)
                records (mapv by-var queries)]
            (try
              (let [loaders (mapv (fn [group] #(mapv by-var group))
                                  (vals (group-by (comp :query/chapter meta) queries)))
                    edition (db/publish-chapters! dir loaders)]
                (is (= 13 (count (:roots edition))))
                (is (= edition (db/publish-chapters! dir loaders))))
              (let [game (db/connect-resources dir)]
                (try
                  (let [db (d/db game)]
                    (is (= (count records) (count (d/datoms db :ave :resource/query))))
                    (is (= 1639 (count (d/datoms db :ave :db/ident))))
                    (is (= (set (ch/query-symbols {}))
                           (set (d/q '[:find [?q ...] :where [_ :resource/query ?q]] db))))
                    (testing "Primary world generation preserves the order of the five linked tables"
                      (is (= [[0 :swn.table/atmosphere] [1 :swn.table/temperature]
                              [2 :swn.table/biosphere] [3 :swn.table/population]
                              [4 :swn.table/tech-level]]
                             (sort-by first
                               (d/q '[:find ?position ?id
                                      :where
                                      [?rule :db/ident :swn.rule/primary-world]
                                      [?rule :world/table-order ?entry]
                                      [?entry :schema/index ?position]
                                      [?entry :world/table ?table]
                                      [?table :db/ident ?id]
                                      [?table :table/rows _]] db)))))
                    (testing "Credits and technology levels are reachable from printed placements"
                      (is (= #{[61 100]}
                             (d/q '[:find ?page ?chips :where
                                    [?s :section/page ?page]
                                    [?s :section/rule ?money]
                                    [?money :credits/chips-per-item ?chips]
                                    [?money :encumbrance/rule ?encumbrance]
                                    [?encumbrance :db/ident :swn.rule/encumbrance]] db)))
                      (is (= (set (map #(keyword "technology" (str "tl" %)) (range 7)))
                             (set (d/q '[:find [?id ...] :where
                                         [?s :section/page 63]
                                         [?s :section/catalog ?catalog]
                                         [?catalog :collection/items ?items]
                                         [?items :schema/items ?item]
                                         [?item :db/ident ?id]] db)))))
                    (testing "Both background tables point to the same twenty profiles"
                      (let [rows (d/q '[:find ?roll ?name ?short ?long ?free
                                        :where
                                        [?t :table/name "Background"]
                                        [?t :table/rows ?rows]
                                        [?rows :schema/items ?row]
                                        [?row :table/roll ?roll]
                                        [?row :row/background ?bg]
                                        [?bg :background/summary ?short]
                                        [?bg :background/name ?name]
                                        [?bg :background/description ?long]
                                        [?bg :background/free-action ?action]
                                        [?action :db/ident ?free]
                                        [?quick :row/background ?bg]
                                        [?quick :background/quick-actions ?item]
                                        [?item :slot/training ?action]] db)]
                        (is (= 20 (count rows) (count (set (map second rows)))))
                        (is (= (range 1 21) (sort (map first rows))))
                        (is (every? (fn [[_ _ short long]] (< 0 (count short) (count long))) rows))))
                    (testing "Quick actions retain order in both sources, including the free skill once"
                      (let [entries (d/q '[:find ?parent ?name ?i ?ident
                                           :where
                                           [?parent :background/quick-actions ?slot]
                                           (or-join [?parent ?name]
                                             [?parent :db/ident ?name]
                                             (and [?parent :row/background ?bg]
                                                  [?bg :db/ident ?name]))
                                           [?slot :schema/index ?i]
                                           [?slot :slot/training ?action]
                                           [?action :db/ident ?ident]] db)
                            profiles (:collection/items (results 'backgrounds))]
                        (is (= 120 (count entries)))
                        (is (= (frequencies (for [bg (concat profiles (:table/rows (results 'background-skills-table)))
                                                  [i a] (map-indexed vector (:background/quick-actions bg))]
                                              [(or (:db/ident bg) (:row/background bg)) i (:slot/training a)]))
                               (frequencies (map rest entries))))
                        (doseq [bg profiles]
                          (is (= 1 (count (filter #{(:background/free-action bg)}
                                                  (map :slot/training (:background/quick-actions bg)))))))))
                    (testing "Starting ranks and conversion examples join through one skill"
                      (is (= #{[:skill/telepathy 0 9 5] [:skill/metapsionics 0 7 3]
                               [:skill/biopsionics 0 2 1]}
                             (d/q '[:find ?id ?start ?old ?converted
                                    :where
                                    [?row :row/skill ?skill]
                                    [?row :skill/level ?start]
                                    [?skill :db/ident ?id]
                                    [?example :conversion/skill ?skill]
                                    [?example :conversion/old-rating ?old]
                                    [?example :skill/level ?converted]] db))))
                    (testing "Faction goals use the same categories as the asset catalog"
                      (is (= #{[:faction/cunning 25] [:faction/force 26] [:faction/wealth 25]}
                             (set (d/q '[:find ?category (count ?asset)
                                         :where
                                         [?goal :goal/rival-only? true]
                                         [?goal :goal/destroy-category ?category]
                                         (or-join [?asset ?category]
                                           [?asset :asset/category ?category]
                                           (and [?row :row/asset ?asset] [?row :row/category ?category]))
                                         [?asset :asset/hp _]] db)))))
                    (testing "A named skill and its training action lead to the same definition"
                      (is (= 25 (count (d/q '[:find ?row
                                              :where
                                              [?row :row/skill ?skill]
                                              [?skill :skill/summary ?summary]
                                              [?skill :skill/name ?name]
                                              [?row :table/action ?action]
                                              [?action :action/skills ?skill]] db))))
                      (is (= #{[2 1 1]}
                             (d/q '[:find ?picks ?level ?technique
                                    :where
                                    [?table :psychic/selection ?grant]
                                    [?table :table/class ?class]
                                    [?class :class/abilities ?grant]
                                    [?grant :psychic/skill-picks ?picks]
                                    [?grant :psychic/repeat-level ?level]
                                    [?grant :psychic/free-technique-level-on-repeat ?technique]] db))))
                    (testing "The Soldier carries 80 rounds for a 30-round rifle and a TL0 backpack"
                      (is (= #{[100 "1d12" 30 80 0 5 1]}
                             (d/q '[:find ?credits ?damage ?capacity ?rounds ?tl ?cost ?enc
                                    :where
                                    [?package :db/ident :equipment-package/soldier]
                                    [?package :equipment-package/credits ?credits]
                                    [?package :equipment-package/items ?weapon]
                                    [?weapon :item/definition ?rifle]
                                    [?rifle :db/ident :weapon/combat-rifle]
                                    [?rifle :damage/dice ?damage]
                                    [?rifle :magazine/rounds ?capacity]
                                    [?package :equipment-package/items ?ammo]
                                    [?ammo :item/unit :unit/round]
                                    [?ammo :item/count ?rounds]
                                    [?package :equipment-package/items ?pack]
                                    [?pack :item/definition ?backpack]
                                    [?pack :item/tl ?tl]
                                    [?backpack :db/ident :equipment/backpack]
                                    [?backpack :equipment/variants ?variants]
                                    [?variants :schema/items ?variant]
                                    [?variant :variant/tl ?tl]
                                    [?variant :variant/cost ?cost]
                                    [?variant :variant/enc ?enc]] db)))
                      (is (str/starts-with?
                           (d/q '[:find ?text .
                                  :where
                                  [?p :db/ident :equipment-package/soldier]
                                  [?p :equipment-package/items ?item]
                                  [?item :item/definition ?device]
                                  [?device :db/ident :equipment/compad]
                                  [?device :section/page 71]
                                  [?device :equipment/description ?text]] db)
                           "One of a host")))
                    (testing "Adventurer offers three options and grants none automatically"
                      (is (= #{[:class/partial-warrior 2] [:class/partial-expert 2] [:class/partial-psychic 2]}
                             (d/q '[:find ?id ?picks
                                    :where
                                    [?c :db/ident :class/adventurer]
                                    [?c :class/abilities ?choice]
                                    [?choice :ability/picks ?picks]
                                    [?choice :ability/partial-classes ?option]
                                    [?option :db/ident ?id]] db))))
                    (testing "Rows and selections join to canonical definitions"
                      (doseq [[edge field n] [[:row/weapon :weapon/name 42]
                                              [:row/asset :asset/hp 75]
                                              [:slot/focus-choice :focus-choice/focus 84]
                                              [:row/class :class/name 8]
                                              [:row/npc :npc/name 34]
                                              [:row/crisis :crisis/description 10]
                                              [:mount/vehicle :vehicle/speed 7]
                                              [:attack/asset :asset/hp 5]]]
                        (is (= n (count (d/q '[:find ?owner ?target
                                               :in $ ?edge ?field
                                               :where
                                               [?owner ?edge ?target]
                                               [?target :db/ident _]
                                               [?target ?field _]] db edge field))) (str edge))))
                    (testing "A choice slot leads to its focus and optional skill"
                      (is (= #{[:focus/specialist :skill/perform]}
                             (d/q '[:find ?focus-id ?skill-id
                                    :where
                                    [?row :row/focus-choices ?slot]
                                    [?slot :schema/index _]
                                    [?slot :slot/focus-choice ?choice]
                                    [?choice :focus-choice/label "Specialist/Entertain"]
                                    [?choice :focus-choice/focus ?focus]
                                    [?focus :db/ident ?focus-id]
                                    [?choice :focus-choice/skill ?skill]
                                    [?skill :db/ident ?skill-id]] db))))
                    (testing "Hacker modifies the same check that Subvert a System requires"
                      (is (= #{[10 :action/main "3d6" 1 24]}
                             (d/q '[:find ?difficulty ?action ?dice ?penalty ?hours
                                    :where
                                    [?row :row/hacking-action ?hack]
                                    [?hack :db/ident :hacking-action/subvert-a-system]
                                    [?hack :hacking/difficulty ?difficulty]
                                    [?hack :hacking/control-action ?timing]
                                    [?timing :db/ident ?action]
                                    [?hack :hacking/rule ?rule]
                                    [?grant :hacking/rule ?rule]
                                    [?grant :ability/focus ?focus]
                                    [?focus :db/ident :focus/hacker]
                                    [?grant :check/dice ?dice]
                                    [?rule :hacking/repeat-modifier ?repeat]
                                    [?repeat :hacking/modifier ?penalty]
                                    [?repeat :hacking/repeat-window-hours ?hours]] db))))
                    (testing "A snap attack can use the general attack and Shock rules via its melee option"
                      (is (= #{[:swn.rule/attack :swn.rule/shock]}
                             (d/q '[:find ?attack-id ?shock-id
                                    :where
                                    [?a :db/ident :combat-action/make-a-snap-attack]
                                    [?a :combat-action/abilities ?grant]
                                    [?grant :attack/options ?option]
                                    [?option :db/ident :combat-action/make-a-melee-attack]
                                    [?option :combat-action/abilities ?ability]
                                    [?ability :attack/rule ?attack]
                                    [?attack :db/ident ?attack-id]
                                    [?attack :shock/rule ?shock]
                                    [?shock :db/ident ?shock-id]
                                    [?shock :shock/minimum-hit-damage? true]] db))))
                    (testing "The sheet resolves definitions and numbered annotations after reopening"
                      (is (= #{[:skill/telepathy "Telepathy"]}
                             (d/q '[:find ?id ?name
                                    :where
                                    [?label :sheet/label "Telepathy"]
                                    [?label :sheet/skill ?s]
                                    [?s :db/ident ?id]
                                    [?s :skill/name ?name]] db)))
                      (is (= #{[4] [5] [9]}
                             (d/q '[:find ?number
                                    :where
                                    [?sheet :sheet/sequence ?sequence]
                                    [?sheet :collection/items ?mark]
                                    [?mark :sheet/label "4, 5, 9"]
                                    [?mark :sheet/steps ?pick]
                                    [?pick :schema/value ?printed]
                                    [?sequence :sequence/steps ?step]
                                    [?step :step/number ?number]
                                    [(= ?printed ?number)]] db))))
                    (questions/check-game db)
                    (gameplay/check-character-creation db)
                    (psionics/check-game db)
                    (hazards/check-game db)
                    (testing "Intermediate mechanics stay out of the edition"
                      (is (empty? (d/datoms db :ave :technique-effect/technique)))
                      (is (empty? (d/datoms db :ave :technique-level/technique)))
                      (is (= 3 (count (d/datoms db :ave :psychic/effort-bonus)))))
                    (testing "An action can be looked up the same way across chapters"
                      (is (= #{[:ability/gunslinger-2-reload :action/on-turn]
                               [:ability/warrior-combat-luck :action/instant]
                               [:ability/cyberware-drone-control-link-command :action/move]
                               [:ability/stutterjump-3-negate-hit :action/instant]}
                             (d/q '[:find ?grant ?timing
                                    :in $ [?grant ...]
                                    :where [?g :db/ident ?grant]
                                           [?g :ability/action ?a]
                                           [?a :db/ident ?timing]]
                                  db [:ability/gunslinger-2-reload :ability/warrior-combat-luck
                                      :ability/cyberware-drone-control-link-command
                                      :ability/stutterjump-3-negate-hit]))))
                    (testing "Snap Attack offers a choice of two attacks"
                      (is (= #{[:combat-action/make-a-melee-attack 1]
                               [:combat-action/make-a-ranged-attack 1]}
                             (d/q '[:find ?option ?n
                                    :where [?owner :db/ident :combat-action/make-a-snap-attack]
                                           [?owner :combat-action/abilities ?grant]
                                           [?grant :attack/count ?n]
                                           [?grant :attack/options ?action]
                                           [?action :db/ident ?option]] db))))
                    (testing "All links to definitions are declared refs"
                      (let [entities (filter map? (tree-seq coll? seq records))
                            ids (into #{} (for [m entities [k v] m :when (= :db/ident k)] v))]
                        (is (= {}
                               (frequencies
                                (for [m entities [attr value] m
                                      :when (and (not= :db/ident attr)
                                                 (not (resources/reference-attributes attr)))
                                      target (if (or (set? value) (vector? value)) value [value])
                                      :when (and (keyword? target) (ids target))]
                                  attr))))))
                    (testing "Cross-chapter links survive publication as refs"
                      (is (= 88 (count (d/q '[:find ?entry :where
                                              [?ship :ship/loadout ?loadout]
                                              [?loadout :schema/items ?entry]
                                              [?entry :installation/component ?component]
                                              [?component :db/ident _]] db))))
                      (is (= 1636 (count (d/q '[:find ?option :where
                                                [?row :row/world-tag ?tag]
                                                [?tag :world-tag/suggestions ?options]
                                                [?options :schema/items ?option]
                                                [?option :suggestion/text _]] db))))
                      (doseq [[edge n] {:ability/technique 118 :ability/cyberware 46
                                        :ability/equipment-mod 14 :ability/combat-action 16}]
                        (is (= n (count (d/q '[:find ?grant :in $ ?edge :where
                                               [?grant ?edge ?owner] [?owner :db/ident _]]
                                             db edge))) (str edge)))
                      (doseq [[attribute expected] {:discipline/rule 3 :section/rule 118 :section/table 141 :section/catalog 55
                                                    :section/background 20 :section/class 7 :section/discipline 6
                                                    :section/technique 69 :torching/table 1 :score/attribute 54
                                                    :section/lens 20 :section/focus 28 :section/alien-origin 11 :section/sequence 4 :section/world-tag 100 :section/action 4 :section/combat-action 15 :strain/rule 55
                                                    :row/crisis 10 :crisis/save 1 :crew/no-npc-save 1
                                                    :mishap/recheck 3 :healing/add-skill 1 :stim/unwilling-save 1
                                                    :purchase/granted-asset 1 :attack/during 1 :homeworld/inherits 1}]
                        (is (= :db.type/ref (get-in (d/schema game) [attribute :db/valueType])) (str attribute))
                        (is (= expected (count (d/q '[:find ?source ?id :in $ ?attr
                                                      :where [?source ?attr ?entity] [?entity :db/ident ?id]]
                                                    db attribute))) (str attribute)))
                      (let [holdings (d/q '[:find ?holding ?owner :where
                                             [?holding :holding/faction ?f]
                                             [?f :db/ident ?owner]
                                             [?f :faction/tag ?tag]
                                             [?tag :faction-tag/name _]
                                             [?holding :holding/asset ?asset]
                                             [?asset :asset/name _]] db)]
                        (is (= 30 (count holdings)))
                        (is (= 8 (count (set (map second holdings))))))
                      (is (= #{[:ability/shock-immunity :duration/current-round]
                               [:ability/armor :duration/until-next-turn]}
                             (d/q '[:find ?type ?duration :where
                                    [?a :db/ident :combat-action/total-defense]
                                    [?a :combat-action/abilities ?g]
                                    [?g :ability/combat-action ?a]
                                    [?g :ability/type ?type]
                                    [?g :ability/duration ?duration]] db))))
                    (testing "Pilot is the only eligible skill for both Starfarer and the VI Vehicle Bot"
                      (is (= #{:focus/starfarer :focus/vi-vehicle-bot}
                             (set (d/q '[:find [?id ...]
                                         :where
                                         [?skill :db/ident :skill/pilot]
                                         [?bonus :ability/eligible-skills ?skill]
                                         (not-join [?bonus ?skill]
                                           [?bonus :ability/eligible-skills ?other]
                                           [(!= ?other ?skill)])
                                         [?bonus :ability/type :ability/bonus-skill]
                                         [?bonus :ability/level 1]
                                         [?bonus :ability/focus ?owner]
                                         [?owner :db/ident ?id]
                                         [?owner :focus/abilities ?bonus]] db)))))
                    (is (= 106 (count (d/q '[:find ?a :where
                                             [?f :focus/abilities ?a]
                                             [?a :ability/focus ?f]] db))))
                    (is (= #{[:ability/reload 1] [:ability/miss-damage 2]}
                           (d/q '[:find ?type ?order :where
                                  [?f :db/ident :focus/gunslinger]
                                  [?f :focus/abilities ?a]
                                  [?a :ability/level 2]
                                  [?a :ability/type ?type]
                                  [?a :ability/order ?order]] db)))
                    (is (= #{[:class/warrior 2 :ability/combat-luck]
                             [:class/expert 2 :ability/skill-reroll]}
                           (d/q '[:find ?class ?order ?type
                                  :where
                                  [?c :class/abilities ?a]
                                  [?a :ability/class ?c]
                                  [?c :db/ident ?class]
                                  [?a :ability/order ?order]
                                  [?a :ability/type ?type]
                                  [?a :ability/uses-per-scene 1]] db)))
                    (is (= 312 (count (d/q '[:find ?row :where
                                              [?row :table/action ?a] [?a :db/ident _]] db))))
                    (is (= #{["Sniper" 1] ["Gunslinger" 1] ["Close Combatant" 3]}
                           (set (d/q '[:find ?name (count ?option)
                                       :where
                                       [?b :ability/eligible-skills ?s] [?s :db/ident :skill/shoot]
                                       [?b :ability/eligible-skills ?option]
                                       [?f :focus/abilities ?b]
                                       [?b :ability/focus ?f] [?f :focus/name ?name]] db))))
                    (is (= #{[:attribute/wisdom] [:attribute/charisma]}
                           (d/q '[:find ?name :where
                                  [?e :ability/technique ?t]
                                  [?t :db/ident :technique/telepathic-assault]
                                  [?e :technique/save ?save]
                                  [?save :save/best-modifier-from ?attribute]
                                  [?attribute :db/ident ?name]] db)))
                    (is (= #{[2 :attribute/wisdom 18] [2 :attribute/intelligence 18] [2 :attribute/charisma 18]}
                           (d/q '[:find ?points ?name ?maximum :where
                                  [?row :table/result "+2 Mental"]
                                  [?row :table/action ?action]
                                  [?action :action/points ?points]
                                  [?action :action/attribute-group ?group]
                                  [?group :attribute-group/attributes ?attribute]
                                  [?attribute :db/ident ?name]
                                  [?action :action/rule ?rule]
                                  [?rule :growth/maximum ?maximum]] db))))
                  (finally (d/close game))))
              (characters/check-campaign dir (io/file dir "campaign"))
              (finally (delete-temp! dir)))))

        (testing "Game resources and dice"
          (is (= 100 (count (:collection/items (results 'world-tags)))))
          (is (= 2 (count (filter #(= 2665 (:event/year %)) (:sequence/events (results 'timeline))))))
          (let [events (:sequence/events (results 'timeline))
                sections (:sections/items (results 'the-history-of-space-rules))]
            (is (vector? events))
            (is (= [121 122 123 124 125 126 127] (sort (set (map :section/page sections)))))
            (is (= {126 16 127 15} (frequencies (map :section/page events))))
            (is (apply <= (map :event/year events)))
            (is (= [(:db/ident (results 'timeline)) (:db/ident (results 'timeline))]
                   (keep :section/sequence sections))))
          (is (= {:dice 26 :lookup 16 :reference 19}
                 (frequencies (map (comp :table/kind meta) (ch/query-vars {:query/kind :table})))))
          (is (= #{'skills 'psychic-skills}
                 (set (map (comp :name meta)
                           (ch/query-vars {:resource/kind :collection :resource/entity :skill})))))
          (let [tables (for [v queries
                             :let [n (:name (meta v))]
                             t (ch/query-tables n (results n))]
                         t)]
            (is (= {:dice 187 :lookup 17 :reference 25} (frequencies (map :table/kind tables))))
            (is (= 40 (count (filter :background/name tables))))
            (is (= 48 (count (filter :table/parent tables)))))
          (doseq [v queries
                  :let [{:keys [name table/kind query/embedded-tables]} (meta v)]
                  :when (or kind embedded-tables)
                  :let [tables (ch/query-tables name (results name))]]
            (is (seq tables) (str name))
            (doseq [t tables]
              (when (= :dice (:table/kind t))
                (is (every? #(and (integer? (:table/roll %))
                                  (not (contains? % :table/die)))
                            (:table/rows t)) (str name)))
              (is (= :table (:resource/kind t)) (str name))
              (is (= (or kind embedded-tables) (:table/kind t)) (str name))
              (is (= (= :dice (:table/kind t)) (some? (:table/die t))) (str name))
              (is (and (string? (:table/name t)) (seq (:table/name t))
                       (vector? (:table/columns t)) (seq (:table/columns t))
                       (every? string? (:table/columns t)) (seq (:table/rows t))) (str name))))
          (is (= #{"Hacking Circumstances" "Types of Systems" "Common Hacking Actions"}
                 (set (map :table/name
                           (ch/tables snapshot {:table/kind #{:lookup :reference}
                                                :query/chapter :systems :schema/index 58})))))
          (doseq [[key n] {'general-equipment 61 'armor-items 18 'hulls 12 'ship-weapons 19
                           'faction-assets 75 'npcs 19 'hacking-modifiers 8}]
            (is (= n (count (mapcat :table/rows (ch/query-tables key (results key))))) (str key)))
          (is (= {"General NPC Type" 5 "Specific Examples" 14}
                 (into {} (for [t (:table/tables (results 'npcs))] [(:table/name t) (count (:table/rows t))]))))
          (is (= #{"Hacking Circumstances" "Types of Systems"} (set (map :table/name (:table/tables (results 'hacking-modifiers))))))
          (let [drugs (first (filter #(= "Pharmaceuticals" (:table/name %)) (:table/tables (results 'general-equipment))))]
            (is (= ["Pharmaceuticals" "Cost/Dose" "Enc." "TL"] (:table/columns drugs)))
            (is (= 9 (count (:table/rows drugs)))))
          (is (= ["Employee" "Wage/day"] (:table/columns (results 'employee-wages))))
          (is (= 8 (count (:table/rows (results 'spike-drill-modifiers)))))
          (is (some #(str/includes? % "burst mode") (:table/notes (results 'ranged-weapons))))
          (is (some #(str/includes? % "suppress") (:table/notes (results 'heavy-weapons))))
          (is (= 2 (count (:table/notes (results 'ship-fittings)))))
          (is (= 1 (count (:table/notes (results 'employee-wages)))))
          (is (= 3 (:packing/items-per-slot (results 'general-equipment))))
          (is (= 2 (count (:table/notes (results 'ship-defenses)))))
          (is (= "Hybrid of two or more types"
                 (first (for [table (:table/tables (results 'creature-tables))
                              :when (= "Alien Body Traits" (:table/name table))
                              row (:table/rows table)
                              :when (= 6 (:table/roll row))]
                          (:table/result row)))))
          (doseq [[table definitions ref] '[[world-tag-index world-tags :row/world-tag]
                                             [ship-crises ship-crisis-effects :row/crisis]]
                  :let [rows (:table/rows (results table))
                        items (:collection/items (results definitions))]]
            (is (= (set (map ref rows)) (set (map :db/ident items))))
            (is (every? #(= #{:table/roll ref} (set (keys %))) rows))
            (is (not-any? :table/roll items)))
          (is (= 100 (count (:table/rows (results 'adventure-seeds)))))
          (is (= 20 (count (:table/rows (results 'alien-lenses)))))
          (is (= 20 (count (:table/tables (results 'name-generators)))))
          (doseq [{:keys [name/language table/rows]} (:table/tables (results 'name-generators))]
            (is (= (zipmap (range 1 101) (repeat 1)) (frequencies (map :table/roll rows))) language))
          (is (= 240 (count (mapcat :table/rows (:table/tables (results 'one-roll-tables))))))
          (is (= 2 (count (filter #(= 16 (:table/roll %)) (:table/rows (results 'spike-drill-mishaps))))))
          (is (= (:table/tables (results 'quick-focus-table))
                 (set (for [table (ch/page-tables snapshot 30)
                            :when (= 'quick-focus-table (:table/query table))]
                        (dissoc table :table/query)))))
          (let [single '[background-table class-and-style-table background-skills-table
                         psychic-skill-table bonus-skill-table torching-table ship-crises
                         world-tag-index reaction-table adventure-seeds alien-lenses
                         spike-drill-mishaps poison-table system-points-of-interest hazard-table conflict-table]
                multiple '[world-generation-tables creature-tables one-roll-tables quick-focus-table
                           problem-tables people-tables place-tables other-world-tables beast-body-table
                           name-generators]]
            (doseq [key single] (is (set? (:table/rows (results key))) (str key)))
            (doseq [key multiple] (is (set? (:table/tables (results key))) (str key)))
            (doseq [key (concat single multiple)
                    :let [result (results key)]
                    {:table/keys [die rows] :as table} (or (:table/tables result) [result])
                    :let [[_ count-str sides] (re-matches #"(\d*)d(\d+)" die)
                          dice (or (when (seq count-str) (parse-long count-str)) 1)]]
              (is (set? rows) (str key))
              (is (every? #(empty? (select-keys % [:table/name :table/key :table/die
                                                   :table/group :name/language])) rows)
                  (str key " " (:table/name table)))
              (is (= (set (range dice (inc (* dice (parse-long sides)))))
                     (set (map :table/roll rows))) (str key " " die))))
          (doseq [key '[system-points-of-interest hazard-table conflict-table]
                  row (:table/rows (results key))]
            (is (= 2 (count (:table/tables row))))
            (doseq [{:table/keys [die rows]} (:table/tables row)]
              (is (= "d10" die))
              (is (set? rows))
              (is (= (range 1 11) (sort (map :table/roll rows))))
              (is (not-any? :table/name rows))))))
      (finally (d/close conn)))))

(deftest extraction-is-independent-of-publication
  (let [dir (temp-dir)
        path (.getCanonicalPath dir)]
    (try
      ;; A developer's rulebook may already contain a published edition.
      (let [source (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
        (try
          (d/copy (d/db source) path)
          (finally (d/close source))))
      (let [scratch (d/create-conn path)]
        (try
          (db/retract-resources! scratch)
          (let [pdf (d/db scratch)
                published (ch/query-vars {})
                queries (concat published (ch/query-vars {:query/intermediate? true}))]
            (is (seq (d/datoms pdf :ave :PDDocument/getPages)))
            (is (empty? (d/datoms pdf :ave :swn/derived)))
            (is (empty? (d/datoms pdf :ave :resource/query)))
            (let [baseline (into {} (map (juxt identity #(% pdf))) queries)]
              (let [loaders (resources/chapter-loaders pdf)]
                (is (= 13 (count loaders)))
                (is (= 273 (:resources (db/transact-resources! pdf scratch)))))
              (let [combined (d/db scratch)]
                (is (= (count published) (count (d/datoms combined :ave :resource/query))))
                (doseq [query queries]
                  (testing (str (symbol query))
                    (is (= (baseline query) (query combined))))))))
          (finally (d/close scratch))))
      (finally (delete-temp! dir)))))

(deftest shared-database
  (let [dir (temp-dir)
        conn (d/create-conn (.getCanonicalPath dir))
        defs [{:resource/query 'one :db/ident :example/a :example/value 1}
              {:resource/query 'two :table/action :example/a}]
        extract (fn [db] (is (seq (d/datoms db :ave :example/source))) defs)]
    (try
      (d/transact! conn [{:example/source "keep" :db/ident :example/source}])
      (let [before (vec (d/datoms (d/db conn) :eav))]
        (with-redefs [resources/chapter-loaders (fn [db] [#(extract db)])]
          (db/transact-resources! conn)
          (db/transact-resources! conn)
          (is (= 2 (count (d/datoms (d/db conn) :ave :resource/query))))
          (is (= #{[1]} (d/q '[:find ?v :where [?r :table/action ?a] [?a :example/value ?v]]
                             (d/db conn)))))
        (with-redefs [resources/chapter-loaders (constantly [(constantly [(assoc (first defs) :db/ident :example/source)])])]
          (is (thrown? clojure.lang.ExceptionInfo (db/transact-resources! conn)))
          (is (= 2 (count (d/datoms (d/db conn) :ave :resource/query)))))
        (with-redefs [resources/chapter-loaders (constantly [(constantly [(first defs)])])]
          (db/transact-resources! (d/db conn) conn)
          (is (empty? (d/datoms (d/db conn) :ave :table/action))))
        (db/retract-resources! conn)
        (is (= before (vec (d/datoms (d/db conn) :eav)))))
      (finally (d/close conn) (delete-temp! dir)))))

(deftest upgrade-class-ability-references
  (let [conn (d/create-conn nil {:swn/derived {:db/valueType :db.type/boolean}
                                 :class/abilities {:db/valueType :db.type/ref}})
        records [{:resource/query 'classes :class/abilities #{:ability/a :ability/b}}
                 {:resource/query 'abilities :collection/items #{{:db/ident :ability/a} {:db/ident :ability/b}}}]]
    (try
      (d/transact! conn [[:db/add -1 :class/abilities -2] [:db/add -2 :old/text "Old heading"]])
      (with-redefs [resources/chapter-loaders (constantly [(constantly records)])]
        (is (thrown? clojure.lang.ExceptionInfo (db/transact-resources! conn)))
        (let [edge (first (d/datoms (d/db conn) :ave :class/abilities))]
          (d/transact! conn [[:db/add (:e edge) :swn/derived true]
                             [:db/add (:v edge) :swn/derived true]]))
        (db/transact-resources! conn)
        (is (= 2 (count (d/datoms (d/db conn) :ave :class/abilities))))
        (is (empty? (d/datoms (d/db conn) :ave :old/text))))
      (finally (d/close conn)))))

(deftest upgrade-keyword-references
  (let [conn (d/create-conn nil {:swn/derived {:db/valueType :db.type/boolean}
                                 :row/crisis {:db/valueType :db.type/keyword}})
        records [{:resource/query 'crises :db/ident :crisis/fire}
                 {:resource/query 'effects :row/crisis :crisis/fire}]]
    (try
      (d/transact! conn [[:db/add 1 :row/crisis :crisis/fire]])
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Incompatible resource schema"
                            (db/replace-resources! conn records)))
      (is (= :crisis/fire (:v (first (d/datoms (d/db conn) :ave :row/crisis)))))
      (d/transact! conn [[:db/add 1 :swn/derived true]])
      (testing "Failed replacement rolls back both the retractions and the schema"
        (let [prepared (resources/prepare records)]
          (with-redefs [resources/prepare (constantly (update prepared :tx-data conj
                                                             [:db/add -99 :row/crisis [:db/ident :missing/id]]))]
            (is (thrown? Exception (db/replace-resources! conn records)))))
        (is (= :db.type/keyword (get-in (d/schema conn) [:row/crisis :db/valueType])))
        (is (= :crisis/fire (:v (first (d/datoms (d/db conn) :ave :row/crisis))))))
      (db/replace-resources! conn records)
      (is (= #{[:crisis/fire]} (d/q '[:find ?id :where [?e :row/crisis ?r] [?r :db/ident ?id]]
                                   (d/db conn))))
      (finally (d/close conn)))))

(deftest upgrade-printed-labels-to-references
  (doseq [[field target] [[:armor/category :armor-category/combat-armor]
                          [:technique/discipline :discipline/telekinesis]]]
    (let [conn (d/create-conn nil {:swn/derived {:db/valueType :db.type/boolean}
                                   field {:db/valueType :db.type/string}})
          records [{:resource/query 'definition :db/ident target}
                   {:resource/query 'placement field target}]]
      (try
        (d/transact! conn [[:db/add 1 field "Original label"]])
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Incompatible resource schema"
                              (db/replace-resources! conn records)))
        (is (= "Original label" (:v (first (d/datoms (d/db conn) :ave field)))))
        (d/transact! conn [[:db/add 1 :swn/derived true]])
        (db/replace-resources! conn records)
        (is (= target (d/q '[:find ?id . :in $ ?field
                             :where [?owner ?field ?entity] [?entity :db/ident ?id]]
                           (d/db conn) field)))
        (finally (d/close conn))))))

(deftest relationship-names
  (testing "Game attributes name the relationship without a storage suffix"
    (is (empty? (filter #(re-find #"(?:^|-)ref$" (name %))
                        resources/reference-attributes))))
  (testing "Relationships to definitions are registered for publication"
    (is (every? resources/reference-attributes
                [:technique/discipline :armor/category :armor/improvement-skill
                 :slot/training :slot/focus-choice :table/class :mount/vehicle
                 :item/definition :attack/asset :faction-tag/goal]))))

(deftest faction-category-upgrade
  (let [conn (d/create-conn nil {:swn/derived {:db/valueType :db.type/boolean}
                                 :asset/category {:db/valueType :db.type/string}})
        records [{:resource/query 'assets :db/ident :asset/example :asset/category :faction/force}
                 {:resource/query 'goals :goal/destroy-category :faction/force}]]
    (try
      (d/transact! conn [[:db/add 1 :asset/category "Force"]])
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Incompatible resource schema"
                            (db/replace-resources! conn records)))
      (is (= "Force" (:v (first (d/datoms (d/db conn) :ave :asset/category)))))
      (d/transact! conn [[:db/add 1 :swn/derived true]])
      (db/replace-resources! conn records)
      (is (= :faction/force
             (d/q '[:find ?category .
                    :where
                    [_ :asset/category ?category]
                    [_ :goal/destroy-category ?category]] (d/db conn))))
      (finally (d/close conn)))))

(deftest cross-book-publication
  (let [dir (temp-dir)
        calls (atom [])
        ident #(keyword "example" (str "entry-" %))
        records (fn [i] [{:resource/query (symbol (str "book-" i) "rules")
                          :source/book (keyword (str "book-" i)) :source/chapter :rules
                          :db/ident (ident i) :table/action (ident (mod (inc i) 10))
                          :example/value (if (zero? i) 1 [i])}])
        order [7 1 0 6 2 3 4 5 9 8]
        loaders (mapv (fn [i] #(do (swap! calls conj i) (records i))) order)
        broken (conj (pop loaders) (constantly [{:resource/query 'bad :db/ident (ident 8)
                                                :table/action :missing}]))
        edges (fn [conn] (d/q '[:find ?id ?next
                                 :where [?e :db/ident ?id] [?e :table/action ?t]
                                        [?t :db/ident ?next]] (d/db conn)))
        expected (set (for [i order] [(ident i) (ident (mod (inc i) 10))]))]
    (try
      (db/publish-chapters! dir loaders)
      (is (= (concat order order) @calls))
      (is (thrown? Exception (db/publish-chapters! dir broken)))
      (is (thrown? clojure.lang.ExceptionInfo
                   (db/publish-chapters! dir (conj loaders (constantly [{:resource/query 'dupe
                                                                        :db/ident (ident 0)}])))))
      (let [published (db/connect-resources dir)
            combined (d/create-conn)]
        (try
          (is (= expected (edges published)))
          (is (= :db.type/ref (get-in (d/schema published) [:example/value :db/valueType])))
          (with-redefs [resources/chapter-loaders (constantly (vec (reverse loaders)))]
            (db/transact-resources! combined))
          (is (= expected (edges combined)))
          (with-redefs [resources/chapter-loaders (constantly broken)]
            (is (thrown? Exception (db/transact-resources! combined))))
          (is (= expected (edges combined)))
          (finally (d/close published) (d/close combined))))
      (finally (delete-temp! dir)))))
