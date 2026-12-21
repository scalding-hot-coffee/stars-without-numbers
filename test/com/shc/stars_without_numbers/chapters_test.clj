(ns com.shc.stars-without-numbers.chapters-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters :as ch]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest rulebook-queries
  ;; Use a populated rulebook directory when supplied. The normal loader
  ;; imports the local Free Edition on first use.
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            queries (ch/query-vars {})
            results (into {} (for [v queries] [(:name (meta v)) (v snapshot)]))]
        (testing "Every discoverable query returns a self-describing resource"
          (is (= 92 (count results)))
          (is (= results (edn/read-string (pr-str results))))
          (doseq [v queries
                  :let [{:keys [name query/book query/chapter query/pages] :as m} (meta v)
                        result (results name)
                        fields [:resource/kind :resource/entity :table/kind]]]
            (testing (str name)
              (is (= '([db]) (:arglists m)))
              (is (map? result))
              (is (= name (:resource/query result)))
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
          (is (nil? (ch/page snapshot 261)))
          (is (= (range 1 21) (map :table/roll (filter :background/free-skill (ch/backgrounds snapshot))))))
        (testing "Discovery and section order"
          (is (= 12 (count (ch/query-vars {:query/kind :rules}))))
          (is (= 12 (count (set (map (comp :query/chapter meta) queries)))))
          (is (= #{'disciplines 'core-techniques 'techniques 'torching-table 'torching-actions 'psionics-rules}
                 (set (map (comp :name meta) (ch/query-vars {:query/chapter :psionics})))))
          (doseq [v (ch/query-vars {:query/kind :rules})
                  :let [{:keys [name] [start end] :query/pages} (meta v)
                        rows (:sections/items (results name))]]
            (is (= (count rows) (count (set (map (juxt :section/page :section/index) rows)))) (str name))
            (is (every? #(and (<= start (:section/page %) end)
                              (not (str/blank? (:section/title %)))
                              (vector? (:section/paragraphs %))
                              (seq (:section/paragraphs %))) rows) (str name))))

        (testing "Character creation"
          (doseq [key '[character-creation-steps skills psychic-skills attribute-growth-rules
                        equipment-packages classes foci background-details]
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
            (is (every? #(= #{:step/number :step/description} (set (keys %))) steps))
            (is (str/ends-with? (:step/description (nth steps 10)) "being defeated.")))
          (doseq [[key n] {'background-details 20 'classes 4 'foci 25 'equipment-packages 10}]
            (is (= n (count (:collection/items (results key)))) (str key)))
          (is (= 8 (count (:table/tables (results 'quick-focus-table)))))
          (is (= :character-creation/skill-list (:resource/key (results 'skills))))
          (is (= :character-creation/psychic-skills (:resource/key (results 'psychic-skills))))
          (let [standard (:collection/items (results 'skills))
                psychic (:collection/items (results 'psychic-skills))]
            (is (= 19 (count standard)))
            (is (= 6 (count psychic)))
            (is (every? #(= #{:db/ident :skill/name :skill/description} (set (keys %)))
                        (concat standard psychic))))
          (is (= {2 24 0 1} (frequencies (map (comp count :focus/levels) (:collection/items (results 'foci))))))
          (let [{:table/keys [die rows] :as table} (results 'background-table)]
            (is (= "d20" die))
            (is (set? rows))
            (is (= (range 1 21) (sort (map :table/roll rows))))
            (is (= (set (map :background/name (:collection/items (results 'background-details))))
                   (set (map :background/name rows))))
            (is (some #{(assoc table :table/query 'background-table)}
                      (ch/page-tables snapshot 12))))
          (doseq [bg (:collection/items (results 'background-details))
                  table ((juxt :background/learning :background/growth) bg)]
            (is (set? (:table/rows table)))
            (is (= (range 1 (inc (parse-long (subs (:table/die table) 1))))
                   (sort (map :table/roll (:table/rows table)))))))

        (testing "Printed outcomes resolve to reusable actions and rules"
          (let [training (results 'training-actions)
                torching (results 'torching-actions)
                growth (results 'attribute-growth-rules)
                backgrounds (:collection/items (results 'background-details))
                rolls (for [bg backgrounds
                            table [(:background/growth bg) (:background/learning bg)]
                            row (:table/rows table)] row)
                actions (concat (:collection/items training) (:collection/items torching))
                by-id (into {} (map (juxt :db/ident identity)) actions)
                label (comp :action/name by-id)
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
                                (mapcat :background/quick-actions backgrounds)
                                (for [q '[bonus-skill-table psychic-skill-table torching-table]
                                      row (:table/rows (results q))]
                                  (:table/action row))))))
            (doseq [row (concat rolls (:table/rows (results 'torching-table))
                                (:table/rows (results 'bonus-skill-table))
                                (:table/rows (results 'psychic-skill-table)))]
              (is (= (or (:table/result row)
                         (if-let [level (:skill/level row)]
                           (str (:skill/name row) "-" level)
                           (:skill/name row)))
                     (label (:table/action row)))))
            (doseq [bg (concat backgrounds (:table/rows (results 'background-skills-table)))]
              (is (= (:background/quick-skills bg) (mapv label (:background/quick-actions bg)))))
            (doseq [bg backgrounds]
              (is (= (:background/free-skill bg) (label (:background/free-action bg))))
              (is (some #{(:background/free-action bg)} (:background/quick-actions bg))))
            (is (= :training/work-0 (:background/free-action (first (filter #(= "Worker" (:background/name %)) backgrounds)))))
            (is (= standard (:action/skills (by-id :training/any-skill))))
            (is (= #{:skill/stab :skill/punch :skill/shoot} (:action/skills (by-id :training/any-combat))))
            (is (= #{:skill/stab :skill/shoot} (:action/skills (by-id :training/stab-or-shoot))))
            (is (= #{:skill/shoot :skill/trade} (:action/skills (by-id :training/shoot-or-trade-0))))
            (is (= #{:training/any-skill} (:training/excluded-picks training)))
            (is (= #{:background/learning} (:training/pick-from training)))
            (is (= [2 3 true] ((juxt :training/pick-count :training/maximum-rolls :training/quick-includes-free?) training)))
            (is (= [[1 0 nil] [2 1 nil] [3 nil :training/any-skill]]
                   (mapv (juxt :receipt/number :receipt/level :receipt/replacement)
                         (sort-by :receipt/number (:training/receipts (:training/rule training))))))
            (is (= [:action/upgrade-skill 0 1]
                   ((juxt :action/type :action/required-level :action/level)
                    (by-id (:table/action (apply max-key :table/roll (:table/rows (results 'bonus-skill-table))))))))
            (is (= [2 1 1] ((juxt :psychic/picks :psychic/repeat-level :psychic/free-technique-level-on-repeat)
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
          (let [focus {:db/ident :focus/test
                       :focus/levels {1 "Gain Shoot or Unknown as a bonus skill."}}]
            (with-redefs [ch/foci (constantly {:collection/items #{focus}})]
              (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unrecognized focus bonus"
                                    (ch/focus-skill-bonuses snapshot))))))

        (testing "Focus bonuses join to skills, creation receipts and advancement costs"
          (let [catalog (results 'focus-skill-bonuses)
                bonuses (:collection/items catalog)
                foci (into {} (map (juxt :db/ident identity)) (:collection/items (results 'foci)))
                options (into {} (map (juxt :focus-bonus/focus :focus-bonus/skills)) bonuses)
                creation (:training/rule (results 'training-actions))
                advancement (results 'focus-advancement-rules)
                standard (set (map :db/ident (:collection/items (results 'skills))))
                psychic (set (map :db/ident (:collection/items (results 'psychic-skills))))
                combat #{:skill/punch :skill/shoot :skill/stab}]
            (is (= 25 (count foci)))
            (is (= 1 (:focus-bonus/picks catalog)))
            (is (= 21 (count bonuses) (count options)))
            (is (= #{:skill/punch :skill/stab} (options :focus/shocking-assault)))
            (is (= combat (options :focus/close-combatant)))
            (is (= (apply disj standard combat) (options :focus/specialist)))
            (is (= psychic (options :focus/psychic-training)))
            (is (= #{:focus/unique-gift :focus/die-hard :focus/wild-psychic-talent :focus/ironhide}
                   (set (remove options (keys foci)))))
            (doseq [{:focus-bonus/keys [focus level skills text]} bonuses]
              (is (= 1 level))
              (is (str/starts-with? (get-in foci [focus :focus/levels level]) text))
              (is (every? (into standard psychic) skills)))
            (is (= (:db/ident creation) (:focus-bonus/creation-rule catalog)))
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
                               [(get ?bonus :focus-bonus/focus) ?id]
                               [(contains? ?ids ?id)]
                               [(get ?bonus :focus-bonus/skills) [?skill ...]]]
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
                          [(get ?bonus :focus-bonus/focus) ?ref]
                          [(= ?ref ?focus)]
                          [(get ?bonus :focus-bonus/skills) [?skill ...]]
                          [(get ?catalog :focus-bonus/advancement-rule) ?id]
                          [(get ?rule :db/ident) ?id]
                          [(get ?rule :focus-advancement/skill-points) ?points]
                          [(inc ?current) ?next]
                          [(get ?cost :skill/level) ?next]
                          [(get ?cost :skill/point-cost) ?points]]
                        catalog :focus/sniper advancement (:table/rows (results 'skill-point-costs)) 1)))))

        (testing "Psionics and repeated headings"
          (is (= 6 (count (:collection/items (results 'disciplines))) (count (:collection/items (results 'core-techniques)))))
          (is (= 63 (count (:collection/items (results 'techniques)))))
          (is (= (set (map :discipline/name (:collection/items (results 'disciplines))))
                 (set (map :technique/discipline (:collection/items (results 'techniques))))))
          (is (every? #(= (range 5) (keys (:technique/levels %))) (:collection/items (results 'core-techniques))))
          (let [strain (first (filter #(= "System Strain" (:section/title %)) (:sections/items (results 'psionics-rules))))]
            (is (= 32 (:section/page strain)))
            (is (str/starts-with? (first (:section/paragraphs strain)) "Many curative")))
          (is (= #{6 8 10 12 "14+"} (set (map :skill-check/difficulty (:table/rows (results 'skill-check-difficulties)))))))

        (testing "Game resources and dice"
          (is (= 100 (count (:collection/items (results 'world-tags)))))
          (is (= 2 (count (filter #(= 2665 (:event/year %)) (:sequence/events (results 'timeline))))))
          (is (vector? (:sequence/events (results 'timeline))))
          (is (= {:dice 26 :lookup 15 :reference 19}
                 (frequencies (map (comp :table/kind meta) (ch/query-vars {:query/kind :table})))))
          (is (= #{'skills 'psychic-skills}
                 (set (map (comp :name meta)
                           (ch/query-vars {:resource/kind :collection :resource/entity :skill})))))
          (let [tables (for [v queries
                             :let [n (:name (meta v))]
                             t (ch/query-tables n (results n))]
                         t)]
            (is (= {:dice 187 :lookup 16 :reference 25} (frequencies (map :table/kind tables))))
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
          (is (= 7 (:spike-drill/base-difficulty (results 'spike-drill-modifiers))))
          (is (= 8 (count (:table/rows (results 'spike-drill-modifiers)))))
          (is (some #(str/includes? % "burst mode") (:table/notes (results 'ranged-weapons))))
          (is (some #(str/includes? % "suppress") (:table/notes (results 'heavy-weapons))))
          (is (= 2 (count (:table/notes (results 'ship-fittings)))))
          (is (= 1 (count (:table/notes (results 'employee-wages)))))
          (is (every? #(= 2 (count (:table/notes %))) (:table/tables (results 'general-equipment))))
          (is (= 2 (count (:table/notes (results 'ship-defenses)))))
          (is (= "Hybrid of two or more types"
                 (some #(when (and (= "Alien Body Traits" (:table/name %)) (= 6 (:table/roll %)))
                          (:table/result %))
                       (mapcat :table/rows (:table/tables (results 'creature-tables))))))
          (is (= (:table/rows (results 'world-tag-index))
                 (set (map #(select-keys % [:world-tag/name :table/roll]) (:collection/items (results 'world-tags))))))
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
              (let [identity-keys (filter #(contains? table %)
                                          [:table/group :class/name :class/style :name/language])]
                (is (every? #(= (select-keys table identity-keys) (select-keys % identity-keys))
                            rows) (str key)))
              (is (= (set (range dice (inc (* dice (parse-long sides)))))
                     (set (map :table/roll rows))) (str key " " die))))
          (doseq [key '[system-points-of-interest hazard-table conflict-table]
                  row (:table/rows (results key))]
            (is (= 2 (count (:table/tables row))))
            (doseq [{:table/keys [die rows name]} (:table/tables row)]
              (is (= "d10" die))
              (is (set? rows))
              (is (= (range 1 11) (sort (map :table/roll rows))))
              (is (every? #(= name (:table/name %)) rows))))))
      (finally (d/close conn)))))
