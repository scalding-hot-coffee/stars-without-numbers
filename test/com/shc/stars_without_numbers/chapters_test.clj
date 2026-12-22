(ns com.shc.stars-without-numbers.chapters-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters :as ch]
            [com.shc.stars-without-numbers.resources :as resources]
            [com.shc.stars-without-numbers.chapters.character-creation :as character]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(defn- temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory
            "swn-test-" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- delete-temp! [dir]
  (doseq [f (reverse (file-seq dir))]
    (clojure.java.io/delete-file f)))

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
            results (into {} (for [v queries] [(:name (meta v)) (v snapshot)]))]
        (testing "Every discoverable query returns a self-describing resource"
          (is (= 189 (count results)))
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
          (is (= #{'disciplines 'core-techniques 'techniques 'torching-table 'torching-actions 'psionics-rules
                   'psionic-training-rules 'effort-rules 'system-strain-rules
                   'core-technique-levels 'technique-effects}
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
            (with-redefs [character/foci (constantly {:collection/items #{focus}})]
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

        (testing "Full class progression and Adventurer options"
          (let [classes (into {} (map (juxt :db/ident identity)) (:collection/items (results 'classes)))
                abilities (:collection/items (results 'class-abilities))
                by-class (into {} (map (juxt :ability/class identity)) abilities)
                adventurer (classes :class/adventurer)
                partials (set (map :db/ident (:class/partial-classes adventurer)))
                rules (results 'class-advancement-rules)]
            (is (= #{:class/expert :class/psychic :class/warrior :class/adventurer} (set (keys classes))))
            (is (= 2 (:class/partial-picks adventurer)))
            (is (= #{:class/partial-expert :class/partial-psychic :class/partial-warrior} partials))
            (is (= 6 (count abilities)))
            (is (= (into partials (keys (dissoc classes :class/adventurer))) (set (keys by-class))))
            (doseq [[id c] classes]
              (is (= [1 :attribute/constitution] ((juxt :class/hp-minimum :class/hp-modifier) c)))
              (is (= (if (= id :class/warrior) ["1d6+2" 1 1] ["1d6" 0 2])
                     ((juxt :class/starting-hp-roll :class/starting-attack-bonus :class/attack-level-divisor) c))))
            (is (= ["d6" 1 1 3 1 4]
                   ((juxt :advancement/hit-die :advancement/minimum-per-die :advancement/minimum-hp-gain
                          :advancement/skill-points :advancement/reserved-psychic-points
                          :advancement/skill-maximum) rules)))
            (is (= 1 (:warrior/uses-per-scene (by-class :class/warrior))))
            (is (nil? (:warrior/uses-per-scene (by-class :class/partial-warrior))))
            (is (= 1 (:expert/failed-check-rerolls-per-scene (by-class :class/expert))))
            (is (nil? (:expert/failed-check-rerolls-per-scene (by-class :class/partial-expert))))
            (doseq [id [:class/warrior :class/partial-warrior]]
              (is (= [:focus/combat 2] ((juxt :ability/focus-category :ability/hp-per-level) (by-class id)))))
            (doseq [id [:class/expert :class/partial-expert]]
              (is (= [:focus/non-combat 1] ((juxt :ability/focus-category :ability/extra-skill-points-per-level)
                                            (by-class id))))
              (is (= (disj (set (map :db/ident (:collection/items (results 'skills))))
                           :skill/stab :skill/punch :skill/shoot)
                     (:ability/eligible-skills (by-class id)))))
            (is (= [2 false 1] ((juxt :psychic/skill-picks :psychic/restricted?
                                      :psychic/free-technique-level-on-repeat) (by-class :class/psychic))))
            (is (= [1 true :psychic/initial-discipline]
                   ((juxt :psychic/skill-picks :psychic/restricted? :psychic/effort-skill)
                    (by-class :class/partial-psychic))))
            (doseq [id (:advancement/psychic-classes rules)]
              (is (= [1 1 #{:attribute/constitution :attribute/wisdom}]
                     ((juxt :psychic/effort-base :psychic/effort-minimum :psychic/best-modifier-from)
                      (by-class id)))))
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
                        adventurer (by-class :class/partial-warrior) [1 4 5])))))

        (testing "Every printed focus level has a matching benefit"
          (let [foci (into {} (map (juxt :db/ident identity)) (:collection/items (results 'foci)))
                rules (results 'focus-selection-rules)
                benefits (:collection/items (results 'focus-benefits))
                by-level (into {} (map (juxt (juxt :focus-benefit/focus :focus-benefit/level) identity)) benefits)
                training (foci :focus/psychic-training)
                wild (foci :focus/wild-psychic-talent)]
            (is (= [1 true true 1] ((juxt :focus/starting-levels :focus/levels-stack?
                                          :focus/extra-pick-can-upgrade? :focus/default-picks-per-focus) rules)))
            (is (= 48 (count benefits) (count by-level)))
            (doseq [[id focus] foci [level text] (:focus/levels focus)]
              (is (= text (:focus-benefit/text (by-level [id level])))))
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
                     [:focus/armsman 1 :thrown/incompatible-focus :focus/gunslinger]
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
                     [:focus/gunslinger 1 :thrown/incompatible-focus :focus/armsman]
                     [:focus/gunslinger 2 :reload/uses-per-round 1]
                     [:focus/hacker 1 :check/dice "3d6"]
                     [:focus/hacker 2 :hack/duration-die "1d4"]
                     [:focus/healer 1 :stabilize/action :action/on-turn]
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
                          [(get ?bonus :focus-bonus/focus) ?id]
                          [(get ?bonus :focus-bonus/skills) [?skill ...]]
                          [(get ?focus :focus/required-classes) [?class ...]]
                          [(get ?ability :ability/class) ?class]
                          [(get ?ability :psychic/restricted?) ?restricted]
                          [(get ?focus :focus/partial-psychic-initial-only?) ?limited]
                          (or-join [?restricted ?limited ?skill]
                            [(false? ?restricted)]
                            (and [(true? ?restricted)] [(true? ?limited)] [(= ?skill ?initial)]))]
                        training (:collection/items (results 'focus-skill-bonuses))
                        (:collection/items (results 'class-abilities)) :skill/telepathy)))))

        (testing "Psionic rules and technique identities"
          (let [training (results 'psionic-training-rules)
                effort (results 'effort-rules)
                strain (results 'system-strain-rules)
                disciplines (:collection/items (results 'disciplines))
                skills (set (map :db/ident (:collection/items (results 'psychic-skills))))
                cores (:collection/items (results 'core-techniques))
                powers (:collection/items (results 'techniques))
                levels (:collection/items (results 'core-technique-levels))
                effects (:collection/items (results 'technique-effects))
                by-id (into {} (map (juxt :technique-effect/technique identity)) effects)
                by-level (into {} (map (juxt (juxt :technique-level/technique :technique/level) identity)) levels)
                ids (set (map :db/ident (concat cores powers)))]
            (is (= [0 true 0 1 true true]
                   ((juxt :training/core-minimum-level :training/core-automatic? :training/core-cost
                          :training/additional-cost-per-level :training/retraining-gm-approval?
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
            (is (= (set (map :db/ident disciplines)) (set (map :technique/discipline-ref powers))
                   (set (map :technique/discipline-ref cores))))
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
          (is (= (set (map :discipline/name (:collection/items (results 'disciplines))))
                 (set (map :technique/discipline (:collection/items (results 'techniques))))))
          (is (every? #(= (range 5) (keys (:technique/levels %))) (:collection/items (results 'core-techniques))))
          (let [strain (first (filter #(= "System Strain" (:section/title %)) (:sections/items (results 'psionics-rules))))]
            (is (= 32 (:section/page strain)))
            (is (str/starts-with? (first (:section/paragraphs strain)) "Many curative")))
          (is (= #{6 8 10 12 "14+"} (set (map :skill-check/difficulty (:table/rows (results 'skill-check-difficulties)))))))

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
                          [(get ?effect :technique-effect/technique) ?technique]
                          [(= ?technique :technique/telepathic-assault)]
                          [(get ?effect :technique/save) ?id]
                          [(get ?save :db/ident) ?id]
                          [(get ?save :save/best-modifier-from) ?pair]]
                        (:collection/items (results 'technique-effects)) (:collection/items saves))))
            (is (= 4 (count types)))
            (is (= 11 (count actions)))
            (is (every? types (map :combat-action/type actions)))
            (is (= [:action/instant :action/on-turn 59]
                   ((juxt :combat-action/type :combat-action/summary-action :source/summary-page) dropped)))
            (is (= [10 8 6 1] ((juxt :stabilize/no-tools :stabilize/medkit :stabilize/lazarus-patch
                                     :stabilize/difficulty-per-elapsed-round) injury)))
            (is (= -1 (:check/untrained-penalty (results 'skill-check-rules))))
            (is (= 3 (:falling/full-meters-per-die (results 'falling-rules))))))

        (testing "Structured combat data preserves every original stat row"
          (doseq [[source derived] '[[melee-weapons melee-weapon-effects]
                                     [ranged-weapons ranged-weapon-effects]
                                     [heavy-weapons heavy-weapon-effects]
                                     [hulls hull-crew]
                                     [ship-weapons ship-weapon-qualities]
                                     [npcs human-combat]
                                     [robots robot-combat]
                                     [beasts beast-combat]
                                     [faction-assets asset-combat]]
                  :let [table (results source)
                        rows (or (:table/rows table) (mapcat :table/rows (:table/tables table)))
                        items (:collection/items (results derived))]]
            (testing (str derived)
              (is (= (count rows) (count items)))
              (is (= (set rows) (set (map #(select-keys % (keys (first rows))) items)))))))
        (testing "Equipment, starships and opponents"
          (let [items (fn [k] (:collection/items (results k)))
                ranged (items 'ranged-weapon-effects)
                assets (items 'asset-combat)]
            (is (= #{"Musket" "Crude Pistol"}
                   (set (map :weapon/name (filter #(= 2 (:reload/main-actions %)) ranged)))))
            (is (every? #(= (:weapon/burst? %) (str/ends-with? (:weapon/damage %) "*")) ranged))
            (is (= 3 (:burst/rounds (results 'burst-rules))))
            (is (= [10 7 5] ((juxt :encumbrance/normal-meters :encumbrance/light-meters
                                   :encumbrance/heavy-meters) (results 'encumbrance-rules))))
            (is (= :save/evasion (:suppression/save (results 'suppression-rules))))
            (is (= 3 (count (filter :weapon/suppress? (items 'heavy-weapon-effects)))))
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
            (is (= 33 (count (remove :asset/can-attack? assets))))))
        (testing "Sector, advancement and trade parameters"
          (is (= [8 10 "1d10" 20] ((juxt :sector/columns :sector/rows :sector/stars-dice :sector/stars-bonus)
                                    (results 'star-placement-rules))))
          (is (= 2 (:world/recommended-tags (results 'world-tag-rules))))
          (is (= 3 (:experience/basic-per-member (results 'experience-award-rules))))
          (is (= ["2d6" "2d6+1" 1000 -1]
                 ((juxt :trade/purchase-dice :trade/sale-dice :trade/expensive-multiplier
                        :trade/bargaining-risk-modifier) (results 'quick-trade-rules)))))

        (testing "Discover the defining Vars once and retain metadata on qualified symbols"
          (let [symbols (ch/query-symbols {})]
            (is (= 12 (count (set (map namespace symbols)))))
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
              (is (= (set rows) (set (map #(select-keys % (keys (first rows))) items))))
              (is (every? #(not (str/blank? (text %))) items))))
          (let [by-id (fn [query] (into {} (map (juxt :db/ident identity)) (:collection/items (results query))))
                implants (by-id 'cyberware-effects)
                fittings (by-id 'drone-fitting-effects)
                ships (:collection/items (results 'ship-fitting-effects))]
            (is (= "Holoskin Emitter" (:cyberware/heading (implants :cyberware/holoskin-emitters))))
            (is (= "Immunofiltration Systems" (:cyberware/heading (implants :cyberware/immunofiltration-system))))
            (is (not (str/includes? (:cyberware/description (implants :cyberware/body-sculpting)) "Cost Strain")))
            (is (= [2 1] ((juxt :strain/per-reroll :reroll/maximum) (implants :cyberware/twitchlock-actuators))))
            (is (= :action/move (:drone/command-action (implants :cyberware/drone-control-link))))
            (is (= :action/main (:drone/action (results 'drone-combat-rules))))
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
            (is (= (set (map :table/name (:table/tables (results 'world-generation-tables))))
                   (set (:world/table-order (results 'primary-world-rules)))))
            (is (= 5000 (:loot/credits-for-second-level (results 'loot-advancement-rules))))
            (is (= 12 (count (set (map (juxt :table/roll :interval/field) intervals)))))
            (is (= 1 (count (filter :interval/instant? intervals))))
            (is (= 9 (:poison/usual-difficulty (results 'creature-poison-rules))))
            (is (= 9 (count (items 'faction-actions))))
            (is (= #{:attack/damage :counter/damage} (some :attack/tie (items 'faction-actions))))
            (is (= (set (map :asset/name (filter :attack/special? (items 'asset-combat))))
                   (set (map :asset/name attacks))))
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
            (is (= 84 (count choices)))
            (is (= :focus/close-combatant (some #(when (= "Close Combat" (:focus-choice/label %))
                                                  (:focus-choice/focus %)) choices)))
            (is (= :skill/perform (some #(when (= "Specialist/Entertain" (:focus-choice/label %))
                                           (:focus-choice/skill %)) choices)))
            (is (= 30 (count holdings)))
            (is (= 75 (count (set (map :db/ident assets)))))
            (is (= 3 (count (filter #(= "Base of Influence" (:asset/name %)) assets))))
            (is (some #(= :asset/force-gengineered-slaves (:holding/asset %)) holdings))
            (is (= 9 (count (items 'pharmaceutical-effects))))
            (is (= 12 (count (items 'equipment-mods))))
            (is (= 3 (:mod/maximum-damage-bonus (results 'equipment-mod-limits))))
            (is (= 9 (count (items 'ship-defense-effects))))
            (is (= 10 (count (items 'ship-crisis-effects))))
            (is (= 7 (count (items 'spike-drill-outcomes))))
            (is (= 2 (count (set (keep #(when (= 16 (:table/roll %)) (:table/action %))
                                      (:table/rows (results 'spike-drill-mishaps)))))))
            (is (every? :damage/dice (items 'melee-weapon-effects)))
            (is (= (set (range 5)) (set (map :skill/level (:table/rows (results 'skill-level-table))))))))

        (testing "The complete game database can be reopened and queried without the PDF"
          (let [dir (temp-dir)
                records (mapv #(results (:name (meta %))) queries)]
            (try
              (let [edition (db/publish-resources! dir records)]
                (is (= edition (db/publish-resources! dir records))))
              (let [game (db/connect-resources dir)]
                (try
                  (let [db (d/db game)]
                    (is (= (count records) (count (d/datoms db :ave :resource/query))))
                    (is (= 541 (count (d/datoms db :ave :db/ident))))
                    (is (= 329 (count (d/q '[:find ?row :where
                                              [?row :table/action ?a] [?a :db/ident _]] db))))
                    (is (= #{["Sniper" 1] ["Gunslinger" 1] ["Close Combatant" 3]}
                           (set (d/q '[:find ?name (count ?option)
                                       :where
                                       [?b :focus-bonus/skills ?s] [?s :db/ident :skill/shoot]
                                       [?b :focus-bonus/skills ?option]
                                       [?b :focus-bonus/focus ?f] [?f :focus/name ?name]] db))))
                    (is (= #{[:attribute/wisdom] [:attribute/charisma]}
                           (d/q '[:find ?name :where
                                  [?e :technique-effect/technique ?t]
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
              (finally (delete-temp! dir)))))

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

(deftest shared-database
  (let [dir (temp-dir)
        conn (d/create-conn (.getCanonicalPath dir))
        defs [{:resource/query 'one :db/ident :example/a :example/value 1}
              {:resource/query 'two :table/action :example/a}]
        extract (fn [db] (is (seq (d/datoms db :ave :example/source))) defs)]
    (try
      (d/transact! conn [{:example/source "keep" :db/ident :example/source}])
      (let [before (vec (d/datoms (d/db conn) :eav))]
        (with-redefs [resources/extract extract]
          (db/transact-resources! conn)
          (db/transact-resources! conn)
          (is (= 2 (count (d/datoms (d/db conn) :ave :resource/query))))
          (is (= #{[1]} (d/q '[:find ?v :where [?r :table/action ?a] [?a :example/value ?v]]
                             (d/db conn)))))
        (with-redefs [resources/extract (constantly [(assoc (first defs) :db/ident :example/source)])]
          (is (thrown? clojure.lang.ExceptionInfo (db/transact-resources! conn)))
          (is (= 2 (count (d/datoms (d/db conn) :ave :resource/query)))))
        (with-redefs [resources/extract (constantly [(first defs)])]
          (db/transact-resources! (d/db conn) conn)
          (is (empty? (d/datoms (d/db conn) :ave :table/action))))
        (db/retract-resources! conn)
        (is (= before (vec (d/datoms (d/db conn) :eav)))))
      (finally (d/close conn) (delete-temp! dir)))))
