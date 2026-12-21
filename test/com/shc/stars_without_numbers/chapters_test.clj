(ns com.shc.stars-without-numbers.chapters-test
  (:require [clojure.string :as str]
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
          (is (= 88 (count results)))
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
                         :rule (:growth/attributes result)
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
          (is (= #{'disciplines 'core-techniques 'techniques 'torching-table 'psionics-rules}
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
            (is (every? #(= #{:skill/name :skill/description} (set (keys %)))
                        (concat standard psychic))))
          (is (= {2 24 0 1} (frequencies (map (comp count :focus/levels) (:collection/items (results 'foci))))))
          (let [{:table/keys [die rows] :as table} (results 'background-table)]
            (is (= "d20" die))
            (is (set? rows))
            (is (= (range 1 21) (sort (map :table/roll rows))))
            (is (every? #(= die (:table/die %)) rows))
            (is (= (set (map :background/name (:collection/items (results 'background-details))))
                   (set (map :background/name rows))))
            (is (some #{(assoc table :table/query 'background-table)}
                      (ch/page-tables snapshot 12))))
          (doseq [bg (:collection/items (results 'background-details))
                  table ((juxt :background/learning :background/growth) bg)]
            (is (set? (:table/rows table)))
            (is (every? #(= (:table/die table) (:table/die %)) (:table/rows table)))
            (is (= (range 1 (inc (parse-long (subs (:table/die table) 1))))
                   (sort (map :table/roll (:table/rows table)))))))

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
                 (set (map #(select-keys % [:world-tag/name :table/roll :table/die]) (:collection/items (results 'world-tags))))))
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
                                          [:table/die :table/group :class/name :class/style :name/language])]
                (is (every? #(= (select-keys table identity-keys) (select-keys % identity-keys))
                            rows) (str key)))
              (is (every? #(= die (:table/die %)) rows) (str key))
              (is (= (set (range dice (inc (* dice (parse-long sides)))))
                     (set (map :table/roll rows))) (str key " " die))))
          (doseq [key '[system-points-of-interest hazard-table conflict-table]
                  row (:table/rows (results key))]
            (is (= 2 (count (:table/tables row))))
            (doseq [{:table/keys [die rows]} (:table/tables row)]
              (is (= "d10" die))
              (is (set? rows))
              (is (= (range 1 11) (sort (map :table/roll rows))))
              (is (every? #(= die (:table/die %)) rows))))))
      (finally (d/close conn)))))
