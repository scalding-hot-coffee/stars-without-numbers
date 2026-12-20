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
            results (into {} (for [v queries
                                   :let [name (:name (meta v))
                                         rows (v snapshot)]]
                               (do (is (= '([db]) (:arglists (meta v))) (str name))
                                   (is (seq rows) (str name))
                                   [name rows])))]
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
                        rows (results name)]]
            (is (= (count rows) (count (set (map (juxt :section/page :section/index) rows)))) (str name))
            (is (every? #(and (<= start (:section/page %) end)
                              (not (str/blank? (:section/title %)))
                              (vector? (:section/paragraphs %))
                              (seq (:section/paragraphs %))) rows) (str name))))

        (testing "Character creation"
          (doseq [[key n] {'character-creation-steps 18 'background-details 20
                           'classes 4 'foci 25 'equipment-packages 10 'quick-focus-table 48}]
            (is (= n (count (results key))) (str key)))
          (let [standard (:character-creation/skill-list (results 'skills))
                psychic (:character-creation/psychic-skills (results 'psychic-skills))]
            (is (= 19 (count standard)))
            (is (= 6 (count psychic)))
            (is (every? #(= #{:skill/name :skill/description} (set (keys %)))
                        (concat standard psychic))))
          (is (= {2 24 0 1} (frequencies (map (comp count :focus/levels) (results 'foci)))))
          (is (= (set (map :background/name (results 'background-details)))
                 (set (map :background/name (results 'background-table)))))
          (doseq [bg (results 'background-details)
                  table ((juxt :background/learning :background/growth) bg)]
            (is (every? (fn [[roll row]] (and (= roll (:table/roll row))
                                               (= (:table/die table) (:table/die row))))
                        (:table/rolls table)))))

        (testing "Psionics and repeated headings"
          (is (= 6 (count (results 'disciplines)) (count (results 'core-techniques))))
          (is (= 63 (count (results 'techniques))))
          (is (= (set (map :discipline/name (results 'disciplines)))
                 (set (map :technique/discipline (results 'techniques)))))
          (is (every? #(= (range 5) (keys (:technique/levels %))) (results 'core-techniques)))
          (let [strain (first (filter #(= "System Strain" (:section/title %)) (results 'psionics-rules)))]
            (is (= 32 (:section/page strain)))
            (is (str/starts-with? (first (:section/paragraphs strain)) "Many curative")))
          (is (= #{6 8 10 12 "14+"} (set (map :skill-check/difficulty (results 'skill-check-difficulties))))))

        (testing "Game resources and dice"
          (doseq [[key n] {'general-equipment 61 'armor-items 18 'hulls 12 'ship-weapons 19
                           'world-tags 100 'adventure-seeds 100 'faction-assets 75
                           'alien-lenses 20 'name-generators 2000 'one-roll-tables 240}]
            (is (= n (count (results key))) (str key)))
          (is (= (results 'world-tag-index)
                 (set (map #(select-keys % [:world-tag/name :table/roll :table/die]) (results 'world-tags)))))
          (doseq [[language rows] (group-by :name/language (results 'name-generators))]
            (is (= (zipmap (range 1 101) (repeat 2)) (frequencies (map :table/roll rows))) language))
          (is (= 2 (count (filter #(= 16 (:table/roll %)) (results 'spike-drill-mishaps)))))
          (doseq [key '[background-table class-and-style-table background-skills-table
                        psychic-skill-table bonus-skill-table torching-table ship-crises
                        world-tag-index reaction-table adventure-seeds alien-lenses
                        spike-drill-mishaps world-generation-tables creature-tables
                        one-roll-tables quick-focus-table problem-tables people-tables
                        place-tables other-world-tables beast-body-table poison-table
                        system-points-of-interest hazard-table conflict-table]
                  [[die] rows] (group-by (if (= key 'quick-focus-table)
                                               (juxt :table/die :class/style)
                                               (juxt :table/die :table/name))
                                             (results key))
                  :let [[_ count-str sides] (re-matches #"(\d*)d(\d+)" die)
                        dice (or (when (seq count-str) (parse-long count-str)) 1)]]
            (is (= (set (range dice (inc (* dice (parse-long sides)))))
                   (set (map :table/roll rows))) (str key " " die)))
          (doseq [key '[system-points-of-interest hazard-table conflict-table]]
            (is (every? #(= 20 (count (:table/rolls %))) (results key)) (str key)))))
      (finally (d/close conn)))))
