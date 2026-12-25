(ns com.shc.stars-without-numbers.factions-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.chapters.factions :as factions]
            [com.shc.stars-without-numbers.db :as db]
            [datalevin.core :as d]))

(deftest faction-owners-and-exceptions
  (let [conn (db/connect (or (System/getenv "SWN_RULEBOOK_DIR") "data/rulebook"))]
    (try
      (let [snapshot (d/db conn)
            assets (:collection/items (factions/asset-combat snapshot))
            profiles (into {} (map (juxt :db/ident identity)) assets)
            goals (:collection/items (factions/faction-goals snapshot))
            tags (:collection/items (factions/faction-tags snapshot))
            sections (:sections/items (factions/factions-rules snapshot))]
        (testing "Each printed category joins the right prose even across column and page breaks"
          (is (= 73 (count assets) (count profiles)))
          (is (every? #(not (str/blank? (:asset/description %))) assets))
          (is (not (str/includes? (:asset/description (profiles :asset/cunning-false-front)) "Informers:")))
          (is (str/includes? (:asset/description (profiles :asset/wealth-scavenger-fleet)) "2 FacCreds a turn"))
          (is (= #{:swn.rule/bases-of-influence}
                 (set (map :asset/base-rule (filter #(= "Base of Influence" (:asset/name %)) assets)))))
          (is (= [true false] ((juxt :asset/permission-required? :asset/move-permission-required?)
                              (profiles :asset/force-capital-fleet)))))
        (testing "Goals, combat and tests have different requirements"
          (is (= 11 (count goals)))
          (is (= 3 (count (filter :goal/rival-only? goals))))
          (is (not-any? #{"" "-"} (keep :asset/note assets)))
          (let [table (factions/faction-assets snapshot)
                rows (:table/rows table)]
            (is (= 75 (count rows)))
            (is (= (set (keys profiles)) (set (map :row/asset rows))))
            (is (= (set (map :category/key (:asset/categories table)))
                   (set (map :row/category (filter #(= :asset/base-of-influence (:row/asset %)) rows))))))
          (is (= #{["Exchange Consulate" 4 :faction-action/attack]}
                 (d/q '[:find ?name ?turns ?forbidden
                        :in [?tag ...] [?goal ...]
                        :where
                        [(get ?tag :faction-tag/goal) ?id]
                        [(get ?goal :db/ident) ?id]
                        [(get ?tag :faction-tag/name) ?name]
                        [(get ?goal :goal/turns) ?turns]
                        [(get ?goal :goal/forbidden-action) ?forbidden]]
                      tags goals)))
          (is (false? (:asset-test/actor-wins-tie? (factions/using-assets-rules snapshot))))
          (is (= 3 (some :seize/occupation-turns (:collection/items (factions/faction-actions snapshot))))))
        (testing "Tables and holdings have a single owner"
          (is (= (count sections) (count (set (map (juxt :section/page :section/index) sections)))))
          (is (= #{217 219 221 223} (set (map :section/page (filter :section/table sections)))))
          (is (not-any? :faction/assets (:collection/items (factions/example-factions snapshot))))
          (is (= 30 (count (:collection/items (factions/example-faction-assets snapshot)))))))
      (finally (d/close conn)))))
