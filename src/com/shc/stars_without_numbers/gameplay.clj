(ns com.shc.stars-without-numbers.gameplay
  "Discover queries over published resources separately from PDF extraction."
  (:require [com.shc.stars-without-numbers.gameplay.character-creation]
            [com.shc.stars-without-numbers.gameplay.characters]))

(defn query-vars [criteria]
  (->> '(com.shc.stars-without-numbers.gameplay.character-creation
          com.shc.stars-without-numbers.gameplay.characters)
       (mapcat (comp vals ns-publics))
       (filter (fn [v]
                 (let [m (meta v)]
                   (and (:query/book m) (= criteria (select-keys m (keys criteria)))))))
       (sort-by (juxt (comp :query/step meta) (comp :line meta)))))

(defn query-symbols [criteria]
  (mapv #(with-meta (symbol %) (meta %)) (query-vars criteria)))

(comment
  (query-vars {:query/chapter :character-creation})

  (query-symbols {:query/step 4})

  (query-symbols {:query/source :campaign}))
