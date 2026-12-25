(ns com.shc.stars-without-numbers.gameplay.characters
  "Read a saved character and the book in the same query. Only :character/id is required."
  (:require [datalevin.core :as d]))

(defn learned-skills
  "Levels belong to this character. Names and descriptions belong to the book."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/step 9 :query/pages [7 8] :query/kind :gameplay :query/source :campaign}
  [db character]
  (when-let [id (:character/id character)]
    (when-let [rows
               (d/q '[:find ?skills .
                      :in $ ?id
                      :where
                      [?pc :character/id ?id]
                      [(q [:find [?row ...] :in $ ?owner
                           :where
                           [?owner :character/skills ?training]
                           [?training :skill/level ?level]
                           [?training :selection/skill ?skill]
                           [?skill :db/ident ?ident]
                           [?skill :skill/name ?name]
                           [?skill :skill/description ?description]
                           [(hash-map :db/ident ?ident :skill/name ?name :skill/level ?level
                                      :skill/description ?description) ?row]]
                          $ ?pc) ?skills]]
                    db id)]
      {:collection/items (set rows)})))

(defn class-abilities
  "Include only partial classes actually chosen from the full class's options."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/step 6 :query/pages [17 18] :query/kind :gameplay :query/source :campaign}
  [db character]
  (when-let [id (:character/id character)]
    (when-let [abilities
               (d/q '[:find (distinct ?entry) .
                      :in $ ?id
                      :where
                      [?pc :character/id ?id]
                      [?pc :character/class ?full]
                      (or-join [?pc ?full ?member]
                        [?pc :character/class ?member]
                        (and [?pc :character/partial-classes ?member]
                             [?full :class/abilities ?choice]
                             [?choice :ability/partial-classes ?member]))
                      [?member :db/ident ?class]
                      [?member :class/abilities ?grant]
                      [?grant :db/ident ?ability]
                      [?grant :ability/type ?type]
                      [(hash-map :db/ident ?ability :ability/class ?class :ability/type ?type) ?entry]]
                    db id)]
      {:collection/items abilities})))

(defn inventory
  "Follow each possession to its catalog entry. Keep separate stacks in input order."
  {:query/book :stars-without-number :query/chapter :character-creation
   :query/step 13 :query/pages [24 25] :query/kind :gameplay :query/source :campaign}
  [db character]
  (when-let [id (:character/id character)]
    (when-let [rows
               (d/q '[:find ?items .
                      :in $ ?id
                      :where
                      [?pc :character/id ?id]
                      [(q [:find ?i ?row :in $ ?owner
                           :where
                           [?owner :character/inventory ?slot]
                           [?slot :schema/index ?i]
                           [?slot :item/count ?count]
                           [?slot :item/definition ?definition]
                           [?definition :db/ident ?ident]
                           (or [?definition :equipment/name ?name]
                               [?definition :armor/name ?name]
                               [?definition :weapon/name ?name]
                               [?definition :artifact/name ?name])
                           [(hash-map :item/definition ?ident :item/count ?count :item/label ?name) ?row]]
                          $ ?pc) ?items]]
                    db id)]
      {:collection/items (mapv second (sort-by first rows))})))

(comment
  (do
    (def conn ((requiring-resolve 'com.shc.stars-without-numbers.db/connect-campaign) "campaigns/example"))
    (def db (d/db conn))
    (def hero {:character/id (d/q '[:find ?id . :where [_ :character/id ?id]] db)}))

  (learned-skills db hero)

  (class-abilities db hero)

  (inventory db hero)

  (d/close conn))
