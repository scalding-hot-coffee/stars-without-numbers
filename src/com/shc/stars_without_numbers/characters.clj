(ns com.shc.stars-without-numbers.characters
  "Character snapshots in a campaign. Gameplay maps stay keyed by book idents."
  (:require [com.shc.edn-schema.core :as schema]
            [com.shc.stars-without-numbers.db :as db]
            [com.shc.stars-without-numbers.gameplay.character-creation :as creation]
            [datalevin.core :as d]))

(def ^:private measurements
  {:character/attributes [:score/attribute :attributes/attribute-score]
   :character/skills [:selection/skill :skill/level]
   :character/foci [:selection/focus :focus/level]})

(def ^:private targets
  {:character/class [:class/name]
   :character/partial-classes [:class/name]
   :character/background [:background/name]
   :character/weapons [:weapon/name]
   :character/armor [:armor/ac :armor/base-ac]
   :character/shield [:shield/rule]
   :score/attribute [:attributes/attribute]
   :selection/skill [:skill/name]
   :selection/focus [:focus/name]
   :item/definition [:equipment/name :weapon/name :armor/name :artifact/name]})

(def ^:private fields
  {:character/id uuid? :character/name string? :character/goal string?
   :character/class keyword? :character/background keyword? :character/level pos-int?
   :character/armor keyword? :character/shield keyword?
   :character/partial-classes set? :character/weapons set?
   :character/skills map? :character/foci map? :character/attributes map?
   :character/inventory vector?})

(defn- records [character]
  (when-not (uuid? (:character/id character))
    (throw (ex-info "A character needs a UUID" {})))
  (doseq [[field value] character]
    (when-not ((get fields field (constantly false)) value)
      (throw (ex-info "Unsupported character field or value" {:field field :value value}))))
  (doseq [item (:character/inventory character)]
    (when-not (and (map? item) (= #{:item/count :item/definition} (set (keys item)))
                   (pos-int? (:item/count item)) (keyword? (:item/definition item)))
      (throw (ex-info "Expected an inventory definition and positive count" {:item item}))))
  (reduce-kv
   (fn [result field [link amount]]
     (if-let [scores (field character)]
       (assoc result field
              (mapv (fn [[id value]]
                      (when-not (and (keyword? id) (int? value)
                                     (if (= field :character/skills) (not (neg? value)) (pos? value)))
                        (throw (ex-info "Invalid character measurement" {:field field :id id :value value})))
                      {link id amount value})
                    (sort-by key scores)))
       result))
   character measurements))

(defn prepare
  "Resolve only the referenced book entities. Never emit transactions for them."
  [db character]
  (let [tree (records character)
        partials (:character/partial-classes character)
        {:ability/keys [picks partial-classes]} (when (seq partials)
                                                (creation/partial-class-options db character))]
    (when (and (seq partials)
               (not (and picks (<= (count partials) picks) (every? partial-classes partials))))
      (throw (ex-info "Invalid partial class selection" {:character/partial-classes partials})))
    (doseq [record (cons tree (mapcat tree (conj (keys measurements) :character/inventory)))
            [field value] record
            :let [attrs (targets field)]
            :when attrs
            id (if (set? value) value [value])
            :let [target (when (keyword? id) (d/entity db [:db/ident id]))]]
      (when-not (and target (some #(get target %) attrs))
        (throw (ex-info "Unknown or incompatible definition" {:field field :id id}))))
    (when-let [class (:character/class tree)]
      (when-not (some #(= class (:db/ident %)) (:collection/items (creation/available-classes db {})))
        (throw (ex-info "Expected a full character class" {:character/class class}))))
    (schema/prepare-content tree {:identity-key :db/ident
                                  :reference-attributes (set (keys targets))})))

;; Only the root and its directly contained rows belong to the character.
;; Never walk through book references when replacing a snapshot.
(defn- owned-facts [db root]
  (let [facts (filter #(or (fields (:a %)) (= "schema" (namespace (:a %))))
                      (d/datoms db :eav root))]
    (into (vec facts)
          (comp (filter #(or (contains? measurements (:a %)) (= :character/inventory (:a %))))
                (mapcat #(d/datoms db :eav (:v %))))
          facts)))

(defn load-character
  "Reconstruct a gameplay map, including empty collections and inventory order."
  [conn id]
  (let [db (d/db conn)]
    (when-let [root (:db/id (d/entity db [:character/id id]))]
      (let [facts (owned-facts db root)
            links (for [fact facts :when (targets (:a fact))]
                    (first (d/datoms db :eav (:v fact) :db/ident)))
            tree (schema/read-tree (d/schema conn) (concat facts (distinct links)) root)]
        (reduce-kv (fn [character field [link amount]]
                     (if-let [rows (field tree)]
                       (assoc character field (into {} (map (juxt link amount)) rows))
                       character))
                   tree measurements)))))

(defn save-character!
  "Atomically replace the complete snapshot. Omitted fields are removed.
   The UUID and root entity remain stable. Child rows have no external owners."
  [conn character]
  (let [id (:character/id character)]
    (when-not (get (d/schema conn) :character/id)
      (throw (ex-info "Use a campaign connection" {})))
    (d/with-transaction [writer conn]
      (let [db (d/db writer)
            {:keys [schema tx-data]} (prepare db character)
            installed (d/schema writer)
            additions (apply dissoc schema (keys installed))
            root (:db/id (d/entity db [:character/id id]))
            old (when root (owned-facts db root))]
        (doseq [[field spec] schema
                :let [existing (installed field)]
                :when (and existing (not= spec (select-keys existing (keys spec))))]
          (throw (ex-info "Incompatible character schema" {:field field :expected spec :actual existing})))
        (when (seq additions) (d/update-schema writer additions))
        (when-not (and root (= character (load-character writer id)))
          (d/transact! writer
            (into (vec (for [{:keys [e a v]} old :when (not= a :character/id)]
                         [:db/retract e a v]))
                  (for [[op e a v] tx-data]
                    [op (if (and root (= -1 e)) root e) a v]))))))
    id))

(comment
  ;; The first open copies data/resources. Subsequent opens use this campaign alone.
  (do
    (def conn (db/connect-campaign "campaigns/example"))
    (def hero {:character/id (random-uuid)
               :character/name "Rin" :character/goal "Find the lost courier"
               :character/level 1 :character/background :background/pilot
               :character/class :class/adventurer
               :character/partial-classes #{:class/partial-expert :class/partial-psychic}
               :character/attributes {:attribute/dexterity 14 :attribute/strength 10}
               :character/skills {:skill/pilot 0 :skill/telepathy 0}
               :character/foci {:focus/gunslinger 1}
               :character/inventory [{:item/definition :weapon/laser-rifle :item/count 1}]
               :character/weapons #{:weapon/laser-rifle}}))

  (prepare (d/db conn) hero)

  (save-character! conn hero)

  (load-character conn (:character/id hero))

  (save-character! conn (assoc-in hero [:character/skills :skill/pilot] 1))

  (d/close conn))
