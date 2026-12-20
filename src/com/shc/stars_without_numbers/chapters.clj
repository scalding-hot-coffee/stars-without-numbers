(ns com.shc.stars-without-numbers.chapters
  "Query layer over the loaded COS tree (see db.clj for the wiring).

   All fns take a db value first and return entities or plain data.
   The COS tree uses the actual PDF dictionary keys (:Type, :MediaBox,
   :Kids, :Contents, etc.) as attribute names, plus two structural keys
   invented by the edn-schema library: :schema/index (position in an
   ordered collection) and :schema/value (leaf scalar in a decomposed
   vector). Object identity is :cos.object/number.

   Pages are 0-based PDF page indices."
  (:require [clojure.string :as str]
            [datalevin.core :as d]))

;;; Chapter / page tree ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn titles
  "All page nodes in the tree, ordered by their position in the
   catalog's page collection. Returns a vector of page entities."
  [db]
  (->> (d/q '[:find ?e ?idx
              :where [?e :Type :Page] [?e :schema/index ?idx]]
            db)
       (sort-by second)
       (mapv first)
       (mapv #(d/entity db %))))

(defn page-count
  "Total number of page nodes."
  [db]
  (count (d/q '[:find ?e .
                :where [?e :Type :Page]] db)))

(defn page
  "The page entity by 0-based PDF page index."
  [db n]
  (d/entity db [:cos.object/number n]))

(defn page-tree
  "The Pages root node."
  [db]
  (d/entity db [:cos.object/number 2]))

(defn kids
  "The ordered children of the Pages root."
  [db]
  (->> (d/q '[:find ?e ?idx
              :where [?root :Type :Pages] [?root :Kids ?e] [?e :schema/index ?idx]]
            db)
       (sort-by second)
       (mapv first)
       (mapv #(d/entity db %))))

(defn object
  "Any COS object by number."
  [db n]
  (d/entity db [:cos.object/number n]))

(defn objects-with-key
  "All entities that have a specific key with a specific value.
   e.g. (objects-with-key db :Type :Font)"
  [db key value]
  (->> (d/q '[:find [?e ...]
              :in $ ?k ?v
              :where [?e ?k ?v]]
            db key value)
       (mapv #(d/entity db %))))

;;; COS navigation ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn cos-object-data
  "The full data map of a COS object entity, resolving refs recursively."
  [db e]
  (into {}
        (map (fn [[k v]]
               [k (if (d/entity? v) (cos-object-data db v) v)])
             e)))

(defn page-media-box
  "The MediaBox vector of a page, from its decomposed child entities."
  [db page-e]
  (->> (d/q '[:find ?v ?idx
              :in $ ?e
              :where [?e :MediaBox ?child]
                     [?child :schema/index ?idx]
                     [?child :schema/value ?v]]
            db (:db/id page-e))
       (sort-by second)
       (mapv first)))

(defn page-content
  "The content stream entity of a page (the Contents ref)."
  [db page-e]
  (d/entity db (:Contents page-e)))

;;; Label normalization (preserved from prior art) ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn normalize-label
  "Lowercase kebab-case for PDF labels. Runs of punctuation/whitespace
   become separators; leading/trailing separators are removed."
  [s]
  (-> s
      str/lower-case
      (str/replace #"[^\p{L}\p{N}]+" "-")
      (str/replace #"^-|-$" "")))

(comment
  ;; Scratchpad — evaluate forms against the loaded db.
  (def conn (db/ensure-loaded!))
  (def db (d/db conn))

  (page-count db)
  (count (titles db))
  (normalize-label "Attribute Score")
  ;; => "attribute-score"

  (first (kids db))
  (page-media-box db (first (kids db)))
  (objects-with-key db :Type :Font)
  (object db 3)
  (db/close conn))
