(ns com.shc.stars-without-numbers.chapters.core
  "Shared query helpers behind the per-chapter namespaces.

   All fns take an open datalevin conn (com.shc.stars-without-numbers.db/open-conn)
   and return plain data. Pages are 0-based PDF page indices, exactly as
   loaded. Sections are identified by their slash-joined :section/key path,
   e.g. \"Equipment and Vehicles/Armor\".

   These read the raw loaded tree only — no interpretation of content."
  (:require [clojure.string :as str]
            [datalevin.core :as d]))

(defn chapter
  "The chapter entity by exact title: {:chapter/title :chapter/order
   :chapter/synthetic :chapter/start-page :chapter/end-page}. Nil if the
   chapter is not loaded."
  [conn title]
  (let [db (d/db conn)]
    (when-let [e (first (d/q '[:find [?e ...]
                              :in $ ?t
                              :where [?e :chapter/title ?t]]
                             db title))]
      (d/pull db '[*] e))))

(defn sections
  "All section entities of the chapter, in document order (by start page,
   then key). Each carries :section/key, :section/title, :section/depth,
   :section/order, :section/start-page, :section/end-page, :section/parent
   and :section/chapter."
  [conn title]
  (let [db (d/db conn)]
    (->> (d/q '[:find ?e ?k ?sp
                :in $ ?t
                :where [?e :section/chapter ?c]
                       [?c :chapter/title ?t]
                       [?e :section/key ?k]
                       [?e :section/start-page ?sp]]
              db title)
         (sort-by (fn [[_ k sp]] [sp k]))
         (mapv first)
         (mapv #(d/pull db '[*] %)))))

(defn subsections
  "Direct children of the section at `key`, in outline order."
  [conn key]
  (let [db (d/db conn)]
    (->> (d/q '[:find ?e ?o
                :in $ ?k
                :where [?p :section/key ?k]
                       [?e :section/parent ?p]
                       [?e :section/order ?o]]
              db key)
         (sort-by second)
         (mapv first)
         (mapv #(d/pull db '[*] %)))))

(defn chapter-subsections
  "The chapter's direct sections (depth 0), in outline order — the chapter
   itself is not a section, so its top-level children have no parent."
  [conn title]
  (->> (sections conn title)
       (filterv #(zero? (:section/depth %)))))

(defn section
  "The section entity at `key`, or nil."
  [conn key]
  (let [db (d/db conn)]
    (when-let [e (first (d/q '[:find [?e ...]
                              :in $ ?k
                              :where [?e :section/key ?k]]
                            db key))]
      (d/pull db '[*] e))))

(defn page
  "One raw page entity by 0-based PDF index: {:page/number :page/text
   :page/basic-tables :page/spreadsheet-tables :page/chapter}."
  [conn n]
  (let [db (d/db conn)]
    (when-let [e (first (d/q '[:find [?e ...]
                              :in $ ?n
                              :where [?e :page/number ?n]]
                            db n))]
      (d/pull db '[*] e))))

(defn pages
  "All page entities owned by the chapter, in page order."
  [conn title]
  (let [db (d/db conn)]
    (->> (d/q '[:find [?e ...]
                :in $ ?t
                :where [?e :page/chapter ?c] [?c :chapter/title ?t]]
              db title)
         (sort)
         (mapv #(d/pull db '[*] %)))))

(defn page-numbers
  "Just the 0-based page indices owned by the chapter, in order."
  [conn title]
  (d/q '[:find [?n ...]
         :in $ ?t
         :where [?e :page/chapter ?c] [?c :chapter/title ?t] [?e :page/number ?n]]
       (d/db conn) title))

(defn section-pages
  "Pages inside the section's [start end) range. NB: the last page of a
   section can be shared with the next one (sections start mid-page)."
  [conn key]
  (when-let [{:keys [section/start-page section/end-page]} (section conn key)]
    (->> (range start-page end-page)
         (mapv #(page conn %))
         (remove nil?)
         vec)))

(defn chapter-text
  "Raw stripper text of every page in the chapter, joined in page order."
  [conn title]
  (str/join "\n\n" (map :page/text (pages conn title))))

(defn page-text
  "Raw stripper text of one page (0-based index)."
  [conn n]
  (:page/text (page conn n)))

(defn basic-tables
  "Raw tabula basic-extraction tables of one page: [[[cell]]]."
  [conn n]
  (:page/basic-tables (page conn n)))

(defn spreadsheet-tables
  "Raw tabula spreadsheet-extraction tables of one page: [[[cell]]]."
  [conn n]
  (:page/spreadsheet-tables (page conn n)))
