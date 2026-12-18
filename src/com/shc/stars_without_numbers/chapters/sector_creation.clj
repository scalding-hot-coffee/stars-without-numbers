(ns com.shc.stars-without-numbers.chapters.sector-creation
  "Queries over the loaded Sector Creation chapter."
  (:require [clojure.string :as str]
            [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Sector Creation")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))

;; The d100 tag index is four columns of 25: index row k holds tags k,
;; k+25, k+50 and k+75. Basic extraction fuses each row into two cells,
;; each holding two number/name pairs as one string. The expected numbers
;; let us split cells unambiguously — tag names can contain digits
;; ("Area 51") — and repair the final "100", which the extraction clips
;; to "00".

(defn- tag-cell-pairs
  "Split \"<num> <name> <num2> <name2>\" into two [num name] pairs, given
  the expected `num2` (the leading number is read from the cell)."
  [cell num2]
  (let [[_ n1 rest] (re-matches #"\s*(\d+)\s+(.*)$" (str cell))
        sep         (some #(when (str/includes? rest (str " " % " ")) %)
                          (distinct [(str num2)
                                     (format "%02d" (mod num2 100))]))
        i           (when sep (str/index-of rest (str " " sep " ")))]
    (when (and n1 sep i)
      [[(parse-long n1) (str/trim (subs rest 0 i))]
       [num2 (str/trim (subs rest (+ i (count sep) 2)))]])))

(defn world-tag-index
  "The numbered world tag index from the World Tags section's first page
  (basic extraction): 100 [number tag-name] pairs in book order,
  [1 \"Abandoned Colony\"] ... [100 \"Zombies\"]."
  [conn]
  (->> (take 1 (core/section-pages conn "Sector Creation/World Tags"))
       (mapcat :page/basic-tables)
       (mapcat identity)
       (mapcat (fn [[c1 c2 :as row]]
               (when (and (= 2 (count row))
                          (re-matches #"\s*\d+\s+.*" (str c1))
                          (re-matches #"\s*\d+\s+.*" (str c2)))
                 (let [k (some-> (re-matches #"\s*(\d+)\s+.*" (str c1))
                                 second
                                 parse-long)]
                   (when (and k (<= 1 k 25))
                     (when-let [p1 (tag-cell-pairs c1 (+ k 25))]
                       (when-let [p2 (tag-cell-pairs c2 (+ k 75))]
                         (into p1 p2))))))))
       vec))
