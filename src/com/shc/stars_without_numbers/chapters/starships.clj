(ns com.shc.stars-without-numbers.chapters.starships
  "Queries over the loaded Starships chapter."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Starships")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))

;; The basic extraction fuses the hull table's columns into two cells per
;; row: "Name Cost Speed Armor HP" and "Crew AC Power Mass Hardpoints Class".
(def ^:private hull-left
  #"^(.+?)\s+([\d.,]+[km]?)\s+(\S+)\s+(\d+)\s+(\d+)$")

(def ^:private hull-right
  #"^\s*(\S+)\s+(\d+)\s+(\d+)\s+(\d+)\s+(\d+)(?:\s+(.+))?$")

(defn hulls
  "Parsed hull stat rows from the Starship Hulls section (basic extraction,
   pdf pages 97-98): {:name :cost :speed :armor :hp :crew :ac :power :mass
   :hardpoints :class} maps. Values are raw strings (cost \"200k\", crew
   \"1/1\", speed \"N/A\" for stations); :class is nil for stations."
  [conn]
  (->> (core/section-pages conn "Starships/Building a Starship/Starship Hulls")
       (mapcat :page/basic-tables)
       (mapcat identity)
       (keep (fn [[a b :as row]]
               (when (and (= 2 (count row)) (seq a) (seq b))
                 (when-let [[_ name cost speed armor hp] (re-matches hull-left a)]
                   (when-let [[_ crew ac power mass hard class]
                              (re-matches hull-right b)]
                     {:name name :cost cost :speed speed :armor armor :hp hp
                      :crew crew :ac ac :power power :mass mass
                      :hardpoints hard :class class})))))
       vec))
