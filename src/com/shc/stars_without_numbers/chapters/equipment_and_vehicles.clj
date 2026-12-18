(ns com.shc.stars-without-numbers.chapters.equipment-and-vehicles
  "Queries over the loaded Equipment and Vehicles chapter."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Equipment and Vehicles")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))

(defn- item-row?
  "A real stat row: numeric cost and tech level, and an AC that starts with
  a digit (shields: \"13/+1 bonus\"). Prose rows under the table have text
  bleeding into the AC column and fail this."
  [[_name ac1 ac2 cost _enc tl]]
  (and (re-matches #"[\d,]+" (str cost))
       (re-matches #"\d+" (str tl))
       (or (re-matches #"\d+.*" (str ac1))
           (re-matches #"\d+.*" (str ac2)))))

(defn armor-items
  "Parsed rows of the Armor stat table (basic extraction, pdf pages 67-68):
   {:name :category :ac :cost :enc :tl} maps. Values are raw strings —
   shields keep their textual AC (\"13/+1 bonus\"), costs keep their commas
   (\"30,000\"). Categories come from the group rows (Primitive/Street/
   Combat/Powered Armor)."
  [conn]
  (let [rows (->> (core/section-pages conn "Equipment and Vehicles/Armor")
                  (mapcat :page/basic-tables)
                  (filter #(some (fn [row] (some #{"Armor Type"} row)) %))
                  first
                  ;; drop page-header and column-header rows
                  (filter (fn [[name]] (and (seq name)
                                            (not= name "Armor Type")))))]
    (:items
      (reduce (fn [{:keys [category] :as acc} [name ac1 ac2 cost enc tl :as row]]
                (cond
                  ;; a bare name is a category group row
                  (and (seq name) (not-any? seq [ac1 ac2 cost enc tl]))
                  (assoc acc :category name)

                  (item-row? row)
                  (update acc :items conj
                          {:name     name
                           :category category
                           ;; shields put their AC/bonus in the first class
                           ;; column, items in the second
                           :ac       (if (seq ac1) ac1 ac2)
                           :cost     cost
                           :enc      enc
                           :tl       tl})

                  :else acc))
              {:category nil :items []}
              rows))))
