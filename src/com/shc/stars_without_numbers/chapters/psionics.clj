(ns com.shc.stars-without-numbers.chapters.psionics
  "Queries over the loaded Psionics chapter."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Psionics")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))

(defn disciplines
  "The seven psionic disciplines, in book order: the chapter's direct
   sections after the two introductory ones (Psionic Skills; Psionic
   Powers and Techniques)."
  [conn]
  (->> (core/chapter-subsections conn title)
       (drop 2)
       (mapv :section/title)))
