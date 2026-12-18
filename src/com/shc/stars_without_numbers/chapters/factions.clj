(ns com.shc.stars-without-numbers.chapters.factions
  "Queries over the loaded Factions chapter (faction turns, actions and
   assets)."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Factions")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))
