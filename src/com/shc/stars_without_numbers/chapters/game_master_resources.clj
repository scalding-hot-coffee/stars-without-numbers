(ns com.shc.stars-without-numbers.chapters.game-master-resources
  "Queries over the loaded Game Master Resources chapter (complications,
   trade, house rules, name generators, one-roll tables)."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Game Master Resources")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))
