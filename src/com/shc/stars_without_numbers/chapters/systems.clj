(ns com.shc.stars-without-numbers.chapters.systems
  "Queries over the loaded Systems chapter (checks, combat, hazards,
   advancement, quick reference)."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Systems")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))
