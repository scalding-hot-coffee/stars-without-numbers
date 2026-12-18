(ns com.shc.stars-without-numbers.chapters.xenobestiary
  "Queries over the loaded Xenobestiary chapter (humanity, robots/VIs,
   beasts, aliens)."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Xenobestiary")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))
