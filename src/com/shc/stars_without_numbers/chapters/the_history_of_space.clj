(ns com.shc.stars-without-numbers.chapters.the-history-of-space
  "Queries over the loaded The History of Space chapter."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "The History of Space")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))
