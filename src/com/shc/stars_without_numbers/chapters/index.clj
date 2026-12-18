(ns com.shc.stars-without-numbers.chapters.index
  "Queries over the loaded Index chapter (one page)."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Index")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))
