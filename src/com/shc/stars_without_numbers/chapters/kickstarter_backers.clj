(ns com.shc.stars-without-numbers.chapters.kickstarter-backers
  "Queries over the loaded Kickstarter Backers chapter."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Kickstarter Backers")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))
