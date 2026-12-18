(ns com.shc.stars-without-numbers.chapters.into-the-waiting-night
  "Queries over the Into the Waiting Night chapter (intro fiction)."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Into the Waiting Night")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))
