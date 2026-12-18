(ns com.shc.stars-without-numbers.chapters.adventure-creation
  "Queries over the loaded Adventure Creation chapter."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Adventure Creation")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))
