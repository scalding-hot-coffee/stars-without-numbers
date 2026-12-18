(ns com.shc.stars-without-numbers.chapters.front-matter
  "Queries over the synthetic Front Matter chapter — cover, credits and
   contents pages that precede the first real chapter."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Front Matter")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))
