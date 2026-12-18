(ns com.shc.stars-without-numbers.chapters.character-creation
  "Queries over the loaded Character Creation chapter."
  (:require [com.shc.stars-without-numbers.chapters.core :as core]))

(def title "Character Creation")

(defn chapter [conn] (core/chapter conn title))
(defn sections [conn] (core/sections conn title))
(defn pages [conn] (core/pages conn title))
(defn text [conn] (core/chapter-text conn title))

(defn backgrounds
  "The background names, in book order (Barbarian ... Worker)."
  [conn]
  (mapv :section/title
        (core/subsections conn "Character Creation/Choosing a Background")))

(defn classes
  "The character class names (Expert, Psychic, Warrior, Adventurer)."
  [conn]
  (mapv :section/title
        (core/subsections conn "Character Creation/Character Classes")))

(defn foci
  "The focus names, in book order (Alert ... Wild Psychic Talent)."
  [conn]
  (mapv :section/title
        (core/subsections conn "Character Creation/Choosing a Focus/The Focus List")))
