(ns com.shc.stars-without-numbers.dice-roller.grammar
  (:require [instaparse.core :as insta]
            [clojure.java.io :as io]))

(def dice-grammar
  "Grammar for parsing dice notation like '2d6', '1d20+3', '3d8-2', 'd4', '2d6+1d4-1'"
  (insta/parser (io/resource "shared/dice-grammar.bnf")))
