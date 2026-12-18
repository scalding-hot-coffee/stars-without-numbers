(ns com.shc.stars-without-numbers.dice-roller.core
  (:require [instaparse.core :as insta]
            [clojure.string :as str]
            [com.shc.stars-without-numbers.dice-roller.grammar :refer [dice-grammar]]))

(def ^:dynamic *neo-dice-notations*
  "Set of dice notations that should be treated as neo dice (concatenated rolls)"
  #{"d66" "d44"})

(defn roll-die
  "Roll a single die with the given number of sides"
  [sides]
  (inc (rand-int sides)))

(defn roll-dice
  "Roll `n` dice, each with `sides` number of sides"
  [n sides]
  (repeatedly n #(roll-die sides)))

(defn roll-neo-dice
  "Roll neo dice where each digit represents a separate die, the results
   concatenated (e.g. d66 -> two d6 rolls read as 11..66)."
  [sides]
  (let [digits (map #(Integer/parseInt (str %)) (str sides))]
    (when (some zero? digits)
      (throw (ex-info "Neo dice notation contains a zero digit"
                      {:notation (str "d" sides)})))
    (Integer/parseInt (apply str (map roll-die digits)))))

(defn- evaluate-ast
  "Evaluate a parsed dice AST.

   Returns [value rolls], where `value` is the numeric result of the
   expression and `rolls` is a flat vector of every individual die roll
   made while evaluating it, in evaluation order. Multi-dice terms
   contribute their per-die results (summed into the value), so
   `roll` returns value and `roll-individual` returns rolls.

   `env` maps variable names (strings, e.g. \"L\" \"HCL\" \"Tier\") to
   numeric values."
  [ast env]
  (letfn [(combine [[v1 r1] op [v2 r2]]
            [(case (first op)
               :plus  (+ v1 v2)
               :minus (- v1 v2)
               :times (* v1 v2))
             (into r1 r2)])

          (fold-ops [operands+operators]
            ;; children are (operand (operator operand)*)
            (loop [acc (ev (first operands+operators))
                   remaining (rest operands+operators)]
              (if (empty? remaining)
                acc
                (recur (combine acc (first remaining) (ev (second remaining)))
                       (drop 2 remaining)))))

          (ev [ast]
            (case (first ast)
              :expr (fold-ops (rest ast))            ; + / - level
              :term (fold-ops (rest ast))            ; * / x level (binds tighter)
              :factor (ev (second ast))
              :paren (ev (second ast))
              :variable (let [vname (second ast)]
                          (if (contains? env vname)
                            [(get env vname) []]
                            (throw (ex-info "Unbound dice variable"
                                            {:variable vname
                                             :available (vec (keys env))}))))
              :bracket-array (let [factors (filter vector? (rest (second ast)))
                                   terms (map ev factors)
                                   terms (map ev factors)
                                   value (vec (flatten (map first terms)))
                                   rolls (into [] (mapcat second) terms)]
                              [value rolls])
              :individual-dice (let [dice-parts (rest ast)
                                     num-dice (Integer/parseInt (second (first dice-parts)))
                                     sides (Integer/parseInt (second (second dice-parts)))
                                     rolls (vec (roll-dice num-dice sides))]
                                 [(apply + rolls) rolls])
              :dice (let [dice-parts (rest ast)
                          num-dice (if (= (count dice-parts) 1)
                                     1
                                     (Integer/parseInt (second (first dice-parts))))
                          sides (Integer/parseInt (second (last dice-parts)))
                          dice-notation (str "d" sides)]
                      (if (and (= num-dice 1) (contains? *neo-dice-notations* dice-notation))
                        [(roll-neo-dice sides) []]
                        (let [rolls (vec (roll-dice num-dice sides))]
                          [(apply + rolls) rolls])))
              :number [(Integer/parseInt (second ast)) []]))]
    (ev ast)))

(defn parse-dice-expression
  "Parse a dice expression string and return the AST"
  [expr]
  (dice-grammar (str/trim expr)))

(defn- eval-or-throw
  "Parse and evaluate `dice-expr` under `env`; throws on parse failure."
  [dice-expr env]
  (let [parsed (parse-dice-expression dice-expr)]
    (if (insta/failure? parsed)
      (throw (ex-info "Invalid dice expression" {:expression dice-expr
                                                 :error parsed}))
      (evaluate-ast parsed env))))

(defn roll
  "Main function to roll dice from a dice notation string.
   Supports NdM±K, d66, {brackets}, NXdM, plus multiplication (x / *),
   parentheses, and variables resolved from `env` (e.g. \"d6+L\", \"3d6x10\",
   \"(2d6+HCL)x(2d6+HCL)\")."
  ([dice-expr] (roll dice-expr {}))
  ([dice-expr env]
   (first (eval-or-throw dice-expr env))))

(defn roll-individual
  "Roll dice and return every individual die result as a vector, in roll
   order — e.g. \"2d6\" -> [3 5], \"d6+1d4\" -> [3 2], \"2Xd6\" -> [3 5 1 4].
   `env` as in `roll`."
  ([dice-expr] (roll-individual dice-expr {}))
  ([dice-expr env]
   (let [[_ rolls] (eval-or-throw dice-expr env)]
     (vec rolls))))
