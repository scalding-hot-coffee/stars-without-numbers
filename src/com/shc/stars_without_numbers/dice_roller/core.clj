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
  "Roll count dice, each with sides number of sides"
  [count sides]
  (repeatedly count #(roll-die sides)))

(defn roll-neo-dice
  "Roll neo dice where each digit represents a separate die"
  [sides]
  (let [digits (map #(Integer/parseInt (str %)) (str sides))
        rolls (map roll-die digits)]
    (Integer/parseInt (apply str rolls))))

(defn- evaluate-ast-internal
  "Internal function to handle mutually recursive AST evaluation.
   `env` maps variable names (strings, e.g. \"L\" \"HCL\" \"Tier\") to numeric values."
  [ast env]
  (letfn [(evaluate-bracket-array [dice-list-ast]
            (let [terms (filter #(not (and (vector? %) (= :ws (first %))))
                                (rest dice-list-ast))]
              (flatten (map evaluate-dice-ast terms))))

          (fold-ops [operands+operators]
            ;; children are (operand (operator operand)*); ws is hidden so no filtering needed
            (loop [result (evaluate-dice-ast (first operands+operators))
                   remaining (rest operands+operators)]
              (if (empty? remaining)
                result
                (let [operator (first remaining)
                      operand (second remaining)]
                  (recur (case (first operator)
                           :plus  (+ result (evaluate-dice-ast operand))
                           :minus (- result (evaluate-dice-ast operand))
                           :times (* result (evaluate-dice-ast operand)))
                         (drop 2 remaining))))))

          (evaluate-dice-ast [ast]
            (case (first ast)
              :expr (fold-ops (rest ast))            ; + / - level
              :term (fold-ops (rest ast))            ; * / x level (binds tighter)
              :factor (evaluate-dice-ast (second ast))
              :paren (evaluate-dice-ast (second ast))
              :variable (let [vname (second ast)]
                          (if (contains? env vname)
                            (get env vname)
                            (throw (ex-info "Unbound dice variable"
                                            {:variable vname
                                             :available (vec (keys env))}))))
              :bracket-array (evaluate-bracket-array (second ast))
              :individual-dice (let [dice-parts (rest ast)
                                     num-dice (Integer/parseInt (second (first dice-parts)))
                                     sides (Integer/parseInt (second (second dice-parts)))]
                                 (roll-dice num-dice sides))
              :dice (let [dice-parts (rest ast)
                          num-dice (if (= (count dice-parts) 1)
                                     1
                                     (Integer/parseInt (second (first dice-parts))))
                          sides (Integer/parseInt (second (last dice-parts)))
                          dice-notation (str "d" sides)]
                      (if (and (= num-dice 1) (contains? *neo-dice-notations* dice-notation))
                        (roll-neo-dice sides)
                        (apply + (roll-dice num-dice sides))))
              :number (Integer/parseInt (second ast))))]
    (evaluate-dice-ast ast)))

(defn parse-dice-expression
  "Parse a dice expression string and return the AST"
  [expr]
  (dice-grammar (str/trim expr)))

(defn evaluate-dice-ast
  "Evaluate a parsed dice AST and return the result.
   `env` (optional) maps variable names to numbers, e.g. {\"L\" 3 \"HCL\" 5}.
   An unbound variable throws."
  ([ast] (evaluate-dice-ast ast {}))
  ([ast env] (evaluate-ast-internal ast env)))

(defn roll
  "Main function to roll dice from a dice notation string.
   Supports NdM±K, d66, {brackets}, NXdM, plus multiplication (x / *),
   parentheses, and variables resolved from `env` (e.g. \"d6+L\", \"3d6x10\",
   \"(2d6+HCL)x(2d6+HCL)\")."
  ([dice-expr] (roll dice-expr {}))
  ([dice-expr env]
   (let [parsed (parse-dice-expression dice-expr)]
     (if (insta/failure? parsed)
       (throw (ex-info "Invalid dice expression" {:expression dice-expr
                                                  :error parsed}))
       (evaluate-dice-ast parsed env)))))

(defn roll-individual
  "Roll dice and return individual results as an array. `env` as in `roll`."
  ([dice-expr] (roll-individual dice-expr {}))
  ([dice-expr env]
   (let [parsed (parse-dice-expression dice-expr)]
     (if (insta/failure? parsed)
       (throw (ex-info "Invalid dice expression" {:expression dice-expr
                                                  :error parsed}))
       (let [result (evaluate-dice-ast parsed env)]
         (if (sequential? result)
           (vec result)
           [result]))))))
