(ns com.shc.stars-without-numbers.dice-roller.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [com.shc.stars-without-numbers.dice-roller.core :as dr]))

(defn- range-holds?
  "Roll `expr` (with optional env) `n` times; assert every result is within [lo hi]."
  ([expr lo hi] (range-holds? expr {} lo hi))
  ([expr env lo hi]
   (every? #(<= lo % hi) (repeatedly 500 #(dr/roll expr env)))))

;; ---- backward compatibility: existing notation must be unchanged ----

(deftest existing-notation-still-works
  (testing "plain and modified dice (no new features)"
    (is (range-holds? "d6" 1 6))
    (is (range-holds? "2d6" 2 12))
    (is (range-holds? "1d20+3" 4 23))
    (is (range-holds? "3d8-2" 1 22))
    (is (range-holds? "2d6+1d4-1" 2 15)))
  (testing "d66 neo-dice still yields 11..66"
    (is (every? (fn [v] (and (<= 11 v 66)
                             (<= 1 (quot v 10) 6)
                             (<= 1 (mod v 10) 6)))
                (repeatedly 500 #(dr/roll "d66")))))
  (testing "single-arg roll (bunny-borg style) unaffected"
    (is (<= 1 (dr/roll "d6") 6))))

;; ---- new: multiplication ----

(deftest multiplication
  (testing "constant multiplier with x"
    (is (range-holds? "3d6x10" 30 180))
    (is (range-holds? "2d6x5" 10 60)))
  (testing "* is accepted as an alias for x"
    (is (range-holds? "2d6*5" 10 60)))
  (testing "multiplication binds tighter than addition"
    ;; 1 + 2x3  ==  1 + 6  == 7   (NOT (1+2)x3 == 9)
    (is (= 7 (dr/roll "1+2x3"))))
  (testing "pure arithmetic sanity"
    (is (= 100 (dr/roll "10x10")))))

;; ---- new: parentheses ----

(deftest parentheses
  (testing "parens override precedence"
    (is (= 9 (dr/roll "(1+2)x3"))))
  (testing "nested / product of groups"
    (is (range-holds? "(1d6+1)x(1d6+1)" 4 49))))

;; ---- new: env-resolved variables ----

(deftest variables
  (testing "single variable in an additive expression (e.g. cleric Healing d6+L)"
    (is (range-holds? "d6+L" {"L" 3} 4 9))
    (is (range-holds? "d6+L" {"L" 5} 6 11)))
  (testing "variable used as a bare term"
    (is (= 5 (dr/roll "L" {"L" 5}))))
  (testing "4aD hidden treasure: (2d6+HCL)x(2d6+HCL)"
    (let [env {"HCL" 5}]
      ;; each factor is 2d6+5 => 7..17, product 49..289
      (is (range-holds? "(2d6+HCL)x(2d6+HCL)" env 49 289))))
  (testing "multiple distinct variables"
    (is (= 8 (dr/roll "L+Tier" {"L" 6 "Tier" 2}))))
  (testing "unbound variable throws with a helpful message"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unbound dice variable"
                          (dr/roll "d6+L" {}))))
  (testing "variable names are case-sensitive (documented behavior)"
    (is (thrown? clojure.lang.ExceptionInfo (dr/roll "d6+L" {"l" 3})))))

;; ---- disambiguation: variables must not swallow the 'd' of dice ----

(deftest tokenizer-disambiguation
  (testing "d6 parses as dice, not variable 'd' + 6"
    (is (<= 1 (dr/roll "d6") 6)))
  (testing "HCL (no 'd') parses as a variable"
    (is (= 4 (dr/roll "HCL" {"HCL" 4})))))
