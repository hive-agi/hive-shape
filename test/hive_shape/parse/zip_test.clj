;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.zip-test
  "Three zipper primitives every parse submodule sits on.

   The one worth stating carefully is `zloc->end-position`, whose docstring
   says ESTIMATE: it counts newlines in the node's own string and adds them to
   the start line. That is exact for a node whose text is the whole span, which
   is every node rewrite-clj hands back, and it is the reason end-line is
   always >= line and never depends on what follows the node.

   Positions require {:track-position? true}; without it rewrite-clj answers
   nil and these would silently produce {:line nil}. Every fixture here opts
   in, which is itself the contract callers must honour."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-shape.parse.zip :as pzip]))

(defn- tracked [s] (z/of-string s {:track-position? true}))

;; ---------------------------------------------------------------------------
;; zloc->position
;; ---------------------------------------------------------------------------

(deftest zloc-position-is-one-based-line-and-col
  (testing "the first form starts at 1,1"
    (is (= {:line 1 :col 1} (pzip/zloc->position (tracked "(def a 1)")))))
  (testing "a nested node reports its own coordinates, not its parent's"
    (let [inner (-> (tracked "(def a 1)") z/down z/right)]
      (is (= {:line 1 :col 6} (pzip/zloc->position inner)))))
  (testing "a later line is reported as such"
    (let [second-form (-> (tracked "(a)\n(b)") z/right)]
      (is (= {:line 2 :col 1} (pzip/zloc->position second-form))))))

(defspec zloc-position-is-always-a-line-col-map 100
  (prop/for-all [n (gen/choose 0 6)]
    (let [src  (str (str/join (repeat n "\n")) "(x)")
          pos  (pzip/zloc->position (tracked src))]
      (and (= #{:line :col} (set (keys pos)))
           (= (inc n) (:line pos))
           (= 1 (:col pos))))))

;; ---------------------------------------------------------------------------
;; zloc->end-position
;; ---------------------------------------------------------------------------

(deftest zloc-end-position-counts-the-nodes-own-newlines
  (testing "a single-line form ends on the line it starts on"
    (is (= 1 (pzip/zloc->end-position (tracked "(def a 1)")))))
  (testing "a form spanning three lines ends two lines below its start"
    (is (= 3 (pzip/zloc->end-position (tracked "(defn f\n  [x]\n  x)")))))
  (testing "text AFTER the node does not extend it"
    (is (= 1 (pzip/zloc->end-position (tracked "(a)\n\n\n(b)")))
        "the trailing blank lines belong to no node here")))

(defspec end-position-is-start-plus-the-newlines-in-the-node 100
  (prop/for-all [breaks (gen/choose 0 5)]
    (let [src  (str "(f" (str/join (repeat breaks "\n ")) ")")
          zloc (tracked src)]
      (= (+ (:line (pzip/zloc->position zloc)) breaks)
         (pzip/zloc->end-position zloc)))))

(defspec end-position-never-precedes-the-start 100
  (prop/for-all [lead   (gen/choose 0 4)
                 breaks (gen/choose 0 4)]
    (let [src  (str (str/join (repeat lead "\n"))
                    "(f" (str/join (repeat breaks "\n ")) ")")
          zloc (tracked src)]
      (>= (pzip/zloc->end-position zloc)
          (:line (pzip/zloc->position zloc))))))

;; ---------------------------------------------------------------------------
;; zloc-siblings
;; ---------------------------------------------------------------------------

(deftest zloc-siblings-starts-at-itself
  (testing "the seq INCLUDES the starting location, it is not right-siblings"
    (let [first-child (-> (tracked "(a b c)") z/down)]
      (is (= ["a" "b" "c"] (map z/string (pzip/zloc-siblings first-child))))))
  (testing "from the middle it yields only what follows"
    (let [middle (-> (tracked "(a b c)") z/down z/right)]
      (is (= ["b" "c"] (map z/string (pzip/zloc-siblings middle))))))
  (testing "a lone node is a one-element seq"
    (is (= ["a"] (map z/string (pzip/zloc-siblings (-> (tracked "(a)") z/down)))))))

(defspec zloc-siblings-length-is-the-remaining-children 100
  (prop/for-all [n    (gen/choose 1 8)
                 skip (gen/choose 0 7)]
    (let [skip  (min skip (dec n))
          src   (str "(" (str/join " " (range n)) ")")
          start (nth (iterate z/right (z/down (tracked src))) skip)]
      (= (- n skip) (count (pzip/zloc-siblings start))))))

(deftest zloc-siblings-is-lazy-enough-to-take-from
  ;; It is (iterate z/right) + take-while, so realising the head must not
  ;; require walking to the end.
  (let [src (str "(" (str/join " " (range 500)) ")")]
    (is (= ["0" "1" "2"]
           (map z/string (take 3 (pzip/zloc-siblings (z/down (tracked src)))))))))
