(ns hive-shape.schema.zip
  "The one Zloc value-object. Every namespace that takes or returns a rewrite-clj
   zipper location references THIS — a second copy would drift the moment either
   zipper representation changes."
  (:require [rewrite-clj.zip :as z]))

(def Zloc
  "A rewrite-clj zipper location. BOTH representations qualify: the [node path]
   VECTOR of the default zipper, and the MAP of a `:track-position? true` custom
   zipper. Both are live in hive-shape — parse.forms and parse.schema build
   tracked zippers while the :require/:import parsers build untracked ones — so a
   vector-shaped test rejects half the callers.

   The head test goes through `z/node`, which is representation-agnostic.
   `(satisfies? rewrite-clj.node.protocols/Node …)` is NOT usable as a guard:
   rewrite-clj extends Node to Object, so it answers true for [1 2].

   Carries :gen/elements so the schema stays generatable — the :fn guard alone
   has no generator."
  [:and
   {:gen/elements [(z/of-string "(ns a.b\n  (:require [c.d :as e] f.g)\n  (:import (java.time LocalDate) java.util.Date))")
                   (z/of-string "[c.d :as e]")
                   (z/of-string "(defn f [x] (inc x))")
                   (z/of-string "(ns a.b (:require [c.d :as e]))" {:track-position? true})]}
   [:fn {:error/message "not a rewrite-clj zipper location"}
    (fn [loc]
      (boolean (try (some? (z/node loc)) (catch Throwable _ false))))]])

(def TrackedZloc
  "A zipper location built with `{:track-position? true}`.

   The distinction Zloc deliberately blurs, named at last. rewrite-clj's
   position functions THROW on an untracked zipper — not answer nil — so any
   function reaching for `z/position` has `tracked` as a genuine precondition,
   not a preference. Stating it as Zloc instead makes the contract a lie that
   generative checking finds within a dozen cases.

   The guard calls z/position and treats a throw as `not tracked`, because
   rewrite-clj exposes no predicate for it. :gen/elements therefore carries
   only tracked zippers, spanning the shapes the parse layer actually builds:
   a whole ns form, a defn, a nested collection, and a single token."
  [:and
   {:gen/elements [(z/of-string "(ns a.b\n  (:require [c.d :as e]))" {:track-position? true})
                   (z/of-string "(defn f [x]\n  (inc x))" {:track-position? true})
                   (z/of-string "[1 {:a 2} #{3}]" {:track-position? true})
                   (z/of-string "42" {:track-position? true})]}
   [:fn {:error/message "not a POSITION-TRACKED rewrite-clj zipper location"}
    (fn [loc]
      (boolean (try (some? (z/position loc)) (catch Throwable _ false))))]])
