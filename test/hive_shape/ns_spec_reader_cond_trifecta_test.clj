(ns hive-shape.ns-spec-reader-cond-trifecta-test
  "Schema, property and mutation checks for `ns-form-specs` over ns forms whose
   requires sit inside reader conditionals. The basilisp case is the friction:
   `[clojure.string :as str]` moved under `:default` was reported as dropped."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-shape.validate :as validate]))

(def ^:private expected-requires
  {"(ns a (:require [clojure.string :as str]))"
   #{'clojure.string}

   "(ns a (:require #?(:lpy [basilisp.string :as str] :default [clojure.string :as str])))"
   #{'basilisp.string 'clojure.string}

   "(ns a (:require #?(:clj [clojure.java.io :as io] :cljr [clojure.clr.io :as io] :cljs [goog.string :as gs])))"
   #{'clojure.java.io 'clojure.clr.io 'goog.string}

   "(ns a (:require #?@(:clj [[x.y :as y] [x.z :as z]] :cljs [[w.v :as v]])))"
   #{'x.y 'x.z 'w.v}

   "(ns a (:require [p.q :as q] #?(:cljrs [r.s :as s])))"
   #{'p.q 'r.s}

   "(ns a (:require #?(:clj (prefix [one :as o] [two :as t]))))"
   #{'prefix.one 'prefix.two}})

(def ^:private NsSrc (into [:enum] (keys expected-requires)))

(def ^:private Specs
  [:map
   [:require [:set :symbol]]
   [:alias [:set :symbol]]
   [:refer [:set :symbol]]
   [:import [:set :symbol]]])

(defn- requires-law
  "Every branch of every reader conditional contributes its requires."
  [src out]
  (= (get expected-requires src) (:require out)))

(hst/deftrifecta-from-schema ns-form-specs-reads-every-branch
  #'validate/ns-form-specs
  {:in NsSrc
   :out Specs
   :rel requires-law
   :contract true
   :num-tests 40
   :seed 0
   :n-cases 6})

(def ^:private libspecs
  ["[clojure.string :as str]" "[clojure.set :as set :refer [union]]"
   "[a.b :as b]" "[c.d]" "[e.f :refer [g h]]"])

(defn- render
  "An ns source requiring `libs`; `:wrap` places them inside a splicing reader
   conditional, on one platform or on two."
  [{:keys [libs wrap]}]
  (let [body (str/join " " libs)]
    (str "(ns probe (:require "
         (case wrap
           nil       body
           :one      (str "#?@(:clj [" body "])")
           :two      (str "#?@(:lpy [" body "] :default [" body "])"))
         "))")))

(def ^:private specs-of (comp validate/ns-form-specs render))

(def ^:private gen-case
  (gen/fmap (fn [libs] {:libs (vec (distinct libs))})
            (gen/not-empty (gen/vector (gen/elements libspecs) 1 4))))

(defprop-metamorphic moving-requires-under-a-reader-conditional-keeps-them
  specs-of
  #(assoc % :wrap :one)
  =
  gen-case
  {:num-tests 60})

(defprop-metamorphic duplicating-requires-across-branches-keeps-them
  specs-of
  #(assoc % :wrap :two)
  =
  gen-case
  {:num-tests 60})

(deftest the-basilisp-move-is-not-a-loss
  (testing "the friction's exact rewrite: the require now sits under :default"
    (is (nil? (validate/ns-spec-loss
               "(ns probe.rc (:require [clojure.string :as str] #?(:clj [clojure.java.io :as io])))"
               "(ns probe.rc (:require #?(:lpy [basilisp.string :as str] :default [clojure.string :as str]) #?(:clj [clojure.java.io :as io])))")))))

(deftest a-require-dropped-from-every-branch-is-still-a-loss
  (is (= {:require '[clojure.java.io] :alias '[io]}
         (validate/ns-spec-loss
          "(ns probe.rc (:require [clojure.string :as str] #?(:clj [clojure.java.io :as io])))"
          "(ns probe.rc (:require [clojure.string :as str]))"))))
