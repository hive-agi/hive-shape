(ns hive-shape.parse.fixtures.dependency-semantics
  (:require [hive-shape.parse.semantics :as semantics]))

(def route-semantics
  (semantics/provider
   {'routes.dsl/defroute
    (semantics/positional
     {:type :defroute
      :name-index 1
      :name-style :keyword})
    'jobs.dsl/defjob
    (semantics/positional
     {:type :defjob
      :name-index 1
      :name-style :keyword
      :address-style :qualified})}))