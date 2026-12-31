(ns hive-shape.hooks.emit-code
  "Analyze only evaluated holes in a hive-shape code template."
  (:require [clj-kondo.hooks-api :as api]))

(defn- unquote-node? [node]
  (contains? #{:unquote :unquote-splicing} (:tag node)))

(defn- unquoted-exprs [node]
  (cond
    (nil? node) nil
    (unquote-node? node) (:children node)
    :else (mapcat unquoted-exprs (:children node))))

(defn code [{:keys [node]}]
  (let [body (second (:children node))]
    {:node (api/vector-node
            (vec (when body (unquoted-exprs body))))}))
