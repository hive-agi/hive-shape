(ns hive-shape.reader-cond
  "Pure: read one form with its reader conditionals kept, then flatten every
   conditional to the union of all its branches, spliced in place."
  (:require [hive-dsl.result :as r]
            [malli.core :as m]))

(defn read-preserving
  "Pure: the first form of `src`, read with `:read-cond :preserve` and
   `*read-eval*` off, or nil when the Clojure reader refuses it."
  [src]
  (r/rescue nil
    (binding [*read-eval* false]
      (read-string {:read-cond :preserve} src))))

(m/=> read-preserving [:=> [:cat :string] :any])

(defn- branches
  "The values of every branch of reader conditional `rc`; a splicing
   conditional contributes the elements of each branch value."
  [rc]
  (let [vs (take-nth 2 (rest (:form rc)))]
    (if (:splicing? rc) (apply concat vs) vs)))

(defn all-branches
  "Pure: `form` with every reader conditional replaced by ALL its branches,
   at any depth. Lists and vectors keep their type; other values pass through."
  [form]
  (letfn [(elems [x] (if (reader-conditional? x)
                       (mapcat elems (branches x))
                       [(expand x)]))
          (expand [x] (cond
                        (seq? x)    (apply list (mapcat elems x))
                        (vector? x) (into [] (mapcat elems) x)
                        :else       x))]
    (expand form)))

(m/=> all-branches [:=> [:cat :any] :any])
