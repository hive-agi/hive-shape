(ns hive-shape.delete-coordinate-trifecta-test
  "Schema, property, mutation, and metamorphic checks for duplicate-safe
   coordinate delete. The pure transform is the proof target; handler tests
   cover filesystem/event transport separately."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-shape.edit :as edit]))

(def ^:private duplicate-source
  (str "(ns carto.coordinate)\n\n"
       "(defn foo [x] (* x 1))\n\n"
       "(defn bar [] :b)\n\n"
       "(defn foo [y] (+ y 2))\n"))

(def ^:private coordinate-inputs
  [{:source duplicate-source :name "foo" :target-line 3}
   {:source duplicate-source :name "foo" :target-line 7}])

(def ^:private CoordinateDeleteInput
  [:enum
   {:source duplicate-source :name "foo" :target-line 3}
   {:source duplicate-source :name "foo" :target-line 7}])

(def ^:private CoordinateDeleteOutput
  [:map
   [:new-content :string]
   [:deleted-source :string]
   [:deleted-lines [:tuple :int :int]]
   [:type :keyword]
   [:name :string]])

(defn- coordinate-delete-law
  [{:keys [target-line]} {:keys [deleted-lines new-content]}]
  (and (= [target-line target-line] deleted-lines)
       (= 1 (count (re-seq #"\(defn foo" new-content)))
       (case target-line
         3 (and (not (str/includes? new-content "(* x 1)"))
                (str/includes? new-content "(+ y 2)"))
         7 (and (str/includes? new-content "(* x 1)")
                (not (str/includes? new-content "(+ y 2)")))
         false)))

(hst/deftrifecta-from-schema coordinate-delete-contract
  #'edit/delete-form
  {:in CoordinateDeleteInput
   :out CoordinateDeleteOutput
   :rel coordinate-delete-law
   :contract true
   :num-tests 30
   :seed 0
   :n-cases 2})

(defn- flip-coordinate [input]
  (update input :target-line {3 7 7 3}))

(defn- complementary-deletes?
  [left right]
  (and (not= (:deleted-source left) (:deleted-source right))
       (not= (:new-content left) (:new-content right))
       (= 1 (count (re-seq #"\(defn foo" (:new-content left))))
       (= 1 (count (re-seq #"\(defn foo" (:new-content right))))))

(defprop-metamorphic coordinate-delete-respects-coordinate
  edit/delete-form
  flip-coordinate
  complementary-deletes?
  (gen/elements coordinate-inputs)
  {:num-tests 30})
