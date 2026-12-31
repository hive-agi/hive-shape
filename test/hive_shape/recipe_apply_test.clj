;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.recipe-apply-test
  "CARTO 1b8cc6bd: apply-requires! must merge a spec's :refer symbols even when
   the namespace is already required (ensure-require matches by :ns only). Plus a
   trifecta (golden + property + mutation) over the deterministic add-refer subject."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-shape.recipe.apply :as rapply]
            [hive-shape.fs.ops :as file-ops]))

(defn- tmp-clj!
  "Write `src` to a fresh temp .clj file; return its absolute path."
  [src]
  (let [f (java.io.File/createTempFile "recipe-apply" ".clj")]
    (.deleteOnExit f)
    (spit f src)
    (.getAbsolutePath f)))

(defn add-refer-content
  "Deterministic trifecta subject: write `src`, merge `ok` into the
   hive-dsl.result :require via :add-refer, return the resulting file content."
  [src]
  (let [f (java.io.File/createTempFile "add-refer" ".clj")]
    (.deleteOnExit f)
    (spit f src)
    (file-ops/ns-edit-file {:file (.getAbsolutePath f) :op :add-refer
                            :ns "hive-dsl.result" :refer ["ok"]})
    (slurp f)))

(def ^:private gen-ns-src
  (gen/fmap (fn [n] (str "(ns demo.s" n "\n  (:require [hive-dsl.result :as r]))\n"))
            gen/nat))

;; --- the fix: apply-requires! merges :refer into an already-present :require ---

(deftest apply-requires-merges-refer-into-existing-require
  (testing "ns already requires the lib WITHOUT the needed refer -> refer is merged"
    (let [tmp      (tmp-clj! "(ns demo.r\n  (:require [hive-dsl.result :as r]))\n")
          approved [{:file tmp :suggestion {:kind :result}}]
          rbk      {:result {:ns "hive-dsl.result" :as "r" :refer ["ok"]}}
          out      (rapply/apply-requires! nil approved rbk)
          content  (slurp tmp)]
      (is (= 1 (count out)))
      (is (nil? (:error (first out))))
      (is (str/includes? content "ok"))
      (is (re-find #":refer\s*\[[^\]]*\bok\b" content)
          "ok must land inside the hive-dsl.result libspec's :refer vec"))))

(deftest apply-requires-add-refer-is-idempotent
  (testing "running apply-requires! twice does not duplicate the refer"
    (let [tmp      (tmp-clj! "(ns demo.i\n  (:require [hive-dsl.result :as r]))\n")
          approved [{:file tmp :suggestion {:kind :result}}]
          rbk      {:result {:ns "hive-dsl.result" :as "r" :refer ["ok"]}}]
      (rapply/apply-requires! nil approved rbk)
      (rapply/apply-requires! nil approved rbk)
      (is (= 1 (count (re-seq #"\bok\b" (slurp tmp))))))))

;; --- trifecta: golden snapshot + property + mutation over the add-refer subject ---

(deftrifecta add-refer-ok
  hive-shape.recipe-apply-test/add-refer-content
  {:golden-path "test/golden/structural/recipe-apply-add-refer.edn"
   :cases       {:no-refer    "(ns demo.a\n  (:require [hive-dsl.result :as r]))\n"
                 :other-refer "(ns demo.b\n  (:require [hive-dsl.result :as r :refer [err]]))\n"
                 :already-ok  "(ns demo.c\n  (:require [hive-dsl.result :as r :refer [ok]]))\n"}
   :gen         gen-ns-src
   :pred        (fn [content] (str/includes? content "ok"))
   :num-tests   40
   :mutations   [["drops-ok" (fn [_] "(ns m\n  (:require [hive-dsl.result :as r]))\n")]
                 ["empties"  (fn [_] "")]]})
