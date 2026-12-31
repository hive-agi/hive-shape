;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.render-law-test
  "House-stack coverage for the data->source renderer. Checkable law:
   (read-string (render-form form)) = form over ICodeAtom-free form-data
   (regex literals + ##NaN excluded — Java-equality artifacts). Facets:
     (1) hive-test `deftrifecta`            — example golden + generative
         property (the law via :pred) + mutation.
     (2) hive-schemas `deftrifecta-from-schema` — schema-DERIVED conformance +
         relation (the law via :rel) off the `Form` value-object.
     (3) a pinned-seed (424242) deftest     — deterministic golden-lock over 600.
   The stateful/temporal plane (the emitted-macros fold invariant) lives under
   test-recife (recife, DEV :recife alias only) — see render-fold-recife-test."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-schemas.test :as hst]
            [hive-shape.emit.render :as render]
            [hive-shape.schema.render :as rs]
            [hive-shape.emit.code :as code]
            [hive-shape.kernel.emit :as kernel]))

;; ---------------------------------------------------------------------------
;; generators
;; ---------------------------------------------------------------------------

(def ^:private gen-leaf
  (gen/one-of
   [(gen/return nil) gen/boolean gen/large-integer
    (gen/double* {:NaN? false :infinite? false})
    gen/string gen/keyword gen/keyword-ns gen/symbol gen/symbol-ns]))

(def ^:private gen-form
  (gen/scale
   #(min % 8)
   (gen/recursive-gen
    (fn [inner]
      (gen/one-of [(gen/list inner) (gen/vector inner)
                   (gen/set inner) (gen/map inner inner)]))
    gen-leaf)))

;; schema-DERIVED generator, size-bounded so cljfmt stays cheap over 600 cases.
(def ^:private BoundedForm
  [:any {:gen/gen (gen/scale #(min % 6) (mg/generator rs/Form))}])

;; ---------------------------------------------------------------------------
;; (1) hive-test deftrifecta — golden + property + mutation
;; ---------------------------------------------------------------------------

(defn render-roundtrip
  "Relational subject: Form -> {:src (render-form form)
                                :roundtrips? (= form (read-string src))}."
  [form]
  (let [src (render/render-form form)]
    {:src src :roundtrips? (= form (read-string src))}))

(deftrifecta render-form-law
  hive-shape.render-law-test/render-roundtrip
  {:golden-path   "test/golden/structural/render-form.edn"
   :cases         {:defn   '(defn g [x] (inc x))
                   :let    '(let [a 1 b 2] (+ a b))
                   :map    {:a 1 :b [2 3 4]}
                   :nested '(when (pos? n) (do (step x) (recur (dec n))))}
   :xf            :src
   :gen           gen-form
   :pred          :roundtrips?
   :property-type :pred
   :num-tests     600
   :mutations     [["blank-src" (fn [_] {:src "" :roundtrips? false})]
                   ["const-src" (fn [_] {:src "(x)" :roundtrips? true})]]})

;; ---------------------------------------------------------------------------
;; (2) hive-schemas deftrifecta-from-schema — free schema-derived coverage
;;     :out :string yields no mutants (too permissive) -> :mutation false +
;;     the round-trip law as the :rel oracle (per the tuple/set recipe).
;; ---------------------------------------------------------------------------

(hst/deftrifecta-from-schema render-form-schema
  hive-shape.emit.render/render-form
  {:in        BoundedForm
   :out       :string
   :rel       (fn [in out] (= in (read-string out)))
   :mutation  false
   :num-tests 600})

;; ---------------------------------------------------------------------------
;; (3) pinned-seed deterministic golden-lock
;; ---------------------------------------------------------------------------

(deftest render-form-roundtrip-law-seed-424242
  (testing "the round-trip law holds over 600 forms at the proven seed"
    (let [res (tc/quick-check 600
                             (prop/for-all [form gen-form]
                               (= form (read-string (render/render-form form))))
                             :seed 424242)]
      (is (:pass? res) (pr-str (dissoc res :function :property))))))

;; ---------------------------------------------------------------------------
;; example / structural deftests
;; ---------------------------------------------------------------------------

(deftest icode-atom-escapes
  (testing "auto-kw renders an auto-resolved keyword literal"
    (is (= "::foo" (render/render-form (render/auto-kw :foo)))))
  (testing "raw splices verbatim pre-formatted source"
    (is (= "(a b)" (render/render-form (render/raw "(a b)"))))))

(deftest code-macro-builds-form-data
  (testing "plain symbols stay unqualified; ~x evaluates; templates round-trip"
    (let [f (code/code (defn ~(symbol "g") [~(symbol "x")] (inc ~(symbol "x"))))]
      (is (= '(defn g [x] (inc x)) f))
      (is (= f (read-string (render/render-form f))))))
  (testing "~@ splices a sequence into the enclosing collection"
    (is (= '(vector 1 2 3) (code/code (vector ~@(list 1 2 3))))))
  (testing "::kw becomes an auto-resolved keyword atom in the emitted ns"
    (is (= "::k" (render/render-form (code/code ::k))))))

(deftest render-forms-joins-top-level
  (testing "render-forms renders each top-level form and each round-trips"
    (let [forms ['(def a 1) '(def b 2)]
          src   (render/render-forms forms)]
      (is (= forms (read-string (str "[" src "]")))))))

(deftest emitted-macros-single-source-of-truth
  (testing "each emitted-macros head feeds break-rules with its :break rule"
    (doseq [[head mm] render/emitted-macros]
      (is (= (:break mm) (get render/break-rules head)))))
  (testing "each emitted-macros head carries the kernel row's :indent, so the
            projection cannot drift from the table it is derived from"
    (doseq [[head mm] render/emitted-macros]
      (is (= [(:indent (get kernel/layout-rules head))] (:indent mm))
          (str head)))))

(deftest emitted-macros-conforms-to-schema
  (testing "render/emitted-macros conforms to the EmittedMacros value-object"
    (is (m/validate rs/EmittedMacros render/emitted-macros))))
