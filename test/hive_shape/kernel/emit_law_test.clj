;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.emit-law-test
  "Laws for the emit kernel.

   The kernel exists to render forms-as-data to indented source WITHOUT calling
   a formatter, so that emitting is portable to cljw and costs one pass. Two
   laws license that, and cljfmt appears here as the ORACLE for the second — it
   is a test-scope dependency, never a runtime one:

     round-trip  (read-string (render-form f)) = f
     fixpoint    (cljfmt/reformat-string (render-form f)) = (render-form f)

   The fixpoint law is the load-bearing one: it says the kernel's output is
   already what cljfmt would produce, so removing cljfmt from the emit path
   changes nothing observable.

   The remaining tests pin the things a law cannot state — the single-source
   coupling inside the layout table, agreement with the cljfmt-backed renderer
   the kernel replaces, host-independence of set order, and the native arm."
  (:require [cljfmt.core :as fmt]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape.emit.render :as render]
            [hive-shape.kernel.emit :as emit]
            [hive-shape.kernel.emit-check :as check]
            [hive-shape.kernel.runtime-arm :as arm]
            [hive-shape.schema.render :as sr]
            [malli.generator :as mg]))

(def ^:private generated
  "A generative corpus from the SAME schema that governs the round-trip law, at
   several sizes so both the fits-on-one-line and the deeply-broken paths are
   exercised. Seeded, so a failure is reproducible."
  (delay (vec (concat (mg/sample sr/Form {:size 30 :seed 424242})
                      (mg/sample sr/Form {:size 60 :seed 7})
                      (mg/sample sr/Form {:size 40 :seed 99})
                      (mg/sample sr/Form {:size 20 :seed 1234})))))

(defn- law-failures
  "Every corpus entry that breaks `pred`, as {:form :out} pairs."
  [forms pred]
  (->> forms
       (keep (fn [form]
               (let [out (emit/render-form form)]
                 (when-not (pred form out) {:form form :out out}))))
       vec))

;; =============================================================================
;; The two laws
;; =============================================================================

(deftest round-trip-law
  (testing "rendered source reads back as the form it came from"
    (doseq [[label forms] {"curated" check/corpus "generated" @generated}]
      (let [bad (law-failures forms (fn [form out] (= form (read-string out))))]
        (is (empty? bad) (str label " round-trip failures: " (pr-str (take 2 bad))))))))

(deftest cljfmt-fixpoint-law
  (testing "the kernel already emits what cljfmt would produce, so dropping
            cljfmt from the emit path changes nothing observable"
    (doseq [[label forms] {"curated" check/corpus "generated" @generated}]
      (let [bad (law-failures forms (fn [_ out] (= out (fmt/reformat-string out))))]
        (is (empty? bad)
            (str label " fixpoint failures: "
                 (pr-str (map (fn [{:keys [out]}]
                                {:emitted out :cljfmt-would (fmt/reformat-string out)})
                              (take 2 bad)))))))))

(deftest width-budget-respected
  (testing "no emitted line exceeds the budget unless it holds one unbreakable token"
    (let [over (->> check/corpus
                    (keep (fn [form]
                            (let [lines (str/split-lines (emit/render-form form))
                                  wide  (filter #(> (count %) emit/default-width) lines)]
                              (when (seq wide) {:form form :lines wide}))))
                    vec)]
      (is (empty? over) (str "lines over " emit/default-width ": " (pr-str over))))))

;; =============================================================================
;; The layout table — one definition, two projections
;; =============================================================================

(deftest block-rule-matches-head-args
  (testing "every [:block n] row carries :head-args n, which is what makes cljfmt
            apply block indent rather than falling back to list indent"
    (let [bad (->> emit/layout-rules
                   (keep (fn [[head {:keys [head-args indent]}]]
                           (let [[kind n] indent]
                             (when (and (= kind :block) (not= n head-args))
                               {:head head :block n :head-args head-args}))))
                   vec)]
      (is (empty? bad) (str "block/head-args disagreement: " (pr-str bad))))))

(defn- effective-indent
  "The body column a rule actually yields for a head line carrying `head-args`
   args: two columns, or :align when block indent does not apply. Two rules that
   place the body in the same column are NOT drift, however they are spelled —
   [:inner] and [:block n] with n args on the head line both indent two."
  [rule head-args]
  (let [[kind n] rule]
    (cond (= kind :inner) 2
          (and (= kind :block) (= n head-args)) 2
          :else :align)))

(deftest layout-indents-agree-with-cljfmt
  (testing "the vendored layout places bodies in the column cljfmt would choose,
            so a cljfmt upgrade that moves a body turns THIS red instead of
            silently breaking the fixpoint law"
    (let [;; the emit path merges emitted-macros OVER cljfmt's defaults, so a head
          ;; declared there legitimately overrides cljfmt's regex-derived rule
          defaults (merge fmt/default-indents
                          (update-vals render/emitted-macros :indent))
          regexes  (filter #(instance? java.util.regex.Pattern %) (keys defaults))
          cljfmt-rule (fn [head]
                        (or (get defaults head)
                            (some #(when (re-find % (name head)) (get defaults %)) regexes)))
          normalise (fn [rule] (when rule (let [[kind n] (first rule)]
                                            (if (= kind :inner) [:inner] [:block n]))))
          bad (->> emit/layout-rules
                   (keep (fn [[head {:keys [indent head-args]}]]
                           (when-let [theirs (normalise (cljfmt-rule head))]
                             (when (not= (effective-indent indent head-args)
                                         (effective-indent theirs head-args))
                               {:head head :ours indent :cljfmt theirs
                                :head-args head-args}))))
                   vec)]
      (is (empty? bad) (str "layout drifted from cljfmt: " (pr-str bad))))))

;; =============================================================================
;; Agreement with the renderer it replaces, and the regressions found building it
;; =============================================================================

(defn- has-multi-set?
  "True when `form` contains a set of more than one element — the only shape on
   which the kernel deliberately departs from the renderer it replaces."
  [form]
  (boolean (some #(and (set? %) (> (count %) 1))
                 (tree-seq coll? seq form))))

(deftest render-facade-delegates-to-the-kernel
  (testing "hive-shape.emit.render is a pass-through, so the JVM facade cannot
            grow a second renderer that drifts from the portable one"
    (let [bad (->> check/corpus
                   (keep (fn [form]
                           (let [k (emit/render-form form)
                                 r (render/render-form form)]
                             (when-not (= k r) {:form form :kernel k :render r}))))
                   vec)]
      (is (empty? bad) (str "facade/kernel divergence: " (pr-str (take 2 bad))))))

  (testing "and the facade's projections stay derived from the kernel's table"
    (doseq [[head mm] render/emitted-macros]
      (is (= (:break mm) (get render/break-rules head))
          (str "emitted-macros and break-rules disagree for " head)))
    (is (= (set (keys render/break-rules)) (set (keys emit/layout-rules)))
        "break-rules must project every layout row")))

(deftest set-ordering-is-canonical
  (testing "a set renders to ONE spelling regardless of the order it arrives in,
            so emitted bytes cannot depend on host hash order"
    (doseq [form (filter has-multi-set? check/corpus)]
      (let [once (emit/render-form form)
            ;; re-read and re-render: a different internal ordering must not show
            twice (emit/render-form (read-string once))]
        (is (= once twice) (str "set ordering is not canonical for " (pr-str form)))
        (is (= (read-string once) form)
            (str "sorting changed the VALUE for " (pr-str form)))))))

(deftest empty-collections-never-grow-a-nil-head
  (testing "an empty collection has nothing to break; without the guard it
            overflows a deep column, reaches the broken-call path, and renders
            its nil head as (nil)"
    (doseq [empty-coll ['() [] {} #{}]]
      (let [deep (list 'outer-function-with-a-long-name
                       (list 'inner-function-also-quite-long empty-coll empty-coll)
                       empty-coll)]
        (is (= deep (read-string (emit/render-form deep)))
            (str "round-trip lost for " (pr-str empty-coll)))))))

(deftest set-order-is-host-independent
  (testing "sets render in rendered-text order, so hash iteration order — which
            differs between the JVM and cljw — cannot reach the emitted bytes"
    (is (= "#{:alpha :beta :gamma}" (emit/inline #{:gamma :alpha :beta})))
    (is (= "#{:alpha :beta :gamma}" (emit/inline #{:beta :gamma :alpha})))
    (testing "and reading it back still yields the same set"
      (is (= #{:gamma :alpha :beta} (read-string (emit/inline #{:gamma :alpha :beta})))))))

;; =============================================================================
;; Native arm
;; =============================================================================

(def ^:private jvm-replay
  (delay (with-out-str (check/report))))

(deftest jvm-arm-is-complete
  (testing "the reference replay covers the whole corpus and terminates"
    (is (str/includes? @jvm-replay "EMIT-CHECK-DONE"))
    (is (= (count check/corpus)
           (count (re-seq #"(?m)^\d+\|$" @jvm-replay))))))

(deftest ^:integration cljw-arm-agrees
  (arm/check-arm :cljw "HIVE_CLJW_BIN"
                 ["-cp" "src:test" "-m" "hive-shape.kernel.emit-check"]
                 @jvm-replay "EMIT-CHECK-DONE"))
