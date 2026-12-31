;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.schema.satellite
  "Malli value-objects for FUNCTION-SCHEMA SATELLITES — the `(m/=> subj …)` and
   `(s/fdef subj …)` forms that carry a function's contract.

   Vocabulary (DDD):
     HeadName  — the contract vocabulary: \"=>\" (malli) or \"fdef\" (spec).
     Satellite — one satellite AS WRITTEN: head spelling (:head-alias +
                 :head-name), subject spelling (:subject name part, :qualifier
                 namespace-or-alias part, :written verbatim), the malli :props
                 the function schema carries, its :text and 1-based :line/:col.
     Link      — how a subject spelling reaches a var: :local (bare, this ns),
                 :referred (bare, :refer'd from another ns), :aliased (qualifier
                 is a require alias), :qualified (qualifier is a namespace),
                 :unresolved (qualifier names nothing the ns form declares).
     LinkedSatellite — Satellite plus the resolved :subject-qn and its :link.
     NsContext — the ns facts a subject spelling resolves against.
     Libspec   — the require a target ns needs to compile a satellite.
     ResolutionTarget — the Link a resolution case is built to reach, named by
                 CAUSE: :qualified and :unresolved each have two.
     ResolutionCase — an [NsContext Satellite] pair whose two halves are
                 constructed to stand in one Link's relationship.

   Single source: drives the m/=> contracts on parse.schema AND the
   hive-schemas.test free coverage — no hand-written generator."
  (:require [malli.core]))

(def HeadName
  "Name part of a function-schema head symbol, alias-agnostic."
  [:enum "=>" "fdef"])

(def Link
  "How a subject spelling reaches the var it names."
  [:enum :local :referred :aliased :qualified :unresolved])

(def Satellite
  "One function-schema satellite as written in source. Open map — carriers ride
   extra keys (a scan adds :file, a detector adds a reason)."
  [:map {:closed false}
   [:head-alias [:maybe [:string {:min 1}]]]
   [:head-name  HeadName]
   [:subject    [:string {:min 1}]]
   [:qualifier  [:maybe [:string {:min 1}]]]
   [:written    [:string {:min 1}]]
   [:props      [:maybe :map]]
   [:text       [:string {:min 1}]]
   [:line       [:int {:min 1}]]
   [:col        [:int {:min 1}]]])

(def LinkedSatellite
  "A Satellite whose subject has been resolved against its file's ns form.
   DERIVED from Satellite by construction — the two cannot drift apart.
   :subject-qn is nil exactly when :link is :unresolved."
  (conj Satellite
        [:subject-qn [:maybe [:string {:min 1}]]]
        [:link Link]))

(def Libspec
  "The require a target namespace needs in order to compile a satellite."
  [:map {:closed false}
   [:ns    [:string {:min 1}]]
   [:as    {:optional true} [:string {:min 1}]]
   [:refer {:optional true} [:sequential [:string {:min 1}]]]])

(def Require
  "One parsed libspec of a source's ns form, prefix lists already expanded.

   `:gen/max` is GENERATION-ONLY — malli reads it when building a generator and
   never when validating, so a parsed require may carry any number of refers."
  [:map {:closed false}
   [:ns    [:string {:min 1}]]
   [:as    {:optional true} [:maybe :string]]
   [:refer {:optional true} [:maybe [:sequential {:gen/max 4} :string]]]])

(def NsContext
  "The ns facts a subject spelling resolves against: the file's own namespace
   name (nil when the source declares none) and its ns-form libspecs.

   `:gen/max` bounds the GENERATOR, not the value — a parsed context may carry
   any number of requires. The bound costs no branch coverage because
   ResolutionCase CONSTRUCTS the qualifier/require relationship instead of
   waiting for one: measured over 300 samples, the :link distribution is the
   same bounded and unbounded."
  [:map {:closed false}
   [:ns-name  [:maybe [:string {:min 1}]]]
   [:requires [:sequential {:gen/max 6} Require]]])

(defn- alnum-token
  "The alphanumeric runs of `s` concatenated. Never empty, and never carrying
   the `.` that on its own makes a qualifier a namespace name."
  [s]
  (let [t (apply str (re-seq #"[a-zA-Z0-9]+" (str s)))]
    (if (seq t) t "g")))

(defn- without-refer
  "`requires` with `nm` removed from every :refer list."
  [requires nm]
  (mapv (fn [r] (cond-> r (:refer r) (update :refer #(vec (remove #{nm} %)))))
        requires))

(defn- without-alias
  "`requires` with alias `a` cleared wherever a libspec declares it as :as."
  [requires a]
  (mapv (fn [r] (cond-> r (= a (:as r)) (assoc :as nil)))
        requires))

(defn- without-ns
  "`requires` minus every libspec that requires namespace `n`."
  [requires n]
  (vec (remove #(= n (:ns %)) requires)))

(defn- spelled
  "`satellite` respelled around `qualifier` (nil for a bare subject), with the
   :written form the two spellings imply."
  [satellite qualifier]
  (assoc satellite
         :qualifier qualifier
         :written   (if qualifier
                      (str qualifier "/" (:subject satellite))
                      (:subject satellite))))

(def ResolutionTarget
  "Which Link a generated resolution case is BUILT to reach. Finer than Link:
   :qualified and :unresolved each have two independent causes, and a target
   names the cause rather than only the outcome."
  [:enum :local :referred :aliased :qualified-required :qualified-dotted
   :unresolved-bare :unresolved-qualifier])

(defn as-resolution-case
  "Rewrite a generated [NsContext Satellite ResolutionTarget] triple into the
   [NsContext Satellite] pair whose subject spelling resolves to `target`:
   forces the qualifier and :written spelling, appends the libspec the target
   needs, and clears the declarations that would classify the pair earlier."
  [[ns-ctx satellite target]]
  (let [subject  (:subject satellite)
        t        (alnum-token subject)
        requires (vec (:requires ns-ctx))]
    (case target
      :local
      [(assoc ns-ctx :ns-name   (or (:ns-name ns-ctx) (str "ns." t))
                     :requires  (without-refer requires subject))
       (spelled satellite nil)]

      :referred
      [(assoc ns-ctx :requires (conj requires {:ns (str "referred." t)
                                               :refer [subject]}))
       (spelled satellite nil)]

      :aliased
      (let [a (str "a" t)]
        [(assoc ns-ctx :requires (conj requires {:ns (str "aliased." t) :as a}))
         (spelled satellite a)])

      :qualified-required
      (let [q (str "q" t)]
        [(assoc ns-ctx :requires (conj (without-alias requires q) {:ns q}))
         (spelled satellite q)])

      :qualified-dotted
      (let [q (str t "." t)]
        [(assoc ns-ctx :requires (without-ns (without-alias requires q) q))
         (spelled satellite q)])

      :unresolved-bare
      [(assoc ns-ctx :ns-name  nil
                     :requires (without-refer requires subject))
       (spelled satellite nil)]

      :unresolved-qualifier
      (let [u (str "u" t)]
        [(assoc ns-ctx :requires (without-ns (without-alias requires u) u))
         (spelled satellite u)]))))

(def ResolutionCase
  "An [NsContext Satellite] pair CONSTRUCTED so the satellite's qualifier and
   the context's requires stand in the relationship one Link variant needs.

   Validation is unchanged — any [NsContext Satellite] pair is a legal value.
   Only GENERATION differs: `:gen/schema` draws a target alongside the pair and
   `:gen/fmap` repairs the pair to reach it. Generating the two independently
   makes :referred, :aliased and :qualified probability-zero, because all three
   require the qualifier to MATCH a declaration and random strings do not
   collide."
  [:tuple {:gen/schema [:tuple NsContext Satellite ResolutionTarget]
           :gen/fmap   #'as-resolution-case}
   NsContext Satellite])

(def schemas
  "Declarative {schema-key malli-form} bundle for registration into a shared
   validation surface when one is wired."
  {:satellite/head-name         HeadName
   :satellite/link              Link
   :satellite/satellite         Satellite
   :satellite/linked            LinkedSatellite
   :satellite/libspec           Libspec
   :satellite/require           Require
   :satellite/ns-context        NsContext
   :satellite/resolution-target ResolutionTarget
   :satellite/resolution-case   ResolutionCase})

;; Rewrites a generated triple into the [NsContext Satellite] pair whose subject
;; spelling resolves to the target. A GENERATOR helper: it exists so a property
;; can be stated over resolvable pairs rather than filtering for them.
(malli.core/=> as-resolution-case [:=> [:cat [:sequential :any]] [:sequential :any]])
