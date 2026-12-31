;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.hygiene
  "Does a namespace-qualified symbol's qualifier have standing in this file?

   hive-shape could already PARSE an ns form (`validate/ns-form-specs`). It
   could not say whether that ns form JUSTIFIES the qualifiers the file goes on
   to use. That is a fact about source and nothing else, so it belongs in the
   leaf. [HIVE-SHAPE-P3b].

   JUSTIFICATION IS AN OPEN RULE CHAIN, not a fixed disjunction. The rules that
   excuse a qualifier are exactly the thing a consumer wants to extend: a house
   convention, a generated-code prefix, a dialect's implicit core. Same shape as
   `hive-shape.parse.kind`, deliberately, so there is one way to read an
   extensible classifier in this library rather than two.

   Order is spaced by 100 so a consumer can slot a rule between the built-ins.
   Unlike `parse.kind` the chain is a DISJUNCTION rather than a first-match
   projection, so order carries no meaning beyond cost: the cheap set lookups
   run before the string analysis. A rule may not veto, only excuse, which is
   what keeps adding one monotonic: registering a rule can shrink the report
   and can never grow it.

   KNOWN LIMITATION, inherited and unchanged: reader conditionals are not
   descended, so a qualifier used only inside `#?(:cljs ...)` is not seen."
  (:require [clojure.string :as str]
            [hive-shape.validate :as validate]
            [malli.core]
            [rewrite-clj.zip :as z]
            [hive-shape.schema.parse-hygiene :as phx]))

;; ---------------------------------------------------------------------------
;; Kernel: pure, no source, no registry
;; ---------------------------------------------------------------------------

(defn class-like?
  "True when `qualifier` reads as a class rather than a namespace: a simple
   name beginning with an uppercase letter, or a dotted name whose LAST segment
   does. `java.util.Date` qualifies, `clojure.string` does not.

   Total over any string, including a trailing dot, whose empty last segment
   is not uppercase-initial and so does not qualify."
  [qualifier]
  (boolean
   (when (seq qualifier)
     (let [seg (if (str/includes? qualifier ".")
                 (peek (str/split qualifier #"\."))
                 qualifier)]
       (and (seq seg) (Character/isUpperCase (char (first seg))))))))

(def built-in-rules
  "The justifications every file gets. A rule is
   {:justification/id kw :justification/order n :justification/justifies? (fn [context qualifier])}
   where `context` carries :nses, :aliases and :own-ns as strings."
  [{:justification/id         :declared-alias
    :justification/order      100
    :justification/justifies? (fn [{:keys [aliases]} q] (contains? aliases q))}
   {:justification/id         :required-ns
    :justification/order      200
    :justification/justifies? (fn [{:keys [nses]} q] (contains? nses q))}
   {:justification/id         :own-ns
    :justification/order      300
    :justification/justifies? (fn [{:keys [own-ns]} q] (= own-ns q))}
   {:justification/id         :implicit-core
    :justification/order      400
    :justification/justifies? (fn [_ q] (= "clojure.core" q))}
   {:justification/id         :class-like
    :justification/order      500
    :justification/justifies? (fn [_ q] (class-like? q))}])

(defn chain
  "Rules of `registry` in evaluation order. Pure: sorts by order, then by id so
   two rules sharing an order still order deterministically."
  [registry]
  (vec (sort-by (juxt :justification/order (comp str :justification/id))
                (vals registry))))

(defn justified-with
  "True when any rule in `chain` excuses `qualifier` under `context`. Pure."
  [chain context qualifier]
  (boolean (some (fn [rule]
                   ((:justification/justifies? rule) context qualifier))
                 chain)))

;; ---------------------------------------------------------------------------
;; Protocol: the strategy seam
;; ---------------------------------------------------------------------------

(defprotocol IQualifierJustifier
  "Decides whether a qualifier has standing. ONE method, so a consumer can
   reify a wholly different policy without touching the rule chain."
  (-justified? [justifier context qualifier]))

(defrecord RuleChainJustifier [chain]
  IQualifierJustifier
  (-justified? [_ context qualifier]
    (justified-with chain context qualifier)))

(defonce ^:private registry
  (atom (into {} (map (juxt :justification/id identity)) built-in-rules)))

(defn register-rule!
  "Register a justification, replacing any rule sharing its id. Returns the id."
  [rule]
  (swap! registry assoc (:justification/id rule) rule)
  (:justification/id rule))

(defn deregister-rule!
  "Remove the justification registered under `id`. Returns id."
  [id]
  (swap! registry dissoc id)
  id)

(defn rule-chain-justifier
  "A justifier over the registry as it stands right now."
  []
  (->RuleChainJustifier (chain @registry)))

;; ---------------------------------------------------------------------------
;; Boundary: source in, findings out
;; ---------------------------------------------------------------------------

(defn top-level-forms
  "Sexprs of every top-level form in `source`."
  [source]
  (->> (iterate z/right (z/of-string source))
       (take-while some?)
       (map z/sexpr)))

(defn ns-context
  "The justification context `forms` establishes: {:nses :aliases :own-ns},
   with nses and aliases as string SETS and own-ns a string or nil.

   Built on `validate/ns-form-specs`, which already reads every :require and
   :use clause and expands prefix lists, rather than on a second ns parser."
  [forms]
  (let [ns-form (first (filter #(and (seq? %) (= 'ns (first %))) forms))
        {:keys [require alias]} (when ns-form
                                  (validate/ns-form-specs (pr-str ns-form)))]
    {:nses    (into #{} (map str) require)
     :aliases (into #{} (map str) alias)
     :own-ns  (when (and ns-form (symbol? (second ns-form)))
                (str (second ns-form)))}))

(defn unjustified
  "Qualified symbols in `forms` whose qualifier `justifier` does not excuse
   under `context`, as [{:sym s :alias qualifier} ...], distinct, in encounter
   order. Pure with respect to the filesystem."
  [justifier context forms]
  (->> forms
       (mapcat #(tree-seq coll? seq %))
       (filter symbol?)
       (keep (fn [sym]
               (when-let [qualifier (namespace sym)]
                 (when-not (-justified? justifier context qualifier)
                   {:sym sym :alias qualifier}))))
       distinct
       vec))

(defn lint
  "Namespace-qualified symbols in `source` whose qualifier the ns form does not
   justify. [] when clean."
  [source]
  (let [forms (top-level-forms source)]
    (unjustified (rule-chain-justifier) (ns-context forms) forms)))

(def Justifier
  "`phx/Justifier` narrowed by the protocol itself. The schema namespace cannot
   name the protocol without a load cycle, so the `satisfies?` half is composed
   HERE, where it is in scope."
  [:and phx/Justifier
   [:fn {:error/message "must satisfy hive-shape.parse.hygiene/IQualifierJustifier"}
    #(satisfies? IQualifierJustifier %)]])

(malli.core/=> class-like? [:=> [:cat :string] :boolean])
(malli.core/=> chain [:=> [:cat phx/RuleRegistry] phx/RuleChain])
(malli.core/=> justified-with [:=> [:cat phx/RuleChain phx/Context :string] :boolean])
(malli.core/=> register-rule! [:=> [:cat phx/JustificationRule] phx/RuleId])
(malli.core/=> deregister-rule! [:=> [:cat phx/RuleId] phx/RuleId])
(malli.core/=> rule-chain-justifier [:=> [:cat] Justifier])
(malli.core/=> top-level-forms [:=> [:cat :string] [:sequential :any]])
(malli.core/=> ns-context [:=> [:cat [:sequential :any]] phx/Context])
(malli.core/=> unjustified
               [:=> [:cat Justifier phx/Context [:sequential :any]] phx/Findings])
(malli.core/=> lint [:=> [:cat :string] phx/Findings])
