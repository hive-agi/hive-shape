;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.schema
  "Function-schema satellites — `(m/=> subj …)` / `(s/fdef subj …)` — as a
   first-class parse citizen.

   A satellite is bound to its subject by SUBJECT SYMBOL, never by adjacency,
   and that symbol may name a var in ANOTHER namespace (`alias/f`,
   `other.ns/f`). Resolution therefore runs against the file's ns form, and
   every satellite carries the qualified name it resolves to.

   API (pure; sources are strings, locations are rewrite-clj zippers):
     satellite-info        — classify one zipper form, nil when it is not one
     satellites            — every satellite in a source, in source order
     ns-context            — {:ns-name :requires} of a source's ns form
     resolve-subject       — Satellite + NsContext -> {:subject-qn :link}
     linked-satellites     — satellites carrying :subject-qn and :link
     satellites-by-subject — {subject-qn [LinkedSatellite …]}
     local-satellites      — {subject-name [LinkedSatellite …]}, :local only
     attached-satellites   — satellites bound to one name or qualified name
     strip-satellites      — drop satellites for given names/qns from a source
     satellite-require     — libspec a target ns needs to compile a satellite

   Targeting rule shared by attached-satellites / strip-satellites: a target
   containing `/` matches the RESOLVED :subject-qn; a bare target matches the
   :subject name of satellites that resolve into the source's own namespace."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [rewrite-clj.zip :as z]
            [hive-shape.parse.meta :as pmeta]
            [hive-shape.parse.tokens :as tokens]
            [hive-shape.parse.zip :as pzip]
            [hive-shape.schema.satellite :as sat]))

(def ^:private head-names
  "Name part of a function-schema head symbol, alias-agnostic."
  #{"=>" "fdef"})

(def ^:private head-ns
  "Canonical namespace a schema head resolves to, keyed by head name."
  {"=>" "malli.core" "fdef" "clojure.spec.alpha"})

(defn satellite-head?
  "Is `sym` the head symbol of a function-schema form, under any alias?"
  [sym]
  (boolean (and (symbol? sym) (head-names (name sym)))))

(defn- name-parts
  "[qualifier name] of a symbol spelling: \"m/=>\" -> [\"m\" \"=>\"],
   \"=>\" -> [nil \"=>\"]. nil when either half would be empty."
  [s]
  (when (and (string? s) (seq s))
    (if-let [i (str/last-index-of s "/")]
      (when (and (pos? i) (< (inc i) (count s)))
        [(subs s 0 i) (subs s (inc i))])
      [nil s])))

(defn- schema-props
  "Malli properties map of a function-schema node — the map immediately after
   `:=>` in `[:=> {props} input output]`. nil when the node carries none, is
   not a `[:=> …]` vector, or does not read."
  [zloc]
  (let [s (rescue nil (z/sexpr zloc))]
    (when (and (vector? s) (= :=> (first s)) (map? (second s)))
      (second s))))

(defn satellite-info
  "Satellite for `zloc` when it is a function-schema list form — head name in
   #{=> fdef} with a symbol subject — else nil."
  [zloc]
  (when (= :list (z/tag zloc))
    (let [head             (z/down zloc)
          [h-alias h-name] (name-parts (rescue nil (str (z/sexpr head))))
          subj             (some-> head z/right)
          subj-s           (rescue nil (z/sexpr subj))
          [row col]        (z/position zloc)]
      (when (and h-name (head-names h-name) (symbol? subj-s))
        (when-let [[qualifier subject] (name-parts (str subj-s))]
          {:head-alias h-alias
           :head-name  h-name
           :subject    subject
           :qualifier  qualifier
           :written    (str subj-s)
           :props      (some-> subj z/right schema-props)
           :text       (z/string zloc)
           :line       row
           :col        col})))))

(defn- top-level-locs
  "Seq of top-level form zippers in `source` (whitespace/comments skipped).
   Empty on nil, blank, or unparseable source."
  [source]
  (when (and (string? source) (not (str/blank? source)))
    (when-let [z0 (rescue nil (z/of-string source {:track-position? true}))]
      (->> z0 (iterate z/right) (take-while some?)))))

(defn satellites
  "Every function-schema satellite in `source`, in source order."
  [source]
  (into [] (keep satellite-info) (top-level-locs source)))

(defn ns-context
  "The ns facts of `source`: {:ns-name :requires}, requires being libspec maps
   with prefix lists expanded. {:ns-name nil :requires []} when the source
   declares no ns form or does not parse."
  [source]
  (let [ctx (rescue nil
              (when-let [ns-loc (some (fn [loc]
                                        (when (and (= :list (z/tag loc))
                                                   (= 'ns (tokens/safe-sexpr (z/down loc))))
                                          loc))
                                      (top-level-locs source))]
                (let [name-loc  (some-> (z/down ns-loc) z/right)
                      ns-name   (some-> name-loc tokens/safe-sexpr str not-empty)
                      rest-locs (some-> name-loc z/right pzip/zloc-siblings)]
                  (assoc (pmeta/find-ns-clauses rest-locs) :ns-name ns-name))))]
    {:ns-name  (:ns-name ctx)
     :requires (vec (:requires ctx))}))

(defn- alias->ns
  "{alias-string namespace-string} from `requires`."
  [requires]
  (into {} (keep (fn [{:keys [ns as]}] (when (not-empty as) [as ns]))) requires))

(defn- refer->ns
  "{referred-name-string namespace-string} from `requires`."
  [requires]
  (into {}
        (mapcat (fn [{:keys [ns refer]}]
                  (map (fn [r] [(str r) ns]) (or refer []))))
        requires))

(defn resolve-subject
  "{:subject-qn :link} for satellite `info` inside `ns-ctx`. :subject-qn is nil
   exactly when :link is :unresolved — a qualifier that is neither a declared
   alias, a required namespace, nor a dotted namespace name, or a bare subject
   in a source that declares no namespace."
  [{:keys [ns-name requires]} {:keys [subject qualifier written]}]
  (let [aliases  (alias->ns requires)
        referred (refer->ns requires)
        required (into #{} (map :ns) requires)]
    (cond
      (nil? qualifier)
      (if-let [from (get referred subject)]
        {:subject-qn (str from "/" subject) :link :referred}
        (if ns-name
          {:subject-qn (str ns-name "/" subject) :link :local}
          {:subject-qn nil :link :unresolved}))

      (contains? aliases qualifier)
      {:subject-qn (str (get aliases qualifier) "/" subject) :link :aliased}

      (or (contains? required qualifier) (str/includes? qualifier "."))
      {:subject-qn written :link :qualified}

      :else
      {:subject-qn nil :link :unresolved})))

(defn linked-satellites
  "Every satellite in `source`, each merged with its {:subject-qn :link}.
   `ns-ctx` defaults to the source's own ns form."
  ([source] (linked-satellites source (ns-context source)))
  ([source ns-ctx]
   (mapv #(merge % (resolve-subject ns-ctx %)) (satellites source))))

(defn satellites-by-subject
  "{subject-qn [LinkedSatellite …]} for `source`, source order preserved within
   each subject. Unresolved satellites group under nil."
  ([source] (satellites-by-subject source (ns-context source)))
  ([source ns-ctx]
   (group-by :subject-qn (linked-satellites source ns-ctx))))

(defn local-satellites
  "{subject-name [LinkedSatellite …]} for the satellites of `source` whose
   subject resolves into the source's OWN namespace — the contracts a form
   declared in this file owns."
  ([source] (local-satellites source (ns-context source)))
  ([source ns-ctx]
   (->> (linked-satellites source ns-ctx)
        (filter #(= :local (:link %)))
        (group-by :subject))))

(defn- targets-satellite?
  "Does `target` (a bare name or a qualified name) name this satellite?

   A bare name means the var of that name in the source's OWN namespace
   `ns-name`, however the satellite spells it: `foo`, `my.ns/foo`, or an alias
   of `my.ns`. A source with no ns form resolves no bare name."
  [ns-name target {:keys [subject-qn]}]
  (if (str/includes? (str target) "/")
    (= target subject-qn)
    (boolean (and ns-name (= subject-qn (str ns-name "/" target))))))

(defn attached-satellites
  "Satellites of `source` bound to `target` (a bare name or a qualified name),
   in source order."
  ([source target] (attached-satellites source target (ns-context source)))
  ([source target ns-ctx]
   (if-not (string? target)
     []
     (into [] (filter #(targets-satellite? (:ns-name ns-ctx) target %))
           (linked-satellites source ns-ctx)))))

(defn strip-satellites
  "Remove every satellite of `source` bound to a member of `targets` (bare names
   or qualified names). Returns the updated source, unchanged when none match."
  ([source targets] (strip-satellites source targets (ns-context source)))
  ([source targets ns-ctx]
   (let [target-set (into #{} (filter string?) targets)
         ns-name    (:ns-name ns-ctx)]
     (if (empty? target-set)
       source
       (loop [text source]
         (let [victim (some (fn [loc]
                              (when-let [info (satellite-info loc)]
                                (let [linked (merge info (resolve-subject ns-ctx info))]
                                  (when (some #(targets-satellite? ns-name % linked) target-set)
                                    loc))))
                            (top-level-locs text))]
           (if victim
             (recur (z/root-string (z/remove victim)))
             text)))))))

(defn satellite-require
  "Libspec the target ns needs to compile a satellite:
   {:ns :as} | {:ns :refer [head]} | {:ns} (fully-qualified head)."
  [{:keys [head-alias head-name]}]
  (let [ns (get head-ns head-name)]
    (cond
      (nil? head-alias)              {:ns ns :refer [head-name]}
      (str/includes? head-alias ".") {:ns head-alias}
      :else                          {:ns ns :as head-alias})))

(m/=> satellite-head? [:=> [:cat :any] :boolean])
(m/=> satellite-info [:=> [:cat :any] [:maybe sat/Satellite]])
(m/=> satellites [:=> [:cat [:maybe :string]] [:sequential sat/Satellite]])
(m/=> ns-context [:=> [:cat [:maybe :string]] sat/NsContext])
(m/=> resolve-subject
      [:=> [:cat sat/NsContext sat/Satellite]
       [:map [:subject-qn [:maybe :string]] [:link sat/Link]]])
(m/=> linked-satellites
      [:function
       [:=> [:cat [:maybe :string]] [:sequential sat/LinkedSatellite]]
       [:=> [:cat [:maybe :string] sat/NsContext] [:sequential sat/LinkedSatellite]]])
(m/=> satellite-require
      [:=> [:cat [:map
                  [:head-alias [:maybe :string]]
                  [:head-name [:enum "=>" "fdef"]]]]
       sat/Libspec])

;; Satellite queries. Each preserves SOURCE ORDER within a subject, which is
;; what lets a caller re-emit them without reshuffling a file.
(malli.core/=> attached-satellites
               [:function
                [:=> [:cat :any :any] [:sequential :map]]
                [:=> [:cat :any :any [:maybe :map]] [:sequential :map]]])

(malli.core/=> local-satellites
               [:function
                [:=> [:cat :any] [:map-of :any [:sequential :map]]]
                [:=> [:cat :any [:maybe :map]] [:map-of :any [:sequential :map]]]])

;; Unresolved satellites group under nil rather than being dropped, so a caller
;; can see that something did not resolve instead of silently losing it.
(malli.core/=> satellites-by-subject
               [:function
                [:=> [:cat :any] [:map-of :any [:sequential :map]]]
                [:=> [:cat :any [:maybe :map]] [:map-of :any [:sequential :map]]]])

;; Returns the updated SOURCE, unchanged when nothing matched.
(malli.core/=> strip-satellites
               [:function
                [:=> [:cat :string :any] :string]
                [:=> [:cat :string :any [:maybe :map]] :string]])
