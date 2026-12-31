;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.emit.ns-spec
  "Internal zipper helpers for ns-form shape manipulation.

   Not part of the public hive-shape API — used by hive-shape.validate
   to locate / parse / rewrite :require / :import / :refer specs.

   Every fn takes a rewrite-clj zloc (or spec-map) and returns a zloc
   or pure data. No IO, no logging, no error wrapping — pushed out to
   the caller so this namespace stays a small kit of primitives."
  (:require [rewrite-clj.zip :as z]
            [clojure.string :as str]
            [hive-shape.emit.render :as render]
            [malli.core]
            [hive-dsl.result :as r]
            [hive-shape.schema.emit-ns-spec :as ns-spec-schema]))

;; =============================================================================
;; ns-form navigation
;; =============================================================================

(defn- ns-list?
  "True when `loc` is a (ns ...) list."
  [loc]
  (boolean
   (and (= :list (z/tag loc))
        (some-> loc z/down z/sexpr (= 'ns)))))

(defn- meta-target
  "The form a reader-metadata node (`:meta` / legacy `:meta*`) annotates: its
   last live child, skipping `#_` discards. Descends through stacked metadata
   (`^:a ^:b (ns ...)`). Returns the innermost non-metadata zloc, or nil."
  [loc]
  (loop [inner (some-> loc z/down z/rightmost)]
    (cond
      (nil? inner) nil
      (= :uneval (z/tag inner)) (recur (z/left inner))
      (#{:meta :meta*} (z/tag inner)) (recur (some-> inner z/down z/rightmost))
      :else inner)))

(defn zloc->ns-form
  "Navigate zloc to the top-level (ns ...) form. Returns zloc or nil.

   An ns form carrying reader metadata (Clerk's `^{:nextjournal.clerk/...}
   (ns ...)`, or stacked `^:a ^:b (ns ...)`) sits under a top-level `:meta`
   node; the zloc returned is then the (ns ...) list inside it, so an edit
   made through it keeps the metadata. Top-level `#_` discards are skipped."
  [zloc]
  (loop [loc zloc]
    (cond
      (nil? loc) nil
      (ns-list? loc) loc
      (#{:meta :meta*} (z/tag loc)) (let [inner (meta-target loc)]
                                      (if (and inner (ns-list? inner))
                                        inner
                                        (recur (z/right loc))))
      :else (recur (z/right loc)))))

(defn clause-loc
  "Given zloc at an ns form, return zloc at the (kw ...) clause (e.g. :require,
   :import) or nil."
  [ns-loc kw]
  (loop [loc (some-> ns-loc z/down z/right)] ; skip 'ns and ns-name
    (cond
      (nil? loc) nil
      (and (= :list (z/tag loc))
           (= kw (some-> loc z/down z/sexpr))) loc
      :else (recur (z/right loc)))))

(defn require-clause-loc
  "Convenience: clause-loc ns-loc :require."
  [ns-loc]
  (clause-loc ns-loc :require))

;; =============================================================================
;; require libspec inspection
;; =============================================================================

(defn require-has-ns?
  "True if (:require ...) clause already contains a spec for target-ns.
   Matches by bare symbol or the :ns of a vector spec."
  [req-loc target-ns]
  (let [sym (symbol target-ns)]
    (loop [loc (some-> req-loc z/down z/right)]
      (cond
        (nil? loc) false
        (and (= :token (z/tag loc)) (= sym (z/sexpr loc))) true
        (and (= :vector (z/tag loc))
             (= sym (some-> loc z/down z/sexpr))) true
        :else (recur (z/right loc))))))

(defn libspec-loc
  "In a (:require ...) clause, find the libspec for target-ns. Returns zloc
   at the bare symbol token or vector spec, or nil."
  [req-loc target-ns]
  (let [sym (symbol target-ns)]
    (loop [loc (some-> req-loc z/down z/right)]
      (cond
        (nil? loc) nil
        (and (= :token (z/tag loc)) (= sym (z/sexpr loc))) loc
        (and (= :vector (z/tag loc))
             (= sym (some-> loc z/down z/sexpr))) loc
        :else (recur (z/right loc))))))

(defn libspec->map
  "Parse a vector libspec zloc into {:ns :as :refer}. Bare token returns {:ns ..}.
   :refer carries the keyword :all for `:refer :all`, otherwise a vector of name
   strings. Total over legal :require specs."
  [loc]
  (cond
    (= :token (z/tag loc))
    {:ns (str (z/sexpr loc))}

    (= :vector (z/tag loc))
    (let [head    (z/down loc)
          ns-sym  (z/sexpr head)
          tail    (loop [l (z/right head), acc {}]
                    (if (nil? l)
                      acc
                      (let [k (z/sexpr l)
                            v-loc (z/right l)]
                        (cond
                          (nil? v-loc) acc
                          (= :as k)    (recur (z/right v-loc)
                                              (assoc acc :as (str (z/sexpr v-loc))))
                          (= :refer k) (let [v (z/sexpr v-loc)]
                                         (recur (z/right v-loc)
                                                (assoc acc :refer (if (keyword? v)
                                                                    v
                                                                    (mapv str v)))))
                          :else        (recur (z/right v-loc) acc)))))]
      (assoc tail :ns (str ns-sym)))

    :else {}))

(defn spec->str
  "Build a libspec string from {:ns :as :refer}. :refer is either the keyword :all
   or a collection of names. TOTAL — a spec whose parts carry delimiters renders
   verbatim instead of throwing, so the caller (not this fn) decides what to do
   with source that does not parse."
  [{:keys [ns as refer]}]
  (let [refer-all? (keyword? refer)
        spec       (cond-> [(symbol (str ns))]
                     as         (into [:as (symbol (str as))])
                     refer-all? (into [:refer refer])
                     (and (not refer-all?) (seq refer))
                     (into [:refer (mapv (comp symbol str) refer)]))]
    (or (r/rescue nil (render/render-form spec))
        (pr-str spec))))

(defn merge-libspec
  "Pure: fold a requested {:as :refer} into the EXISTING libspec map `m` of the
   same namespace. Adding a require for a namespace already present must not
   answer success while dropping what was asked for (an `:as` alias silently
   skipped leaves `alias/x` unresolvable).

   Returns one of
     {:noop reason}           everything requested is already there
     {:map m' :reason reason} m' carries the requested alias / refers
     {:error msg :reason :alias-conflict}  the ns already has a DIFFERENT :as
     {:error msg :reason :unmergeable-libspec}  the existing entry is not a
                              vector or bare symbol (prefix list), so it
                              cannot be extended in place"
  [m {:keys [ns as refer]}]
  (let [as        (some-> as str)
        want      (cond (keyword? refer) refer
                        (seq refer)      (mapv str refer)
                        :else            nil)
        have-as   (:as m)
        have-ref  (:refer m)]
    (cond
      (and (empty? m) (or as want))
      {:error  (str ns " is required through a form that cannot be extended in"
                    " place; add " (when as (str ":as " as " ")) (when want ":refer ")
                    "by hand or with ns-edit")
       :reason :unmergeable-libspec}

      (and as have-as (not= as have-as))
      {:error  (str ns " is already required :as " have-as "; refusing to add :as " as)
       :reason :alias-conflict}

      :else
      (let [add-as?   (and as (not have-as))
            ref-adds  (cond
                        (nil? want)            nil
                        (= :all have-ref)      nil
                        (keyword? want)        (when-not (= want have-ref) want)
                        :else                  (not-empty
                                                (vec (remove (set have-ref) want))))
            m'        (cond-> m
                        add-as?          (assoc :as as)
                        (keyword? ref-adds) (assoc :refer ref-adds)
                        (vector? ref-adds)  (assoc :refer (vec (concat have-ref ref-adds))))]
        (if (or add-as? ref-adds)
          {:map    m'
           :reason (str "merged into existing " ns " require:"
                        (when add-as? (str " :as " as))
                        (when ref-adds (str " :refer " (pr-str ref-adds))))}
          {:noop (str ns " already required"
                      (when as (str " :as " as))
                      (when want " with the requested refers"))})))))

(defn replace-spec
  "Replace a libspec zloc with a new spec built from the supplied map.
   Throws ex-info when loc is nil — z/replace on nil yields a detached
   [node path] pair that navigates wrong instead of failing."
  [loc spec-map]
  (when (nil? loc)
    (throw (ex-info "replace-spec: nil loc" {:fn `replace-spec :spec-map spec-map})))
  (z/replace loc (z/node (z/of-string (spec->str spec-map)))))

;; =============================================================================
;; import spec inspection
;; =============================================================================

(defn parse-class-spec
  "Split a fully-qualified class name into [pkg-sym class-sym].
   'java.util.Date' -> ['java.util 'Date]. Returns nil on bad input."
  [s]
  (when-let [s (and s (str/trim s))]
    (let [idx (.lastIndexOf ^String s ".")]
      (when (pos? idx)
        [(symbol (subs s 0 idx))
         (symbol (subs s (inc idx)))]))))

(defn find-import-spec
  "In a (:import ...) clause, find the spec containing target-class. Accepts a
   fully-qualified name (java.time.LocalDate) or a bare class name (LocalDate).
   Matches flat tokens and grouped imports written as a list (pkg C1 C2) or a
   vector [pkg C1 C2]. A bare name matches by class regardless of package; an
   FQ name additionally requires the package to match. Returns
   {:loc zloc :pkg sym :class sym :form :token | :list | :vector [:hit zloc]}."
  [imp-loc target-class]
  (let [parsed  (parse-class-spec target-class)
        tgt-pkg (first parsed)
        tgt-cls (if parsed (second parsed) (some-> target-class str/trim symbol))]
    (when tgt-cls
      (loop [loc (some-> imp-loc z/down z/right)]
        (cond
          (nil? loc) nil

          (= :token (z/tag loc))
          (let [t     (z/sexpr loc)
                t-str (str t)
                dot   (.lastIndexOf t-str ".")
                t-cls (symbol (if (pos? dot) (subs t-str (inc dot)) t-str))]
            (if (or (and tgt-pkg (= t (symbol target-class)))
                    (and (nil? tgt-pkg) (= tgt-cls t-cls)))
              {:loc loc :pkg (when parsed tgt-pkg) :class t-cls :form :token}
              (recur (z/right loc))))

          (#{:list :vector} (z/tag loc))
          (let [grp-pkg (some-> loc z/down z/sexpr)
                classes (->> (some-> loc z/down z/right)
                             (iterate z/right)
                             (take-while some?)
                             (filter #(= :token (z/tag %))))
                hit     (some #(when (= tgt-cls (z/sexpr %)) %) classes)]
            (if (and hit (or (nil? tgt-pkg) (= tgt-pkg grp-pkg)))
              {:loc loc :hit hit :pkg grp-pkg :class tgt-cls :form (z/tag loc)}
              (recur (z/right loc))))

          :else (recur (z/right loc)))))))

(defn remove-with-prev-whitespace
  "Remove a node and the whitespace/newline immediately before it (best-effort).
   Throws ex-info when loc is nil."
  [loc]
  (when (nil? loc)
    (throw (ex-info "remove-with-prev-whitespace: nil loc"
                    {:fn `remove-with-prev-whitespace})))
  (z/remove loc))

(malli.core/=> parse-class-spec [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] [:or :nil [:vector :any]]])

(malli.core/=> spec->str [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map] :string])

(malli.core/=> zloc->ns-form
               [:=> [:cat [:maybe ns-spec-schema/Zloc]] [:maybe ns-spec-schema/Zloc]])

(malli.core/=> clause-loc
               [:=> [:cat [:maybe ns-spec-schema/Zloc] ns-spec-schema/ClauseKey] [:maybe ns-spec-schema/Zloc]])

(malli.core/=> require-clause-loc
               [:=> [:cat [:maybe ns-spec-schema/Zloc]] [:maybe ns-spec-schema/Zloc]])

(malli.core/=> libspec-loc
               [:=> [:cat [:maybe ns-spec-schema/Zloc] ns-spec-schema/NsName] [:maybe ns-spec-schema/Zloc]])

(malli.core/=> require-has-ns?
               [:=> [:cat [:maybe ns-spec-schema/Zloc] ns-spec-schema/NsName] :boolean])

(malli.core/=> libspec->map
               [:=> [:cat [:maybe ns-spec-schema/Zloc]] ns-spec-schema/LibspecMap])

(malli.core/=> merge-libspec
               [:=> [:cat ns-spec-schema/LibspecMap ns-spec-schema/LibspecSpec]
                ns-spec-schema/MergeLibspecResult])

(malli.core/=> replace-spec
               [:=> [:cat ns-spec-schema/Zloc ns-spec-schema/LibspecSpec] ns-spec-schema/Zloc])

(malli.core/=> find-import-spec
               [:=> [:cat [:maybe ns-spec-schema/Zloc] [:maybe :string]] [:maybe ns-spec-schema/ImportSpecHit]])

(malli.core/=> remove-with-prev-whitespace
               [:=> [:cat ns-spec-schema/Zloc] ns-spec-schema/Zloc])
