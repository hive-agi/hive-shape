;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.validate
  "Namespace-declaration editing — idempotent add/remove/rename of
   :require / :import / :refer specs.

   \"Validate\" in the sense of validating + reshaping ns-form shape:
   every operation walks the (ns ...) form, inspects the current specs,
   and either returns a :noop (already satisfies the desired shape) or
   a new source string with the minimum edit applied.

   Primitive zipper helpers live in hive-shape.emit.ns-spec;
   this namespace drives them via ensure-require + the ns-edit
   multimethod.

   Public API:
   - ensure-require  — idempotent add-require (legacy single-op API)
   - ns-edit         — multi-op dispatch: add/remove/rename require,
                       add/remove refer, add/remove import"
  (:require [hive-shape.nav :as nav]
            [hive-shape.emit.ns-spec :as ns-spec]
            [rewrite-clj.zip :as z]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [clojure.set :as set]
            [malli.core]
            [hive-shape.schema.ns-specs :as ns-schema]
            [hive-shape.nav.dialect :as dialect]
            [hive-shape.reader-cond :as reader-cond]))

;; =============================================================================
;; ensure-require — idempotent single-shot add
;; =============================================================================

(defn- append-to-existing-require
  "Append `dep-str` as a new libspec vector inside an existing (:require ...)
   clause. Aligns new dep's column to the first sibling vector (else col 13)."
  [req-loc dep-str]
  (letfn [(first-vec-child [loc]
            (loop [l (z/down loc)]
              (cond (nil? l)              nil
                    (= :vector (z/tag l)) l
                    :else                 (recur (z/right l)))))
          (rightmost-vec [loc]
            (loop [l loc, last-vec l]
              (let [r (z/right l)]
                (if (and r (= :vector (z/tag r)))
                  (recur r r)
                  last-vec))))]
    (let [new-dep   (z/node (z/of-string dep-str))
          first-dep (first-vec-child req-loc)
          ;; fall back to column 13 (after "(:require ") when no sibling
          dep-col   (or (some-> first-dep z/position second) 13)
          updated   (if first-dep
                      (-> (rightmost-vec first-dep)
                          (z/insert-right* new-dep)
                          (z/insert-space-right (dec dep-col))
                          (z/insert-newline-right))
                      ;; empty (:require) — just append child
                      (z/append-child req-loc new-dep))]
      {:new-content (z/root-string updated)
       :changed?    true
       :reason      "appended to existing :require"})))

(defn- create-require-clause
  "Create a fresh (:require [...]) clause as the last child of the ns form."
  [ns-loc dep-str]
  (let [new-clause (z/node (z/of-string (str "(:require " dep-str ")")))
        ns-col     (or (some-> ns-loc z/position second) 1)
        indent     (inc ns-col) ;; 2 spaces when ns is at col 1
        updated    (-> ns-loc
                       z/down
                       z/rightmost
                       (z/insert-right* new-clause)
                       (z/insert-space-right indent)
                       (z/insert-newline-right))]
    {:new-content (z/root-string updated)
     :changed?    true
     :reason      "created new :require clause"}))

(defn- libspec?
  "Pure: clojure.core's own discriminator — a libspec is a symbol, or a
   vector whose second element is absent or a keyword. Any other sequential
   spec is a prefix list."
  [spec]
  (or (symbol? spec)
      (and (vector? spec)
           (or (nil? (second spec))
               (keyword? (second spec))))))

(defn- expand-libspec
  "Pure: one :require/:use libspec -> [{:ns sym :as sym|nil :refer #{sym}}].
   Accepts a bare symbol, a [ns & opts] vector, and a prefix list in either
   the (prefix a [b :as c]) or [prefix a [b :as c]] spelling, nested to any
   depth. :as-alias counts as an alias; :use's :only counts as a refer list.
   Unrecognised shapes yield []."
  [spec]
  (cond
    (symbol? spec)
    [{:ns spec}]

    (libspec? spec)
    (let [[nm & opts] spec
          o (when (even? (count opts)) (apply hash-map opts))
          r (or (:refer o) (:only o))]
      [{:ns    nm
        :as    (or (:as o) (:as-alias o))
        :refer (when (coll? r) (set r))}])

    (sequential? spec)
    (let [[prefix & more] spec]
      (mapcat (fn [s]
                (map #(update % :ns (fn [n] (symbol (str prefix "." n))))
                     (expand-libspec s)))
              more))

    :else []))

(defn- expand-importspec
  "Pure: one :import spec -> [class-sym]. Accepts a fully-qualified symbol or
   a (package Class1 Class2) grouped list."
  [spec]
  (cond
    (symbol? spec) [spec]
    (coll? spec)   (map #(symbol (str (first spec) "." %)) (rest spec))
    :else          []))

(defn ns-form-specs
  "Pure: the load-bearing specs of an (ns ...) form source string.

   Input:  src — source of a single ns form
   Output: {:require #{sym} :alias #{sym} :refer #{sym} :import #{sym}}
           or nil when `src` is not a readable ns form.

   :require and :use are merged; prefix lists and grouped imports are expanded.
   A spec inside a reader conditional counts on every platform branch."
  [src]
  (r/rescue nil
    (let [form (if-let [read (reader-cond/read-preserving src)]
                 (reader-cond/all-branches read)
                 (z/sexpr (z/of-string src)))]
      (when (and (seq? form) (= 'ns (first form)))
        (let [clauses (filter seq? (rest form))
              of      (fn [k] (mapcat rest (filter #(= k (first %)) clauses)))
              libs    (mapcat expand-libspec (concat (of :require) (of :use)))]
          {:require (set (keep :ns libs))
           :alias   (set (keep :as libs))
           :refer   (set (mapcat #(or (:refer %) []) libs))
           :import  (set (mapcat expand-importspec (of :import)))})))))

(defn ns-spec-loss
  "Pure: specs the `old-src` ns form declares that the `new-src` ns form does not.

   Input:  old-src, new-src — source of one ns form each
   Output: nil when nothing is lost (including when either side is unreadable
           as an ns form), else a non-empty map of only the lost keys, e.g.
           {:require [clojure.set] :alias [set]}.

   Direction-sensitive: additions are invisible here."
  [old-src new-src]
  (let [o (ns-form-specs old-src)
        n (ns-form-specs new-src)]
    (when (and o n)
      (let [lost (into {}
                       (keep (fn [k]
                               (let [d (set/difference (get o k) (get n k))]
                                 (when (seq d) [k (vec (sort d))]))))
                       [:require :alias :refer :import])]
        (when (seq lost) lost)))))

(defn ensure-require
  "Idempotently ensure an ns form has a :require dependency.

   Input:  {:file str | :source str
            :ns str            ; namespace to require, e.g. \"hive-dsl.result\"
            :as str|nil        ; optional alias
            :refer [str]|nil}  ; optional :refer list
   Output: {:new-content str :changed? bool :reason str}
           or {:error str}

   Behavior:
   - If :require clause absent, appends `(:require [ns ...])` to ns form.
   - If :require clause present and target ns already listed, the requested
     :as / :refer are MERGED into that entry (:changed? true, :merged? true);
     a no-op (:changed? false) only when everything requested is already
     there. An existing different :as is refused (:reason :alias-conflict).
   - If :require clause present but target ns missing, appends new dep
     vector to the existing :require.

   DIALECT FILES (hive-shape.nav.dialect, .cljel built in) are parsed through
   the dialect's normaliser and the ns-form edit is then carried back onto the
   raw file, so only the require clause changes. Re-emitting the parsed tree
   would rewrite every dialect token in the file. When the normaliser did not
   preserve length the edit is REFUSED with
   :reason :dialect-not-length-preserving."
  [{:keys [file ns as refer] :as params}]
  (if-let [raw (nav/read-source params)]
    (if (str/blank? ns)
      {:error "ensure-require requires :ns"}
      (let [source (dialect/normalize file raw)
            result (r/rescue-log "ensure-require"
                                 {:error "ensure-require threw"}
                    (let [dep-str (ns-spec/spec->str {:ns ns :as as :refer refer})
                          zloc    (z/of-string source {:track-position? true})
                          ns-loc  (ns-spec/zloc->ns-form zloc)]
                      (if (nil? ns-loc)
                        {:error "No ns form found"}
                        (let [req-loc (ns-spec/require-clause-loc ns-loc)]
                          (cond
                            ;; The ns is present: merge the requested :as /
                            ;; :refer into the existing entry instead of
                            ;; answering success for a request it ignored.
                            (and req-loc (ns-spec/require-has-ns? req-loc ns))
                            (let [spec   (ns-spec/libspec-loc req-loc ns)
                                  merged (ns-spec/merge-libspec
                                          (ns-spec/libspec->map spec)
                                          {:ns ns :as as :refer refer})]
                              (cond
                                (:error merged) merged

                                (:noop merged)
                                {:new-content source
                                 :changed?    false
                                 :reason      (:noop merged)}

                                :else
                                {:new-content (z/root-string
                                               (ns-spec/replace-spec spec (:map merged)))
                                 :changed?    true
                                 :merged?     true
                                 :reason      (:reason merged)}))

                            req-loc
                            (append-to-existing-require req-loc dep-str)

                            :else
                            (create-require-clause ns-loc dep-str))))))]
        (if-let [err (::r/error (meta result))]
          {:error (str "ensure-require failed: " (:message err))}
          (dialect/reproject-result result :new-content raw source))))
    {:error (str "Cannot read source" (when file (str ": " file)))}))

;; =============================================================================
;; ns-edit: add/remove/rename require + import + refer
;; =============================================================================

(defmulti ^:private apply-ns-op
  "Apply an :op to the ns-loc. Returns updated zloc OR map {:error|:noop|:loc}."
  (fn [_ns-loc params] (:op params)))

(defmethod apply-ns-op :default [_ params]
  {:error (str "Unknown ns-edit :op " (pr-str (:op params)))})

;; --- require ops ---------------------------------------------------------

(defmethod apply-ns-op :add-require [ns-loc {:keys [ns as refer]}]
  (let [req-loc (ns-spec/clause-loc ns-loc :require)]
    (cond
      (and req-loc (ns-spec/libspec-loc req-loc ns))
      (let [spec   (ns-spec/libspec-loc req-loc ns)
            merged (ns-spec/merge-libspec (ns-spec/libspec->map spec)
                                          {:ns ns :as as :refer refer})]
        (cond
          (:error merged) (select-keys merged [:error])
          (:noop merged)  {:noop (:noop merged)}
          :else           {:loc    (ns-spec/replace-spec spec (:map merged))
                           :reason (:reason merged)}))

      req-loc
      (let [new-dep   (z/node (z/of-string (ns-spec/spec->str {:ns ns :as as :refer refer})))
            ;; Infer indent from first vector child (sibling dep) or fall back
            ;; to column 13 (after "(:require ") matching ensure-require.
            first-vec (loop [l (z/down req-loc)]
                        (cond (nil? l)              nil
                              (= :vector (z/tag l)) l
                              :else                 (recur (z/right l))))
            dep-col   (or (some-> first-vec z/position second) 13)
            updated   (-> req-loc z/down z/rightmost
                          (z/insert-right* new-dep)
                          (z/insert-space-right (dec dep-col))
                          z/insert-newline-right)]
        {:loc updated :reason "appended require"})

      :else
      (let [new-clause (z/node (z/of-string
                                (str "(:require "
                                     (ns-spec/spec->str {:ns ns :as as :refer refer})
                                     ")")))
            ns-col     (or (some-> ns-loc z/position second) 1)
            indent     (inc ns-col)
            updated    (-> ns-loc z/down z/rightmost
                           (z/insert-right* new-clause)
                           (z/insert-space-right indent)
                           z/insert-newline-right)]
        {:loc updated :reason "created :require clause"}))))

(defmethod apply-ns-op :remove-require [ns-loc {:keys [ns]}]
  (if-let [req-loc (ns-spec/clause-loc ns-loc :require)]
    (if-let [spec (ns-spec/libspec-loc req-loc ns)]
      (let [specs (->> (some-> req-loc z/down z/right)
                       (iterate z/right)
                       (take-while some?)
                       (filter #(#{:vector :list :token} (z/tag %))))]
        (if (<= (count specs) 1)
          {:loc (ns-spec/remove-with-prev-whitespace req-loc)
           :reason (str "removed require " ns " (last in :require — dropped clause)")}
          {:loc (ns-spec/remove-with-prev-whitespace spec)
           :reason (str "removed require " ns)}))
      {:noop (str ns " not in :require")})
    {:noop "no :require clause"}))

(defmethod apply-ns-op :rename-require [ns-loc {:keys [ns new-ns new-as]}]
  (if-let [req-loc (ns-spec/clause-loc ns-loc :require)]
    (if-let [spec (ns-spec/libspec-loc req-loc ns)]
      (let [parsed      (ns-spec/libspec->map spec)
            updated-map (cond-> parsed
                          new-ns (assoc :ns new-ns)
                          new-as (assoc :as new-as))]
        {:loc (ns-spec/replace-spec spec updated-map)
         :reason (str "renamed require " ns " -> " (or new-ns ns)
                      (when new-as (str " :as " new-as)))})
      {:error (str ns " not in :require")})
    {:error "no :require clause"}))

;; --- refer ops -----------------------------------------------------------

(defn- refer-names
  "Normalize a refer-op spec to a vec of refer-name strings. Accepts a
   `:refer` vec (matches the add-require param) or a single `:symbol`."
  [{:keys [symbol refer]}]
  (cond
    (seq refer) (mapv str refer)
    symbol      [(str symbol)]
    :else       []))

(defmethod apply-ns-op :add-refer [ns-loc {:keys [ns] :as op}]
  (if-let [req-loc (ns-spec/clause-loc ns-loc :require)]
    (if-let [spec (ns-spec/libspec-loc req-loc ns)]
      (let [m (ns-spec/libspec->map spec)]
        (if (= :all (:refer m))
          {:noop (str ns " already refers :all")}
          (let [existing (set (:refer m))
                adds     (vec (remove existing (refer-names op)))]
            (if (empty? adds)
              {:noop (str "refer(s) already present in " ns)}
              {:loc (ns-spec/replace-spec spec
                                          (assoc m :refer (vec (concat (:refer m) adds))))
               :reason (str "added :refer " (apply str (interpose " " adds)) " to " ns)}))))
      {:error (str ns " not in :require — add-require first")})
    {:error "no :require clause"}))

(defmethod apply-ns-op :remove-refer [ns-loc {:keys [ns] :as op}]
  (if-let [req-loc (ns-spec/clause-loc ns-loc :require)]
    (if-let [spec (ns-spec/libspec-loc req-loc ns)]
      (let [m (ns-spec/libspec->map spec)]
        (if (= :all (:refer m))
          {:error (str ns " is required :refer :all — no name list to remove from")}
          (let [targets   (set (refer-names op))
                existing  (vec (:refer m))
                removed   (filterv targets existing)
                new-refer (vec (remove targets existing))]
            (if (empty? removed)
              {:noop (str "no matching refer in " ns)}
              (let [new-map (if (seq new-refer)
                              (assoc m :refer new-refer)
                              (dissoc m :refer))]
                {:loc (ns-spec/replace-spec spec new-map)
                 :reason (str "removed :refer " (apply str (interpose " " removed)) " from " ns)})))))
      {:noop (str ns " not in :require")})
    {:noop "no :require clause"}))

;; --- import ops ----------------------------------------------------------

(defmethod apply-ns-op :add-import [ns-loc {:keys [class]}]
  (let [imp-loc   (ns-spec/clause-loc ns-loc :import)
        [pkg cls] (ns-spec/parse-class-spec class)]
    (cond
      (not (and pkg cls))
      {:error (str "Bad :class " (pr-str class) " — must be fully qualified")}

      (and imp-loc (ns-spec/find-import-spec imp-loc class))
      {:noop (str class " already imported")}

      imp-loc
      (let [new-spec (z/node (z/of-string (str "[" pkg " " cls "]")))
            updated  (-> imp-loc z/down z/rightmost
                         (z/insert-right* new-spec)
                         z/insert-newline-right)]
        {:loc updated :reason (str "imported " class)})

      :else
      (let [new-clause (z/node (z/of-string (str "(:import [" pkg " " cls "])")))
            updated    (-> ns-loc z/down z/rightmost
                           (z/insert-right* new-clause)
                           z/insert-newline-right)]
        {:loc updated :reason "created :import clause"}))))

(defmethod apply-ns-op :remove-import [ns-loc {:keys [class]}]
  (if-let [imp-loc (ns-spec/clause-loc ns-loc :import)]
    (if-let [{:keys [loc form hit]} (ns-spec/find-import-spec imp-loc class)]
      (case form
        :token {:loc (ns-spec/remove-with-prev-whitespace loc)
                :reason (str "removed import " class)}
        (:list :vector)
        (let [classes (->> (some-> loc z/down z/right)
                           (iterate z/right)
                           (take-while some?)
                           (filter #(= :token (z/tag %))))]
          (if (= 1 (count classes))
            {:loc (ns-spec/remove-with-prev-whitespace loc)
             :reason (str "removed import " class " (last in pkg)")}
            {:loc (ns-spec/remove-with-prev-whitespace hit)
             :reason (str "removed import " class " from pkg list")}))
        {:noop (str class " not matched")})
      {:noop (str class " not in :import")})
    {:noop "no :import clause"}))

(defn ns-edit
  "Edit an ns form's :require / :import / :refer specs.

   Input:  {:file str | :source str
            :op kw       ; :add-require :remove-require :rename-require
                         ; :add-import  :remove-import
                         ; :add-refer   :remove-refer
            ;; require ops
            :ns str             ; target ns (require/refer ops)
            :as str             ; alias (add-require)
            :refer [str]        ; refer list (add-require)
            :new-ns str         ; rename-require target
            :new-as str         ; rename-require alias
            ;; refer ops
            :symbol str         ; symbol name for add/remove-refer
            ;; import ops
            :class str}         ; fully-qualified class for add/remove-import

   Output: {:new-content str :changed? bool :reason str}
           or {:error str}

   DIALECT FILES (hive-shape.nav.dialect, .cljel built in) are parsed through
   the dialect's normaliser and the ns-form edit is then carried back onto the
   raw file, so only the edited clause changes. Re-emitting the parsed tree
   would rewrite every dialect token in the file. The carry-back holds one
   CONTIGUOUS edit, which every op here produces, and only while the normaliser
   preserves length; when it does not the edit is REFUSED with
   :reason :dialect-not-length-preserving."
  [{:keys [file op] :as params}]
  (cond
    (nil? op)
    {:error "ns-edit requires :op"}

    :else
    (if-let [raw (nav/read-source params)]
      (let [source (dialect/normalize file raw)
            result (r/rescue-log "ns-edit"
                                 {:error "ns-edit threw"}
                    (let [zloc   (z/of-string source {:track-position? true})
                          ns-loc (ns-spec/zloc->ns-form zloc)]
                      (if (nil? ns-loc)
                        {:error "No ns form found"}
                        (let [r (apply-ns-op ns-loc params)]
                          (cond
                            (:error r) r
                            (:noop r)  {:new-content source
                                        :changed?    false
                                        :reason      (:noop r)}
                            (:loc r)   {:new-content (z/root-string (:loc r))
                                        :changed?    true
                                        :reason      (:reason r)}
                            :else      {:error "ns-edit produced no result"})))))]
        (if-let [err (::r/error (meta result))]
          {:error (str "ns-edit failed: " (:message err))}
          (dialect/reproject-result result :new-content raw source)))
      {:error (str "Cannot read source" (when file (str ": " file)))})))

(malli.core/=> create-require-clause [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :map])

(malli.core/=> ns-form-specs
               [:=> [:cat [:maybe :string]] [:maybe ns-schema/NsSpecs]])

(malli.core/=> ns-spec-loss
               [:=> [:cat [:maybe :string] [:maybe :string]] [:maybe ns-schema/NsSpecLoss]])

(malli.core/=> ensure-require
               [:=> [:cat ns-schema/NsEditParams] ns-schema/NsEditResult])

(malli.core/=> ns-edit
               [:=> [:cat ns-schema/NsEditParams] ns-schema/NsEditResult])
