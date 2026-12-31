;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.try-catch
  "Detect (try ... (catch ...)) forms and suggest rewrites to
   hive-dsl macros: rescue, rescue-log, guard, try-effect, try-effect*.

   Pure analysis — no file writes. Walks rewrite-clj zippers to
   find try/catch shapes, classifies the error handling pattern, and
   proposes a structured rewrite suggestion.

   Classification heuristics:
   - Silent swallow: (catch Ex _ nil)           → rescue nil        (0.9)
   - Log + fallback: (catch Ex e (log ..) fb)   → rescue-log        (0.85)
   - Typed catch + fallback:                     → guard             (0.85)
   - Generic catch + fallback:                   → rescue            (0.9)
   - Result-returning: (ok body) / (err ...)     → try-effect        (0.9)
   - Result-map: {:ok false :error (.getMessage e)} → try-result     (0.85)
   - Multi-catch / complex                       → needs-review      (0.0)"
  (:require [hive-shape.schema.zip :as zs]
            [rewrite-clj.zip :as z]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-shape.rewrite.zip-forms
 :refer
 [safe-sexpr zloc-children try-form? catch-form? finally-form?]]
            [hive-shape.emit.render :as render]
            [malli.core]
            [hive-shape.schema.certificate :as cert]))

(defn- walk-all-try-forms
  "DFS walk collecting every (try ...) sub-form. Returns vec of zlocs."
  [root-zloc]
  (let [acc (volatile! [])]
    (loop [loc root-zloc]
      (cond
        (nil? loc)   nil
        (z/end? loc) nil
        :else
        (do (when (try-form? loc)
              (vswap! acc conj loc))
            (recur (z/next loc)))))
    @acc))

;; =============================================================================
;; Try/Catch Shape Detection
;; =============================================================================

(defn detect-try-catch
  "Given a zloc at a (try ...) form, extract its catch shape.

   Returns:
     {:try-body-str   str        ;; the body between try and first catch
      :catches        [{:class sym :binding sym :body-str str
                        :body-sexprs [sexpr]}]  ;; read forms, unreadable dropped
      :has-finally?   bool}
   or nil if not a try form with catch clauses."
  [zloc]
  (when (try-form? zloc)
    (r/rescue nil
      (let [children    (rest (zloc-children zloc))  ; drop 'try
            body-locs   (take-while (fn [loc]
                                      (not (or (catch-form? loc)
                                               (finally-form? loc))))
                                    children)
            catch-locs  (filter catch-form? children)
            has-finally (some finally-form? children)]
        (when (seq catch-locs)
          {:try-body-str (->> body-locs (map z/string) (str/join "\n"))
           :catches      (vec
                          (for [c catch-locs]
                            (let [kids  (rest (zloc-children c))  ; drop 'catch
                                  cls   (safe-sexpr (first kids))
                                  bnd   (safe-sexpr (second kids))
                                  body  (drop 2 kids)]
                              {:class    cls
                               :binding  bnd
                               :body-str (->> body (map z/string) (str/join "\n"))
                               :body-sexprs (vec (keep safe-sexpr body))})))
           :has-finally? (boolean has-finally)})))))

;; =============================================================================
;; Classification
;; =============================================================================

(defn- log-call?
  "True if sexpr looks like a logging call: (log/warn ...), (log/error ...), etc."
  [sexpr]
  (and (list? sexpr)
       (symbol? (first sexpr))
       (let [s (str (first sexpr))]
         (or (str/starts-with? s "log/")
             (str/starts-with? s "log.")
             (str/starts-with? s "timbre/")
             (contains? #{"println" "prn"} s)))))

(defn- result-wrapping?
  "True if body uses hive-dsl Result: (ok ...) / (r/ok ...) pattern."
  [body-sexprs]
  (some (fn [s]
          (and (list? s)
               (let [head (first s)]
                 (or (= 'ok head) (= 'r/ok head)
                     (= 'err head) (= 'r/err head)))))
        body-sexprs))

(defn- nil-body?
  "True if catch body is just nil."
  [body-str body-sexprs]
  (or (str/blank? body-str)
      (= [nil] body-sexprs)
      (= body-str "nil")))

(defn- message-call?
  "True if sexpr is (.getMessage <sym>) or (ex-message <sym>) — the common
   exception-message extraction forms used in result-map catches."
  [sexpr binding]
  (and (list? sexpr)
       (= 2 (count sexpr))
       (let [head (first sexpr)
             arg  (second sexpr)]
         (and (symbol? head)
              (or (= '.getMessage head)
                  (= 'ex-message head)
                  (= 'getMessage head))
              (= arg binding)))))

(defn- result-map-body?
  "True if catch body is a single map literal shaped like an error-result:
     {:ok false :error (.getMessage e)}
     {:error (ex-message e)}
     {:ok false :error (ex-message e) :status 500}  ;; extra keys allowed

   This is the mechanical pattern where a try/catch wraps an exception
   into a Result-style map — a perfect candidate for r/try-effect*.

   Requires:
   - Single expression in catch body
   - That expression is a map literal
   - Map has :error key whose value is (.getMessage <binding>) or (ex-message <binding>)
   - Optionally :ok false"
  [body-sexprs binding]
  (and (= 1 (count body-sexprs))
       (map? (first body-sexprs))
       (let [m (first body-sexprs)
             err-val (get m :error)]
         (and (some? err-val)
              (message-call? err-val binding)
              ;; If :ok is present, it must be false (truthy :ok would be weird here)
              (or (not (contains? m :ok))
                  (= false (get m :ok)))))))

(defn- extract-fallback
  "Extract the last expression in catch body as fallback value.
   Returns the string form, or nil."
  [_body-str body-sexprs]
  (when (seq body-sexprs)
    (let [last-expr (last body-sexprs)]
      ;; Simple fallback: literal or symbol (not a complex form)
      (when (or (nil? last-expr)
                (string? last-expr)
                (number? last-expr)
                (keyword? last-expr)
                (boolean? last-expr)
                (symbol? last-expr)
                (vector? last-expr)
                (map? last-expr)
                (set? last-expr))
        (pr-str last-expr)))))

(defn- contains-symbol?
  "True if `form` contains a free reference to symbol `sym` anywhere in its
   tree. Walks lists, vectors, maps, sets. Used to detect when a derived
   fallback expression references the catch-clause exception binding —
   which would compile-fail after rewrite to (rescue/rescue-log/guard …)
   since those macros use a gensym for their internal catch."
  [form sym]
  (cond
    (and (symbol? form) (= form sym)) true
    (coll? form) (boolean (some #(contains-symbol? % sym) form))
    :else false))

(defn classify-try-catch
  "Classify a single catch clause for hive-dsl rewrite.

   Returns {:kind kw :confidence float :details map}"
  [{:keys [class binding body-str body-sexprs]} try-body-sexprs]
  (let [is-exception?  (= 'Exception class)
        is-throwable?  (= 'Throwable class)
        is-underscore? (or (= '_ binding) (= binding '_))
        has-log?       (some log-call? body-sexprs)
        nil-body?      (nil-body? body-str body-sexprs)
        result-body?   (result-wrapping? body-sexprs)
        try-result?    (result-wrapping? try-body-sexprs)
        result-map?    (and (or is-exception? is-throwable?)
                            (symbol? binding)
                            (not is-underscore?)
                            (result-map-body? body-sexprs binding))
        fallback       (extract-fallback body-str body-sexprs)
        ;; Safety gate: if the named exception binding (e, ex, etc.) is
        ;; referenced inside the catch body or the derived fallback, ANY
        ;; rewrite to rescue/rescue-log/guard breaks scope (those macros
        ;; rebind the throwable as a gensym). Force :needs-review.
        binding-leak?  (and (symbol? binding)
                            (not is-underscore?)
                            (some #(contains-symbol? % binding) body-sexprs))]
    (cond
      ;; Silent swallow: (catch Exception _ nil) or (catch Exception _ )
      (and (or is-exception? is-throwable?) nil-body?)
      {:kind       :rescue
       :confidence 0.9
       :details    {:fallback "nil" :reason "silent swallow — catch with nil body"}}

      ;; Result-map catch: {:ok false :error (.getMessage e)}
      ;; Mechanical wrap-exception-as-Result pattern — try-effect* candidate.
      result-map?
      {:kind       :try-result
       :confidence 0.85
       :details    {:binding (str binding)
                    :reason (str "exception wrapped as result-map — "
                                 "try-effect* candidate (category TODO)")}}

      ;; Result pattern: try body returns (ok ...), catch returns (err ...)
      (and try-result? result-body?)
      {:kind       :try-effect
       :confidence 0.9
       :details    {:reason "Result-returning try/catch — try-effect candidate"}}

      ;; Exception-binding leak: catch body references the bound exception.
      ;; Cannot safely rewrite without losing the binding. Defer to human.
      binding-leak?
      {:kind       :needs-review
       :confidence 0.0
       :details    {:reason (str "catch body references exception binding `"
                                 binding "` — rescue/rescue-log/guard would "
                                 "lose this scope; manual review required")}}

      ;; Log + fallback: (catch Exception e (log/warn ...) fallback)
      (and is-exception? has-log? fallback)
      {:kind       :rescue-log
       :confidence 0.85
       :details    {:fallback fallback :reason "log + fallback pattern"}}

      ;; Generic catch with simple fallback
      (and (or is-exception? is-throwable?) is-underscore? fallback)
      {:kind       :rescue
       :confidence 0.9
       :details    {:fallback fallback :reason "generic catch with fallback"}}

      ;; Typed catch (not Exception/Throwable) with fallback
      (and (not is-exception?) (not is-throwable?) fallback)
      {:kind       :guard
       :confidence 0.85
       :details    {:catch-class (str class) :fallback fallback
                    :reason (str "typed catch " class " — guard candidate")}}

      ;; Everything else
      :else
      {:kind       :needs-review
       :confidence 0.0
       :details    {:reason "complex catch logic — manual review required"}})))

(defn classification->certificate
  "The try-catch classifier's verdict, re-expressed in the certificate algebra.

   `:needs-review` becomes a :needs-review VERDICT — the same human gate the
   classifier already enforced by hand (binding-leak, complex catch logic), now
   stated in the algebra so the shared gate refuses it instead of each caller
   re-implementing the check.

   Every other kind is :unknown at tier :none. This is the honest reading: the
   classifier is a HEURISTIC, and confidence is not a witness. A 0.9-confidence
   guess that (catch Exception _ nil) means `rescue` is still not a proof that
   the rewrite preserves behaviour — only a rung can say that. Confidence is
   carried as evidence, never as a tier."
  [{:keys [kind confidence details]}]
  {:tier        :none
   :verdict     (if (= :needs-review kind) :needs-review :unknown)
   :obligations #{}
   :anchors     #{}
   :evidence    {:classifier :try-catch
                 :kind       kind
                 :confidence confidence
                 :details    details}})

(malli.core/=> classification->certificate
               [:=> [:cat cert/Classification] cert/Certificate])

;; =============================================================================
;; Suggestion Generation
;; =============================================================================

(defn suggest-rewrite
  "Generate a rewrite suggestion from classification + match data.
   When enclosing-fn is provided, auto-derives error category for :try-result.
   The :try-result branch carries :notes flagging the auto-derived/placeholder
   error category for human review before the suggestion is applied."
  ([data classification] (suggest-rewrite data classification nil))
  ([{:keys [try-body-str]} {:keys [kind details]} enclosing-fn]
   (let [body     (or try-body-str "")
         category (if enclosing-fn
                    (keyword (str enclosing-fn "-failed"))
                    :TODO-category)]
     (case kind
       :rescue
       {:new-body   (render/render-form
                     (list 'rescue (render/raw (str (:fallback details))) (render/raw body)))
        :confidence (:confidence details 0.9)
        :kind       :rescue
        :reason     (:reason details)}

       :rescue-log
       {:new-body   (render/render-form
                     (list 'rescue-log (or enclosing-fn "<label>")
                           (render/raw (str (:fallback details))) (render/raw body)))
        :confidence 0.85
        :kind       :rescue-log
        :reason     (:reason details)}

       :guard
       {:new-body   (render/render-form
                     (list 'guard (render/raw (str (:catch-class details)))
                           (render/raw (str (:fallback details))) (render/raw body)))
        :confidence 0.85
        :kind       :guard
        :reason     (:reason details)}

       :try-effect
       {:new-body   (render/render-form (list 'try-effect (render/raw body)))
        :confidence 0.9
        :kind       :try-effect
        :reason     (:reason details)}

       :try-result
       {:new-body   (render/render-form (list 'r/try-effect* category (render/raw body)))
        :confidence 0.85
        :kind       :try-result
        :reason     (:reason details)
        :notes      (if enclosing-fn
                      (str "Auto-derived error category " category
                           " from the enclosing fn name; adjust if a more specific tag fits.")
                      "Replace the :TODO-category placeholder with a domain-specific error keyword before applying.")}

       ;; :needs-review
       {:new-body   nil
        :confidence 0.0
        :kind       :needs-review
        :reason     (:reason details)}))))

;; =============================================================================
;; File Scanner (public API)
;; =============================================================================

;; =============================================================================
;; Scanner Helpers (SLAP decomposition)
;; =============================================================================

(defn- read-source
  "Read file contents. Returns Result."
  [file]
  (if (str/blank? file)
    (r/err :scan/missing-file {:message "scan requires :file"})
    (let [source (r/rescue nil (slurp file))]
      (if source
        (r/ok source)
        (r/err :scan/unreadable {:message (str "Cannot read file: " file)})))))

(defn- parse-source
  "Parse source string into rewrite-clj zipper with position tracking."
  [source]
  (r/try-effect* :scan/parse-failed
    (z/of-string source {:track-position? true})))

(defn- defn-form?
  "True if zloc is a list beginning with defn or defn-."
  [zloc]
  (and zloc
       (= :list (z/tag zloc))
       (let [sym (safe-sexpr (z/down zloc))]
         (or (= 'defn sym) (= 'defn- sym)))))

(defn- find-enclosing-defn
  "Walk up from zloc to find enclosing (defn name ...) or (defn- name ...).
   Returns the function name as a string, or nil if not inside a defn."
  [zloc]
  (loop [loc (z/up zloc)]
    (cond
      (nil? loc)        nil
      (defn-form? loc)  (some-> (z/down loc) z/right safe-sexpr str)
      :else             (recur (z/up loc)))))

(defn- extract-try-body-sexprs
  "Extract sexpr forms from try body (everything before catch/finally)."
  [try-loc]
  (vec (keep safe-sexpr
         (take-while #(not (or (catch-form? %) (finally-form? %)))
                     (rest (zloc-children try-loc))))))

(defn- specific-err-taxonomy?
  "True if a catch body returns (err <kw> ...) / (r/err <kw> ...) carrying a
   specific keyword tag — a try-effect rewrite would discard that error contract."
  [body-sexprs]
  (boolean
    (some (fn [s]
            (and (list? s)
                 (let [head (first s)]
                   (and (or (= 'err head) (= 'r/err head))
                        (keyword? (second s))))))
          body-sexprs)))

(defn- classify-form
  "Classify a try/catch form. Returns {:kind :confidence :details}.
   A (finally ...) clause or multi-catch → :needs-review (a rescue/guard/
   try-effect rewrite would drop the finally / cannot merge catches). A
   Result-returning catch carrying a specific (err :kw ...) taxonomy also
   defers, since try-effect would discard that error contract."
  [data try-loc]
  (let [catches (:catches data)]
    (cond
      (:has-finally? data)
      {:kind :needs-review :confidence 0.0
       :details {:reason "try has a (finally …) clause — a rescue/guard/try-effect rewrite would drop it (resource-release loss); manual review required"}}

      (> (count catches) 1)
      {:kind :needs-review :confidence 0.0
       :details {:reason "multi-catch — manual review"}}

      :else
      (let [c              (first catches)
            classification (classify-try-catch c (extract-try-body-sexprs try-loc))]
        (if (and (= :try-effect (:kind classification))
                 (specific-err-taxonomy? (:body-sexprs c)))
          {:kind :needs-review :confidence 0.0
           :details {:reason "Result-returning try/catch whose catch carries a specific (err :kw …) taxonomy — try-effect would discard that error contract; manual review required"}}
          classification)))))

(defn- build-match
  "Assemble a match map from components."
  [file try-loc data classification suggestion enclosing-fn]
  (let [[line col] (z/position try-loc)]
    {:file           file
     :line           line
     :col            col
     :old-body-str   (z/string try-loc)
     :catches-count  (count (:catches data))
     :has-finally?   (:has-finally? data)
     :enclosing-fn   enclosing-fn
     :classification classification
     :suggestion     suggestion}))

(defn- analyze-try-form
  "Analyze a single try/catch zloc: detect → classify → suggest → assemble."
  [file try-loc]
  (when-let [data (detect-try-catch try-loc)]
    (let [classification (classify-form data try-loc)
          enclosing-fn   (find-enclosing-defn try-loc)
          suggestion     (suggest-rewrite data classification enclosing-fn)]
      (build-match file try-loc data classification suggestion enclosing-fn))))

(defn scan-file-for-try-catch
  "Walk a file, find all try/catch forms, classify and suggest rewrites.

   Input:  {:file str}
   Output: [{:file str :line int :col int
             :old-body-str str
             :catches-count int
             :enclosing-fn str-or-nil
             :classification {:kind :confidence :details}
             :suggestion {:new-body :confidence :kind :reason}}]
           or {:error str}"
  [{:keys [file]}]
  (let [result (r/let-ok [source   (read-source file)
                          zloc     (parse-source source)
                          try-locs (r/ok (walk-all-try-forms zloc))]
                 (r/ok (vec (keep (partial analyze-try-form file) try-locs))))]
    (if (r/ok? result)
      (:ok result)
      {:error (or (get-in result [:error :message])
                  (str (:error result)))})))

(malli.core/=> analyze-try-form [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] [:or :map :nil]])

(malli.core/=> build-match [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any :any :any :any :any] :map])

(malli.core/=> classification->certificate [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map] :map])

(malli.core/=> classify-try-catch [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map :any] :map])

(malli.core/=> contains-symbol? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :boolean])

(malli.core/=> log-call? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> message-call? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :boolean])

(malli.core/=> nil-body? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :boolean])

(malli.core/=> result-map-body? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :boolean])

(malli.core/=> specific-err-taxonomy? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

;; `detect-try-catch` answers the catch SHAPE, or nil when the location is not
;; a try form, so a caller tests rather than catches.
(malli.core/=> detect-try-catch [:=> [:cat [:maybe zs/Zloc]] [:maybe :map]])

;; A recipe scan-fn: review-only hits, never an applied edit.
(malli.core/=> scan-file-for-try-catch [:=> [:cat :map] [:sequential :map]])

;; {:new-body :confidence :kind :reason}. `:confidence` is the classifier's
;; self-report and rides as evidence; see schema.certificate for why it may
;; never be read as a tier.
(malli.core/=> suggest-rewrite
               [:function
                [:=> [:cat :map :map] [:maybe :map]]
                [:=> [:cat :map :map :any] [:maybe :map]]])
