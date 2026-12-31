;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.try-finally
  "Detect (try ... (finally ...)) forms and suggest rewrites to
   `with-open` or `hive-dsl.resource/with-resource`.

   Pure analysis — no file writes. Walks rewrite-clj zippers to
   find try/finally shapes, classifies the cleanup work in the
   finally clause, and proposes a structured rewrite suggestion.

   Heuristics:
   - Single `.close` in finally       → `with-open` rewrite   (conf 0.9)
   - Multiple cleanup calls           → `with-resource`       (conf 0.7)
   - Arbitrary non-cleanup finally    → :needs-review         (conf 0.0)

   Recognized cleanup methods:
     .close .shutdown .release .disconnect .destroy"
  (:require [hive-shape.schema.zip :as zs]
            [rewrite-clj.zip :as z]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-shape.rewrite.zip-forms
 :refer
 [safe-sexpr zloc-children try-form? catch-form? finally-form?]]
            [hive-shape.emit.render :as render]
            [malli.core]))

;; =============================================================================
;; Internal Helpers
;; =============================================================================

(def ^:private cleanup-methods
  "Java interop methods treated as resource cleanup."
  #{".close" ".shutdown" ".release" ".disconnect" ".destroy"})

(defn- cleanup-call?
  "True if zloc is a list like (.close x) where the method is a known
   cleanup method."
  [zloc]
  (and zloc
       (= :list (z/tag zloc))
       (let [head (some-> zloc z/down safe-sexpr)]
         (and (symbol? head)
              (cleanup-methods (str head))))))

(defn- extract-cleanup-call
  "Return {:method str :target str} for a (.close x) style call, or nil."
  [zloc]
  (when (cleanup-call? zloc)
    (let [head-loc   (z/down zloc)
          target-loc (some-> head-loc z/right)]
      {:method (z/string head-loc)
       :target (when target-loc (z/string target-loc))})))

(defn- walk-cleanup-calls
  "Collect every cleanup call inside `zloc` (DFS), returning a vec of
   {:method :target} maps. A non-cleanup list form short-circuits to
   `::non-cleanup` so the caller can classify the finally as impure."
  [zloc]
  (let [acc (volatile! [])
        non (volatile! false)]
    (loop [loc (some-> zloc z/down)]
      (when (and loc (not @non))
        (cond
          (cleanup-call? loc)
          (do (vswap! acc conj (extract-cleanup-call loc))
              (recur (z/right loc)))

          ;; Plain do/progn-ish wrapping — descend
          (and (= :list (z/tag loc))
               (= 'do (safe-sexpr (z/down loc))))
          (do (let [nested (walk-cleanup-calls loc)]
                (if (= ::non-cleanup nested)
                  (vreset! non true)
                  (vswap! acc into nested)))
              (recur (z/right loc)))

          ;; Any other list form in finally that isn't cleanup → non-cleanup
          (= :list (z/tag loc))
          (do (vreset! non true)
              nil)

          :else
          (recur (z/right loc)))))
    (if @non ::non-cleanup @acc)))

;; =============================================================================
;; Public API — detect-try-finally
;; =============================================================================

(defn detect-try-finally
  "Given a rewrite-clj zloc positioned at a (try ...) form, extract its
   shape.

   Returns:
     {:try-body-str     str
      :finally-body-str str
      :cleanup-calls    [{:method str :target str} ...]}

   or nil if zloc is not a try form with a finally clause."
  [zloc]
  (when (try-form? zloc)
    (r/rescue nil
      (let [children     (rest (zloc-children zloc)) ; drop 'try symbol
            finally-loc  (first (filter finally-form? children))
            ;; Body = everything between `try` and the first catch/finally
            body-locs    (take-while (fn [loc]
                                       (not (or (catch-form? loc)
                                                (finally-form? loc))))
                                     children)]
        (when finally-loc
          (let [finally-body-locs (rest (zloc-children finally-loc))
                cleanup-raw       (walk-cleanup-calls finally-loc)
                cleanups          (if (= ::non-cleanup cleanup-raw)
                                    []
                                    cleanup-raw)
                non-cleanup?      (= ::non-cleanup cleanup-raw)]
            {:try-body-str     (->> body-locs
                                    (map z/string)
                                    (str/join "\n"))
             :finally-body-str (->> finally-body-locs
                                    (map z/string)
                                    (str/join "\n"))
             :cleanup-calls    cleanups
             :non-cleanup?     non-cleanup?}))))))

;; =============================================================================
;; Public API — suggest-with-resource
;; =============================================================================

(defn- with-open-rewrite
  "Build a with-open suggestion. Takes the target symbol to close and
   the try body. Caller is responsible for threading the acquire expr."
  [target body-str]
  (render/render-form
   (list 'with-open [(symbol (str target)) (symbol "<acquire-expr>")]
         (render/raw body-str))))

(defn- with-resource-rewrite
  [cleanup-calls body-str]
  (let [targets  (->> cleanup-calls (map :target) distinct (str/join ", "))
        releases (map (fn [c] (render/raw (str "(" (:method c) " r)"))) cleanup-calls)
        form     (concat (list 'with-resource
                               [(symbol "<sym>") (symbol "<acquire-expr>")]
                               :release (concat (list 'fn ['r]) releases))
                         (list (render/raw body-str)))]
    (str ";; Multi-resource cleanup detected for: " targets "\n"
         (render/render-form form))))

(defn suggest-with-resource
  "Given the output of `detect-try-finally`, classify the finally clause
   and produce a rewrite suggestion.

   Returns:
     {:new-body   str
      :confidence 0.0-1.0
      :reason     str
      :kind       :with-open | :with-resource | :needs-review}"
  [{:keys [try-body-str cleanup-calls non-cleanup?] :as data}]
  (cond
    (nil? data)
    {:new-body   nil
     :confidence 0.0
     :reason     "not a try/finally form"
     :kind       :needs-review}

    non-cleanup?
    {:new-body   nil
     :confidence 0.0
     :reason     "finally block contains non-cleanup logic (e.g. logging, state mutation) — manual review required"
     :kind       :needs-review}

    (empty? cleanup-calls)
    {:new-body   nil
     :confidence 0.0
     :reason     "no recognized cleanup calls found in finally"
     :kind       :needs-review}

    (and (= 1 (count cleanup-calls))
         (= ".close" (:method (first cleanup-calls))))
    (let [target (:target (first cleanup-calls))]
      {:new-body   (with-open-rewrite target (or try-body-str ""))
       :confidence 0.9
       :reason     (str "single .close on " target " — idiomatic with-open candidate")
       :kind       :with-open})

    :else
    {:new-body   (with-resource-rewrite cleanup-calls (or try-body-str ""))
     :confidence 0.7
     :reason     (str (count cleanup-calls)
                      " cleanup calls ("
                      (str/join ", " (map :method cleanup-calls))
                      ") — with-resource candidate")
     :kind       :with-resource}))

;; =============================================================================
;; Public API — scan-file-for-finally
;; =============================================================================

(defn- walk-all-try-forms
  "DFS walk zloc collecting every (try ...) sub-form. Returns vec of zlocs."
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

(defn- detect-let-with-open-pattern
  "Recognize `(let [x (open-fn)] (try ... (finally (.close x))))`.
   If the parent of the try-loc is a let with a single binding whose name
   matches the cleanup target, return {:binding-sym str :acquire-expr str}
   to enrich the suggestion. Otherwise nil."
  [try-loc target-sym]
  (r/rescue nil
    (let [let-loc (some-> try-loc z/up)]
      (when (and let-loc
                 (= :list (z/tag let-loc))
                 (= 'let (safe-sexpr (z/down let-loc))))
        (let [bind-vec (some-> let-loc z/down z/right)]
          (when (and bind-vec (= :vector (z/tag bind-vec)))
            (let [pairs (->> (zloc-children bind-vec)
                             (partition-all 2))]
              (some (fn [[sym-loc val-loc]]
                      (when (and sym-loc val-loc
                                 (= target-sym (z/string sym-loc)))
                        {:binding-sym  (z/string sym-loc)
                         :acquire-expr (z/string val-loc)}))
                    pairs))))))))

(defn- enrich-with-let-binding
  "If suggestion is :with-open and the try-form is wrapped in a
   compatible let, substitute the `<acquire-expr>` placeholder with the
   actual binding form."
  [suggestion try-loc]
  (if (and (= :with-open (:kind suggestion))
           (:new-body suggestion))
    (let [target (-> suggestion :new-body
                     (->> (re-find #"\(with-open \[(\S+)"))
                     second)
          enriched (when target
                     (detect-let-with-open-pattern try-loc target))]
      (if enriched
        (update suggestion :new-body
                str/replace "<acquire-expr>" (:acquire-expr enriched))
        suggestion))
    suggestion))

(defn scan-file-for-finally
  "Walk a file, find all try/finally forms, return suggestions.

   Input:  {:file str}
   Output: [{:file str :line int :col int
             :old-body-str str :suggestion <suggest-with-resource out>}]
           or {:error str}"
  [{:keys [file]}]
  (if (str/blank? file)
    {:error "scan-file-for-finally requires :file"}
    (let [source (r/rescue nil (slurp file))]
      (if (nil? source)
        {:error (str "Cannot read file: " file)}
        (r/rescue
         {:error "scan failed"}
         (let [zloc      (z/of-string source {:track-position? true})
               try-locs  (walk-all-try-forms zloc)
               results   (->> try-locs
                              (keep (fn [try-loc]
                                      (when-let [data (detect-try-finally try-loc)]
                                        (let [[line col] (z/position try-loc)
                                              suggestion (-> data
                                                             suggest-with-resource
                                                             (enrich-with-let-binding try-loc))]
                                          {:file         file
                                           :line         line
                                           :col          col
                                           :old-body-str (z/string try-loc)
                                           :suggestion   suggestion}))))
                              vec)]
           results))))))

;; =============================================================================
;; Rich-comment test cases
;; =============================================================================

(comment
  ;; --- Case 1: Single .close → with-open suggestion ----------------------
  (let [src "(let [rdr (clojure.java.io/reader \"/tmp/x\")]
               (try
                 (slurp rdr)
                 (finally (.close rdr))))"
        root (rewrite-clj.zip/of-string src)
        try-loc (first (filter #'try-form? (tree-seq (constantly true)
                                                     #(iterate rewrite-clj.zip/next %)
                                                     root)))]
    ;; Simpler walk for REPL poking — scan via scan-file-for-finally in tests.
    (-> (detect-try-finally try-loc)
        suggest-with-resource))
  ;; => {:kind :with-open :confidence 0.9 ...}

  ;; --- Case 2: Multi-close → with-resource suggestion --------------------
  (let [src "(try
               (do-work a b)
               (finally
                 (.close a)
                 (.shutdown b)))"
        zloc (rewrite-clj.zip/of-string src)]
    (-> (detect-try-finally zloc)
        suggest-with-resource))
  ;; => {:kind :with-resource :confidence 0.7 ...}

  ;; --- Case 3: Non-cleanup finally (logging) → needs-review --------------
  (let [src "(try
               (compute)
               (finally
                 (log/info \"done\")
                 (metrics/increment :computes)))"
        zloc (rewrite-clj.zip/of-string src)]
    (-> (detect-try-finally zloc)
        suggest-with-resource))
  ;; => {:kind :needs-review :confidence 0.0 :reason "...non-cleanup..."}

  ;; --- Integration: scan a file on disk ----------------------------------
  (scan-file-for-finally
   {:file "/home/charlie/PP/hive/hive-mcp/src/hive_mcp/some_ns.clj"})
  )

(malli.core/=> extract-cleanup-call [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] [:or :map :nil]])

(malli.core/=> suggest-with-resource [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map] :map])

(malli.core/=> with-open-rewrite [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :string])

(malli.core/=> detect-try-finally [:=> [:cat [:maybe zs/Zloc]] [:maybe :map]])
(malli.core/=> scan-file-for-finally [:=> [:cat :map] [:sequential :map]])
