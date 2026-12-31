;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; Copyright © 2024–2026 hive-knowledge authors.
;; This file is part of hive-shape.
;; See LICENSE.

(ns hive-shape.fs.ops
  "Direct file-level form read/write via rewrite-clj.

   Bypasses carto KG index entirely — used as:
   1. Fallback when carto index is empty/missing but file path is known
   2. Ad-hoc single-file mode for /tmp scratch and out-of-project files

   All operations are pure file IO + rewrite-clj; no event dispatch,
   no KG edges, no project-root requirement."
  (:require [hive-shape.fs.source-exts :as ext]
            [hive-shape.core :as structural]
            [hive-shape.edit.operation :as edit-op]
            [hive-shape.edit.raw-splice :as raw-splice]
            [hive-shape.parse.diagnostic :as diagnostic]
            [hive-shape.parse.forms :as pforms]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.rewrite.suggestions :as sug]
            [hive-dsl.result :as result]
            [clojure.string :as str]
            [clojure.edn :as edn]
            [hive-shape.fs.project-edn :as pcfg]
            [hive-shape.schema.index-roots :as idx-schema]
            [malli.core :as m]
            [hive-shape.validate :as validate]
            [hive-shape.schema.fs :as fs-schema]
            [hive-shape.schema.fs-io :as io-schema]
            [hive-shape.fs.port :as fs-port]
            [hive-shape.fs.roots :as roots]
            [hive-shape.edit.guard :as guard]
            [hive-shape.lang.registry :as registry]
            [hive-shape.fs.judge :as judge]))

(declare ns->file-candidates deps-edn->roots read-deps-edn carto-source-roots lsp-source-paths expand-root expand-roots merge-index-roots resolve-index-roots discover-source-roots resolve-ns-to-file guess-project-dir)

;; =============================================================================
;; QN Parsing
;; =============================================================================

(defn parse-qn
  "Compatibility tuple projection over shared lexical address parsing.

   Returns [namespace name], optionally followed by the raw discriminator.
   Non-string or unqualified input returns nil. Empty lexical segments remain
   visible for backward compatibility; semantic parse-anchor rejects them."
  [qn]
  (when (string? qn)
    (when-let [{:keys [qualified? namespace name discriminator]}
               (anchor/anchor-parts qn)]
      (when qualified?
        (cond-> [namespace name]
          discriminator (conj discriminator))))))

;; =============================================================================
;; NS → File Resolution (no KG, no project root required)
;; =============================================================================

;; =============================================================================
;; Direct Form Read (no KG)
;; =============================================================================

(defn read-form-file
  "Read a form directly from a file via rewrite-clj.
   No KG, no carto index, no project root needed.

   Input:  {:file str, :qn str} — file is absolute path, qn is 'ns/fn' or just 'fn'
   Output: {:qn str :file str :line int :col int :content str :mode :single-file}
           or {:error str} (error includes 'Did you mean: ...?' hint when
           the file parses cleanly and near-matches exist for fn-name)"
  [{:keys [file qn]}]
  (let [fn-name (or (second (parse-qn qn)) qn)]
    (if (str/blank? fn-name)
      {:error "Provide qn — a qualified name like ns/fn-name or bare fn-name"}
      ;; Resolve via the FULL qn (carries any ::dispatch) so a dispatch-qualified
      ;; defmethod read returns that specific form, not the first same-named one.
      (let [result      (structural/extract-form {:file file :name qn})
            form-found? (and result (not (:error result)))]
        (if form-found?
          {:qn        qn
           :file      file
           :line      (:start-line result)
           :col       1
           :content   (:form-str result)
           :end-line  (:end-line result)
           :type      (:type result)
           :mode      :single-file
           :kg-available? false
           :callers   []
           :callees   []
           :implements []}
          ;; Form not found — enrich error with near-match suggestions.
          ;; Pull the full outline, hand the list to suggestions, append
          ;; "Did you mean: ...?" when something plausible exists.
          (let [outline     (structural/outline {:file file})
                forms       (:forms outline)
                hint        (when (and (seq forms) (nil? (:error outline)))
                              (sug/suggest-form-name fn-name forms))
                hint-suffix (when (and hint (not (str/blank? hint)))
                              (str ". " hint))
                base-err    (or (:error result)
                                (str "No form named '" fn-name "' found in " file))]
            {:error (str base-err
                         hint-suffix
                         ". Hint: try passing :file for single-file mode, "
                         "or run `codebase-map scan` to populate the KG.")
             :mode  :single-file}))))))

(defn read-all-forms-by-name
  "Return ALL top-level forms in `file` whose :name matches (fn-part of) qn,
   preserving source order. When qn carries a `::dispatch` suffix, only the
   defmethod whose dispatch literal matches is returned.

   Forms that only REFER to the name — a function schema, a spec, anything a
   registered `:reference` grammar names (`pforms/definition-form?`) — define
   nothing and are never returned, so a by-name read or edit cannot see one as
   a candidate for the name it merely constrains.

   Input:  {:file str :qn str}  — file absolute, qn is 'ns/fn', bare 'fn', or
                                   'ns/fn::dispatch'
   Output: {:forms [{:qn str :file str :line int :end-line int
                     :form-text str :type kw :name str :dispatch str|nil}]}
           or {:error str} when file unreadable / no form found / invalid input.

   Sorted ascending by :line. Empty :forms is never returned — an empty
   result becomes an :error."
  [{:keys [file qn]}]
  (let [parsed   (parse-qn qn)
        fn-name  (or (second parsed) qn)
        dispatch (nth parsed 2 nil)]
    (cond
      (str/blank? file)    {:error "Provide :file — absolute path"}
      (str/blank? fn-name) {:error "Provide :qn — ns/fn or bare fn-name"}
      :else
      (let [outline (structural/outline {:file file})]
        (if (:error outline)
          {:error (str "Cannot read outline for " file ": " (:error outline))}
          (let [name-s  (str fn-name)
                matches (->> (:forms outline)
                             (filter (fn [f] (= name-s (:name f))))
                             (filter pforms/definition-form?)
                             (filter (fn [f] (or (nil? dispatch)
                                                 (pforms/dispatch-match? dispatch (:dispatch f)))))
                             (sort-by :line)
                             vec)]
            (if (empty? matches)
              {:error (str "No form named '" fn-name "' in " file)}
              {:forms (mapv (fn [f]
                              {:qn        qn
                               :file      file
                               :line      (:line f)
                               :end-line  (:end-line f)
                               :form-text (:body-str f)
                               :type      (:type f)
                               :name      (:name f)
                               :dispatch  (:dispatch f)})
                            matches)})))))))

(defn ambiguous-form-guard
  "Data-safety guard for whole-form write/delete keyed by NAME.

   Resolution cases (op is a label like \"write-form\" for the message):
   - qn carries a `::dispatch`: require exactly one defmethod whose dispatch
     matches. Zero matches → {:reason :dispatch-not-found} (a name-keyed edit
     would fall back to the defmulti / first same-named form and clobber it).
     More than one → {:reason :ambiguous-form}. Exactly one → nil (safe).
   - qn has no dispatch: more than one same-named top-level form (a
     defmulti + its defmethods, several defmethods, or an accidental
     redefinition) → {:reason :ambiguous-form}, else nil.

   Returns nil (safe to proceed) or {:error str :reason kw :candidates [...]}.
   Callers MUST skip this in inline-patch mode: target-line/target-col
   already disambiguate by coordinate."
  [{:keys [file qn op]}]
  (let [parsed    (parse-qn qn)
        fn-name   (or (second parsed) qn)
        dispatch  (nth parsed 2 nil)
        base-qn   (if (and (first parsed) (second parsed))
                    (str (first parsed) "/" (second parsed))
                    (str fn-name))
        family    (:forms (read-all-forms-by-name {:file file :qn base-qn}))
        cand-line (fn [f]
                    (let [head (-> (or (:form-text f) "") str/split-lines first str/trim)
                          head (if (> (count head) 80) (str (subs head 0 80) " …") head)]
                      (str "  " (name (or (:type f) :form)) " @ line " (:line f)
                           (when (:dispatch f) (str " [" (:dispatch f) "]")) ": " head)))
        cand-data (fn [fs] (mapv #(select-keys % [:type :name :line :end-line :dispatch]) fs))]
    (cond
      (empty? family) nil

      dispatch
      (let [matching (filterv #(pforms/dispatch-match? dispatch (:dispatch %)) family)]
        (cond
          (= 1 (count matching)) nil

          (empty? matching)
          {:error      (str (or op "edit") " refused — dispatch '" dispatch "' of qn '" qn
                            "' matched no defmethod of '" base-qn "' in " file
                            ". A name-keyed " (or op "edit") " would fall back to the"
                            " defmulti / first same-named form and clobber it. Candidates:\n"
                            (str/join "\n" (map cand-line family))
                            "\nCheck the dispatch value, or use inline-patch (target-line + target-col).")
           :reason     :dispatch-not-found
           :candidates (cand-data family)}

          :else
          {:error      (str (or op "edit") " refused — dispatch '" dispatch "' of qn '" qn
                            "' matched " (count matching) " defmethods in " file
                            ". Disambiguate with inline-patch (target-line + target-col).")
           :reason     :ambiguous-form
           :candidates (cand-data matching)}))

      :else
      (when (> (count family) 1)
        {:error      (str (or op "edit") " refused — qn '" qn "' resolves to "
                          (count family) " same-named top-level forms in " file
                          ". A whole-form " (or op "edit")
                          " by name would clobber the first match"
                          " (defmulti/defmethod family or a redefinition)."
                          " Candidates:\n"
                          (str/join "\n" (map cand-line family))
                          "\nDisambiguate with inline-patch (target-line + target-col)"
                          " to edit one specific form by coordinate.")
         :reason     :ambiguous-form
         :candidates (cand-data family)}))))

;; =============================================================================
;; Direct Form Write (no KG)
;; =============================================================================

(defn- ns-spec-loss-guard
  "Refuse a positional whole-form rewrite that would drop a :require / :import /
   :refer / alias the ns form at `line` currently declares.

   Input:  file str, line int, new-body str
   Output: {:error str :reason :ns-spec-loss :lost map} when specs would be
           lost, else nil — including when either side is not an ns form, so
           this is inert for every non-ns positional write."
  [file line new-body]
  (let [old (:form-str (structural/extract-form {:file file :line line}))]
    (when-let [lost (and old (validate/ns-spec-loss old new-body))]
      {:error (str "write-form refused — the replacement ns form drops "
                   (str/join ", "
                             (for [[k vs] lost]
                               (str (name k) " " (str/join ", " (map str vs)))))
                   ". Retyping a whole ns form loses specs silently. Use ns-edit "
                   "for require/import/refer changes, or pass "
                   ":allow-ns-spec-loss? true to declare the removal.")
       :reason :ns-spec-loss
       :lost   lost})))

(defn write-form-file
  "Write (replace) a form directly in a file via rewrite-clj splice.
   No KG, no event dispatch, no carto propagation.

   Three modes:
   - Top-level replace (default): replaces the whole form identified by qn.
   - Inline patch: when BOTH :target-line and :target-col are supplied,
     navigates to the sexp at that position inside the qn form and
     replaces only that subtree. The top-level form is still the unit
     of file write; the caller only specifies the inner replacement.
     :new-body must contain exactly one form in inline-patch mode.
   - Positional (:target-line, blank qn): replaces the whole top-level
     form at :target-line regardless of name — the only path that can
     address a NAMELESS form (e.g. a bare (m/=> subj …) schema satellite).

   Input:  {:file str, :qn str, :new-body str, :preview? bool,
            :render-fn (fn splice base -> map)
            :target-line int?     ; optional — inline-patch / positional mode
            :target-col  int?     ; optional — inline-patch mode
            :allow-ns-spec-loss? bool}  ; optional — see the ns refusal below
   Output (normal):
     {:ok true :qn str :file str :replaced-lines [s e] :mode :single-file
      :sub-form? bool?}
     plus :unchanged? true when the splice was byte-identical to the file, in
     which case NO spit happened — write skipped so external watchers see no
     phantom modification. A caller counting writes must not count these.
     The two WHOLE-FORM modes (top-level replace and positional) additionally
     carry :form-count int and :multi-form? bool — how many top-level forms
     :new-body spliced into the one replaced slot. Inline patch carries
     neither: it replaces one inner sexp and admits exactly one form.
   Output (preview? true — no disk write):
     If :render-fn supplied → (render-fn splice base).
     Else → legacy shape:
       {:ok true :qn str :file str :replaced-lines [s e] :mode :single-file
        :preview? true :new-content str :old-form-str str :new-form-str str
        :sub-form? bool? :old-sub-str str? :new-sub-str str?}
       plus the same :form-count / :multi-form? on the whole-form modes.
   Error:
     {:error str}
     A whole-form write aimed at a defprotocol method is REFUSED with a richer
     shape — {:error str :reason :nested-member :member {:type :name :parent
     :line}} — so a caller can re-issue it as an inline-patch at :line.
     A POSITIONAL write whose target is an ns form and whose :new-body drops a
     :require / :import / :refer / alias that form declares is REFUSED with
     {:error str :reason :ns-spec-loss :lost {kw [sym]}}. Pass
     :allow-ns-spec-loss? true to declare the removal, or use ns-edit, which
     edits specs without retyping the form.

   Preview mode is idempotent: repeated calls yield identical output and
   never touch the filesystem."
  [{:keys [file qn new-body preview? render-fn target-line target-col
           allow-ns-spec-loss?]}]
  (let [fn-name      (or (second (parse-qn qn)) qn)
        inline-patch? (and target-line target-col)
        ns-loss-err  (when (and (str/blank? fn-name) target-line
                                (not allow-ns-spec-loss?)
                                (not (str/blank? new-body)))
                       (ns-spec-loss-guard file target-line new-body))]
    (cond
      ns-loss-err ns-loss-err

      ;; Positional: no qn — replace the whole top-level form at :target-line.
      (and (str/blank? fn-name) target-line)
      (if (str/blank? new-body)
        {:error "Provide new-body — the replacement form source string"}
        (let [splice (structural/splice-form-at
                      (cond-> {:file file :line target-line :new-body new-body}
                        target-col (assoc :col target-col)))]
          (if (:error splice)
            {:error (:error splice)}
            (let [base {:ok             true
                        :qn             qn
                        :file           file
                        :replaced-lines (:replaced-lines splice)
                        :form-count     (:form-count splice)
                        :multi-form?    (:multi-form? splice)
                        :mode           :single-file}]
              (if preview?
                (if render-fn
                  (render-fn splice base)
                  (assoc base
                         :preview?     true
                         :new-content  (:new-content splice)
                         :old-form-str (:old-form-str splice)
                         :new-form-str (:new-form-str splice)))
                (let [unchanged? (= (:new-content splice) (fs-port/read-file file))]
                  (if unchanged?
                    (assoc base :unchanged? true)
                    (result/rescue-log
                     "write-form-file/spit"
                     {:error (str "Failed to write file: " file)}
                     (fs-port/write-file! file (:new-content splice))
                     base))))))))

      (str/blank? fn-name)
      {:error "Provide qn — a qualified name like ns/fn-name or bare fn-name"}

      (str/blank? new-body)
      {:error "Provide new-body — the replacement form source string"}

      (and (or target-line target-col) (not inline-patch?))
      {:error "Inline-patch mode requires BOTH :target-line and :target-col"}

      :else
      ;; Resolve via the FULL qn (carries any `::dispatch` discriminator) so a
      ;; dispatch-qualified defmethod splices the right form, not the first
      ;; same-named one (the defmulti).
      (let [form-data (structural/extract-form {:file file :name qn})]
        (if (or (:error form-data) (nil? form-data))
          {:error (str "Cannot locate form '" fn-name "' in " file
                       (when (:error form-data) (str ": " (:error form-data))))}
          (cond
            inline-patch?
            ;; Bound-check: target-line must fall inside the resolved qn form.
            ;; Protects against accidentally patching a sibling form.
            (let [start (:start-line form-data)
                  end   (:end-line form-data)]
              (if-not (<= start target-line end)
                {:error (str "target-line " target-line " outside form '" fn-name
                             "' (lines " start "-" end ")")}
                (let [splice (structural/splice-sexp-at
                              {:file        file
                               :target-line target-line
                               :target-col  target-col
                               :new-body    new-body})]
                  (if (:error splice)
                    (select-keys splice [:error :reason :key :value-target])
                    (let [base {:ok             true
                                :qn             qn
                                :file           file
                                :replaced-lines (:replaced-lines splice)
                                :replaced       (let [s (str (:old-sub-str splice))]
                                                  (if (> (count s) 240)
                                                    (str (subs s 0 240) " …")
                                                    s))
                                :mode           :single-file
                                :sub-form?      true
                                :target-line    target-line
                                :target-col     target-col}]
                      (if preview?
                        (if render-fn
                          (render-fn splice base)
                          (assoc base
                                 :preview?     true
                                 :new-content  (:new-content splice)
                                 :old-form-str (:old-form-str splice)
                                 :new-form-str (:new-form-str splice)
                                 :old-sub-str  (:old-sub-str splice)
                                 :new-sub-str  (:new-sub-str splice)))
                        ;; Idempotent: skip spit when content is byte-identical
                        ;; so external readers don't see a phantom file-modified
                        ;; event.
                        (let [unchanged? (= (:new-content splice) (fs-port/read-file file))]
                          (if unchanged?
                            (assoc base :unchanged? true)
                            (result/rescue-log
                             "write-form-file/spit"
                             {:error (str "Failed to write file: " file)}
                             (fs-port/write-file! file (:new-content splice))
                             base)))))))))

            (= :defprotocol-method (:type form-data))
            ;; A defprotocol method is NESTED; a whole-form replace would
            ;; clobber the entire enclosing defprotocol (data loss). Force the
            ;; surgical path. (inline-patch is handled above and is allowed.)
            {:error  (str "write-form refused — '" fn-name "' is a defprotocol method "
                          "nested in protocol '" (:parent form-data) "'. A whole-form "
                          "write would replace the entire enclosing defprotocol. Edit "
                          "the method with inline-patch (target-line " (:start-line form-data)
                          " + target-col), or rewrite the whole defprotocol by its name.")
             :reason :nested-member
             :member {:type :defprotocol-method :name (:name form-data)
                      :parent (:parent form-data) :line (:start-line form-data)}}

            :else
            (if-let [amb (ambiguous-form-guard {:file file :qn qn :op "write-form"})]
              amb
              (let [splice (structural/splice-form-at
                            {:file file :line (:start-line form-data) :new-body new-body})]
                (if (:error splice)
                  {:error (:error splice)}
                  (let [base {:ok             true
                              :qn             qn
                              :file           file
                              :replaced-lines (:replaced-lines splice)
                              :form-count     (:form-count splice)
                              :multi-form?    (:multi-form? splice)
                              :mode           :single-file}]
                    (if preview?
                      (if render-fn
                        (render-fn splice base)
                        (assoc base
                               :preview?     true
                               :new-content  (:new-content splice)
                               :old-form-str (:old-form-str splice)
                               :new-form-str (:new-form-str splice)))
                      ;; Idempotent: skip spit when content is byte-identical
                      ;;.
                      (let [unchanged? (= (:new-content splice) (fs-port/read-file file))]
                        (if unchanged?
                          (assoc base :unchanged? true)
                          (result/rescue-log
                           "write-form-file/spit"
                           {:error (str "Failed to write file: " file)}
                           (fs-port/write-file! file (:new-content splice))
                           base))))))))))))))

;; =============================================================================
;; NS :require insertion (idempotent)
;; =============================================================================

(defn ensure-require-in-file
  "Idempotently add a :require to a file's ns form and write to disk.
   Safe to call repeatedly — no-op when already required.

   Input:  {:file str, :ns str, :as str|nil, :refer [str]|nil}
   Output: {:ok true :file str :changed? bool :reason str}
           or {:error str}"
  [{:keys [file ns as refer]}]
  (cond
    (str/blank? file)
    {:error "Provide :file"}

    (str/blank? ns)
    {:error "Provide :ns — namespace to require"}

    :else
    (let [result (structural/ensure-require
                  {:file file :ns ns :as as :refer refer})]
      (if (:error result)
        result
        (do
          (when (:changed? result)
            (fs-port/write-file! file (:new-content result)))
          {:ok       true
           :file     file
           :ns       ns
           :changed? (boolean (:changed? result))
           :reason   (:reason result)})))))

;; =============================================================================
;; ns-edit: add/remove/rename require + import + refer
;; =============================================================================

(defn ns-edit-file
  "Edit ns form on disk via structural/ns-edit. Writes if changed and not preview.

   Input:  same as structural/ns-edit + optional :preview? bool
   Output: {:ok true :file str :op kw :changed? bool :reason str
            :new-content str?}  ; new-content included when :preview? or :changed?
           or {:error str}"
  [{:keys [file op preview?] :as params}]
  (cond
    (str/blank? file)
    {:error "Provide :file"}

    (nil? op)
    {:error "Provide :op"}

    :else
    (let [result (structural/ns-edit (assoc params :file file))]
      (if (:error result)
        result
        (let [base {:ok       true
                    :file     file
                    :op       op
                    :changed? (boolean (:changed? result))
                    :reason   (:reason result)}]
          (cond
            preview?
            (assoc base :preview? true :new-content (:new-content result))

            (:changed? result)
            (do (fs-port/write-file! file (:new-content result))
                base)

            :else base))))))

;; =============================================================================
;; Direct Form Insert (no KG)
;; =============================================================================

(defn insert-form-file
  "Insert new top-level content into a file via rewrite-clj.
   No KG, no carto index, no project root needed.

   Input:  {:file str, :new-body str, :after str|nil, :before str|nil,
            :preview? bool, :render-fn (fn insert-result base -> map)}
   Output (normal):
     {:ok true :file str :insert-line int :new-form-str str
      :form-count int :multi-form? bool :mode :single-file}
   Output (preview? true — no disk write):
     {:ok true :file str :insert-line int :mode :single-file
      :preview? true :new-content str :new-form-str str}
   Error:
     {:error str}

   Nothing is written when the underlying insert is refused — an
   unparseable source file is reported rather than appended to."
  [{:keys [file new-body after before preview? render-fn]}]
  (cond
    (str/blank? new-body)
    {:error "Provide :new-body — the form source to insert"}

    (str/blank? file)
    {:error "Provide :file — absolute path to target file"}

    :else
    (let [insert-result (structural/insert-form
                         {:file file :new-body new-body
                          :after after :before before})]
      (if (:error insert-result)
        insert-result
        (let [base {:ok           true
                    :file         file
                    :insert-line  (:insert-line insert-result)
                    :new-form-str (:new-form-str insert-result)
                    :form-count   (:form-count insert-result)
                    :multi-form?  (:multi-form? insert-result)
                    :mode         :single-file}]
          (if preview?
            (if render-fn
              (render-fn insert-result base)
              (assoc base
                     :preview?    true
                     :new-content (:new-content insert-result)))
            (result/rescue-log
             "insert-form-file/spit"
             {:error (str "Failed to write file: " file)}
             (fs-port/write-file! file (:new-content insert-result))
             base)))))))

;; =============================================================================
;; Direct Form Delete (no KG)
;; =============================================================================

(defn delete-form-file
  "Delete a top-level form from a file via rewrite-clj.
   No KG, no carto index, no project root needed.

   Three modes:
   - By name (default): deletes the form identified by qn. A qn resolving to
     >1 same-named top-level form is REFUSED (:ambiguous-form) to avoid
     clobbering a defmulti/defmethod family or a redefinition.
   - Coordinate (:target-line + qn): deletes the single same-named top-level
     form whose line span covers :target-line, bypassing the ambiguity guard.
   - Positional (:target-line, blank qn): deletes the top-level form at
     :target-line regardless of name — the only path that can address a
     NAMELESS form (e.g. a bare (m/=> subj …) schema satellite).

   Input:  {:file str, :qn str, :preview? bool, :target-line int?}
   Output (normal):
     {:ok true :qn str :file str :deleted-source str :deleted-lines [s e]
      :type kw :name str :mode :single-file}
   Output (preview? true — no disk write):
     Same as normal PLUS {:preview? true :new-content str}
   Error:
     {:error str :reason kw}

   Idempotency: deleting a non-existent form returns
   {:error ... :reason :form-not-found} — never throws. Safe to retry."
  [{:keys [file qn preview? target-line]}]
  (let [fn-name (or (second (parse-qn qn)) qn)
        coord?  (some? target-line)
        finish  (fn [del]
                  (if (:error del)
                    del
                    (let [base {:ok             true
                                :qn             qn
                                :file           file
                                :deleted-source (:deleted-source del)
                                :deleted-lines  (:deleted-lines del)
                                :type           (:type del)
                                :name           (:name del)
                                :mode           :single-file}]
                      (if preview?
                        (assoc base :preview? true :new-content (:new-content del))
                        (result/rescue-log
                         "delete-form-file/spit"
                         {:error (str "Failed to write file: " file)
                          :reason :spit-failed}
                         (fs-port/write-file! file (:new-content del))
                         base)))))]
    (cond
      (str/blank? file)
      {:error "Provide :file — absolute path to target file" :reason :missing-file}

      ;; Positional: no qn — delete the top-level form at :target-line.
      (and (str/blank? fn-name) target-line)
      (finish (structural/delete-form {:file file :target-line target-line}))

      (str/blank? fn-name)
      {:error "Provide qn — a qualified name like ns/fn-name or bare fn-name"
       :reason :missing-qn}

      coord?
      ;; Coordinate mode: target-line disambiguates one of N same-named forms.
      (let [cands (:forms (read-all-forms-by-name {:file file :qn qn}))
            hit   (some (fn [f] (when (<= (:line f) target-line (:end-line f)) f))
                        cands)]
        (if-not hit
          {:error  (str "delete-form target-line " target-line
                        " covers no form named '" fn-name "' in " file
                        (when (seq cands)
                          (str " — same-named forms at lines "
                               (str/join ", " (map :line cands)))))
           :reason :target-line-miss}
          (finish (structural/delete-form
                   {:file file :name qn :target-line target-line}))))

      (= :defprotocol-method (:type (structural/extract-form {:file file :name qn})))
      ;; Nested defprotocol method — a whole-form delete would remove the entire
      ;; enclosing defprotocol. Refuse and point at the surgical path.
      (let [m (structural/extract-form {:file file :name qn})]
        {:error  (str "delete-form refused — '" fn-name "' is a defprotocol method "
                      "nested in protocol '" (:parent m) "'. Deleting it whole-form "
                      "would remove the entire enclosing defprotocol. Edit the "
                      "defprotocol by its name or use inline-patch instead.")
         :reason :nested-member})

      :else
      (if-let [amb (ambiguous-form-guard {:file file :qn qn :op "delete-form"})]
        amb
        (finish (structural/delete-form {:file file :name qn}))))))

(defmulti execute-edit-op!
  "Interpret one promoted EditOp at the filesystem boundary.

   EditOp closes the command vocabulary; this multimethod keeps effectful
   behavior open and independently replaceable from parsing and transaction
   orchestration."
  :adt/variant)

(defmethod execute-edit-op! :edit-op/write-form
  [op]
  (write-form-file (edit-op/arguments op)))

(defmethod execute-edit-op! :edit-op/insert-form
  [op]
  (insert-form-file (edit-op/arguments op)))

(defmethod execute-edit-op! :edit-op/delete-form
  [op]
  (delete-form-file (edit-op/arguments op)))

(defmethod execute-edit-op! :edit-op/ensure-require
  [op]
  (ensure-require-in-file (edit-op/arguments op)))

(defmethod execute-edit-op! :edit-op/ns-edit
  [op]
  (let [{:keys [ns-op] :as arguments} (edit-op/arguments op)]
    (ns-edit-file (-> arguments
                      (dissoc :ns-op)
                      (assoc :op ns-op)))))

(defn- foreign-verdict
  "A foreign tier's verdict on candidate `source`.

   The tier's entry is a SYMBOL, resolved here at CALL time, so hive-shape
   keeps its rule that a consumer reads the registry and never names a tier
   library. A tier that registered but cannot be resolved is refused rather
   than waved through: the file is certainly not Clojure, so falling back to
   the Clojure reader would refuse it anyway and blame the wrong parser.

   `opts` (e.g. {:input original}) is forwarded only to a tier whose `:verify`
   declares a second argument; a strictly one-arity `:verify` is called with
   `source` alone, so a tier that does not consume opts is never broken by an
   arity it did not declare. A tier's `:formatted` offer is carried out as
   `:lang/formatted` so a reporter can offer a format-then-retry."
  ([t source] (foreign-verdict t source nil))
  ([t source opts]
   (let [lang        (:language t)
         sym         (registry/entry lang [:verify])
         verify      (when sym
                       (try (requiring-resolve sym) (catch Throwable _ nil)))
         takes-opts? (boolean
                      (some (fn [al] (or (some #{'&} al) (>= (count al) 2)))
                            (:arglists (meta verify))))]
     (cond
       (nil? verify)
       {:valid? false
        :lang/language lang
        :lang/reason :verify-unavailable
        :error (str "the " (name lang) " tier names " (pr-str sym)
                    " for :verify, which does not resolve")}

       :else
       (let [v (try (if (and (seq opts) takes-opts?)
                      (verify source opts)
                      (verify source))
                    (catch Throwable e
                      {:error (or (ex-message e) (str e))
                       :reason :verify-threw}))]
         (if (:error v)
           (cond-> {:valid? false
                    :lang/language lang
                    :lang/reason (:reason v)
                    :error (:error v)}
             (:formatted v) (assoc :lang/formatted (:formatted v)))
           {:valid? true :lang/language lang}))))))

(defn source-verdict
  "Is `source` acceptable as the new contents of `file`?

   A file a foreign LangTier claims is judged by THAT tier; only a file no
   tier claims falls through to the Clojure reader.

   Gating every language on `clojure.tools.reader` did not make the write
   safe, it made it UNREACHABLE. A correct Python edit read as unparseable
   and was rolled back as `:post-splice-invalid`, so the one verb that writes
   arbitrary text into a file worked for exactly one language no matter how
   many tiers had been written. Routing it through the chain unblocks every
   tier at once rather than one per language.

   `:verify` is the right entry rather than a new one, because the TCK
   already defines it as the post-edit gate: every edit law asserts that the
   source an edit produced is source the tier's own `:verify` accepts. Using
   anything else here would gate writes by a rule no tier was proven against.

   PUBLIC because a consumer that reports on a write must report the same
   verdict that decided it. carto's raw-splice handler renders a diagnostic
   beside the outcome, and computing that with `diagnose-source` while the
   gate used a tier produced the confident nonsense this whole change is
   about: `Invalid symbol: b:.` printed against a perfectly good Python
   docstring, next to a write that had in fact succeeded.

   `opts` (optional) is forwarded to the tier's `:verify`. carto's raw-splice
   passes `{:input original}` so a tier can tell an INPUT that was already
   unclean from an edit that broke a clean file; the no-tier (Clojure) path
   ignores it. `:path file` is always added, so a tier whose verdict depends
   on project context (rustfmt's edition and rustfmt.toml) resolves it from
   the real location rather than from nowhere.

   -> {:valid? bool ...}, the shape `diagnose-source` answers in."
  ([file source] (source-verdict file source nil))
  ([file source opts]
   (let [t (registry/tier-for-path file)]
     (case (judge/verdict-judge {:path (str file) :tier t})
       :tier    (foreign-verdict t source (merge {:path (str file)} opts))
       :clojure (let [ordinary (diagnostic/diagnose-source source)
                      original (:input opts)
                      phel-prefix "#?(:phel (php/"
                      readable-prefix "#?(:phel (php/interop"
                      substitute #(str/replace % phel-prefix readable-prefix)]
                  (if (and (str/ends-with? (str file) ".cljc")
                           (string? original)
                           (str/includes? original phel-prefix)
                           (str/includes? source phel-prefix)
                           (not (:valid? ordinary))
                           (not (:valid? (diagnostic/diagnose-source original)))
                           (:valid? (diagnostic/diagnose-source (substitute original))))
                    (diagnostic/diagnose-source (substitute source))
                    ordinary))
       :text    judge/text-verdict))))

(m/=> source-verdict [:=> [:cat :string :string] :map])

(defn- raw-splice-file
  [{:keys [file] :as arguments}]
  (let [before (fs-port/read-file file)
        preview (raw-splice/splice-source before arguments)]
    (if (:error preview)
      preview
      (do
        (fs-port/write-file! file (:source preview))
        (let [readback (fs-port/read-file file)
              verdict (source-verdict file readback {:input before})]
          (if (:valid? verdict)
            {:ok true
             :file file
             :line-range (:line-range preview)
             :byte-range (:byte-range preview)
             :deleted-text (:deleted-text preview)
             :diagnostic verdict}
            (let [rollback-ok?
                  (result/rescue-log
                   "raw-splice/rollback" false
                   (fs-port/write-file! file before)
                   (= before (fs-port/read-file file)))
                  lang (:lang/language verdict)]
              ;; :reason stays :post-splice-invalid whoever judged the
              ;; candidate. It is the refusal callers already match on, and a
              ;; tier's own reason is detail about WHY, not a different
              ;; outcome; it rides along as :lang/reason in the diagnostic.
              {:error (if lang
                        (str "Raw splice left source the " (name lang)
                             " tier rejects; original restored")
                        "Raw splice left source unparseable; original restored")
               :reason :post-splice-invalid
               :diagnostic verdict
               :rollback-ok? rollback-ok?})))))))

(defmethod execute-edit-op! :edit-op/raw-splice
  [op]
  (raw-splice-file (edit-op/arguments op)))

(defmethod execute-edit-op! :default
  [op]
  {:error (str "No filesystem executor for edit op: " (edit-op/kind op))})

(defn- txn-op-error
  "Structural validation of a single transactional op map. Checks that
   :op is a supported EditOp kind, :file is a non-blank string naming an
   existing file, and op-specific required keys are present:
     :write-form     — :new-body, plus :qn unless :target-line is given
     :insert-form    — :new-body
     :delete-form    — :qn unless :target-line is given
     :ensure-require — :ns
     :ns-edit        — :ns-op (the ns-edit sub-operation keyword)
   Returns nil when the op passes, else
   {:error str :reason :invalid-op :failed-op op-map}."
  [{:keys [op file qn new-body target-line ns ns-op
           new-text line-range byte-range] :as op-map}]
  (let [refuse   (fn [msg] {:error msg :reason :invalid-op :failed-op op-map})
        present? (fn [s] (and (string? s) (not (str/blank? s))))]
    (cond
      (not (edit-op/supported-kind? op))
      (refuse (str "Unknown op: " op))

      (not (present? file))
      (refuse (str "Op " op " requires :file — absolute path string"))

      (not (fs-port/exists? ^String file))
      (refuse (str "Op " op " target file does not exist: " file))

      (and (contains? #{:write-form :insert-form} op)
           (not (present? new-body)))
      (refuse (str "Op " op " requires :new-body"))

      (and (contains? #{:write-form :delete-form} op)
           (not (present? qn))
           (nil? target-line))
      (refuse (str "Op " op " requires :qn (or :target-line)"))

      (and (= op :ensure-require) (not (present? ns)))
      (refuse "Op :ensure-require requires :ns")

      (and (= op :ns-edit) (nil? ns-op))
      (refuse "Op :ns-edit requires :ns-op — the ns-edit sub-operation keyword")

      (and (= op :raw-splice) (not (string? new-text)))
      (refuse "Op :raw-splice requires string :new-text")

      (and (= op :raw-splice)
           (= (boolean line-range) (boolean byte-range)))
      (refuse "Op :raw-splice requires exactly one :line-range or :byte-range")

      :else nil)))

(defn- txn-snapshot
  "Read every file into a backup map. Returns {:backups {path content}}
   when every read succeeds, else
   {:error str :reason :snapshot-failed :failed-files [path ...]}."
  [files]
  (let [pairs  (mapv (fn [f]
                       [f (result/rescue-log
                           "txn/backup" ::backup-failed
                           (fs-port/read-file f))])
                     files)
        failed (into []
                     (comp (filter #(= ::backup-failed (second %)))
                           (map first))
                     pairs)]
    (if (seq failed)
      {:error        (str "Backup snapshot failed for: " (str/join ", " failed))
       :reason       :snapshot-failed
       :failed-files failed}
      {:backups (into {} pairs)})))

(defn- txn-rollback!
  "Restore every requested file from backups. Every restore is attempted;
   returns true only when all files had backups and all writes succeeded."
  [backups files]
  (->> files
       (mapv (fn [file]
               (if-let [backup (get backups file)]
                 (result/rescue-log
                  "txn/rollback" false
                  (fs-port/write-file! file backup)
                  true)
                 false)))
       (every? true?)))

(def ^:private source-oracle
  "The transactional guard's oracle, built once over the default dialect
   registry. Standing follows each dialect's own :dialect/syntax? flag."
  (guard/clojure-syntax-oracle))

(defn- guarded-execute-edit-op!
  "`execute-edit-op!` under the post-write source guard: an op that leaves its
   target unparseable is undone and reported as an error rather than committed.

   Before this, only :edit-op/raw-splice checked its own readback; the other
   five variants wrote with no post-condition at all.

   The guard is assembled per call, and reads the executor and the filesystem
   port through fns rather than captured values, so a redefined defmethod or
   port is seen by the very next op instead of by the next JVM."
  [op]
  (let [g (guard/source-guard source-oracle
                              (fn [f] (fs-port/read-file f))
                              (fn [f t] (fs-port/write-file! f t)))]
    ((guard/guarding g (fn [o] (execute-edit-op! o))) op)))

(defn- execute-transaction!
  "Execute promoted EditOps sequentially against a complete backup snapshot."
  [ops backups]
  (loop [remaining ops
         results   []
         touched   #{}]
    (if-let [op (first remaining)]
      (let [raw-op (edit-op/op-map op)
            file   (edit-op/target-file op)
            result (result/rescue-log
                    "txn/op"
                    {:error (str "Op threw: " (edit-op/kind op)
                                 " on " file)}
                    (guarded-execute-edit-op! op))]
        (if (:error result)
          (merge (select-keys result [:reason :diagnostic])
                 {:error           (:error result)
                  :failed-op       raw-op
                  :rollback-ok?    (txn-rollback! backups (conj touched file))
                  :partial-results results})
          (recur (rest remaining)
                 (conj results result)
                 (conj touched file))))
      {:ok true :results results :files-touched touched})))

;; =============================================================================
;; Transactional Write (atomic multi-op with rollback)
;; =============================================================================

(defn transactional-write!
  "Execute multiple structural edits sequentially with rollback on failure.

   Input: vector of raw op maps, each with:
     :op       — :write-form | :insert-form | :delete-form | :ensure-require |
                 :ns-edit | :raw-splice
     :file     — absolute path to an existing file
     + op-specific keys (e.g. :qn :new-body :after :before :target-line
     :target-col :ns :as :refer).
     :ns-edit ops carry their sub-operation under :ns-op. :raw-splice ops carry
     string :new-text and exactly one :line-range or :byte-range.

   Pre-flight, before any write:
     1. Validate every boundary map, then promote it to EditOp. Refusal:
          {:error str :reason :invalid-op :failed-op map}
     2. Snapshot every distinct target file. Refusal:
          {:error str :reason :snapshot-failed :failed-files [path ...]}
   Pre-flight does NOT dry-run edits; execution failure still triggers rollback.

   Output:
     {:ok true :results [per-op-result ...] :files-touched #{path ...}}
   Error during execution:
     {:error str :failed-op map :rollback-ok? bool :partial-results [...]}

   Rollback restores every previously successful target plus the failing target
   from the pre-transaction snapshot. Every restore is attempted."
  [ops]
  (if (empty? ops)
    {:ok true :results [] :files-touched #{}}
    (or (some txn-op-error ops)
        (let [edit-ops (mapv edit-op/promote ops)
              files    (distinct (map edit-op/target-file edit-ops))
              snapshot (txn-snapshot files)]
          (if (:error snapshot)
            snapshot
            (execute-transaction! edit-ops (:backups snapshot)))))))

;; =============================================================================
;; Fallback Resolution (ns→file when KG empty)
;; =============================================================================

(defn fallback-resolve
  "Attempt to resolve qn to file:line when carto KG has no entry.
   Uses ns→path heuristic + structural analysis.
   Returns {:file str :line int :form-text str} or nil."
  [qn scope]
  (when-let [[ns-part fn-name] (parse-qn qn)]
    (let [project-dir (guess-project-dir scope)
          file        (resolve-ns-to-file ns-part project-dir)]
      (when file
        (let [form-data (structural/extract-form {:file file :name fn-name})]
          (when (and form-data (not (:error form-data)))
            {:file      file
             :line      (:start-line form-data)
             :col       1
             :form-text (:form-str form-data)}))))))

(malli.core/=> ambiguous-form-guard [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map] [:or :map :nil]])

(malli.core/=> fallback-resolve [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] [:or :map :nil]])

(malli.core/=> ns-spec-loss-guard [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any :any] [:or :map :nil]])

(malli.core/=> read-all-forms-by-name [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map] :map])

(malli.core/=> read-form-file [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map] :map])

(malli.core/=> txn-snapshot [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :map])

(malli.core/=> parse-qn
               [:=> [:cat :any] [:maybe fs-schema/QnParts]])

(malli.core/=> write-form-file
               [:=> [:cat io-schema/WriteFormFileParams] io-schema/WriteFormFileResult])

(malli.core/=> insert-form-file
               [:=> [:cat io-schema/InsertFormFileParams] io-schema/InsertFormFileResult])

(malli.core/=> delete-form-file
               [:=> [:cat io-schema/DeleteFormFileParams] io-schema/DeleteFormFileResult])

(malli.core/=> ns-edit-file
               [:=> [:cat io-schema/NsEditFileParams] io-schema/NsEditFileResult])

(malli.core/=> ensure-require-in-file
               [:=> [:cat io-schema/EnsureRequireParams] io-schema/EnsureRequireResult])

(malli.core/=> transactional-write!
               [:=> [:cat io-schema/TxnOps] io-schema/TxnResult])

(def ns->file-candidates hive-shape.fs.roots/ns->file-candidates)

(def deps-edn->roots hive-shape.fs.roots/deps-edn->roots)

(def ^:private read-deps-edn hive-shape.fs.roots/read-deps-edn)

(def read-manifest hive-shape.fs.roots/read-manifest)

(def project-dir-of hive-shape.fs.roots/project-dir-of)

(def project-markers hive-shape.fs.roots/project-markers)

(def carto-source-roots hive-shape.fs.roots/carto-source-roots)

(def lsp-source-paths hive-shape.fs.roots/lsp-source-paths)

(def expand-root hive-shape.fs.roots/expand-root)

(def expand-roots hive-shape.fs.roots/expand-roots)

(def merge-index-roots hive-shape.fs.roots/merge-index-roots)

(def resolve-index-roots hive-shape.fs.roots/resolve-index-roots)

(def discover-source-roots hive-shape.fs.roots/discover-source-roots)

(def resolve-ns-to-file hive-shape.fs.roots/resolve-ns-to-file)

(def guess-project-dir hive-shape.fs.roots/guess-project-dir)
