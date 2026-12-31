;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.nav.match
  "Pattern-matching / form extraction over Clojure source.

   Read-only. Uses parse.clj (pure) for rewrite-clj zipper walks, with
   a string-scan + paren-balance fallback when the reader chokes on
   broken source (useful mid-edit when the file doesn't fully parse).

   Public API:
   - extract-form    — by :name or :line
   - complexity      — per-form nesting / branch metrics + summary
   - search-forms    — pred-map structural search"
  (:require [hive-shape.nav :as nav]
            [hive-shape.parse :as parse]
            [clojure.string :as str]
            [hive-shape.log :as log]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.parse.forms :as pforms]
            [malli.core]
            [hive-shape.parse.diagnostic :as diag]
            [hive-shape.schema.nav :as nav-schema]
            [hive-shape.nav.dialect :as dialect]))

(def ^:private def-syms
  "Top-level definition symbols recognised by the broken-source fallback.
   Order matters for prefix scan — longer syms first to avoid partial
   matches (e.g. 'defn-' must beat 'defn')."
  ["defprotocol" "defrecord" "defmacro-" "defmacro" "defmethod"
   "defmulti" "defonce" "deftype" "defn-" "defn" "def"])

(defn- line-named-form-tail
  "Pure: when `line` starts `(<def-sym> <form-name>` with whitespace
   immediately after the name (or end-of-line), return the remainder of the
   line following the name — possibly the empty string. Returns nil when the
   line does not open such a form. No regex."
  [line form-name]
  (some (fn [sym]
          (let [prefix (str "(" sym " " form-name)
                plen   (count prefix)]
            (when (and (str/starts-with? line prefix)
                       (or (= plen (count line))
                           (Character/isWhitespace (.charAt ^String line plen))))
              (subs line plen))))
        def-syms))

(defn- first-token
  "Pure: first whitespace-delimited token of `s`, or nil when `s` is blank."
  [s]
  (first (remove str/blank? (str/split (str s) #"\s+"))))

(defn- read-head-sym
  "Pure: pull the first symbol token after `(` from a form string. Nil
   when the string doesn't start with an open paren."
  [s]
  (when (and s (str/starts-with? s "("))
    (let [body (subs s 1)
          end  (some (fn [i]
                       (when (Character/isWhitespace (.charAt ^String body i))
                         i))
                     (range (count body)))]
      (when end (subs body 0 end)))))

(defn- extract-form-by-name-fallback
  "String-scan + paren-balance fallback for extracting a named form from
   broken source. Used when rewrite-clj cannot parse mid-edit files.

   `form-name` accepts every shape `parse.forms/extract-form-by-name` does:
   a bare short name, a qualified name, an Anchor value, or a
   dispatch-qualified qn (\"my.ns/calc::premium\"). Candidates are scanned in
   order — the dispatch-stripped qualified literal first, so a
   source-qualified defmethod such as `(defmethod clojure.core/print-method
   Long ...)` stays addressable, then the short-name projection.

   When the anchor carries a `::dispatch` discriminator, only a form whose
   first token after the name matches that discriminator is accepted, so a
   single defmethod is addressed instead of the defmulti that shares its name.

   :name in the result is the candidate that actually matched, mirroring the
   parseable-source contract rather than echoing the caller's input.

   Returns {:form-str :start-line :end-line :type :name :partial? true} or nil."
  [source form-name]
  (let [anc        (anchor/parse-anchor form-name)
        dispatch   (some-> anc anchor/anchor->dispatch)
        short      (some-> anc anchor/anchor->short-name)
        base       (or (some-> anc anchor/anchor->qn) short)
        candidates (->> [base short] (remove str/blank?) distinct)
        lines      (str/split-lines source)
        hit        (some (fn [cand]
                           (some (fn [i]
                                   (when-let [tail (line-named-form-tail (nth lines i) cand)]
                                     (when (or (nil? dispatch)
                                               (pforms/dispatch-match? dispatch (first-token tail)))
                                       [i cand])))
                                 (range (count lines))))
                         candidates)]
    (when hit
      (let [[start-idx matched] hit
            end-idx (loop [i        start-idx
                           depth    0
                           started? false]
                      (if (>= i (count lines))
                        (dec (count lines))
                        (let [line (nth lines i)
                              [d saw-open?]
                              (reduce (fn [[d saw?] ch]
                                        (let [d' (case ch \( (inc d) \) (dec d) d)]
                                          [d' (or saw? (> d' 0))]))
                                      [depth false] line)
                              started?' (or started? saw-open?)]
                          (if (and started?' (<= d 0))
                            i
                            (recur (inc i) d started?')))))
            form-str (str/join "\n" (subvec (vec lines) start-idx (inc end-idx)))
            type-str (read-head-sym form-str)]
        {:form-str   form-str
         :start-line (inc start-idx)
         :end-line   (inc end-idx)
         :type       (keyword (or type-str "unknown"))
         :name       matched
         :partial?   true}))))

(defn- reader-complaint
  "The reader's complaint about `source`, or nil when `source` parses.
   diagnostic/diagnose-source is the one authority on that question."
  [source]
  (let [{:keys [valid? message]} (diag/diagnose-source source)]
    (when-not valid?
      (or message "source does not parse"))))

(defn- extract-miss
  "Answer for a lookup that yielded no form. `cause` is a thrown parse's
   message when there was one, else nil.

   A nil result is AMBIGUOUS: the parse layer returns nil both when the name is
   absent from readable source and when the reader could not read the source at
   all, and those two want different answers. So ASK the reader which it was
   rather than inferring brokenness from whether some call happened to throw.

   A :name on unreadable source reaches the string-scan fallback; a :line never
   does, because a line number in a file the reader could not read does not
   identify a form."
  [source {:keys [name line]} cause]
  (let [err (or cause (reader-complaint source))]
    (cond
      (and err name) (or (extract-form-by-name-fallback source name)
                         {:error (str "Extract failed (file has reader errors): " err)})
      err            {:error (str "Extract failed: " err)}
      :else          {:error (str "No form found"
                                  (when name (str " named '" name "'"))
                                  (when line (str " at line " line)))})))

(defn extract-form
  "Extract a form by name or line number.
   Registry key: :sa/form

   Input:  {:file str, :line int} or {:file str, :name str} or {:source str, ...}
   Output: {:form-str str :start-line int :end-line int :type kw :name str|nil}
           or {:error str}

   :form-str is the RAW file text. A file whose extension has a registered
   dialect (hive-shape.nav.dialect) is READ through that dialect's normaliser,
   because the reader cannot read raw elisp, but the returned span is sliced
   back out of the raw source so a round trip does not rewrite the file. When
   the normaliser did not preserve length the span cannot be recovered, and the
   result carries :normalised? true rather than a silently rewritten body.

   When the source does not parse, a name-based lookup falls back to a
   string-scan + paren-balance extraction accepting the same anchor shapes as
   the parseable path — short name, qualified name, or dispatch-qualified qn —
   and its results carry :partial? true. Whether the source parses is decided
   by the reader, not by whether the parse call threw; see extract-miss."
  [{:keys [file line name] :as params}]
  (if-let [raw (nav/read-source params)]
    (let [source (dialect/normalize file raw)
          back   #(dialect/denormalise-span % raw source :form-str :start-line)]
      (try
        (-> (or (cond
                  name (parse/extract-form-by-name source name)
                  line (parse/extract-form-at-line source line)
                  :else {:error "Provide :name or :line to extract a form"})
                (extract-miss source params nil))
            back)
        (catch Exception e
          (log/error "Extract failed:" (ex-message e))
          (back (extract-miss source params (ex-message e))))))
    {:error (str "Cannot read source" (when file (str ": " file)))}))

(defn complexity
  "Complexity analysis for a file.
   Registry key: :sa/complexity

   Input:  {:file str} or {:source str}
   Output: {:forms [{:name str :type kw :complexity form-complexity-map}]
            :summary {:avg-nesting float :max-nesting int :avg-let-bindings float}}
           or {:error str} when the source cannot be read or the outline throws.

   Only NAMED forms reach :forms, so :summary averages are over those; a file
   of nothing but anonymous forms yields zeroed averages, not an error.

   A file whose extension has a registered dialect (hive-shape.nav.dialect) is
   read through that dialect's normaliser. Nothing is carried back: every value
   here is a name or a number, so there is no source span to restore."
  [{:keys [file] :as params}]
  (if-let [raw (nav/read-source params)]
    (try
      (let [source  (dialect/normalize file raw)
            result  (parse/file-outline source)
            forms   (:forms result)
            named   (filter :name forms)
            entries (mapv (fn [f]
                            {:name       (:name f)
                             :type       (:type f)
                             :complexity {:nesting-depth  (:nesting-depth f)
                                          :let-bindings   (:let-bindings f)
                                          :cond-branches  (:cond-branches f)
                                          :total-nodes    (:total-nodes f)
                                          :interop-calls  (:interop-calls f)}})
                          named)
            n       (count entries)
            avg-n   (if (pos? n)
                      (double (/ (reduce + (map #(get-in % [:complexity :nesting-depth]) entries)) n))
                      0.0)
            max-n   (reduce max 0 (map #(get-in % [:complexity :nesting-depth]) entries))
            avg-lb  (if (pos? n)
                      (double (/ (reduce + (map #(get-in % [:complexity :let-bindings]) entries)) n))
                      0.0)]
        {:forms   entries
         :summary {:avg-nesting      avg-n
                   :max-nesting      max-n
                   :avg-let-bindings avg-lb}})
      (catch Exception e
        (log/error "Complexity analysis failed:" (ex-message e))
        {:error (str "Complexity failed: " (ex-message e))}))
    {:error (str "Cannot read source" (when file (str ": " file)))}))

(defn search-forms
  "Structural pattern search over a file.
   Registry key: :sa/search

   Input:  {:file str, :pred-map map} or {:source str, :pred-map map}
   Output: vec of form maps matching criteria — [] when nothing matches.
           {:error str} when the source cannot be read or the reader throws;
           callers that thread the result as a seq must check for a map first.

   A file whose extension has a registered dialect (hive-shape.nav.dialect) is
   READ through that dialect's normaliser and each hit's :body-str is sliced
   back out of the RAW source. Without the normaliser the reader fails on the
   whole file and the search reports [] — indistinguishable from a genuine
   no-match, which is why this path is worth more than a louder error."
  [{:keys [file pred-map] :as params}]
  (if-let [raw (nav/read-source params)]
    (let [source (dialect/normalize file raw)]
      (try
        (-> (or (parse/find-forms-matching source pred-map) [])
            (dialect/denormalise-spans raw source :body-str :line))
        (catch Exception e
          (log/error "Search failed:" (ex-message e))
          {:error (str "Search failed: " (ex-message e))})))
    {:error (str "Cannot read source" (when file (str ": " file)))}))

(malli.core/=> extract-form-by-name-fallback [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] [:or :map :nil]])

(malli.core/=> extract-form
               [:=> [:cat nav-schema/ExtractParams] nav-schema/ExtractResult])

(malli.core/=> search-forms
               [:=> [:cat nav-schema/SearchParams] nav-schema/SearchResult])

(malli.core/=> complexity
               [:=> [:cat nav-schema/SourceRef] nav-schema/ComplexityResult])
