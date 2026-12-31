;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.regex-literal
  "Find regex LITERALS that a named predicate states exactly, and suggest the
   rewrite. A 2026-11-26 census found 5,815 `#\"...\"` literals in the hive
   workspace; most spell a plain string, a prefix, a suffix, an extension set,
   an alternation of literals, a path root, an ASCII case-insensitive literal,
   or one of a few validators repeated across repositories. Each of those has a
   name now: `clojure.string`, `hive-system.text`, `hive-system.pattern.common`.

   The pattern is read by a small recogniser over its SOURCE, not by another
   regex. A shape is recognised only when every character is a literal or an
   escaped metacharacter; anything else is left alone.

   A `re-find` answers a string or nil, and the rewrite answers a boolean, so a
   rewrite is AUTOMATIC only where the call's value is used as a truth value:
   an if/when/cond test, `not`, an and/or in such a position, `is`, a filter
   predicate. Elsewhere the site is reported for review with no body.

   One semantic difference is graded, not hidden: under `re-find`, Java's `$`
   also matches before a final line terminator, which `ends-with?` does not.
   An end-anchored rewrite of a `re-find` therefore carries a confidence below
   the automatic threshold. `re-matches` has no such quirk.

   Strata
     Value objects  Shape, Suggestion, catalog-sources
     Promote        literal-of, alternatives, classify, render
     Pipeline       boolean-position?, analyze-call
     Boundary       scan-file-for-regex-literals"
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [rewrite-clj.zip :as z]))

;;; ===========================================================================
;;; Value objects
;;; ===========================================================================

(def Shape
  "What a regex literal says, as data: an op and its arguments, and whether
   it anchors at the end (which grades a `re-find` rewrite)."
  [:map
   [:op [:enum :equals :starts-with :ends-with :includes :starts-with-any
         :ends-with-any :includes-any :one-of :extension-in :under-path
         :includes-ci :catalog]]
   [:args [:vector :any]]
   [:end? :boolean]])

(def catalog-sources
  "Java regex source -> `hive-system.pattern.common` catalog id. Mirrors that
   catalog's `:replaces`; hive-carto's recipe test pins the two together."
  {"^[0-9a-f]{64}$"                                             :hive.pattern/hex64
   "^[0-9a-f]{40}$"                                             :hive.pattern/hex40
   "^[0-9a-f]{32}$"                                             :hive.pattern/hex32
   "^sha256:[0-9a-f]{64}$"                                      :hive.pattern/sha256-prefixed
   "^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$" :hive.pattern/uuid
   "^\\d{14}-[0-9a-f]{8}$"                                      :hive.pattern/memory-id
   "^\\d+$"                                                     :hive.pattern/digits
   "^[a-z][a-z0-9\\-]*$"                                        :hive.pattern/slug})

(def auto-threshold
  "Confidence at or above which a recipe applies a suggestion unattended."
  0.85)

;;; ===========================================================================
;;; Promote: reading a regex source
;;; ===========================================================================

(def ^:private meta-chars (set ".^$*+?()[]{}|\\"))

(defn literal-of
  "The string regex source `s` matches exactly when it holds no operator
   (an escaped metacharacter or escaped punctuation is a literal), else nil.
   `\\n`, `\\d` and other letter escapes are operators here. Pure."
  [s]
  (when (string? s)
    (let [n (count s) sb (StringBuilder.)]
      (loop [i 0]
        (if (>= i n)
          (str sb)
          (let [c (.charAt ^String s i)]
            (cond
              (= c \\)
              (when (< (inc i) n)
                (let [d (.charAt ^String s (inc i))]
                  (when-not (Character/isLetterOrDigit d)
                    (.append sb d)
                    (recur (+ i 2)))))

              (contains? meta-chars c) nil
              :else (do (.append sb c) (recur (inc i))))))))))

(defn- split-unescaped-bars
  "`s` split on every `|` that is not escaped."
  [^String s]
  (loop [i 0 start 0 parts []]
    (cond
      (>= i (count s))        (conj parts (subs s start))
      (= \\ (.charAt s i))    (recur (+ i 2) start parts)
      (= \| (.charAt s i))    (recur (inc i) (inc i) (conj parts (subs s start i)))
      :else                   (recur (inc i) start parts))))

(defn alternatives
  "[prefix alts] when source `s` is a literal prefix followed by ONE group of
   literal alternatives, `pre(a|b)` or `pre(?:a|b)`, that ends the source;
   else nil. Pure."
  [^String s]
  (when (and (string? s) (str/ends-with? s ")"))
    (let [open (loop [i 0]
                 (cond (>= i (count s))     nil
                       (= \\ (.charAt s i)) (recur (+ i 2))
                       (= \( (.charAt s i)) i
                       :else                (recur (inc i))))]
      (when open
        (let [prefix (literal-of (subs s 0 open))
              inner  (subs s (inc open) (dec (count s)))
              inner  (if (str/starts-with? inner "?:") (subs inner 2) inner)
              alts   (mapv literal-of (split-unescaped-bars inner))]
          (when (and prefix (seq alts) (every? some? alts) (every? seq alts))
            [prefix alts]))))))

(defn- strip-end-anchor
  "[body end?] for source `s`: its trailing `$` removed when it is an anchor."
  [^String s]
  (if (and (str/ends-with? s "$") (not (str/ends-with? s "\\$")))
    [(subs s 0 (dec (count s))) true]
    [s false]))

(defn- under-root
  "The root literal when body `s` is `root(/|$)` or `root(?:/|$)`, else nil."
  [s]
  (some (fn [tail] (when (str/ends-with? s tail)
                     (literal-of (subs s 0 (- (count s) (count tail))))))
        ["(/|$)" "(?:/|$)"]))

(defn classify
  "The Shape regex source `src` has under `mode` (:find for `re-find`,
   :matches for `re-matches`), or nil when no named predicate states it. Pure."
  [src mode]
  (when (string? src)
    (let [matches?  (= :matches mode)
          ci?       (str/starts-with? src "(?i)")
          s         (if ci? (subs src 4) src)
          start?    (or matches? (str/starts-with? s "^"))
          s         (if (str/starts-with? s "^") (subs s 1) s)
          root      (when start? (under-root s))
          [s end?]  (strip-end-anchor s)
          end?      (or matches? end?)
          catalog   (get catalog-sources (if matches? (str "^" src "$") src))
          bare      (when (and (not start?) (not end?) (not (str/includes? s "(")))
                      ;; `a|b` with no anchor. An anchor would bind to ONE side
                      ;; (`^a|b` is `(^a)|b`), so only the unanchored form is read.
                      (let [parts (mapv literal-of (split-unescaped-bars s))]
                        (when (and (< 1 (count parts)) (every? seq parts)) parts)))]
      (cond
        catalog                   {:op :catalog :args [catalog] :end? true}
        ci?                       (when-let [l (and (not start?) (not end?) (literal-of s))]
                                    (when (seq l) {:op :includes-ci :args [l] :end? false}))
        (and root (not matches?)) {:op :under-path :args [root] :end? true}
        bare                      {:op :includes-any :args [bare] :end? false}
        :else
        (if-let [l (literal-of s)]
          (when (seq l)
            {:op   (cond (and start? end?) :equals start? :starts-with end? :ends-with :else :includes)
             :args [l]
             :end? end?})
          (when-let [[prefix alts] (alternatives s)]
            (let [full (mapv #(str prefix %) alts)]
              (cond
                (and start? end?)         {:op :one-of :args [full] :end? true}
                (and (= "." prefix) end?) {:op :extension-in :args [alts] :end? true}
                start?                    {:op :starts-with-any :args [full] :end? false}
                end?                      {:op :ends-with-any :args [full] :end? true}
                :else                     {:op :includes-any :args [full] :end? false}))))))))

;;; ===========================================================================
;;; Promote: rendering
;;; ===========================================================================

(def require-kind
  "op -> the require kind its rendering needs (`:require-by-kind` keys)."
  {:equals :core :one-of :core
   :starts-with :string :ends-with :string :includes :string
   :starts-with-any :text :ends-with-any :text :includes-any :text
   :extension-in :text :under-path :text :includes-ci :text
   :catalog :catalog})

(def default-aliases
  "The alias each require kind is written under when the file has none."
  {:string "str" :text "text" :catalog "pc"})

(def kind-ns
  "require kind -> namespace."
  {:string 'clojure.string :text 'hive-system.text :catalog 'hive-system.pattern.common})

(defn- strs [xs] (str "[" (str/join " " (map pr-str xs)) "]"))

(defn render
  "The code stating Shape `shape` of `subject` (source text), with `aliases`
   {kind alias}. Pure."
  [{:keys [op args]} subject aliases]
  (let [a  (fn [k] (get aliases k (default-aliases k)))
        [x] args]
    (case op
      :equals          (str "(= " subject " " (pr-str x) ")")
      :one-of          (str "(contains? #{" (str/join " " (map pr-str x)) "} " subject ")")
      :starts-with     (str "(" (a :string) "/starts-with? " subject " " (pr-str x) ")")
      :ends-with       (str "(" (a :string) "/ends-with? " subject " " (pr-str x) ")")
      :includes        (str "(" (a :string) "/includes? " subject " " (pr-str x) ")")
      :starts-with-any (str "(" (a :text) "/starts-with-any? " subject " " (strs x) ")")
      :ends-with-any   (str "(" (a :text) "/ends-with-any? " subject " " (strs x) ")")
      :includes-any    (str "(" (a :text) "/includes-any? " subject " " (strs x) ")")
      :extension-in    (str "(" (a :text) "/extension-in? " subject " " (strs x) ")")
      :under-path      (str "(" (a :text) "/under-path? " subject " " (pr-str x) ")")
      :includes-ci     (str "(" (a :text) "/includes-ci? " subject " " (pr-str x) ")")
      :catalog         (str "(" (a :catalog) "/matches? " x " " subject ")"))))

;;; ===========================================================================
;;; Pipeline: where the call's value goes
;;; ===========================================================================

(def ^:private test-positions
  "Head -> the argument positions whose value is used as a truth value."
  {"if" #{1} "if-not" #{1} "when" #{1} "when-not" #{1} "is" #{1}
   "not" #{1} "boolean" #{1} "true?" #{1} "false?" #{1} "assert" #{1}})

(def ^:private predicate-heads
  "Heads whose first argument is a predicate (truthiness only)."
  #{"filter" "filterv" "remove" "every?" "not-any?" "not-every?" "take-while" "drop-while"})

(defn- head-name
  "The symbol name heading a list or a `#(...)` fn literal (whose first child
   is its head), else nil."
  [zloc]
  (when (contains? #{:list :fn} (z/tag zloc))
    (when-let [h (z/down zloc)]
      (let [v (r/rescue nil (z/sexpr h))]
        (when (symbol? v) (name v))))))

(defn- position [zloc]
  (loop [l (z/left zloc) i 0] (if l (recur (z/left l) (inc i)) i)))

(defn boolean-position?
  "True when the value of the form at `zloc` is only used as a truth value.
   A `#(...)` call site is a predicate when it is the first argument of a
   predicate-taking head."
  ([zloc] (boolean-position? zloc 6))
  ([zloc depth]
   (boolean
    (if (= :fn (z/tag zloc))
      (when-let [parent (z/up zloc)]
        (and (contains? predicate-heads (head-name parent)) (= 1 (position zloc))))
      (when-let [parent (and (pos? depth) (z/up zloc))]
        (case (z/tag parent)
          :fn   (when-let [gp (z/up parent)]
                  (and (contains? predicate-heads (head-name gp)) (= 1 (position parent))))
          :list (let [h (head-name parent) i (position zloc)]
                  (cond
                    (contains? (get test-positions h #{}) i) true
                    (= "cond" h)                            (odd? i)
                    (contains? #{"and" "or"} h)             (boolean-position? parent (dec depth))
                    :else                                   false))
          false))))))

;;; ===========================================================================
;;; Pipeline: one call site
;;; ===========================================================================

(defn- file-aliases
  "{namespace-symbol alias-string} of the `(:require ...)` of the ns form at
   the head of `root`."
  [root]
  (let [ns-form (r/rescue nil (z/sexpr root))]
    (if (and (seq? ns-form) (= 'ns (first ns-form)))
      (into {}
            (for [clause (rest ns-form)
                  :when (and (seq? clause) (= :require (first clause)))
                  spec (rest clause)
                  :when (vector? spec)
                  :let [[nsym & opts] spec m (apply hash-map (if (even? (count opts)) opts []))]
                  :when (and (symbol? nsym) (symbol? (:as m)))]
              [nsym (name (:as m))]))
      {})))

(defn- enclosing-fn [zloc]
  (let [top (loop [z zloc] (if-let [u (z/up z)] (if (z/up u) (recur u) z) z))]
    (when (= :list (z/tag top))
      (some-> top z/down z/right (#(r/rescue nil (z/sexpr %))) str))))

(defn analyze-call
  "The match for the `re-find`/`re-matches` call at `zloc` in `file`, given the
   file's `aliases`; nil when its pattern is not a literal or names no shape."
  [file aliases zloc]
  (let [mode    (case (head-name zloc) "re-find" :find "re-matches" :matches nil)
        re-loc  (some-> zloc z/down z/right)
        subj    (some-> re-loc z/right)]
    (when (and mode re-loc subj (nil? (z/right subj)) (= :regex (z/tag re-loc)))
      (let [src   (or (:pattern (z/node re-loc)) "")
            shape (classify src mode)]
        (when shape
          (let [kind      (require-kind (:op shape))
                present   (get aliases (kind-ns kind))
                bool?     (boolean-position? zloc)
                quirk?    (and (= :find mode) (:end? shape) (not= :catalog (:op shape)))
                conf      (cond (not bool?) 0.0 quirk? 0.8 :else 0.95)
                [row col] (z/position zloc)]
            {:file          file
             :line          row
             :col           col
             :old-body-str  (z/string zloc)
             :enclosing-fn  (enclosing-fn zloc)
             :classification {:kind (:op shape) :confidence conf
                              :details {:source src :mode mode :boolean-position? bool?}}
             :suggestion
             {:new-body   (when bool?
                            (cond->> (render shape (z/string subj)
                                             (cond-> {} present (assoc kind present)))
                              (= :fn (z/tag zloc)) (str "#")))
              :confidence conf
              :kind       (if (or present (= :core kind)) :none kind)
              :reason     (cond
                            (not bool?) "the call's value is used as a string, not only as a truth value: review"
                            quirk?      "under re-find `$` also matches before a final line terminator: equivalent unless the subject ends in one"
                            :else       (str "the literal is exactly " (name (:op shape))))}}))))))

;;; ===========================================================================
;;; Boundary
;;; ===========================================================================

(defn- call-sites
  "Every `re-find`/`re-matches` list in the zipper `root`, in order."
  [root]
  (loop [loc root acc []]
    (if (z/end? loc)
      acc
      (recur (z/next loc)
             (if (contains? #{"re-find" "re-matches"} (head-name loc)) (conj acc loc) acc)))))

(defn scan-file-for-regex-literals
  "Walk `file`, classify every `re-find`/`re-matches` over a regex literal, and
   suggest the named predicate that states it.

   Input:  {:file str}
   Output: [{:file :line :col :old-body-str :enclosing-fn :classification
             :suggestion {:new-body :confidence :kind :reason}}] or {:error str}"
  [{:keys [file]}]
  (let [result (r/let-ok [source (r/try-effect* :scan/read-failed (slurp file))
                          root   (r/try-effect* :scan/parse-failed
                                   (z/of-string source {:track-position? true}))]
                 (let [aliases (file-aliases root)]
                   (r/ok (into [] (keep #(analyze-call file aliases %)) (call-sites root)))))]
    (if (r/ok? result)
      (:ok result)
      {:error (or (:message result) (str (:error result)))})))

;;; ===========================================================================
;;; Contracts
;;; ===========================================================================

(m/=> literal-of [:=> [:cat :any] [:maybe :string]])

(m/=> alternatives [:=> [:cat :any] [:maybe [:tuple :string [:vector :string]]]])

(m/=> classify [:=> [:cat :any :keyword] [:maybe Shape]])

(m/=> render [:=> [:cat Shape :string [:map-of :keyword :string]] :string])

(m/=> boolean-position? [:function
                         [:=> [:cat :any] :boolean]
                         [:=> [:cat :any :int] :boolean]])

(m/=> analyze-call [:=> [:cat :string [:map-of :symbol :string] :any] [:maybe :map]])

(m/=> scan-file-for-regex-literals
      [:=> [:cat [:map [:file :string]]] [:or [:vector :map] [:map [:error :string]]]])
