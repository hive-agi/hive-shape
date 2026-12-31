;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.forms
  "File / form level structural analysis — outline, extraction,
   structural search, ns-decl, diff.

   Pure. Consumes the lower-level primitives in parse.tokens / parse.zip
   / parse.meta and the complexity metrics in parse.complexity. The public
   API lives here; hive-shape.parse (the top-level façade) simply
   re-exports these fns."
  (:require [rewrite-clj.zip :as z]
            [clojure.string :as str]
            [clojure.set :as set]
            [hive-shape.parse.tokens :as tokens]
            [hive-shape.parse.zip :as pzip]
            [hive-shape.parse.meta :as pmeta]
            [hive-shape.parse.anchor :as anchor]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.parse.complexity :as cx]
            [hive-shape.parse.outline-cache :as ocache]
            [hive-shape.parse.form :as form]
            [hive-shape.parse.semantics :as semantics]
            [malli.core]
            [hive-shape.parse.schema :as pschema]
            [hive-shape.schema.parse-forms :as forms-schema]))

;; =============================================================================
;; Outline + Extraction
;; =============================================================================

(defn- symbol-named-def-head?
  "True when a list form's head + 2nd position define a symbol-named form:
   a closed-set def head (`tokens/def-forms` — always names by 2nd
   position), or an open `def`-prefixed head (`tokens/def-form?`) whose
   2nd position is a plain, possibly meta-wrapped, symbol."
  [first-sym head-zloc]
  (boolean
   (and head-zloc
        (symbol? first-sym)
        (or (tokens/def-forms first-sym)
            (and (tokens/def-form? first-sym)
                 (pmeta/symbol-name-loc? (z/right head-zloc)))))))

(defrecord ListFormSyntax
  [location head-location head-symbol named-definition? provisional-type])

(defn- source-requires
  [root-zloc]
  (when-let [ns-zloc
             (some (fn [loc]
                     (when (and (= :list (z/tag loc))
                                (= 'ns (some-> loc z/down
                                               tokens/safe-sexpr)))
                       loc))
                   (pzip/zloc-siblings root-zloc))]
    (let [name-loc (some-> ns-zloc z/down z/right)
          rest-locs (some-> name-loc z/right pzip/zloc-siblings)]
      (:requires (pmeta/find-ns-clauses rest-locs)))))

(defn source-head-resolver
  "Build the macro-head resolver for a parsed source root."
  [root-zloc]
  (semantics/namespace-head-resolver
   (source-requires root-zloc)))

(defn- inspect-list-form
  "Collect structural evidence and any registered semantic projection."
  ([zloc]
   (inspect-list-form zloc semantics/identity-head-resolver))
  ([zloc head-resolver]
   (let [head-location     (z/down zloc)
         head-symbol       (when head-location
                             (tokens/safe-sexpr head-location))
         named-definition? (symbol-named-def-head? head-symbol head-location)
         provisional-type  (if (symbol? head-symbol)
                             (tokens/classify-form-type head-symbol)
                             :other)
         syntax            (assoc
                            (->ListFormSyntax zloc
                                              head-location
                                              head-symbol
                                              named-definition?
                                              provisional-type)
                            :head-resolver head-resolver)]
     (assoc syntax :registered-semantics (semantics/project syntax)))))

(defn- keyword-registered-name
  "Name declared by a keyword argument rather than a second-position symbol."
  [{:keys [head-location head-symbol named-definition? provisional-type]}]
  (when (and head-location
             (symbol? head-symbol)
             (not named-definition?)
             (or (= :other provisional-type)
                 (tokens/def-form? head-symbol)))
    (pmeta/extract-keyword-form-name head-location)))

(defn- declared-form-type
  "Resolve the semantic type of a list from its syntactic evidence."
  [{:keys [head-symbol named-definition? provisional-type]} keyword-name]
  (cond
    keyword-name
    (keyword (name head-symbol))

    (and (symbol? head-symbol)
         (not named-definition?)
         (tokens/def-form? head-symbol))
    :other

    :else
    provisional-type))

(defn- declared-form-name
  "Resolve the name introduced by a list form, if any."
  [{:keys [head-location named-definition?]} form-type keyword-name]
  (or (when named-definition?
        (pmeta/extract-form-name head-location form-type))
      keyword-name
      (when (and head-location
                 (= :ns form-type)
                 (not named-definition?))
        (pmeta/extract-ns-form-name head-location))))

(defn- declared-dispatch
  "Return a defmethod's raw dispatch spelling."
  [{:keys [head-location]} form-type]
  (when (and head-location (= :defmethod form-type))
    (pmeta/extract-dispatch-val head-location form-type)))

(defn- private-form?
  "True when syntax or metadata marks a declaration private."
  [{:keys [head-location]} form-type]
  (or (= form-type :defn-)
      (= form-type :defmacro-)
      (boolean
       (when head-location
         (pmeta/private-name? (z/right head-location))))))

(defn- declared-semantics
  "The four identity discriminants for a list form that NO registration covers,
   derived from its syntax instead of looked up.

   Shaped like a registration's projection on purpose. A registered head already
   carries :type, :name, :dispatch and :address-style in ONE value; an
   unregistered head derived them in four places, with the address-style rule
   stranded at the call site away from the type rule it depends on. Both paths
   now hand `list-form-identity` the same four keys.

   The derivations are sequential, not independent: the keyword name decides the
   type, the type decides the name and the dispatch, and type and keyword name
   together decide the address style."
  [syntax]
  (let [keyword-name (keyword-registered-name syntax)
        type         (declared-form-type syntax keyword-name)]
    {:type          type
     :name          (declared-form-name syntax type keyword-name)
     :dispatch      (declared-dispatch syntax type)
     :address-style (when (and keyword-name (not= :def type)) :typed)}))

(defn- list-form-identity
  "Promote a list's naming evidence to a semantic form identity.

   Address style: a keyword-named registration is typed (`reg-sub:items`), so
   two registries never collapse on one keyword. A keyword-named `def` — the
   namespaced `s/def` shape — is the exception: the keyword IS the definition's
   name, so it stays qualified (`ns/parcela`).

   The two sources default address style DIFFERENTLY, and that asymmetry is
   load-bearing rather than an oversight. A registration that declares no style
   means `:typed`, because registering a head is a claim that its name needs
   qualifying. Silence from a bare unregistered head is not that claim, so it
   stays nil and the form keeps its plain address."
  [{:keys [registered-semantics] :as syntax}]
  (let [{:keys [type name dispatch address-style]}
        (if registered-semantics
          (update registered-semantics :address-style #(or % :typed))
          (declared-semantics syntax))]
    (form/form-identity type name dispatch address-style)))

(defn- list-form-signature
  "Promote callable and documentation facts to a semantic signature."
  [{:keys [location head-location head-symbol named-definition?
           registered-semantics]
    :as syntax}
   identity]
  (if-let [{:keys [arities docstring private?]}
           (:signature registered-semantics)]
    (form/form-signature arities docstring private?)
    (let [form-type (:type identity)]
      (form/form-signature
       (when (and head-location (tokens/defn-like head-symbol))
         (pmeta/extract-arities location head-location))
       (when named-definition?
         (pmeta/extract-docstring head-location))
       (private-form? syntax form-type)))))

(defn- zloc-source
  "Promote zipper position and text to a reusable semantic source value.

   Renders the form ONCE: the source value carries the text and the end line is
   derived from that same text, rather than each rendering the subtree."
  [zloc]
  (let [position (pzip/zloc->position zloc)
        rendered (z/string zloc)]
    (form/form-source
     (form/source-span (:line position)
                       (pzip/zloc->end-position zloc rendered)
                       (:col position))
     rendered)))

(defn- list-syntax-descriptor
  "Assemble the semantic descriptor for already-inspected list syntax."
  [{:keys [location] :as syntax}]
  (let [identity (list-form-identity syntax)]
    (form/descriptor
     identity
     (list-form-signature syntax identity)
     (zloc-source location)
     (form/form-complexity (cx/form-complexity location)))))

(defn- list-form-descriptor
  "Inspect and assemble the semantic descriptor for one list form."
  ([zloc]
   (list-form-descriptor zloc semantics/identity-head-resolver))
  ([zloc head-resolver]
   (-> (inspect-list-form zloc head-resolver)
       list-syntax-descriptor)))

(defn semantic-list-form
  "Project meaningful semantics for one list zloc, or nil for an invocation."
  [zloc head-resolver]
  (let [outlined (-> (list-form-descriptor zloc head-resolver)
                     form/project-outline)]
    (when (or (:name outlined)
              (not= :other (:type outlined)))
      outlined)))

(defn- atomic-form-descriptor
  "Assemble the semantic descriptor for one non-list syntax node."
  [zloc]
  (form/descriptor
   (form/form-identity :other)
   (form/form-signature)
   (zloc-source zloc)
   form/atomic-complexity))

(defmulti ^:private describe-top-level-form
  "Describe a top-level zipper node according to its structural family."
  (fn [zloc _head-resolver]
    (z/tag zloc)))

(defmethod describe-top-level-form :default
  [zloc _head-resolver]
  (atomic-form-descriptor zloc))

(defmethod describe-top-level-form :list
  [zloc head-resolver]
  (list-form-descriptor zloc head-resolver))

(defn- top-level-form-meta
  "Project one semantic top-level descriptor to the public outline shape."
  ([zloc]
   (top-level-form-meta zloc semantics/identity-head-resolver))
  ([zloc head-resolver]
   (-> (describe-top-level-form zloc head-resolver)
       form/project-outline)))

(defn- sibling-list-syntaxes
  "Collect ListFormSyntax values from one zipper sibling run."
  ([zloc]
   (sibling-list-syntaxes zloc semantics/identity-head-resolver))
  ([zloc head-resolver]
   (->> (pzip/zloc-siblings zloc)
        (filter #(= :list (z/tag %)))
        (map #(inspect-list-form % head-resolver)))))

(defn- wrapper-syntax?
  "True when inspected list syntax is a supported definition wrapper."
  [{:keys [head-symbol]}]
  (boolean
   (and (symbol? head-symbol)
        (tokens/descend-wrappers head-symbol))))

(defn- nested-def-descriptors
  "Compose semantic descriptors for named definitions nested in a wrapper."
  ([wrapper-zloc]
   (nested-def-descriptors wrapper-zloc
                           semantics/identity-head-resolver))
  ([wrapper-zloc head-resolver]
   (when (and wrapper-zloc (= :list (z/tag wrapper-zloc)))
     (->> (sibling-list-syntaxes
           (some-> wrapper-zloc z/down z/right)
           head-resolver)
          (mapcat (fn [syntax]
                    (cond
                      (:named-definition? syntax)
                      [(list-syntax-descriptor syntax)]

                      (wrapper-syntax? syntax)
                      (or (nested-def-descriptors (:location syntax)
                                                  head-resolver)
                          [])

                      :else
                      [])))
          vec))))

;; =============================================================================
;; Primary Public API
;; =============================================================================

(defn- find-nested-def-forms
  "Project named semantic definitions nested in a wrapper."
  ([zloc]
   (find-nested-def-forms zloc semantics/identity-head-resolver))
  ([zloc head-resolver]
   (when (and zloc (= :list (z/tag zloc)))
     (mapv form/project-outline
           (nested-def-descriptors zloc head-resolver)))))

(defn- reader-conditional-body
  "The (…) list inside a #? / #?@ reader macro, nil for any other node.

   Its elements alternate platform keyword and body form, and a keyword is not
   a named definition, so the list can be handed straight to the ordinary
   nested-def walker without a branch-aware pass of its own."
  [zloc]
  (when (and zloc (= :reader-macro (z/tag zloc)))
    (some-> zloc z/down z/right)))

(defn- linked-file-satellites
  "Resolve every collected function-schema satellite against the file's own ns
   facts, so each carries :subject-qn and :link."
  [sat-infos ns-name requires]
  (let [ns-ctx {:ns-name ns-name :requires (vec requires)}]
    (mapv #(merge % (pschema/resolve-subject ns-ctx %)) sat-infos)))

(defn- attach-satellites
  "Attach every :local satellite to the outline entry its subject names, under
   :schema. Entries no satellite names are returned unchanged."
  [forms satellites]
  (let [by-subject (->> satellites
                        (filter #(= :local (:link %)))
                        (group-by :subject))]
    (if (empty? by-subject)
      forms
      (mapv (fn [form]
              (if-let [sats (get by-subject (:name form))]
                (assoc form :schema sats)
                form))
            forms))))

(defn- top-level-line-spans
  "1-based [start-line end-line] spans of each top-level form, found with
   Clojure's OWN reader — which reads names the tools.reader backend rejects
   (e.g. the multi-slash `a/b/c`). Used only on the fallback path, to re-attempt
   each form in isolation. Best-effort: a form Clojure itself cannot read (or an
   unknown reader tag) ends the scan. Pure over its input string."
  [source-str]
  (let [rdr  (clojure.lang.LineNumberingPushbackReader.
              (java.io.StringReader. source-str))
        opts {:eof ::eof :read-cond :preserve}]
    (letfn [(skip-ws []
              (loop []
                (let [c (.read rdr)]
                  (cond
                    (= c -1)                        :eof
                    (Character/isWhitespace c)       (recur)
                    (= c (int \;))                  (do (loop []
                                                          (let [d (.read rdr)]
                                                            (when (and (not= d -1)
                                                                       (not= d (int \newline)))
                                                              (recur))))
                                                        (recur))
                    :else                           (do (.unread rdr c) :form)))))]
      (binding [*read-eval* false]
        (loop [spans []]
          (if (= :eof (skip-ws))
            spans
            (let [start-line (.getLineNumber rdr)
                  form       (try (read opts rdr) (catch Throwable _ ::err))]
              (if (or (= form ::err) (= form ::eof))
                spans
                (recur (conj spans [start-line (.getLineNumber rdr)]))))))))))

(defn- blank-unreadable-forms
  "Blank ONLY the top-level forms rewrite-clj cannot parse, replacing their
   lines with empty lines so line numbers are preserved and the rest of the
   file still outlines. Returns cleaned source, or nil when no offending span
   could be isolated (so the caller does not loop). Pure over its input."
  [source-str]
  (let [lines  (vec (str/split-lines source-str))
        nlines (count lines)
        spans  (top-level-line-spans source-str)
        bad    (filter (fn [[st en]]
                         (let [en  (min en nlines)
                               seg (str/join "\n" (subvec lines (dec st) en))]
                           (nil? (rescue nil (z/of-string seg)))))
                       spans)]
    (when (seq bad)
      (str/join "\n"
                (reduce (fn [lv [st en]]
                          (reduce (fn [lv2 i] (assoc lv2 i ""))
                                  lv
                                  (range (dec st) (min en nlines))))
                        lines bad)))))

(defn- parse-outline-zloc
  "Position-tracked zipper for outlining. Fast path: a whole-file rewrite-clj
   parse. When ONE top-level form is unreadable to rewrite-clj's tools.reader
   backend it throws and would lose EVERY form; so blank just the offending
   forms and retry, isolating the damage to the unreadable form. nil when
   nothing parses. Never throws."
  [source-str]
  (or (rescue nil (z/of-string source-str {:track-position? true}))
      (rescue nil (some-> (blank-unreadable-forms source-str)
                          (z/of-string {:track-position? true})))))

(defn- file-outline*
  "Uncached outline. See `file-outline` for the contract."
  [source-str]
  (when (and source-str (not (str/blank? source-str)))
    (let [zloc          (parse-outline-zloc source-str)
          requires      (source-requires zloc)
          head-resolver (semantics/namespace-head-resolver requires)
          [forms sats]  (loop [loc  zloc
                               acc  []
                               sats []]
                          (if (nil? loc)
                            [acc sats]
                            ;; Per-form isolation: an unreadable top-level
                            ;; form (e.g. a multi-slash symbol tools.reader
                            ;; rejects) throws inside describe-top-level-form.
                            ;; Rescue it so ONLY that form is dropped, never
                            ;; every form in the file. z/right/z/tag/z/down are
                            ;; structural — they never coerce the bad token —
                            ;; so loop navigation past it stays safe.
                            (let [contrib
                                  (rescue nil
                                    (let [meta      (top-level-form-meta
                                                     loc head-resolver)
                                          first-sym (when (= :list (z/tag loc))
                                                      (some-> (z/down loc)
                                                              tokens/safe-sexpr))
                                          nested    (cond
                                                      (and (symbol? first-sym)
                                                           (tokens/descend-wrappers
                                                            first-sym))
                                                      (find-nested-def-forms
                                                       loc head-resolver)

                                                      (= :reader-macro (z/tag loc))
                                                      (find-nested-def-forms
                                                       (reader-conditional-body loc)
                                                       head-resolver))
                                          sat       (when (pschema/satellite-head?
                                                           first-sym)
                                                      (pschema/satellite-info loc))]
                                      {:meta meta :nested nested :sat sat}))]
                              (recur (z/right loc)
                                     (if contrib
                                       (-> acc
                                           (conj (:meta contrib))
                                           (into (or (:nested contrib) [])))
                                       acc)
                                     (if-let [sat (:sat contrib)]
                                       (conj sats sat)
                                       sats)))))
          ns-name       (some (fn [form]
                                (when (= :ns (:type form))
                                  (:name form)))
                              forms)
          satellites    (linked-file-satellites sats ns-name requires)
          loc-count     (count (str/split-lines source-str))]
      {:ns ns-name
       :forms (attach-satellites forms satellites)
       :satellites satellites
       :summary
       {:total-forms    (count forms)
        :defn-count     (count
                         (filter
                          #(#{:defn :defn- :defmacro :defmacro-} (:type %))
                          forms))
        :def-count      (count
                         (filter #(#{:def :defonce} (:type %)) forms))
        :protocol-count (count
                         (filter #(= :defprotocol (:type %)) forms))
        :record-count   (count
                         (filter #(= :defrecord (:type %)) forms))
        :schema-count   (count satellites)
        :max-nesting    (reduce max 0 (map :nesting-depth forms))
        :loc            loc-count}})))

(def ^:private phel-bare-interop "(php/ ")
(def ^:private phel-masked-interop "(php/_")

(defn- phel-tolerant-outline
  "`file-outline*`, retried for Phel `.cljc` sources whose bare `(php/ ...)`
   interop the Clojure reader rejects. The retry masks `(php/ ` as the
   same-length `(php/_`, so every line and column is unchanged, and puts the
   original text back into each form's :body-str."
  [source-str]
  (let [outline (rescue nil (file-outline* source-str))]
    (if (or (seq (:forms outline))
            (not (string? source-str))
            (not (str/includes? source-str phel-bare-interop)))
      outline
      (let [masked (rescue nil (file-outline* (str/replace source-str phel-bare-interop
                                                           phel-masked-interop)))]
        (if (seq (:forms masked))
          (update masked :forms
                  (fn [forms]
                    (mapv #(cond-> %
                             (string? (:body-str %))
                             (update :body-str str/replace phel-masked-interop
                                     phel-bare-interop))
                          forms)))
          outline)))))

(defn file-outline
  "Structural outline of a Clojure source string.

   Extracts top-level forms, supported nested definitions, source positions,
   signatures, and complexity metrics. Definitions wrapped in a top-level
   reader conditional are surfaced as ordinary forms, one per branch that
   defines one. Function-schema satellites (`(m/=> subj …)` / `(s/fdef subj …)`)
   ride along: every satellite of the source under :satellites, each carrying
   the :subject-qn it resolves to and its :link, and every :local satellite
   additionally under its subject entry's :schema. Returns nil for nil or blank
   input.

   Memoized on the source content: callers resolve forms one at a time, so the
   same file is outlined many times per pass. See parse.outline-cache."
  [source-str]
  (ocache/cached ::outline source-str #(phel-tolerant-outline source-str)))

(defn addressable-handles
  "Set of `[form-type name]` handles `source-str` exposes — the projection any
   indexer or search surface can address a form by.

   Derived from `file-outline`: every entry that NAMES something is
   addressable. `:other` entries and entries with a nil :name name nothing
   (a plain call, a reader macro, `(in-ns 'foo)`) and are dropped.

   Input:  source-str — Clojure source string
   Output: #{[form-type-kw name-str] ...}

   Consumers that answer \"is my view of this file conformal with the index?\"
   compare against THIS, so a vocabulary change lands in one place."
  [source-str]
  (into #{}
        (comp (remove #(or (= :other (:type %))
                           (nil? (:name %))))
              (map (juxt :type :name)))
        (:forms (file-outline source-str))))

(defn- source-list-syntaxes
  "Parse source into inspected top-level list forms."
  [source-str]
  (let [root (z/of-string source-str {:track-position? true})]
    (sibling-list-syntaxes root (source-head-resolver root))))

(defn registered-member-forms
  "Return member projections contributed by registered macro semantics."
  [source-str]
  (when (and source-str (not (str/blank? source-str)))
    (rescue []
      (->> (source-list-syntaxes source-str)
           (mapcat #(get-in % [:registered-semantics :members] []))
           vec))))

(defn- protocol-syntax?
  "True when inspected list syntax declares a protocol."
  [{:keys [head-symbol]}]
  (= 'defprotocol head-symbol))

(defn- protocol-method-syntaxes
  "Inspect list-shaped members nested directly inside a protocol declaration."
  [{:keys [head-location head-resolver]}]
  (sibling-list-syntaxes
   (some-> head-location z/right z/right)
   (or head-resolver semantics/identity-head-resolver)))

(defn- protocol-method-descriptor
  "Promote one protocol member's syntax to a semantic member descriptor."
  [parent {:keys [location head-location head-symbol]}]
  (when (symbol? head-symbol)
    (let [signature-tail (z/right head-location)]
      (form/member-descriptor
       (form/form-identity :defprotocol-method (name head-symbol))
       (form/form-signature
        (pmeta/extract-arities-from signature-tail)
        (pmeta/extract-docstring-from signature-tail)
        false)
       (form/form-membership parent)
       (zloc-source location)))))

(defn- protocol-member-descriptors
  "Describe every valid method nested in one protocol declaration."
  [protocol-syntax]
  (let [parent (:name (list-form-identity protocol-syntax))]
    (keep #(protocol-method-descriptor parent %)
          (protocol-method-syntaxes protocol-syntax))))

(defn protocol-method-descriptors
  "Return semantic descriptors for every valid defprotocol member in source.

   Signatures remain domain data even though protocol-method-forms intentionally
   preserves its established, source-address compatibility map."
  [source-str]
  (when (and source-str (not (str/blank? source-str)))
    (rescue []
      (->> (source-list-syntaxes source-str)
           (filter protocol-syntax?)
           (mapcat protocol-member-descriptors)
           vec))))

(defn protocol-method-forms
  "Enumerate defprotocol methods as addressable compatibility entries.

   Protocol methods remain separate from file-outline's top-level forms.
   Their arities and docstrings live on protocol-method-descriptors; this
   projection deliberately keeps the established member-map key set."
  [source-str]
  (some->> (protocol-method-descriptors source-str)
           (mapv form/project-outline)))

(defn- typed-form-name
  [form short-name]
  (when-let [form-type (:type form)]
    (when (and (keyword? form-type)
               (not= :other form-type)
               (not (str/blank? short-name)))
      (str (name form-type) ":" short-name))))

(defn- reference-form?
  "True when a form NAMES a definition it does not introduce, so its name is a
   reference rather than a declaration."
  [form]
  (= :reference (:address-style form)))

(defn definition-form?
  "True when an outlined form DEFINES the name it carries.

   A `:reference` form (a function schema, a spec) NAMES a definition made
   elsewhere, so it never competes for that name: name-keyed lookup, the
   same-name ambiguity guard and every by-name edit must skip it."
  [form]
  (not (reference-form? form)))

(defn- named-form-anchors
  [namespace form discriminator]
  (if-let [declared (anchor/parse-anchor (:name form))]
    (let [short-name      (anchor/anchor->short-name declared)
          declared        (anchor/with-discriminator declared discriminator)
          short           (anchor/short-anchor short-name discriminator)
          file-qualified  (when (and namespace
                                     (nil? (anchor/anchor->ns declared)))
                            (anchor/qn-anchor namespace short-name discriminator))
          typed-name      (typed-form-name form short-name)
          typed-short     (when typed-name
                            (anchor/short-anchor typed-name discriminator))
          typed-qualified (when (and namespace typed-name)
                            (anchor/qn-anchor namespace typed-name discriminator))]
      (into #{}
            (remove nil?
                    (if (reference-form? form)
                      [typed-short typed-qualified]
                      [declared short file-qualified
                       typed-short typed-qualified]))))
    #{}))

(defn- extension-anchor
  "Anchor a form's EXTENDING namespace owns.

   For an extension form the written symbol names what is being extended, not
   where the extension lives: `(defmethod base/run :carto ...)` in ns ext.core
   is owned by ext.core, and `base` is a reference. Returns the extender's
   qualified spelling of the short name, or the short anchor when no namespace
   is known."
  [namespace form]
  (when-let [short-name (some-> (anchor/parse-anchor (:name form))
                                anchor/anchor->short-name)]
    (if namespace
      (anchor/qn-anchor namespace short-name)
      (anchor/short-anchor short-name))))

(defn- extension-anchors
  "Extender-owned Anchors for one extension form, bare and discriminated."
  [namespace form discriminator]
  (if-let [bare (extension-anchor namespace form)]
    (cond-> #{bare}
      discriminator (conj (anchor/with-discriminator bare discriminator)))
    #{}))

(defmulti form-anchors
  "Canonical Anchor values by which one parsed form is addressable.

   Dispatch is the form's syntax kind. The default method covers ordinary named
   forms and exposes both name and type:name spellings. Special forms add only
   the genuinely different address dimensions."
  (fn [_namespace form] (:type form)))

(defmethod form-anchors :default
  [namespace form]
  (named-form-anchors namespace form nil))

(defmethod form-anchors :defmethod
  [namespace form]
  (let [base          (named-form-anchors namespace form nil)
        discriminator (anchor/canonical-discriminator (:dispatch form))
        declared      (if discriminator
                        (into base (named-form-anchors namespace form discriminator))
                        base)]
    (into declared (extension-anchors namespace form discriminator))))

(defmethod form-anchors :defprotocol-method
  [namespace form]
  (let [method-anchors (named-form-anchors namespace form nil)
        parent-form    (assoc form
                              :type :defprotocol
                              :name (:parent form))
        member-anchors (named-form-anchors namespace parent-form (:name form))]
    (into method-anchors member-anchors)))

(defmethod form-anchors :ns
  [_namespace form]
  (if-let [namespace (:name form)]
    (into (named-form-anchors nil form nil)
          [(anchor/qn-anchor namespace "ns")])
    #{}))

(defn- addressable-forms*
  "Uncached. See `addressable-forms`."
  [source-str]
  (when-let [{:keys [ns forms]} (file-outline source-str)]
    (->> (concat forms
                 (protocol-method-forms source-str)
                 (registered-member-forms source-str))
         (keep (fn [outlined]
                 (let [anchors (form-anchors ns outlined)]
                   (when (seq anchors)
                     {:form outlined
                      :anchors anchors}))))
         vec)))

(defn addressable-forms
  "Promote named source forms into parsed forms paired with canonical Anchors.

   Universal structural addressing, including unnamed and nested syntax, lives
   in hive-shape.parse.address; this compatibility projection keeps named forms.

   Memoized on the source content: resolving one form by name walks this whole
   list, and callers resolve forms one at a time. See parse.outline-cache."
  [source-str]
  (ocache/cached ::addressable source-str #(addressable-forms* source-str)))

(defn- preferred-named-anchor
  [namespace form]
  (when-let [declared (anchor/parse-anchor (:name form))]
    (let [short-name (anchor/anchor->short-name declared)
          form-type  (:type form)
          style      (or (:address-style form)
                         (if (and (keyword? form-type)
                                  (tokens/def-form?
                                   (symbol (name form-type))))
                           :qualified
                           :typed))
          local-name (if (and (#{:typed :reference} style) (some? form-type))
                       (str (name form-type) ":" short-name)
                       short-name)
          target-ns  (or (anchor/anchor->ns declared) namespace)]
      (if target-ns
        (anchor/qn-anchor target-ns local-name)
        (anchor/short-anchor local-name)))))

(defmulti primary-form-anchor
  "Return the preferred semantic Anchor for one outlined form, or nil."
  (fn [_namespace form] (:type form)))

(defn primary-form-address
  "Return the preferred semantic address string for one outlined form, or nil."
  [namespace form]
  (some-> (primary-form-anchor namespace form)
          anchor/anchor->string))

(defn form-qn
  "The qualified name an outlined form is ADDRESSED by under `namespace`.

   The preferred semantic address when the form has one, and the plain
   `namespace/name` spelling when it does not. TOTAL: every outlined form
   answers a string, so no caller has to keep its own `(str ns \"/\" name)`
   fallback. Hand-rolled copies of that fallback are how two spellings of the
   same address drift apart.

   The fallback is narrower than it looks: an unregistered macro head is still
   addressed, by its TYPED spelling (`acme.core/unknown-head:orphan`), so the
   `namespace/name` branch is reached only by a form carrying no :name, which
   answers the bare `\"namespace/\"`. That degenerate answer is deliberate, not
   an oversight: it is what the callers being consolidated already mint, and a
   qn is a KG identity, so changing the spelling would orphan every edge
   already keyed by it."
  [namespace form]
  (or (primary-form-address namespace form)
      (str namespace "/" (:name form))))

(defmethod primary-form-anchor :ns
  [_namespace form]
  (when-let [namespace (:name form)]
    (anchor/qn-anchor namespace "ns")))

(defmethod primary-form-anchor :defprotocol-method
  [namespace form]
  (when-let [parent (:parent form)]
    (some-> (preferred-named-anchor namespace
                                    {:type :defprotocol
                                     :name parent})
            (anchor/with-discriminator (:name form)))))

(defmethod primary-form-anchor :defmethod
  [namespace form]
  (some-> (extension-anchor namespace form)
          (anchor/with-discriminator
           (anchor/canonical-discriminator (:dispatch form)))))

(defmethod primary-form-anchor :default
  [namespace form]
  (preferred-named-anchor namespace form))

(defn addressable-anchors
  "Set of all canonical Anchor values exposed by source-str."
  [source-str]
  (into #{}
        (mapcat :anchors)
        (or (addressable-forms source-str) [])))

(defn- anchor-candidates
  [address]
  (->> [(anchor/unqualified-anchor address) address]
       distinct
       vec))

(defn resolve-addressable-form
  "Resolve string-like address or Anchor to the underlying parsed form map.

   Unqualified projection is tried first for compatibility with source-local
   lookup. Exact qualification remains available for explicit aliases such as
   namespace/ns."
  [source-str requested]
  (when-let [address (anchor/parse-anchor requested)]
    (let [entries (addressable-forms source-str)]
      (some (fn [candidate]
              (some (fn [{:keys [form anchors]}]
                      (when (contains? anchors candidate)
                        form))
                    entries))
            (anchor-candidates address)))))

(defn- form->extraction
  [{:keys [body-str line end-line type name dispatch parent member?]}]
  (cond-> {:form-str   body-str
           :start-line line
           :end-line   end-line
           :type       type
           :name       name}
    member?       (assoc :parent parent :member? true)
    (not member?) (assoc :dispatch dispatch)))

(defn extract-form-at-line
  "Extract the complete form body containing a given line number.

   Input:  source-str  — Clojure source string
           target-line — 1-based line number
   Output: {:form-str str :start-line int :end-line int :type kw :name str|nil}
           or nil if no form contains that line"
  [source-str target-line]
  (when-let [{:keys [forms]} (file-outline source-str)]
    (some (fn [form]
            (when (<= (:line form) target-line (:end-line form))
              {:form-str   (:body-str form)
               :start-line (:line form)
               :end-line   (:end-line form)
               :type       (:type form)
               :name       (:name form)}))
          forms)))

(defn dispatch-match?
  "True when two discriminator spellings have the same canonical identity."
  [requested stored]
  (boolean
   (when (and requested stored)
     (= (anchor/canonical-discriminator requested)
        (anchor/canonical-discriminator stored)))))

(defn extract-form-by-name
  "Extract one addressable form by semantic address.

   Accepted spellings are generated by form-anchors rather than interpreted by
   a lookup-time special-case ladder:

     name
     namespace/name
     type:name
     namespace/type:name
     name::discriminator
     namespace/Protocol::member

   Returns the established extraction map shape; protocol members retain
   :parent and :member?, while top-level forms retain :dispatch."
  [source-str form-name]
  (some-> (resolve-addressable-form source-str form-name)
          form->extraction))

;; =============================================================================
;; Structural Pattern Search
;; =============================================================================

(defn find-forms-matching
  "Find all top-level forms matching a structural predicate.

   pred-map filters on structural properties:
     :type             — keyword or set of keywords
     :min-arity        — int, minimum args in any arity
     :max-arity        — int, maximum args in any arity
     :multi-arity?     — bool, has multiple arities
     :min-nesting      — int, minimum nesting depth
     :min-let-bindings — int, minimum let-binding count
     :has-docstring?   — bool
     :private?         — bool
     :name-pattern     — regex pattern or string for form name

   Input:  source-str — Clojure source string
           pred-map   — filter criteria map
   Output: vec of form maps (same shape as file-outline :forms entries)"
  [source-str pred-map]
  (when-let [{:keys [forms]} (file-outline source-str)]
    (let [{:keys [type min-arity max-arity multi-arity?
                  min-nesting min-let-bindings
                  has-docstring? private? name-pattern]} pred-map
          type-set  (cond
                      (keyword? type) #{type}
                      (set? type)     type
                      :else           nil)
          name-re   (when name-pattern
                      (if (string? name-pattern)
                        (re-pattern name-pattern)
                        name-pattern))]
      (->> forms
           (filter (fn [form]
                     (and
                      ;; Type filter
                      (or (nil? type-set) (type-set (:type form)))
                      ;; Arity filters
                      (or (nil? min-arity)
                          (some #(>= (count (:args %)) min-arity) (:arities form)))
                      (or (nil? max-arity)
                          (some #(<= (count (:args %)) max-arity) (:arities form)))
                      ;; Multi-arity
                      (or (nil? multi-arity?)
                          (= multi-arity? (> (count (:arities form)) 1)))
                      ;; Nesting
                      (or (nil? min-nesting)
                          (>= (:nesting-depth form) min-nesting))
                      ;; Let bindings
                      (or (nil? min-let-bindings)
                          (>= (:let-bindings form) min-let-bindings))
                      ;; Docstring
                      (or (nil? has-docstring?)
                          (= has-docstring? (some? (:docstring form))))
                      ;; Private
                      (or (nil? private?)
                          (= private? (:private? form)))
                      ;; Name pattern
                      (or (nil? name-re)
                          (and (:name form) (re-find name-re (:name form)))))))
           vec))))

;; =============================================================================
;; Namespace Declaration
;; =============================================================================

(defn extract-ns-declaration
  "Parse the ns declaration from source, extracting requires, imports.

   Input:  source-str — Clojure source string
   Output: {:ns-name str
            :requires [{:ns str :as str|nil :refer [str]|nil}]
            :imports  [str]
            :meta     map|nil}
           or nil if no ns form"
  [source-str]
  (when-let [{:keys [forms]} (file-outline source-str)]
    (when-let [ns-form (first (filter #(= :ns (:type %)) forms))]
      (rescue nil
        (let [zloc      (z/of-string (:body-str ns-form))
                      name-loc  (some-> (z/down zloc) z/right)
                      ns-name   (when name-loc (str (tokens/safe-sexpr name-loc)))
                      rest-locs (when name-loc (pzip/zloc-siblings (z/right name-loc)))
                      clauses   (pmeta/find-ns-clauses rest-locs)]
                  (assoc clauses :ns-name ns-name :meta nil))))))

(defn source-ns
  "The namespace `source-str` declares, as a string, or nil when it declares
   none.

   Reads the first top-level `(ns ...)` or `(in-ns '...)` form. Metadata on the
   name is stripped and the `in-ns` quote is not part of the result. Never
   throws: unparsable input yields nil.

   Walks top-level forms and stops at the first hit, so it costs a fraction of
   `file-outline` when the namespace is all the caller wants."
  [source-str]
  (when (and source-str (not (str/blank? source-str)))
    (rescue nil
      (loop [loc (z/of-string source-str)]
        (when loc
          (or (when (= :list (z/tag loc))
                (when-let [head (z/down loc)]
                  (when (contains? #{'ns 'in-ns} (tokens/safe-sexpr head))
                    (pmeta/extract-ns-form-name head))))
              (recur (z/right loc))))))))

(defn ns-alias-map
  "{alias-or-full-ns-str ns-str} for a file's requires, so a symbol written
   `p/IFoo` and one written `full.ns/IFoo` both resolve to the same namespace.

   Every required ns maps to itself, and each `:as` alias maps to its target.
   {} when the file has no ns form or none of it parses."
  [source-str]
  (or (rescue nil
        (reduce (fn [m {:keys [ns as]}]
                  (cond-> (assoc m ns ns)
                    (seq as) (assoc as ns)))
                {}
                (:requires (extract-ns-declaration source-str))))
      {}))

(defn impl-protocol-symbols
  "The protocol/interface symbols a defrecord, deftype, or reify form names,
   in source order and exactly as written. Returns [] for blank, unrelated, or
   unparseable input."
  [form-str]
  (if (str/blank? (str form-str))
    []
    (rescue []
      (let [zloc  (z/of-string form-str)
            head  (some-> (z/down zloc) tokens/safe-sexpr)
            kind  (when (symbol? head) (name head))
            start (case kind
                    ("defrecord" "deftype")
                    (some-> (z/down zloc) z/right z/right z/right)

                    "reify"
                    (some-> (z/down zloc) z/right)

                    nil)]
        (loop [loc start
               acc []]
          (if (nil? loc)
            acc
            (let [sexpr (tokens/safe-sexpr loc)]
              (recur (z/right loc)
                     (if (and (= :token (z/tag loc))
                              (symbol? sexpr))
                       (conj acc (str sexpr))
                       acc)))))))))

;; =============================================================================
;; Structural Diff
;; =============================================================================

(defn forms-diff
  "Compare two source strings structurally, returning added/removed/changed forms.

   Input:  old-source — string of original Clojure source
           new-source — string of modified Clojure source
   Output: {:added   [{:name str :type kw :line int}]
            :removed [{:name str :type kw :line int}]
            :changed [{:name str :type kw :old-line int :new-line int
                        :complexity-delta {:nesting-depth int :let-bindings int}}]}"
  [old-source new-source]
  (let [old-outline (file-outline old-source)
        new-outline (file-outline new-source)
        old-forms   (or (:forms old-outline) [])
        new-forms   (or (:forms new-outline) [])
        ;; Index by name (only named forms can be tracked)
        old-by-name (into {} (keep (fn [f] (when (:name f) [(:name f) f]))) old-forms)
        new-by-name (into {} (keep (fn [f] (when (:name f) [(:name f) f]))) new-forms)
        old-names   (set (keys old-by-name))
        new-names   (set (keys new-by-name))
        added       (->> (set/difference new-names old-names)
                         (mapv (fn [n] (let [f (new-by-name n)]
                                         {:name n :type (:type f) :line (:line f)}))))
        removed     (->> (set/difference old-names new-names)
                         (mapv (fn [n] (let [f (old-by-name n)]
                                         {:name n :type (:type f) :line (:line f)}))))
        changed     (->> (set/intersection old-names new-names)
                         (keep (fn [n]
                                 (let [old-f (old-by-name n)
                                       new-f (new-by-name n)]
                                   (when (not= (:body-str old-f) (:body-str new-f))
                                     {:name             n
                                      :type             (:type new-f)
                                      :old-line         (:line old-f)
                                      :new-line         (:line new-f)
                                      :complexity-delta {:nesting-depth (- (:nesting-depth new-f)
                                                                           (:nesting-depth old-f))
                                                         :let-bindings  (- (:let-bindings new-f)
                                                                           (:let-bindings old-f))}}))))
                         vec)]
    {:added   added
     :removed removed
     :changed changed}))

(malli.core/=> dispatch-match? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :boolean])

(malli.core/=> file-outline [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] [:or :map :nil]])

(malli.core/=> forms-diff [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :map])

(malli.core/=> private-form? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map :any] :boolean])

(malli.core/=> protocol-syntax? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map] :boolean])

(malli.core/=> symbol-named-def-head? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :boolean])

(malli.core/=> wrapper-syntax? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map] :boolean])

(malli.core/=> source-ns
               [:=> [:cat forms-schema/SourceString] [:maybe forms-schema/NamespaceName]])

(malli.core/=> extract-ns-declaration
               [:=> [:cat forms-schema/SourceString] [:maybe forms-schema/NsDeclaration]])

(malli.core/=> ns-alias-map
               [:=> [:cat forms-schema/SourceString] forms-schema/AliasMap])

(malli.core/=> impl-protocol-symbols
               [:=> [:cat forms-schema/SourceString] forms-schema/ImplementationSymbols])

(malli.core/=> protocol-method-forms
               [:=> [:cat forms-schema/SourceString] [:maybe [:vector forms-schema/MemberForm]]])

(malli.core/=> protocol-method-descriptors
               [:=> [:cat forms-schema/SourceString] [:maybe [:vector forms-schema/ProtocolMemberDescriptor]]])

(malli.core/=> registered-member-forms
               [:=> [:cat forms-schema/SourceString] [:maybe [:vector :map]]])

(malli.core/=> addressable-forms
               [:=> [:cat forms-schema/SourceString] forms-schema/AddressableFormsResult])

(malli.core/=> addressable-anchors
               [:=> [:cat forms-schema/SourceString] forms-schema/AnchorSet])

(malli.core/=> addressable-handles
               [:=> [:cat forms-schema/SourceString] forms-schema/AddressableHandles])

(malli.core/=> resolve-addressable-form
               [:=> [:cat forms-schema/SourceString forms-schema/Address] [:maybe forms-schema/ParsedForm]])

(malli.core/=> extract-form-by-name
               [:=> [:cat forms-schema/SourceString forms-schema/Address] [:maybe forms-schema/Extraction]])

(malli.core/=> extract-form-at-line
               [:=> [:cat forms-schema/SourceString :int] [:maybe forms-schema/LineExtraction]])

(malli.core/=> find-forms-matching
               [:=> [:cat forms-schema/SourceString [:maybe forms-schema/PredMap]] [:maybe [:vector forms-schema/OutlineForm]]])

(malli.core/=> definition-form?
               [:=> [:cat :map] :boolean])

(malli.core/=> source-head-resolver
               [:=> [:cat forms-schema/Zloc] forms-schema/MacroHeadResolver])

(malli.core/=> semantic-list-form
               [:=> [:cat forms-schema/Zloc forms-schema/MacroHeadResolver] [:maybe forms-schema/OutlineForm]])

(malli.core/=> form-anchors
               [:=> [:cat [:maybe :string] [:maybe :map]] forms-schema/AnchorSet])

(malli.core/=> primary-form-anchor
               [:=> [:cat [:maybe :string] [:maybe :map]] [:maybe forms-schema/Anchor]])

(malli.core/=> primary-form-address
               [:=> [:cat [:maybe :string] [:maybe :map]] [:maybe :string]])

(malli.core/=> form-qn
               [:=> [:cat [:maybe :string] [:maybe :map]] :string])
