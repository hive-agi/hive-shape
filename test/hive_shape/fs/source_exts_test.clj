;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.source-exts-test
  "Contract tests for hive-shape.fs.source-exts — closes all 17 public vars.

   NOTHING here transcribes a registry projection's current value. Registering
   a dialect is an ordinary act and must not redden this suite; a test that
   spells out today's answer is a stale pin, not a contract. Membership therefore comes from the projection,
   and the property the code actually guarantees is asserted separately.

   Contracts pinned here:
   - the three dotted extension sets equal their registry projections
     (:dialect/compile-target? / :dialect/syntax? / :dialect/tracked?), the
     bare mirrors equal the dotted sets with the leading dot stripped, and no
     set may hold an extension no dialect owns
   - the containment ladder clojure-source-exts ⊂ clojure-syntax-exts ⊂
     tracked-source-exts is STRICT, with each rung difference asserted as the
     registry partition that produces it rather than as a literal
   - clojure-syntax-exts-ordered equals the ordered projection, starts at
     \".clj\", and is duplicate-free
   - the three predicates agree with their sets on members and non-members:
     nil path → nil (not false), non-nil path → proper boolean, suffix match
     is case-sensitive and requires the leading dot, java.io.File coerces
     via str
   - predicate monotonicity: clojure-source-ext? implies clojure-syntax-ext?
     implies tracked-source-ext?
   - a registered-but-untracked dialect (.phel) sits in NO extension set, so a
     non-nil dialect does not imply tracked-source-ext?
   - dialect-of-path / features-for-path / reader-passes-for-path value tables
     keyed by a path whose extension one dialect owns, plus the .cljc
     single-pass default #{:clj}, its two-pass [#{:clj} #{:cljs}] expansion
     with :clj first, the #{:clj} conservative default for unknown paths, and
     features-for-path always equalling the first reader pass
   - the multi-dialect fan-out — dialects-reading, the 2-arity
     reader-passes-for-path, all-reader-passes-for-path — derived per
     extension from :dialect/reads, and native-ext round-tripping through
     dialect-of-path for EVERY registered dialect, so a new one cannot slip in
     untested"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.set :as set]
            [hive-shape.fs.dialect.registry :as reg]
            [hive-shape.fs.source-exts :as sx])
  (:import (java.io File)))

;; =============================================================================
;; Exact values — the 7 data vars
;; =============================================================================

(deftest exact-set-values
  (testing "each dotted set IS the registry projection it claims to be"
    (is (= sx/clojure-source-exts
           (set (reg/exts-where sx/registry :dialect/compile-target?))))
    (is (= sx/clojure-syntax-exts
           (set (reg/exts-where sx/registry :dialect/syntax?))))
    (is (= sx/tracked-source-exts
           (set (reg/exts-where sx/registry :dialect/tracked?)))))
  (testing "each bare mirror is its dotted twin with the leading dot stripped"
    (is (= sx/clojure-source-exts-bare
           (into #{} (map #(subs % 1)) sx/clojure-source-exts)))
    (is (= sx/clojure-syntax-exts-bare
           (into #{} (map #(subs % 1)) sx/clojure-syntax-exts)))
    (is (= sx/tracked-source-exts-bare
           (into #{} (map #(subs % 1)) sx/tracked-source-exts))))
  (testing "a set may narrow the registry, never invent an extension"
    (let [owned (into #{} (mapcat :dialect/exts) sx/registry)]
      (is (set/subset? sx/tracked-source-exts owned))
      (is (set/subset? sx/clojure-syntax-exts owned))
      (is (set/subset? sx/clojure-source-exts owned))))
  (testing "ordered vec: registry order, .clj first, duplicate-free"
    ;; `.clj` stays first because this vector drives JVM-side ns->file
    ;; probing; cljw's OWN probe order (.cljw first, ADR-0189) is the
    ;; runtime's concern, not the indexer's.
    (is (= (reg/exts-where sx/registry :dialect/syntax?)
           sx/clojure-syntax-exts-ordered)
        "the vector must follow registry order, not sort or group")
    (is (= ".clj" (first sx/clojure-syntax-exts-ordered)))
    (is (= sx/clojure-syntax-exts (set sx/clojure-syntax-exts-ordered)))
    (is (= (count sx/clojure-syntax-exts-ordered)
           (count (set sx/clojure-syntax-exts-ordered))))))

(deftest phel-is-registered-but-not-tracked
  ;; Phel is PHP-hosted and its surface is not Clojure syntax, so it carries a
  ;; dialect id for provenance while staying out of every extension set.
  (is (= :phel (sx/dialect-of-path "core.phel")))
  (is (false? (sx/clojure-source-ext? "core.phel")))
  (is (false? (sx/clojure-syntax-ext? "core.phel")))
  (is (false? (sx/tracked-source-ext? "core.phel")))
  (is (= #{:phel} (sx/features-for-path "core.phel"))))

;; =============================================================================
;; Containment ladder + mirror coherence
;; =============================================================================

(deftest containment-ladder
  (let [syntax-not-target (set (reg/exts-where sx/registry
                                               #(and (:dialect/syntax? %)
                                                     (not (:dialect/compile-target? %)))))
        tracked-not-syntax (set (reg/exts-where sx/registry
                                                #(and (:dialect/tracked? %)
                                                      (not (:dialect/syntax? %)))))
        bare               #(into #{} (map (fn [e] (subs e 1))) %)]
    (testing "dotted: source ⊂ syntax ⊂ tracked, strictly"
      (is (set/subset? sx/clojure-source-exts sx/clojure-syntax-exts))
      (is (set/subset? sx/clojure-syntax-exts sx/tracked-source-exts))
      (is (seq syntax-not-target)
          "the ladder must stay STRICT: a syntax-only dialect has to exist")
      (is (seq tracked-not-syntax)
          "and so does a tracked non-syntax one, or tracked collapses onto syntax"))
    (testing "each rung difference is the registry partition that produces it"
      (is (= syntax-not-target
             (set/difference sx/clojure-syntax-exts sx/clojure-source-exts)))
      (is (= tracked-not-syntax
             (set/difference sx/tracked-source-exts sx/clojure-syntax-exts))))
    (testing "bare mirrors follow the same strict ladder"
      (is (set/subset? sx/clojure-source-exts-bare sx/clojure-syntax-exts-bare))
      (is (set/subset? sx/clojure-syntax-exts-bare sx/tracked-source-exts-bare))
      (is (= (bare syntax-not-target)
             (set/difference sx/clojure-syntax-exts-bare sx/clojure-source-exts-bare)))
      (is (= (bare tracked-not-syntax)
             (set/difference sx/tracked-source-exts-bare sx/clojure-syntax-exts-bare))))
    (testing "each bare set is its dotted twin with the leading dot stripped"
      (is (= sx/clojure-source-exts-bare (bare sx/clojure-source-exts)))
      (is (= sx/clojure-syntax-exts-bare (bare sx/clojure-syntax-exts)))
      (is (= sx/tracked-source-exts-bare (bare sx/tracked-source-exts))))
    (testing "ordered vec covers exactly the syntax set"
      (is (= sx/clojure-syntax-exts (set sx/clojure-syntax-exts-ordered))))))

;; =============================================================================
;; Predicates agree with their sets — members, non-members, edge inputs
;; =============================================================================

(def ^:private predicate-cases
  ;; [path source? syntax? tracked? label]
  [["src/core.clj"      true  true  true  "plain .clj"]
   ["src/shared.cljc"   true  true  true  ".cljc is a compile target"]
   ["ui/app.cljs"       true  true  true  ".cljs is a compile target"]
   ["init/config.cljel" false true  true  ".cljel is syntax+tracked, not a compile target"]
   ["clr/core.cljr"     true  true  true  ".cljr is a ClojureCLR compile target"]
   ["tasks/build.bb"    true  true  true  ".bb is a babashka compile target"]
   ["py/core.lpy"       true  true  true  ".lpy is a Basilisp compile target"]
   ["rs/core.cljrs"     true  true  true  ".cljrs is a clojurust compile target"]
   ["php/core.phel"     false false false ".phel is registered but not Clojure syntax"]
   ["deps.edn"          false false true  ".edn is tracked only"]
   ["site/core.el"      false false false "elisp proper is none of them"]
   ["notes.txt"         false false false "prose"]
   ["Main.java"         false false false "other language"]
   ["src/core.CLJ"      false false false "suffix match is case-sensitive (upper)"]
   ["src/core.Clj"      false false false "suffix match is case-sensitive (mixed)"]
   ["myclj"             false false false "bare ext tail without the dot does not match"]
   ["cljc"              false false false "the bare ext string itself does not match"]
   [".clj"              true  true  true  "dotfile named exactly .clj still suffix-matches"]
   ["a/b.edn.clj"       true  true  true  "only the final suffix counts — .clj wins"]
   ["a/b.clj.edn"       false false true  "trailing .edn shadows the earlier .clj"]
   [""                  false false false "empty string matches nothing"]])

(deftest predicates-agree-with-sets
  (doseq [[path source? syntax? tracked? label] predicate-cases]
    (testing label
      (is (= source? (sx/clojure-source-ext? path))
          (str "clojure-source-ext? on " (pr-str path)))
      (is (= syntax? (sx/clojure-syntax-ext? path))
          (str "clojure-syntax-ext? on " (pr-str path)))
      (is (= tracked? (sx/tracked-source-ext? path))
          (str "tracked-source-ext? on " (pr-str path))))))

(deftest predicate-nil-and-coercion
  (testing "nil path returns nil, not false"
    (is (nil? (sx/clojure-source-ext? nil)))
    (is (nil? (sx/clojure-syntax-ext? nil)))
    (is (nil? (sx/tracked-source-ext? nil)))
    (is (nil? (sx/dialect-of-path nil))))
  (testing "non-nil miss returns boolean false, not nil"
    (is (false? (sx/clojure-source-ext? "README.md")))
    (is (false? (sx/clojure-syntax-ext? "README.md")))
    (is (false? (sx/tracked-source-ext? "README.md"))))
  (testing "non-nil hit returns boolean true"
    (is (true? (sx/clojure-source-ext? "src/core.clj")))
    (is (true? (sx/clojure-syntax-ext? "init.cljel")))
    (is (true? (sx/tracked-source-ext? "deps.edn"))))
  (testing "java.io.File coerces via str"
    (is (true? (sx/clojure-source-ext? (File. "src/hive_shape/core.clj"))))
    (is (true? (sx/clojure-syntax-ext? (File. "elisp/init.cljel"))))
    (is (true? (sx/tracked-source-ext? (File. "deps.edn"))))
    (is (= :cljc (sx/dialect-of-path (File. "src/shared.cljc"))))
    (is (false? (sx/clojure-source-ext? (File. "build.gradle"))))))

(deftest predicate-monotonicity
  ;; source-ext? ⇒ syntax-ext? ⇒ tracked-ext?, asserted as material
  ;; implication so every path exercises both checks.
  (doseq [path ["a.clj" "a.cljc" "a.cljs" "a.cljel" "a.edn" "a.el" "a.txt"
                "a" "" ".clj" "x.CLJS" "dir/x.clj.edn" "dir/x.edn.clj"]]
    (testing (pr-str path)
      (is (or (not (sx/clojure-source-ext? path))
              (true? (sx/clojure-syntax-ext? path)))
          "clojure-source-ext? must imply clojure-syntax-ext?")
      (is (or (not (sx/clojure-syntax-ext? path))
              (true? (sx/tracked-source-ext? path)))
          "clojure-syntax-ext? must imply tracked-source-ext?"))))

;; =============================================================================
;; dialect-of-path — value table + coherence with the predicates
;; =============================================================================

(def ^:private dialect-cases
  ;; [path expected-dialect]
  [["src/core.clj"    :clj]
   ["src/shared.cljc" :cljc]
   ["ui/app.cljs"     :cljs]
   ["init/em.cljel"   :cljel]
   ["clr/core.cljr"   :cljr]
   ["tasks/build.bb"  :bb]
   ["py/core.lpy"     :lpy]
   ["rs/core.cljrs"   :cljrs]
   ["php/core.phel"   :phel]
   ["deps.edn"        :edn]
   ["site/core.el"    nil]
   ["notes.txt"       nil]
   ["myclj"           nil]
   ["src/core.CLJ"    nil]
   ["a/b.edn.clj"     :clj]
   ["a/b.clj.edn"     :edn]
   [""                nil]])

(deftest dialect-of-path-table
  (doseq [[path expected] dialect-cases]
    (testing (pr-str path)
      (is (= expected (sx/dialect-of-path path))))))

(deftest dialect-predicate-coherence
  ;; Each predicate must agree with the registry attribute it derives from,
  ;; for every path. A non-nil dialect no longer implies tracked — .phel is
  ;; registered and untracked.
  (doseq [path ["a.clj" "a.cljc" "a.cljs" "a.cljel" "a.cljr" "a.bb" "a.lpy"
                "a.cljrs" "a.phel" "a.edn" "a.el" "a.org" "a" ".cljel"
                "b.CLJC" "dir/x.clj.edn"]]
    (let [d (sx/dialect-of-path path)
          entry (reg/dialect sx/registry d)]
      (testing (pr-str path)
        (is (= (boolean (:dialect/compile-target? entry))
               (sx/clojure-source-ext? path)))
        (is (= (boolean (:dialect/syntax? entry))
               (sx/clojure-syntax-ext? path)))
        (is (= (boolean (:dialect/tracked? entry))
               (sx/tracked-source-ext? path)))))))

;; =============================================================================
;; features-for-path / reader-passes-for-path — tables + first-pass invariant
;; =============================================================================

(def ^:private feature-cases
  ;; [path single-pass-features reader-passes]
  [["a.clj"    #{:clj}       [#{:clj}]]
   ["a.cljs"   #{:cljs}      [#{:cljs}]]
   ["a.cljc"   #{:clj}       [#{:clj} #{:cljs}]]
   ["a.cljel"  #{:cljel}     [#{:cljel}]]
   ["a.cljr"   #{:cljr :clj} [#{:cljr :clj}]]
   ["a.bb"     #{:bb :clj}   [#{:bb :clj}]]
   ["a.lpy"    #{:lpy}       [#{:lpy}]]
   ["a.cljrs"  #{:rust}      [#{:rust}]]
   ["a.phel"   #{:phel}      [#{:phel}]]
   ["a.edn"    #{:clj}       [#{:clj}]]
   ["a.txt"    #{:clj}       [#{:clj}]]
   ["a.CLJS"   #{:clj}       [#{:clj}]]
   [nil        #{:clj}       [#{:clj}]]])

(deftest features-and-reader-passes
  (doseq [[path feats passes] feature-cases]
    (testing (pr-str path)
      (is (= feats (sx/features-for-path path)))
      (is (= passes (sx/reader-passes-for-path path)))
      (is (= (sx/features-for-path path)
             (first (sx/reader-passes-for-path path)))
          "single-pass features must equal the first reader pass")))
  (testing ".cljc two-pass expansion keeps :clj first"
    (let [passes (sx/reader-passes-for-path "x.cljc")]
      (is (= 2 (count passes)))
      (is (= #{:clj} (first passes)))
      (is (= #{:cljs} (second passes))))))

;; =============================================================================
;; Multi-dialect fan-out — dialects-reading / all-reader-passes / native-ext
;; =============================================================================

(deftest dialects-reading-table
  (let [readers-of (fn [ext]
                     (into [] (comp (filter #(contains? (:dialect/reads %) ext))
                                    (map :dialect/id))
                           sx/registry))]
    (testing "every owned extension is consumed by exactly the dialects declaring it"
      (doseq [[ext id] (reg/ext->id sx/registry)]
        (testing ext
          (is (= (readers-of ext) (sx/dialects-reading (str "src/core" ext))))
          (is (contains? (set (sx/dialects-reading (str "src/core" ext))) id)
              "an owner always reads what it owns"))))
    (testing "the portable extension is the shared one, natives are not"
      (let [portable (count (sx/dialects-reading "x.cljc"))]
        (is (< 1 portable)
            ".cljc must be readable by more than one dialect")
        (doseq [[ext _] (reg/ext->id sx/registry)
                :when (= 1 (count (readers-of ext)))]
          (testing ext
            (is (= (readers-of ext) (sx/dialects-reading (str "src/core" ext)))
                "a native extension is consumed only by its owner")))))
    (testing "an unknown extension is consumed by nothing"
      (is (= [] (sx/dialects-reading "README.md")))
      (is (= [] (sx/dialects-reading nil))))))

(deftest all-reader-passes-fans-out-over-every-reader
  (testing ".cljc expands to one pass per dialect that reads it, in registry order"
    (is (= (into [] (comp (filter #(contains? (:dialect/reads %) ".cljc"))
                          (map #(set (:dialect/features %)))
                          (remove empty?))
                 sx/registry)
           (sx/all-reader-passes-for-path "x.cljc"))))
  (testing "the portable entry contributes no pass of its own"
    (is (not (some #{#{}} (sx/all-reader-passes-for-path "x.cljc")))))
  (testing "a single-dialect extension still yields exactly one pass"
    (doseq [[ext id] (reg/ext->id sx/registry)
            :let [readers (filter #(contains? (:dialect/reads %) ext) sx/registry)]
            :when (and (= 1 (count readers))
                       (seq (:dialect/features (first readers))))]
      (testing ext
        (is (= [(set (:dialect/features (reg/dialect sx/registry id)))]
               (sx/all-reader-passes-for-path (str "x" ext)))))))
  (testing "unknown paths fall back to the conservative default"
    (is (= [#{:clj}] (sx/all-reader-passes-for-path "notes.txt")))
    (is (= [#{:clj}] (sx/all-reader-passes-for-path nil)))))

(deftest reader-passes-2-arity-honours-the-requested-dialects
  (testing "explicit ids drive the portable expansion, in the order given"
    (is (= [#{:rust} #{:clj}]
           (sx/reader-passes-for-path "x.cljc" [:cljrs :clj])))
    (is (= [#{:cljw :clj}]
           (sx/reader-passes-for-path "x.cljc" [:cljw]))))
  (testing "ids with no platform features are skipped"
    (is (= [#{:clj}] (sx/reader-passes-for-path "x.cljc" [:cljc :clj :edn]))))
  (testing "an empty or unknown id list falls back to the default pass"
    (is (= [#{:clj}] (sx/reader-passes-for-path "x.cljc" [])))
    (is (= [#{:clj}] (sx/reader-passes-for-path "x.cljc" [:nope]))))
  (testing "a non-portable extension ignores the requested ids"
    (is (= [#{:cljs}] (sx/reader-passes-for-path "x.cljs" [:cljrs :lpy])))
    (is (= [#{:clj}] (sx/reader-passes-for-path "x.clj" [:cljrs])))))

(deftest native-ext-round-trips-with-dialect-of-path
  (testing "EVERY registered dialect round-trips, so a new one cannot go untested"
    (doseq [id (reg/ids sx/registry)]
      (testing (str id)
        (let [e (sx/native-ext id)]
          (is (some? e))
          (is (= id (sx/dialect-of-path (str "src/core" e)))))))
    (is (= (count (reg/ids sx/registry))
           (count (reg/ext->id sx/registry)))
        "one owned extension per dialect; a dialect owning two needs a case here"))
  (testing "ClojureWasm owns .cljw (ADR-0189)"
    (is (= ".cljw" (sx/native-ext :cljw)))
    (is (= :cljw (sx/dialect-of-path "src/core.cljw"))))
  (testing "an unregistered dialect owns none"
    (is (nil? (sx/native-ext :nope)))))

;; =============================================================================
;; Scanner projections — which extensions an analyzer sees vs must be fs-walked
;; =============================================================================

(deftest scanner-projections-partition-the-tracked-code-exts
  (testing "each half is the registry projection it claims to be"
    (is (= sx/lsp-source-exts
           (set (reg/exts-where sx/registry #(and (:dialect/tracked? %)
                                                  (:dialect/lsp? %))))))
    (is (= sx/fs-walked-source-exts
           (set (reg/exts-where sx/registry #(and (:dialect/tracked? %)
                                                  (not (:dialect/lsp? %))
                                                  (not= :data (:dialect/kind %))))))))
  (testing "the two are disjoint and together cover every tracked CODE ext"
    (is (empty? (set/intersection sx/lsp-source-exts sx/fs-walked-source-exts)))
    (is (= (disj sx/tracked-source-exts ".edn")
           (set/union sx/lsp-source-exts sx/fs-walked-source-exts))))
  (testing "neither half is empty, or the partition has silently collapsed"
    (is (contains? sx/lsp-source-exts ".clj")
        ".clj is the anchor of the analyzer half")
    (is (seq sx/fs-walked-source-exts)))
  (testing "every tracked code dialect lands in exactly one half"
    (doseq [d sx/registry
            :when (and (:dialect/tracked? d) (not= :data (:dialect/kind d)))
            ext (:dialect/exts d)]
      (testing ext
        (is (= (boolean (:dialect/lsp? d)) (contains? sx/lsp-source-exts ext)))
        (is (= (not (:dialect/lsp? d)) (contains? sx/fs-walked-source-exts ext))))))
  (testing ".edn is tracked but belongs to neither — carto discovers it separately"
    (is (not (contains? sx/lsp-source-exts ".edn")))
    (is (not (contains? sx/fs-walked-source-exts ".edn"))))
  (testing ".cljw is fs-walked because clj-kondo's DIRECTORY crawl skips it"
    ;; kondo lints an explicitly-named .cljw, but its directory walk only
    ;; picks up .clj/.cljc/.cljs/.edn — measured 2026-08-14. A scan that
    ;; took .cljw off the analyzer would silently index nothing.
    (is (contains? sx/fs-walked-source-exts ".cljw"))
    (is (not (contains? sx/lsp-source-exts ".cljw")))))

(deftest lsp-source-ext?-is-the-analyzer-half-as-a-predicate
  ;; The SET is what the registry projects; the PREDICATE is what a scan
  ;; consumer calls. Both carto consumers used to carry their own
  ;; `#"\.clj[cs]?$"` instead, which dropped .cljd — a tracked dialect the
  ;; analyzer does surface. Exporting the predicate is what makes the
  ;; projection reachable, so there is nothing left to re-spell.
  (testing "true for exactly the analyzer-surfaced extensions"
    (doseq [ext sx/lsp-source-exts]
      (testing ext
        (is (true? (sx/lsp-source-ext? (str "src/demo/a" ext)))))))
  (testing "false for every tracked code ext the analyzer does NOT surface"
    (doseq [ext sx/fs-walked-source-exts]
      (testing ext
        (is (false? (sx/lsp-source-ext? (str "src/demo/a" ext)))))))
  (testing "nil path answers nil, not false, like its sibling predicates"
    (is (nil? (sx/lsp-source-ext? nil))))
  (testing "every tracked CODE path is claimed by exactly one half"
    ;; The universe comes from tracked-source-exts, independent of either
    ;; half, so an extension both halves drop fails here rather than being
    ;; indexed by nothing in silence.
    (doseq [ext (disj sx/tracked-source-exts ".edn")]
      (testing ext
        (is (not= (sx/lsp-source-ext? (str "src/demo/a" ext))
                  (contains? sx/fs-walked-source-exts ext)))))))

(deftest strip-source-ext-removes-every-dialect-extension
  ;; The projection consumers actually needed when deriving a namespace from a
  ;; path. A `#"\.clj[cs]?$"` literal strips three of ten and leaves the rest
  ;; glued on, which yields a well-formed symbol naming nothing rather than an
  ;; error — so the universe here is the registry set, never a literal.
  (testing "every Clojure-syntax extension comes off"
    (doseq [ext sx/clojure-syntax-exts]
      (testing ext
        (is (= "src/demo/my_file" (sx/strip-source-ext (str "src/demo/my_file" ext)))))))
  (testing "longest match wins, so .cljrs is not read as .cljr"
    (is (= "a/b" (sx/strip-source-ext "a/b.cljrs")))
    (is (= "a/b" (sx/strip-source-ext "a/b.cljr"))))
  (testing "a non-Clojure extension is left intact rather than guessed at"
    (is (= "a/b.md" (sx/strip-source-ext "a/b.md")))
    (is (= "a/b.edn" (sx/strip-source-ext "a/b.edn")))
    (is (= "a/b" (sx/strip-source-ext "a/b"))))
  (testing "nil in, nil out"
    (is (nil? (sx/strip-source-ext nil)))))

;; =============================================================================
;; Source roots — per-dialect defaults, not one clj-centric literal
;; =============================================================================

(deftest source-roots-are-declared-per-dialect
  (testing "each dialect reports only its OWN declared roots (ISP)"
    (doseq [id (reg/ids sx/registry)]
      (testing (str id)
        (is (= (vec (:dialect/source-roots (reg/dialect sx/registry id)))
               (vec (sx/source-roots-for id)))
            "source-roots-for must not leak the union into a single dialect"))))
  (testing "portable and data dialects declare none — they live in a host's roots"
    (doseq [id (reg/ids sx/registry)
            :let [d (reg/dialect sx/registry id)]
            :when (not= :runtime (:dialect/kind d))]
      (testing (str id)
        (is (= [] (vec (sx/source-roots-for id)))))))
  (testing "an unregistered dialect declares none"
    (is (= [] (sx/source-roots-for :nope))))
  (testing "the default is the deduped union over tracked dialects, in order"
    (is (= sx/default-source-roots
           (reg/source-roots sx/registry :dialect/tracked?)))
    (is (= sx/default-source-roots (distinct sx/default-source-roots)))
    (is (= ["src" "test"] (take 2 sx/default-source-roots))
        "src and test stay first, ahead of whatever else the registry contributes"))
  (testing "every tracked dialect's roots are contained in the union (LSP)"
    (doseq [id (reg/ids sx/registry)
            :when (:dialect/tracked? (reg/dialect sx/registry id))]
      (testing (str id)
        (is (every? (set sx/default-source-roots) (sx/source-roots-for id))))))
  (testing "an UNtracked dialect's roots do not widen the union"
    (is (= (set sx/default-source-roots)
           (into #{} (comp (filter :dialect/tracked?)
                           (mapcat :dialect/source-roots))
                 sx/registry)))
    (doseq [d sx/registry
            :when (and (not (:dialect/tracked? d))
                       (seq (:dialect/source-roots d)))]
      (testing (str (:dialect/id d) " is registered but untracked")
        (is (seq (sx/source-roots-for (:dialect/id d)))
            "it still declares roots of its own")))))

(deftest literal-roots-drop-globs-for-pure-path-building
  (testing "the literal projection is the union minus every glob"
    (is (= (remove sx/glob-root? sx/default-source-roots)
           (seq sx/literal-source-roots)))
    (is (not-any? sx/glob-root? sx/literal-source-roots)))
  (testing "dropping globs preserves the order of what survives"
    (is (= ["src" "test"] (take 2 sx/literal-source-roots))
        "src and test stay first here too")
    (is (= sx/literal-source-roots (distinct sx/literal-source-roots))))
  (testing "glob-root? recognises a * segment anywhere, and nothing else"
    (is (true? (sx/glob-root? "crates/*/src")))
    (is (true? (sx/glob-root? "*")))
    (is (false? (sx/glob-root? "src")))
    (is (false? (sx/glob-root? "")))
    (is (false? (sx/glob-root? nil)))))
