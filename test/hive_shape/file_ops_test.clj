(ns hive-shape.file-ops-test
  "Unit tests for pure helpers in structural.file-ops.

   Focus: ns->file-candidates polyarity + discover-source-roots
   (deps.edn-driven roots with src/test/dev fallback)."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-shape.fs.ops :as file-ops]
            [hive-shape.fs.source-exts :as ext]))

;; ============================================================
;; ns->file-candidates — single + multi-roots arity
;; ============================================================

(deftest ns->file-candidates-default-roots
  (testing "Single-arity uses [\"src\" \"test\"] roots"
    (let [cs (file-ops/ns->file-candidates "my.cool-ns")]
      (is (some #(str/starts-with? % "src/") cs))
      (is (some #(str/starts-with? % "test/") cs))
      (is (some #(str/starts-with? % "dev/") cs))
      (is (some #(str/starts-with? % "bb/") cs)
          "babashka declares a bb root, so the union carries it")
      (is (every? #(some (fn [e] (str/ends-with? % e))
                         ext/clojure-syntax-exts-ordered)
                  cs)
          "every candidate ends in a registered Clojure-syntax extension"))))

(deftest ns->file-candidates-honors-custom-roots
  (testing "Custom roots replace src/test entirely"
    (let [cs (file-ops/ns->file-candidates "my.ns" ["dev" "bb"])]
      (is (some #(str/starts-with? % "dev/") cs))
      (is (some #(str/starts-with? % "bb/") cs))
      (is (not-any? #(str/starts-with? % "src/") cs)))))

(deftest ns->file-candidates-empty-roots-falls-back
  (testing "Empty roots vector falls back to default — never produces 0 candidates"
    (let [cs (file-ops/ns->file-candidates "my.ns" [])]
      (is (seq cs))
      (is (some #(str/starts-with? % "src/") cs)))))

(deftest ns->file-candidates-emits-both-naming-variants
  (testing "Dash-preserving + underscore-converting variants both emitted"
    (let [cs (file-ops/ns->file-candidates "my-cool.ns")]
      (is (some #(str/includes? % "my_cool/ns") cs))
      (is (some #(str/includes? % "my-cool/ns") cs)))))

;; ============================================================
;; discover-source-roots — deps.edn-driven discovery
;; ============================================================

(defn- tmp-dir []
  (let [d (java.io.File/createTempFile "carto-file-ops-test" "")]
    (.delete d)
    (.mkdirs d)
    d))

(defn- spit-deps! [^java.io.File dir contents]
  (spit (io/file dir "deps.edn") (pr-str contents)))

(defn- mkdir! [^java.io.File dir path]
  (let [f (io/file dir path)]
    (.mkdirs f)
    f))

(deftest discover-source-roots-falls-back-when-no-deps
  (testing "Missing deps.edn → default src+test"
    (let [d (tmp-dir)]
      (is (= ext/literal-source-roots (file-ops/discover-source-roots (.getAbsolutePath d)))))))

(deftest discover-source-roots-falls-back-on-malformed-deps
  (testing "Malformed deps.edn → default (rescue catches edn parse error)"
    (let [d (tmp-dir)]
      (spit (io/file d "deps.edn") "{not valid edn")
      (is (= ext/literal-source-roots (file-ops/discover-source-roots (.getAbsolutePath d)))))))

(deftest discover-source-roots-reads-paths
  (testing ":paths from deps.edn + filtered to existing dirs"
    (let [d (tmp-dir)]
      (spit-deps! d {:paths ["src" "resources" "missing-dir"]})
      (mkdir! d "src")
      (mkdir! d "resources")
      ;; missing-dir intentionally NOT created — should be filtered out
      (let [roots (file-ops/discover-source-roots (.getAbsolutePath d))]
        (is (= #{"src" "resources"} (set roots)))
        (is (not (contains? (set roots) "missing-dir")))))))

(deftest discover-source-roots-includes-alias-extra-paths
  (testing ":aliases :test :extra-paths is picked up"
    (let [d (tmp-dir)]
      (spit-deps! d {:paths ["src"]
                     :aliases {:test {:extra-paths ["test"]}
                               :dev  {:extra-paths ["dev"]}}})
      (mkdir! d "src")
      (mkdir! d "test")
      (mkdir! d "dev")
      (let [roots (set (file-ops/discover-source-roots (.getAbsolutePath d)))]
        (is (contains? roots "src"))
        (is (contains? roots "test"))
        (is (contains? roots "dev"))))))

(deftest discover-source-roots-no-existing-paths-falls-back
  (testing "deps.edn lists paths but none exist → default (never returns [])"
    (let [d (tmp-dir)]
      (spit-deps! d {:paths ["src" "test" "dev"]})
      ;; no dirs created
      (is (= ext/literal-source-roots (file-ops/discover-source-roots (.getAbsolutePath d)))))))

(deftest discover-source-roots-nil-project-dir
  (testing "nil project-dir is safe → default"
    (is (= ext/literal-source-roots (file-ops/discover-source-roots nil)))))

;; ============================================================
;; insert-form-file — guard + metadata propagation on the disk path
;; ============================================================

(defn- tmp-clj!
  "Write `contents` to a fresh temp .clj file and return the java.io.File."
  [contents]
  (let [f (java.io.File/createTempFile "hive-shape-insert-test" ".clj")]
    (.deleteOnExit f)
    (spit f contents)
    f))

(deftest insert-form-file-refuses-corrupting-write
  (testing "an unparseable target file is reported and left byte-identical"
    (let [original "(ns broken)\n\n(defn a [x]\n  (+ x 1)\n"
          f        (tmp-clj! original)
          r        (file-ops/insert-form-file {:file     (.getAbsolutePath f)
                                              :new-body "(defn b [y] y)"})]
      (is (some? (:error r)))
      (is (not (:ok r)))
      (is (= original (slurp f)) "file must not be mutated"))))

(deftest insert-form-file-propagates-form-count
  (testing "multi-form inserts reach disk and report every form"
    (let [f (tmp-clj! "(ns demo)\n\n(def x 1)\n")
          r (file-ops/insert-form-file {:file     (.getAbsolutePath f)
                                        :new-body "(def a 1)\n(def b 2)"})
          on-disk (slurp f)]
      (is (:ok r) (str "unexpected error: " (:error r)))
      (is (= 2 (:form-count r)))
      (is (true? (:multi-form? r)))
      (is (str/includes? on-disk "(def a 1)"))
      (is (str/includes? on-disk "(def b 2)")))))

(deftest insert-form-file-single-form-round-trip
  (testing "the ordinary single-form disk insert is unaffected"
    (let [f (tmp-clj! "(ns demo)\n\n(def x 1)\n")
          r (file-ops/insert-form-file {:file     (.getAbsolutePath f)
                                        :new-body "(def a 1)"})]
      (is (:ok r) (str "unexpected error: " (:error r)))
      (is (= 1 (:form-count r)))
      (is (false? (:multi-form? r)))
      (is (str/includes? (slurp f) "(def a 1)")))))

(deftest write-form-file-trailing-comment-keeps-same-line-sibling
  (testing "a trailing-comment body must not comment out the satellite on disk"
    (let [original "(ns my.ns)\n\n(m/=> foo [:=> [:cat :int] :int]) (s/fdef foo :ret int?)\n\n(defn foo [x] (inc x))\n"
          f        (tmp-clj! original)
          r        (file-ops/write-form-file
                    {:file        (.getAbsolutePath f)
                     :qn          nil
                     :target-line 3
                     :new-body    "(m/=> foo [:=> [:cat :int] :nat-int]) ;; tightened return"})
          on-disk  (slurp f)]
      (is (:ok r) (str "unexpected error: " (:error r)))
      (is (str/includes? on-disk "(s/fdef foo :ret int?)"))
      (is (nil? (re-find #";;[^\n]*\(s/fdef" on-disk))
          (str "s/fdef swallowed by the comment: " (pr-str on-disk)))
      (is (str/includes? on-disk ":nat-int"))
      (is (str/includes? on-disk ";; tightened return")))))

(deftest write-form-file-propagates-form-count
  (testing "a multi-form whole-form write reports every form it spliced"
    (let [f (tmp-clj! "(ns demo)\n\n(defn emit [x] x)\n")
          r (file-ops/write-form-file
             {:file     (.getAbsolutePath f)
              :qn       "demo/emit"
              :new-body "(defn emit [x] (inc x))\n(m/=> emit [:=> [:cat :any] :any])"})]
      (is (:ok r) (str "unexpected error: " (:error r)))
      (is (= 2 (:form-count r)))
      (is (true? (:multi-form? r)))
      (is (str/includes? (slurp f) "(m/=> emit"))))
  (testing "a single-form whole-form write reports one"
    (let [f (tmp-clj! "(ns demo)\n\n(defn emit [x] x)\n")
          r (file-ops/write-form-file
             {:file     (.getAbsolutePath f)
              :qn       "demo/emit"
              :new-body "(defn emit [x] (inc x))"})]
      (is (:ok r) (str "unexpected error: " (:error r)))
      (is (= 1 (:form-count r)))
      (is (false? (:multi-form? r)))))
  (testing "the positional (no-qn) write reports it too"
    (let [f (tmp-clj! "(ns demo)\n\n(m/=> emit [:=> [:cat :any] :any])\n")
          r (file-ops/write-form-file
             {:file        (.getAbsolutePath f)
              :qn          nil
              :target-line 3
              :new-body    "(m/=> emit [:=> [:cat :any] :nat-int])\n(def emit-checked? true)"})]
      (is (:ok r) (str "unexpected error: " (:error r)))
      (is (= 2 (:form-count r)))
      (is (true? (:multi-form? r))))))

;; ============================================================
;; deps-edn->roots — PURE extraction (trifecta: golden + property + mutation)
;;
;; The pure core of discover-source-roots: parsed deps.edn map -> ordered,
;; de-duplicated roots (paths first, then EVERY alias's :extra-paths by sorted
;; alias key). No filesystem. Golden pins canonical decompositions; the property
;; guards totality/dedup over random deps maps; the mutations encode the exact
;; regressions this change fixes — the OLD hard-coded [:test :dev :test-runner]
;; (drops arbitrary aliases) and a paths-only reading (drops all alias extras).
;; ============================================================

(def ^:private gen-root
  (gen/elements ["src" "test" "dev" "resources" "bench" "build" "it" "e2e"]))

(def ^:private gen-alias-entry
  (gen/hash-map :extra-paths (gen/vector gen-root 0 3)))

(def ^:private gen-deps-map
  (gen/hash-map :paths   (gen/vector gen-root 0 4)
                :aliases (gen/map gen/keyword gen-alias-entry {:max-elements 4})))

(defn- roots-shape-ok?
  "deps-edn->roots is total and de-duplicated: a vector of distinct strings."
  [roots]
  (and (vector? roots)
       (every? string? roots)
       (= (count roots) (count (distinct roots)))))

(deftrifecta deps-edn->roots
  hive-shape.fs.ops/deps-edn->roots
  {:golden-path "test/golden/structural/deps-edn-roots.edn"
   :cases       {:paths-only        {:paths ["src" "resources"]}
                 :test-dev          {:paths ["src"]
                                     :aliases {:test {:extra-paths ["test"]}
                                               :dev  {:extra-paths ["dev"]}}}
                 :arbitrary-aliases {:paths ["src"]
                                     :aliases {:build {:extra-paths ["build"]}
                                               :bench {:extra-paths ["bench"]}}}
                 :dedup             {:paths ["src" "test"]
                                     :aliases {:test {:extra-paths ["test"]}}}
                 :nil-input         nil
                 :empty             {}}
   :gen         gen-deps-map
   :pred        roots-shape-ok?
   :mutations   [["only-old-three-aliases"
                  (fn [parsed]
                    (vec (distinct
                          (concat (filter string? (:paths parsed))
                                  (mapcat #(get-in parsed [:aliases % :extra-paths])
                                          [:test :dev :test-runner])))))]
                 ["paths-only-drops-alias-extras"
                  (fn [parsed] (vec (filter string? (:paths parsed))))]]})