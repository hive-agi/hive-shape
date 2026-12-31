(ns hive-shape.edit.guard-test
  "Laws of the post-write source guard.

   The guard exists so a corrupting edit is caught by a checker rather than by
   the next caller to open the file. These tests hold it to four things: the
   decision is total, rollback lands only on the edit that actually broke the
   source, standing is taken from the dialect registry rather than a list here,
   and no sequence of arbitrary writes can leave a parsing file unparseable."
  (:require
   [clojure.test :refer [deftest is testing]]
   [clojure.test.check.clojure-test :refer [defspec]]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [hive-shape.edit.guard :as guard]
   [hive-shape.edit.operation :as edit-op]
   [hive-shape.fs.dialect.registry :as dialects]
   [hive-shape.parse.balance :as balance]
   [hive-shape.parse.diagnostic :as diagnostic]
   [malli.core :as m]))

;; ---------------------------------------------------------------------------
;; An in-memory filesystem, so the guard's laws are checked without disk
;; ---------------------------------------------------------------------------

(defn- fs
  [initial]
  (let [state (atom initial)]
    {:state       state
     :read-file   (fn [p] (get @state p))
     :write-file! (fn [p t] (swap! state assoc p t) t)}))

(defn- replacing-executor
  "An executor with no safety of its own: it overwrites the target with the
   op's :new-body and reports success. Exactly the hazard the guard is for."
  [{:keys [write-file!]}]
  (fn [op]
    (let [{:keys [file new-body]} (edit-op/arguments op)]
      (write-file! file new-body)
      {:ok true :file file})))

(defn- op
  [file new-body]
  (edit-op/promote {:op :write-form :file file :qn "x/y" :new-body new-body}))

(defn- guarded-over
  ([initial] (guarded-over initial (guard/clojure-syntax-oracle)))
  ([initial oracle]
   (let [f (fs initial)]
     [f (guard/guarding (guard/source-guard oracle (:read-file f) (:write-file! f))
                        (replacing-executor f))])))

(def good "(ns a.b)\n(def x 1)\n")
(def broken "(ns a.b)\n(def x 1\n")

;; ---------------------------------------------------------------------------

(deftest decide-is-total-over-its-four-rows
  (testing "every combination of standing and the two verdicts lands on a
            decision, and only one of the eight rolls back"
    (let [rows (for [standing? [true false]
                     before    [{:valid? true} {:valid? false}]
                     after     [{:valid? true} {:valid? false}]]
                 [[standing? (:valid? before) (:valid? after)]
                  (guard/decide standing? before after)])]
      (is (= 8 (count rows)))
      (is (every? (comp some? guard/reason second) rows))
      (is (= #{[true true false]}
             (into #{} (comp (filter (comp guard/rollback? second)) (map first)) rows))
          "rollback must fire exactly when a parsing source stopped parsing"))))

(deftest decide-blames-the-edit-not-the-file
  (testing "an edit to a source that already failed to parse is kept, because
            restoring an equally broken original would destroy the caller's
            work while claiming to protect it"
    (let [d (guard/decide true {:valid? false} {:valid? false})]
      (is (not (guard/rollback? d)))
      (is (= :already-invalid (guard/reason d))))))

(deftest every-decision-conforms-to-its-own-schema
  (testing "each of the eight rows of decide yields a value GuardDecisionMalli accepts"
    (let [decisions (for [standing? [true false]
                          before    [{:valid? true} {:valid? false}]
                          after     [{:valid? true} {:valid? false}]]
                      (guard/decide standing? before after))]
      (is (= 8 (count decisions)))
      (is (every? #(m/validate guard/GuardDecisionMalli %) decisions))))
  (testing "a decision whose :reason is not a keyword is rejected"
    (is (not (m/validate guard/GuardDecisionMalli
                         (assoc (guard/decide false nil nil) :reason "nope"))))))

(deftest a-corrupting-edit-is-rolled-back-and-reported-as-failure
  (testing "the bytes are restored AND the success result is replaced, so a
            caller cannot read ok off a write that was undone"
    (let [[f guarded] (guarded-over {"/p/a.clj" good})
          result      (guarded (op "/p/a.clj" broken))]
      (is (= good (get @(:state f) "/p/a.clj")) "original bytes not restored")
      (is (:error result))
      (is (= :post-edit-invalid (:reason result)))
      (is (true? (:rollback-ok? result)))
      (is (false? (:valid? (:diagnostic result))))
      (is (nil? (:ok result))))))

(deftest a-valid-edit-passes-through-untouched
  (let [[f guarded] (guarded-over {"/p/a.clj" good})
        result      (guarded (op "/p/a.clj" "(ns a.b)\n(def x 2)\n"))]
    (is (= {:ok true :file "/p/a.clj"} result))
    (is (= "(ns a.b)\n(def x 2)\n" (get @(:state f) "/p/a.clj")))))

(deftest an-edit-to-an-already-broken-file-is-left-alone
  (testing "the guard did not break it and must not silently revert it"
    (let [[f guarded] (guarded-over {"/p/a.clj" broken})
          result      (guarded (op "/p/a.clj" "(ns a.b)\n(def x 1\n(def y 2\n"))]
      (is (= {:ok true :file "/p/a.clj"} result))
      (is (= "(ns a.b)\n(def x 1\n(def y 2\n" (get @(:state f) "/p/a.clj"))))))

(deftest a-no-op-write-is-never-blamed
  (testing "writing identical bytes to a broken file is not diagnosed at all"
    (let [[f guarded] (guarded-over {"/p/a.clj" broken})
          result      (guarded (op "/p/a.clj" broken))]
      (is (= {:ok true :file "/p/a.clj"} result))
      (is (= broken (get @(:state f) "/p/a.clj"))))))

(deftest the-oracle-abstains-where-it-has-no-standing
  (testing "a dialect declaring :dialect/syntax? false is judged by nobody
            here, and a corrupting write to it goes through"
    (let [[f guarded] (guarded-over {"/p/a.phel" good})
          result      (guarded (op "/p/a.phel" broken))]
      (is (= {:ok true :file "/p/a.phel"} result))
      (is (= broken (get @(:state f) "/p/a.phel"))
          "the guard rejected a file it has no standing over"))))

(deftest standing-is-read-from-the-registry-not-listed-here
  (testing "OCP: a dialect registered with :dialect/syntax? true comes under
            the guard with no edit to guard.clj, and one registered false stays
            outside it, purely by its own declaration"
    (let [registry (-> dialects/default-registry
                       (dialects/register {:dialect/id :fennel
                                           :dialect/label "Fennel"
                                           :dialect/kind :runtime
                                           :dialect/exts #{".fnl"}
                                           :dialect/reads #{".fnl"}
                                           :dialect/features []
                                           :dialect/source-roots []
                                           :dialect/syntax? true})
                       (dialects/register {:dialect/id :opaque
                                           :dialect/label "Opaque"
                                           :dialect/kind :runtime
                                           :dialect/exts #{".opq"}
                                           :dialect/reads #{".opq"}
                                           :dialect/features []
                                           :dialect/source-roots []
                                           :dialect/syntax? false}))
          oracle   (guard/clojure-syntax-oracle registry)]
      (is (guard/-standing? oracle "/p/a.fnl"))
      (is (not (guard/-standing? oracle "/p/a.opq")))
      (testing "and the standing is load-bearing, not merely reported"
        (let [[f guarded] (guarded-over {"/p/a.fnl" good} oracle)]
          (guarded (op "/p/a.fnl" broken))
          (is (= good (get @(:state f) "/p/a.fnl"))))
        (let [[f guarded] (guarded-over {"/p/a.opq" good} oracle)]
          (guarded (op "/p/a.opq" broken))
          (is (= broken (get @(:state f) "/p/a.opq"))))))))

(deftest the-oracle-is-the-reader-because-balance-is-strictly-weaker
  (testing "every one of these bodies has balanced delimiters and none of them
            reads. A guard that stopped at the balance scanner, as the
            pre-write body check does, would pass all ten."
    (doseq [s ["(def x 1)\n#_"    "(def x 1)\n#"     "(def x 1)\n\\"
               "(def x 1)\n1/0"   "(def x 1)\n##foo" "(def x 1)\n:"
               "(def x 1)\n~@"    "(def x 1)\n#?"    "(def x 1)\n@"
               "(def x 1)\n3.1.4"]]
      (is (:balanced? (balance/scan-balance s)) (str "expected balanced: " (pr-str s)))
      (is (not (:valid? (diagnostic/diagnose-source s)))
          (str "expected unreadable: " (pr-str s))))))

;; ---------------------------------------------------------------------------
;; The safety theorem: no interleaving of arbitrary writes can corrupt a file
;; ---------------------------------------------------------------------------

(def gen-body
  "Candidate whole-file bodies, weighted so most are delimiter hazards. The
   point of the property is that the guard survives a hostile executor, so a
   generator that mostly produced valid Clojure would prove very little."
  (gen/elements
   ["(ns a.b)\n(def x 1)\n"
    "(ns a.b)\n(def x 1\n"
    "(ns a.b)\n(def x 1))\n"
    "(ns a.b)\n(def x [1 2)\n"
    "(ns a.b)\n(def x \"unterminated\n"
    "(ns a.b)\n{:a 1\n"
    ""
    ";; only a comment\n"
    "(ns a.b)\n(defn f [] (let [a 1] a))\n"]))

(defspec no-sequence-of-writes-leaves-a-parsing-source-unparseable 200
  (prop/for-all [bodies (gen/vector gen-body 0 12)]
    (let [[f guarded] (guarded-over {"/p/a.clj" good})]
      (doseq [b bodies]
        (guarded (op "/p/a.clj" b)))
      (:valid? (diagnostic/diagnose-source (get @(:state f) "/p/a.clj"))))))

(defspec a-rolled-back-write-always-reports-its-own-failure 200
  (prop/for-all [body gen-body]
    (let [[f guarded] (guarded-over {"/p/a.clj" good})
          before      (get @(:state f) "/p/a.clj")
          result      (guarded (op "/p/a.clj" body))
          after       (get @(:state f) "/p/a.clj")]
      ;; The file reverted if and only if the result says the edit failed.
      (= (and (not= body before) (= after before))
         (boolean (:error result))))))
