;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.semantics-scope-test
  "The macro-semantics registry is an OPEN set with a LIVE, SCOPED seam.

   Three properties are load-bearing and none implies the others. Opening the
   set (register!) is worthless if `project` froze its vocabulary at load time;
   a live vocabulary is worthless if the set stays closed; and both are worthless
   in a shared image if one project's registration can refuse another's, which is
   what the scope key exists to prevent.

   Sibling of hive-shape.rewrite.effect-vocab-test, with ONE deliberate
   difference this suite pins: here the default readers are EFFECTIVE. See
   `the-default-readers-are-effective-because-carto-asks-is-this-bound`."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-shape.parse :as parse]
            [hive-shape.parse.semantics :as semantics]))

(defn- restoring-registry
  "Undo whatever a test registered, in any scope, so the process-global registry
   cannot leak across test namespaces sharing this JVM."
  [f]
  (let [before (semantics/all-registrations)]
    (try
      (f)
      (finally
        (doseq [[scope entries] (semantics/all-registrations)
                [head _]        entries]
          (when-not (get-in before [scope head])
            (semantics/unregister! head scope)))))))

(use-fixtures :each restoring-registry)

(def ^:private global-scope
  "The baseline scope key, spelled without ::semantics reader resolution so the
   test states the same identity the implementation defaults to."
  (keyword "hive-shape.parse.semantics" "global"))

(defn- projecting
  "A SyntaxSemantics that answers a constant projection, so these tests exercise
   the REGISTRY rather than any zipper-shaped grammar."
  [type]
  (semantics/projector (fn [_] {:type type :name (name type)})))

(defn- projected-type
  "The :type `project` answers for `head` under the currently bound scope."
  [head]
  (:type (semantics/project {:head-symbol head})))

;; ---------------------------------------------------------------------------
;; The seam
;; ---------------------------------------------------------------------------

(deftest a-registration-reaches-a-projection-performed-after-load
  (testing "an unregistered head projects nil, which is the normal answer"
    (is (nil? (semantics/project {:head-symbol 'acme.dsl/defroute}))))
  (testing "and projects once registered, with no reload"
    (semantics/register! 'acme.dsl/defroute (projecting :route))
    (is (= :route (projected-type 'acme.dsl/defroute))
        "if this fails the vocabulary froze at namespace load again"))
  (testing "and is unknown again once unregistered"
    (semantics/unregister! 'acme.dsl/defroute)
    (is (nil? (semantics/project {:head-symbol 'acme.dsl/defroute})))))

(deftest a-snapshot-freezes-but-the-function-reexport-stays-live
  (let [snapshot    (semantics/registrations)
        fn-reexport parse/form-semantics-registrations]
    (semantics/register! 'acme.dsl/defroute (projecting :route))
    (testing "a re-exported FUNCTION resolves the registry at call time"
      (is (some? (get (fn-reexport) 'acme.dsl/defroute))))
    (testing "a snapshot taken earlier cannot see the registration"
      (is (nil? (get snapshot 'acme.dsl/defroute))
          "this is the documented hazard, not a bug in the test"))))

;; ---------------------------------------------------------------------------
;; The reader split, which is where this diverges from effect-vocab
;; ---------------------------------------------------------------------------

(deftest the-default-readers-are-effective-because-carto-asks-is-this-bound
  ;; hive-carto's ShapeGrammarRegistry calls `registered` as its "is this head
  ;; bound by anyone" test before installing over a grammar. A scope-own reading
  ;; would answer nil for a head ::global binds, and carto would install over
  ;; that binding. So `registered` and `registrations` inherit; the scope-own
  ;; views are the separately-named ones.
  (semantics/register! 'inherited/head (projecting :base))
  (testing "registered inherits ::global into any scope"
    (is (some? (semantics/registered 'inherited/head :proj/a))
        "a head bound only in ::global is still BOUND as far as proj/a is concerned")
    (is (some? (binding [semantics/*scope* :proj/a]
                 (semantics/registered 'inherited/head)))))
  (testing "scope-registered does NOT inherit — it reports who declared it"
    (is (nil? (semantics/scope-registered 'inherited/head :proj/a)))
    (is (some? (semantics/scope-registered 'inherited/head global-scope))))
  (testing "registrations is the flat effective map, not the partitioned one"
    (is (some? (get (semantics/registrations :proj/a) 'inherited/head)))
    (is (every? symbol? (keys (semantics/registrations :proj/a)))
        "flat {head semantics}: a scope-keyed map here would break psx/SemanticsRegistry"))
  (testing "scope-registrations is that scope's own layer alone"
    (is (nil? (get (semantics/scope-registrations :proj/a) 'inherited/head)))))

(deftest the-stored-shape-is-scope-partitioned
  (semantics/register! 'stored/here (projecting :base))
  (semantics/register! 'stored/here (projecting :local) {:scope :proj/a})
  (let [stored (semantics/all-registrations)]
    (testing "all-registrations is keyed by scope, not by head"
      (is (contains? stored global-scope))
      (is (contains? stored :proj/a))
      (is (some? (get-in stored [global-scope 'stored/here])))
      (is (some? (get-in stored [:proj/a 'stored/here]))))
    (testing "and registrations flattens one scope's view of it"
      (is (= (set (keys (get stored global-scope)))
             (set (keys (semantics/registrations global-scope))))))))

;; ---------------------------------------------------------------------------
;; Co-tenancy: many projects, one JVM
;; ---------------------------------------------------------------------------

(deftest distinct-scopes-never-collide
  (testing "the same head takes different semantics per scope, with no throw"
    (semantics/register! 'acme.dsl/defroute (projecting :route) {:scope :proj/a})
    (semantics/register! 'acme.dsl/defroute (projecting :handler) {:scope :proj/b})
    (is (= :route   (binding [semantics/*scope* :proj/a]
                      (projected-type 'acme.dsl/defroute))))
    (is (= :handler (binding [semantics/*scope* :proj/b]
                      (projected-type 'acme.dsl/defroute))))
    (is (nil? (get (semantics/registrations) 'acme.dsl/defroute))
        "neither leaks into the baseline scope"))
  (testing "a third scope disagreeing with both is still not a conflict"
    (is (some? (semantics/register! 'acme.dsl/defroute (projecting :page)
                                    {:scope :proj/c})))))

(deftest a-scope-shadows-the-baseline-rather-than-conflicting-with-it
  (semantics/register! 'shadow/me (projecting :base))
  (semantics/register! 'shadow/me (projecting :local) {:scope :proj/a})
  (is (= :base  (projected-type 'shadow/me)))
  (is (= :local (binding [semantics/*scope* :proj/a] (projected-type 'shadow/me))))
  (testing "an unrelated scope inherits the baseline it never overrode"
    (is (= :base (binding [semantics/*scope* :proj/z] (projected-type 'shadow/me))))))

;; ---------------------------------------------------------------------------
;; Conflict policy WITHIN one scope
;; ---------------------------------------------------------------------------

(deftest same-scope-disagreement-is-refused-unless-replace
  (let [route (projecting :route)
        page  (projecting :page)]
    (semantics/register! 'acme.dsl/defroute route {:scope :proj/a})
    (testing "re-registering an equal value is idempotent"
      (is (= route (semantics/register! 'acme.dsl/defroute route {:scope :proj/a}))))
    (testing "a different value in the SAME scope is a genuine conflict"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"registration conflict"
                            (semantics/register! 'acme.dsl/defroute page {:scope :proj/a})))
      (is (= :form-semantics/conflict
             (try (semantics/register! 'acme.dsl/defroute page {:scope :proj/a})
                  (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))
    (testing ":replace? true overrides deliberately"
      (is (= page (semantics/register! 'acme.dsl/defroute page
                                       {:scope :proj/a :replace? true})))
      (is (= page (semantics/scope-registered 'acme.dsl/defroute :proj/a))))))

(deftest a-provider-installs-all-or-nothing
  (let [route (projecting :route)
        page  (projecting :page)
        fresh (projecting :fresh)]
    (semantics/register! 'acme.dsl/defroute route {:scope :proj/a})
    (let [before (semantics/all-registrations)]
      (testing "one conflicting entry rolls the whole provider back"
        (is (thrown? clojure.lang.ExceptionInfo
                     (semantics/register-provider!
                      (semantics/provider {'fresh/one fresh 'acme.dsl/defroute page})
                      {:scope :proj/a})))
        (is (= before (semantics/all-registrations)))
        (is (nil? (semantics/scope-registered 'fresh/one :proj/a))
            "the non-conflicting entry must NOT be left installed")))
    (testing "a clean provider installs every entry"
      (semantics/register-provider!
       (semantics/provider {'fresh/one fresh 'fresh/two route})
       {:scope :proj/a})
      (is (= fresh (semantics/scope-registered 'fresh/one :proj/a)))
      (is (= route (semantics/scope-registered 'fresh/two :proj/a))))
    (testing "unregister-provider! removes only entries still equal to theirs"
      (semantics/register! 'fresh/two page {:scope :proj/a :replace? true})
      (semantics/unregister-provider!
       (semantics/provider {'fresh/one fresh 'fresh/two route})
       :proj/a)
      (is (nil? (semantics/scope-registered 'fresh/one :proj/a)))
      (is (= page (semantics/scope-registered 'fresh/two :proj/a))
          "someone else replaced it since; leave it alone"))))

;; ---------------------------------------------------------------------------
;; Back-compatible defaults
;; ---------------------------------------------------------------------------

(deftest the-single-arity-calls-still-mean-the-baseline-scope
  (let [route (projecting :route)]
    (testing "register! with no opts writes the baseline scope"
      (semantics/register! 'legacy/head route)
      (is (= route (semantics/scope-registered 'legacy/head global-scope))))
    (testing "registered and project with no scope read it back"
      (is (= route (semantics/registered 'legacy/head)))
      (is (= :route (projected-type 'legacy/head))))
    (testing "unregister! with no scope removes it from the baseline"
      (is (= route (semantics/unregister! 'legacy/head)))
      (is (nil? (semantics/registered 'legacy/head))))))

(deftest registration-input-is-validated-before-any-scope-is-touched
  (let [before (semantics/all-registrations)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a symbol"
                          (semantics/register! "acme.dsl/defroute" (projecting :route))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must satisfy SyntaxSemantics"
                          (semantics/register! 'acme.dsl/defroute {:not :semantics})))
    (is (= before (semantics/all-registrations))
        "a refused registration leaves every scope untouched")))
