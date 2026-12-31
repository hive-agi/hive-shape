;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.effect-vocab-test
  "The impure-root vocabulary is an OPEN set with a LIVE seam.

   Two properties are load-bearing and neither is implied by the other. Opening
   the set (register!) is worthless if the consumer froze its projection at
   load time, and a live projection is worthless if the set stays closed. The
   first deftest here is the one that fails if either half regresses."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-shape.rewrite.effect-vocab :as vocab]
            [hive-shape.rewrite.effect-scan :as es]
            [clojure.string :as str]))

(defn- restoring-registry
  "Undo whatever a test registered, in any scope, so the process-global
   registry cannot leak across test namespaces sharing this JVM."
  [f]
  (let [before (vocab/registrations)]
    (try
      (f)
      (finally
        (doseq [[scope entries] (vocab/registrations)
                [qn _]          entries]
          (when-not (get-in before [scope qn])
            (vocab/unregister! qn scope)))))))

(use-fixtures :each restoring-registry)

(def ^:private probe
  "A form invoking a root that is NOT built in."
  "(defn f [c] (datomic.api/transact c []))")

;; ---------------------------------------------------------------------------
;; The seam
;; ---------------------------------------------------------------------------

(deftest a-registration-reaches-a-scan-performed-after-load
  (testing "the root is unknown before registration"
    (is (= #{} (es/effects-in-form probe))))
  (testing "and known to a scan run afterwards, with no reload"
    (vocab/register! "datomic.api/transact" :io)
    (is (= #{:io} (es/effects-in-form probe))
        "if this fails the projection froze at namespace load again"))
  (testing "and unknown again once unregistered"
    (vocab/unregister! "datomic.api/transact")
    (is (= #{} (es/effects-in-form probe)))))

(deftest a-value-reexport-freezes-but-a-function-reexport-stays-live
  ;; hive-carto re-exports BOTH of these. Only one of them keeps working.
  (let [value-reexport vocab/impure-roots
        fn-reexport    vocab/effect-of-callee]
    (vocab/register! "datomic.api/transact" :io)
    (testing "a re-exported FUNCTION resolves the registry at call time"
      (is (= :io (fn-reexport "datomic.api/transact"))))
    (testing "a re-exported VALUE cannot see the registration"
      (is (nil? (get value-reexport "datomic.api/transact"))
          "this is the documented hazard, not a bug in the test"))
    (testing "so effective-roots, not impure-roots, is the readable surface"
      (is (= :io (get (vocab/effective-roots) "datomic.api/transact"))))))

(deftest registering-never-mutates-the-builtin-baseline
  (let [snapshot vocab/impure-roots]
    (vocab/register! "acme.db/write!" :io)
    (vocab/register! "acme.other/thing" :state {:scope :proj/x})
    (is (= snapshot vocab/impure-roots))
    (is (= 53 (count vocab/impure-roots)))
    (is (not (contains? vocab/impure-roots "acme.db/write!")))))

;; ---------------------------------------------------------------------------
;; Co-tenancy: many projects, one JVM
;; ---------------------------------------------------------------------------

(deftest distinct-scopes-never-collide
  (testing "the same qn takes a different tag in each scope, with no throw"
    (vocab/register! "acme.db/write!" :io    {:scope :proj/a})
    (vocab/register! "acme.db/write!" :state {:scope :proj/b})
    (is (= :io    (get (vocab/effective-roots :proj/a) "acme.db/write!")))
    (is (= :state (get (vocab/effective-roots :proj/b) "acme.db/write!")))
    (is (nil? (get (vocab/effective-roots) "acme.db/write!"))
        "neither leaks into ::global"))
  (testing "a third scope disagreeing with both is still not a conflict"
    (is (= :clock (vocab/register! "acme.db/write!" :clock {:scope :proj/c})))))

(deftest a-scope-shadows-global-rather-than-conflicting-with-it
  (vocab/register! "shadow/me" :io)
  (vocab/register! "shadow/me" :state {:scope :proj/a})
  (is (= :io    (get (vocab/effective-roots) "shadow/me")))
  (is (= :state (get (vocab/effective-roots :proj/a) "shadow/me")))
  (testing "registered/ reports the scope's OWN entry, not the inherited one"
    (is (= :state (vocab/registered "shadow/me" :proj/a)))
    (is (nil? (vocab/registered "never-registered/here" :proj/a)))))

;; ---------------------------------------------------------------------------
;; Conflict policy WITHIN one scope
;; ---------------------------------------------------------------------------

(deftest same-scope-disagreement-is-refused-unless-replace
  (vocab/register! "acme.db/write!" :io {:scope :proj/a})
  (testing "re-registering an equal tag is idempotent"
    (is (= :io (vocab/register! "acme.db/write!" :io {:scope :proj/a}))))
  (testing "a different tag in the SAME scope is a genuine conflict"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"registration conflict"
                          (vocab/register! "acme.db/write!" :clock {:scope :proj/a})))
    (is (= :effect-vocab/conflict
           (try (vocab/register! "acme.db/write!" :clock {:scope :proj/a})
                (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))
  (testing ":replace? true overrides deliberately"
    (is (= :clock (vocab/register! "acme.db/write!" :clock {:scope :proj/a :replace? true})))
    (is (= :clock (vocab/registered "acme.db/write!" :proj/a)))))

(deftest a-provider-installs-all-or-nothing
  (vocab/register! "acme.db/write!" :io {:scope :proj/a})
  (let [before (vocab/registrations)]
    (testing "one conflicting entry rolls the whole provider back"
      (is (thrown? clojure.lang.ExceptionInfo
                   (vocab/register-provider! {"fresh/one"      :io
                                              "acme.db/write!" :network}
                                             {:scope :proj/a})))
      (is (= before (vocab/registrations)))
      (is (nil? (vocab/registered "fresh/one" :proj/a))
          "the non-conflicting entry must NOT be left installed")))
  (testing "a clean provider installs every entry"
    (vocab/register-provider! {"fresh/one" :io "fresh/two" :state} {:scope :proj/a})
    (is (= :io    (vocab/registered "fresh/one" :proj/a)))
    (is (= :state (vocab/registered "fresh/two" :proj/a))))
  (testing "unregister-provider! removes only entries still equal to theirs"
    (vocab/register! "fresh/two" :clock {:scope :proj/a :replace? true})
    (vocab/unregister-provider! {"fresh/one" :io "fresh/two" :state} :proj/a)
    (is (nil? (vocab/registered "fresh/one" :proj/a)))
    (is (= :clock (vocab/registered "fresh/two" :proj/a))
        "someone else replaced it since; leave it alone")))

(deftest registration-input-is-validated
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-blank string"
                        (vocab/register! "" :io)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-blank string"
                        (vocab/register! nil :io)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a keyword"
                        (vocab/register! "a/b" "io"))))

;; ---------------------------------------------------------------------------
;; The lossy short-name projection
;; ---------------------------------------------------------------------------

(deftest the-builtin-vocabulary-projects-without-a-cross-tag-collision
  (testing "35 qns collapse to fewer short names, but never onto two tags"
    (is (= {} (es/short-name-conflicts))
        "a built-in collision would make effects-in-form order-dependent")
    (is (< (count (es/short->tag)) (count vocab/impure-roots))
        "the projection IS lossy; that is expected and same-tag only"))
  (testing "every declared tag survives the projection"
    (is (= (set (vals vocab/impure-roots)) (set (vals (es/short->tag)))))))

(deftest the-scanner-spelling-of-java-lang-interop-fires
  ;; clj-kondo, which feeds carto's interop callee edges, reports the
  ;; fully-qualified class (`java.lang.System`). A key spelled only bare
  ;; (`System/nanoTime`) never matches that edge and the effect stays silent.
  (testing "the clock roots kondo actually emits are tagged"
    (is (= :clock (vocab/effect-of-callee "java.lang.System/currentTimeMillis")))
    (is (= :clock (vocab/effect-of-callee "java.lang.System/nanoTime")))
    (is (= :clock (vocab/effect-of-callee "java.lang.Thread/sleep"))))
  (testing "every bare java.lang interop key has its fully-qualified twin, same tag"
    (doseq [[qn tag] vocab/impure-roots
            :let [slash (str/index-of qn "/")
                  cls   (when slash (subs qn 0 slash))]
            :when (and cls (not (str/includes? cls ".")))]
      (is (= tag (get vocab/impure-roots (str "java.lang." qn)))
          (str qn " has no java.lang." qn " key")))))

(deftest a-registration-can-introduce-a-collision-and-it-is-reported
  (vocab/register! "acme.time/now" :io)   ; built-ins map "now" -> :clock
  (testing "the collapse is surfaced rather than silently resolved"
    (let [conflicts (es/short-name-conflicts)]
      (is (contains? conflicts "now"))
      (is (= #{:clock :io} (set (vals (get conflicts "now")))))))
  (testing "resolution is by sorted qn, so it is stable across runs"
    (is (= (es/short->tag) (es/short->tag)))))
