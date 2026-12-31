;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.try-finally-test
  "The three cases the namespace's own rich comment claims, promoted from a
   `(comment ...)` block nobody runs into assertions that do.

     single .close        -> :with-open,     confidence 0.9
     several cleanups     -> :with-resource, confidence 0.7
     anything else        -> :needs-review,  confidence 0.0

   The third is the safety property and the one worth guarding hardest: a
   finally clause that logs or mutates must NEVER be rewritten, because
   with-open would silently reorder that work relative to the close. It is
   detected by `walk-cleanup-calls` short-circuiting on the first list form it
   does not recognise, so the test that matters is a MIXTURE of a real cleanup
   and a non-cleanup call."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-shape.rewrite.try-finally :as tf]))

(defn- detect [src]
  (tf/detect-try-finally (z/of-string src {:track-position? true})))

(defn- suggest [src]
  (tf/suggest-with-resource (detect src)))

;; ---------------------------------------------------------------------------
;; detect-try-finally
;; ---------------------------------------------------------------------------

(deftest detect-requires-a-try-WITH-a-finally
  (testing "a try/finally is detected"
    (is (some? (detect "(try (work) (finally (.close r)))"))))
  (testing "a try with only a catch is not"
    (is (nil? (detect "(try (work) (catch Exception e nil))"))))
  (testing "a bare try is not"
    (is (nil? (detect "(try (work))"))))
  (testing "a form that is not a try at all is not"
    (is (nil? (detect "(do (work))")))
    (is (nil? (detect "42")))))

(deftest detect-splits-body-from-finally
  (let [d (detect "(try (a) (b) (finally (.close r)))")]
    (testing "the body is everything before the first catch/finally"
      (is (= "(a)\n(b)" (:try-body-str d))))
    (testing "the finally body excludes the finally symbol itself"
      (is (= "(.close r)" (:finally-body-str d))))
    (testing "and the cleanup call is extracted structurally"
      (is (= [{:method ".close" :target "r"}] (:cleanup-calls d)))))
  (testing "a catch BEFORE the finally ends the body, and is not part of it"
    (let [d (detect "(try (a) (catch Exception e (h e)) (finally (.close r)))")]
      (is (= "(a)" (:try-body-str d))))))

(deftest detect-recognises-every-cleanup-method-it-documents
  (doseq [m [".close" ".shutdown" ".release" ".disconnect" ".destroy"]]
    (testing m
      (let [d (detect (str "(try (a) (finally (" m " r)))"))]
        (is (= [{:method m :target "r"}] (:cleanup-calls d)))
        (is (not (:non-cleanup? d)))))))

(deftest detect-descends-through-do-but-flags-anything-else
  (testing "a do wrapper is transparent"
    (let [d (detect "(try (a) (finally (do (.close x) (.close y))))")]
      (is (= 2 (count (:cleanup-calls d))))
      (is (not (:non-cleanup? d)))))
  (testing "a non-cleanup call marks the whole finally"
    (let [d (detect "(try (a) (finally (log/info \"done\")))")]
      (is (:non-cleanup? d))
      (is (= [] (:cleanup-calls d)))))
  (testing "MIXED cleanup and non-cleanup is non-cleanup, not partial"
    (let [d (detect "(try (a) (finally (.close r) (metrics/inc :n)))")]
      (is (:non-cleanup? d) "a partial rewrite here would drop the metrics call")
      (is (= [] (:cleanup-calls d))))))

;; ---------------------------------------------------------------------------
;; suggest-with-resource — the classification table
;; ---------------------------------------------------------------------------

(deftest a-single-close-is-a-with-open-candidate
  (let [s (suggest "(try (slurp rdr) (finally (.close rdr)))")]
    (is (= :with-open (:kind s)))
    (is (= 0.9 (:confidence s)))
    (is (str/includes? (:new-body s) "with-open"))
    (is (str/includes? (:new-body s) "rdr"))
    (is (str/includes? (:reason s) "rdr"))))

(deftest several-cleanups-are-a-with-resource-candidate
  (let [s (suggest "(try (do-work a b) (finally (.close a) (.shutdown b)))")]
    (is (= :with-resource (:kind s)))
    (is (= 0.7 (:confidence s)))
    (is (str/includes? (:new-body s) "with-resource"))
    (is (str/includes? (:reason s) ".close"))
    (is (str/includes? (:reason s) ".shutdown"))))

(deftest two-closes-are-with-resource-not-with-open
  ;; :with-open is gated on ONE cleanup that is specifically .close.
  (let [s (suggest "(try (a) (finally (.close x) (.close y)))")]
    (is (= :with-resource (:kind s)))))

(deftest a-single-non-close-cleanup-is-still-with-resource
  (let [s (suggest "(try (a) (finally (.shutdown pool)))")]
    (is (= :with-resource (:kind s))
        "with-open calls .close specifically, so .shutdown cannot use it")))

(deftest anything-unrecognised-is-needs-review-with-zero-confidence
  (testing "a logging finally"
    (let [s (suggest "(try (compute) (finally (log/info \"done\")))")]
      (is (= :needs-review (:kind s)))
      (is (= 0.0 (:confidence s)))
      (is (nil? (:new-body s)))
      (is (str/includes? (:reason s) "non-cleanup"))))
  (testing "an empty finally has nothing to rewrite"
    (let [s (suggest "(try (compute) (finally))")]
      (is (= :needs-review (:kind s)))
      (is (= 0.0 (:confidence s)))))
  (testing "nil input, i.e. a form detect refused, is handled not thrown"
    (let [s (tf/suggest-with-resource nil)]
      (is (= :needs-review (:kind s)))
      (is (= 0.0 (:confidence s)))
      (is (= "not a try/finally form" (:reason s))))))

;; ---------------------------------------------------------------------------
;; scan-file-for-finally — the only IO in the namespace
;; ---------------------------------------------------------------------------

(defn- with-temp-file [content f]
  (let [tmp (java.io.File/createTempFile "hive-shape-try-finally" ".clj")]
    (try (spit tmp content) (f (.getPath tmp))
         (finally (.delete tmp)))))

(deftest scan-file-refuses-input-it-cannot-read
  (testing "a blank or missing :file is an :error map, never a throw"
    (is (= {:error "scan-file-for-finally requires :file"}
           (tf/scan-file-for-finally {:file ""})))
    (is (= {:error "scan-file-for-finally requires :file"}
           (tf/scan-file-for-finally {})))
    (is (str/starts-with? (:error (tf/scan-file-for-finally
                                   {:file "/nonexistent/nope.clj"}))
                          "Cannot read file"))))

(deftest scan-file-finds-every-try-finally-with-coordinates
  (with-temp-file
    "(ns x)\n\n(defn a [r]\n  (try (work) (finally (.close r))))\n\n(defn b []\n  (try (t) (catch Exception e nil)))\n"
    (fn [path]
      (let [results (tf/scan-file-for-finally {:file path})]
        (is (vector? results))
        (is (= 1 (count results)) "only the try WITH a finally is reported")
        (let [{:keys [file line col suggestion old-body-str]} (first results)]
          (is (= path file))
          (is (= 4 line))
          (is (pos-int? col))
          (is (str/includes? old-body-str "finally"))
          (is (= :with-open (:kind suggestion))))))))

(deftest scan-file-enriches-with-open-from-an-enclosing-let
  ;; The <acquire-expr> placeholder is substituted when the try sits in a let
  ;; whose binding name matches the close target.
  (with-temp-file
    "(defn a []\n  (let [rdr (io/reader \"/tmp/x\")]\n    (try (slurp rdr) (finally (.close rdr)))))\n"
    (fn [path]
      (let [s (-> (tf/scan-file-for-finally {:file path}) first :suggestion)]
        (is (= :with-open (:kind s)))
        (is (str/includes? (:new-body s) "io/reader")
            "the real acquire expression replaced the placeholder")
        (is (not (str/includes? (:new-body s) "<acquire-expr>")))))))

(deftest scan-file-is-empty-when-there-is-nothing-to-suggest
  (with-temp-file "(ns x)\n(defn a [] (+ 1 2))\n"
    (fn [path]
      (is (= [] (tf/scan-file-for-finally {:file path}))))))
