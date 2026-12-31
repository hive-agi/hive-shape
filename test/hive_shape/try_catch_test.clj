;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape.try-catch-test
  "Tests for try/catch classifier — especially the :try-result kind
   that catches the (catch Exception e {:ok false :error (.getMessage e)})
   pattern common in hive-connectors."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape.rewrite.try-catch :as tc]))

;; =============================================================================
;; :try-result — result-map catch
;; =============================================================================

(deftest result-map-body-classified-as-try-result
  (testing "Catch body {:ok false :error (.getMessage e)} → :try-result"
    (let [catch-data {:class       'Exception
                      :binding     'e
                      :body-str    "{:ok false :error (.getMessage e)}"
                      :body-sexprs [{:ok false :error '(.getMessage e)}]}
          result     (tc/classify-try-catch catch-data [])]
      (is (= :try-result (:kind result)))
      (is (= 0.85 (:confidence result)))
      (is (= "e" (get-in result [:details :binding]))))))

(deftest result-map-body-with-ex-message
  (testing "Catch body {:error (ex-message e)} → :try-result"
    (let [catch-data {:class       'Exception
                      :binding     'e
                      :body-str    "{:error (ex-message e)}"
                      :body-sexprs [{:error '(ex-message e)}]}
          result     (tc/classify-try-catch catch-data [])]
      (is (= :try-result (:kind result)))
      (is (= 0.85 (:confidence result))))))

(deftest result-map-with-extra-keys
  (testing "Extra keys allowed: {:ok false :error (.getMessage e) :status 500}"
    (let [catch-data {:class       'Exception
                      :binding     'e
                      :body-str    "{:ok false :error (.getMessage e) :status 500}"
                      :body-sexprs [{:ok false :error '(.getMessage e) :status 500}]}
          result     (tc/classify-try-catch catch-data [])]
      (is (= :try-result (:kind result))))))

(deftest result-map-with-throwable
  (testing "Throwable catch also classifies as :try-result"
    (let [catch-data {:class       'Throwable
                      :binding     't
                      :body-str    "{:ok false :error (.getMessage t)}"
                      :body-sexprs [{:ok false :error '(.getMessage t)}]}
          result     (tc/classify-try-catch catch-data [])]
      (is (= :try-result (:kind result))))))

;; =============================================================================
;; Non-matches — must NOT misclassify as :try-result
;; =============================================================================

(deftest truthy-ok-not-try-result
  (testing "{:ok true :error (.getMessage e)} is weird — not :try-result"
    (let [catch-data {:class       'Exception
                      :binding     'e
                      :body-str    "{:ok true :error (.getMessage e)}"
                      :body-sexprs [{:ok true :error '(.getMessage e)}]}
          result     (tc/classify-try-catch catch-data [])]
      (is (not= :try-result (:kind result))))))

(deftest underscore-binding-not-try-result
  (testing "Silent catch (binding _) does not match :try-result"
    (let [catch-data {:class       'Exception
                      :binding     '_
                      :body-str    "nil"
                      :body-sexprs [nil]}
          result     (tc/classify-try-catch catch-data [])]
      (is (= :rescue (:kind result))))))

(deftest static-fallback-not-try-result
  (testing "{:ok false :error \"static\"} not matched — no binding-ref"
    (let [catch-data {:class       'Exception
                      :binding     'e
                      :body-str    "{:ok false :error \"oops\"}"
                      :body-sexprs [{:ok false :error "oops"}]}
          result     (tc/classify-try-catch catch-data [])]
      (is (not= :try-result (:kind result))))))

(deftest wrong-binding-ref-not-try-result
  (testing "Error references different symbol — no match"
    (let [catch-data {:class       'Exception
                      :binding     'e
                      :body-str    "{:error (.getMessage other)}"
                      :body-sexprs [{:error '(.getMessage other)}]}
          result     (tc/classify-try-catch catch-data [])]
      (is (not= :try-result (:kind result))))))

;; =============================================================================
;; Suggestion generation
;; =============================================================================

(deftest try-result-suggestion-format
  (testing "Suggestion wraps body in (r/try-effect* :TODO-category ...)"
    (let [classification {:kind :try-result :confidence 0.85
                          :details {:binding "e"
                                    :reason "exception wrapped as result-map"}}
          match-data     {:try-body-str "(do-thing) (more-thing)"
                          :catches      [{}]}
          suggestion     (tc/suggest-rewrite match-data classification)]
      (is (= :try-result (:kind suggestion)))
      (is (= 0.85 (:confidence suggestion)))
      (is (re-find #"r/try-effect\*" (:new-body suggestion)))
      (is (re-find #":TODO-category" (:new-body suggestion)))
      (is (re-find #"do-thing" (:new-body suggestion)))
      (is (some? (:notes suggestion))))))

;; =============================================================================
;; Guards — finally-drop + error-taxonomy loss (CARTO-RECIPE-BUG 6fc05409)
;; =============================================================================

(defn- scan-src
  "Spit src to a temp .clj file and run the try/catch classifier over it."
  [src]
  (let [f (java.io.File/createTempFile "tc_reg" ".clj")]
    (try
      (spit f src)
      (tc/scan-file-for-try-catch {:file (.getPath f)})
      (finally (.delete f)))))

(deftest finally-clause-forces-needs-review
  (testing "A (finally ...) clause blocks any rewrite — dropping it leaks the resource release"
    (let [[m] (scan-src (str "(ns x)\n(defn f [g c]\n  (try (r/ok (w g))\n"
                             "    (catch Exception e (r/err :budget/execution-failed {:c c}))\n"
                             "    (finally (-release g c))))\n"))]
      (is (true? (:has-finally? m)))
      (is (= :needs-review (get-in m [:classification :kind])))
      (is (= 0.0 (get-in m [:classification :confidence])))
      (is (nil? (get-in m [:suggestion :new-body]))))))

(deftest specific-err-taxonomy-blocks-try-effect
  (testing "Catch carrying a specific (r/err :kw ...) is not silently flattened to try-effect"
    (let [[m] (scan-src (str "(ns x)\n(defn f [g]\n  (try (r/ok (w g))\n"
                             "    (catch Exception e (r/err :gate/execution-failed {}))))\n"))]
      (is (= :needs-review (get-in m [:classification :kind]))))))

(deftest generic-result-still-try-effect
  (testing "Generic (r/err (ex-message e)) with no finally still suggests try-effect"
    (let [[m] (scan-src (str "(ns x)\n(defn f [g]\n  (try (r/ok (w g))\n"
                             "    (catch Exception e (r/err (ex-message e)))))\n"))]
      (is (= :try-effect (get-in m [:classification :kind])))
      (is (= 0.9 (get-in m [:classification :confidence]))))))
