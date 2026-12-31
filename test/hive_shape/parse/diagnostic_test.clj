(ns hive-shape.parse.diagnostic-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-shape.parse.diagnostic :as diagnostic]
            [hive-shape.schema.diagnostic :as sd]
            [malli.core :as m]))

(deftest valid-source-has-a-minimal-verdict
  (is (= {:valid? true}
         (diagnostic/diagnose-source "(ns demo)\n(def x 1)\n"))))

(deftest mismatch-carries-location-context-and-expected-vs-found
  (let [source "(ns broken)\n(defn x [] [1 2)\n"
        verdict (diagnostic/diagnose-source source)]
    (is (false? (:valid? verdict)))
    (is (= :delimiter-mismatch (:reason verdict)))
    (is (= [2 16 "]" ")"]
           ((juxt :line :col :expected :found) verdict)))
    (is (= {:delim "[" :line 2 :col 12} (:opener verdict)))
    (is (= "(defn x [] [1 2)"
           (->> verdict :context :lines
                (filter :focus?) first :text)))
    (is (= {:delim ")" :line 2 :col 16}
           (get-in verdict [:balance :mismatch :close])))
    (is (m/validate sd/ParseDiagnostic verdict))))

(deftest eof-and-extra-delimiters-have-explicit-found-tokens
  (testing "EOF identifies the immediate innermost closer"
    (let [verdict (diagnostic/diagnose-source "(defn f []\n  [1 2]\n")]
      (is (= :missing-delimiter (:reason verdict)))
      (is (= ")" (:expected verdict)))
      (is (= "EOF" (:found verdict)))
      (is (= {:delim "(" :line 1 :col 1}
             (get-in verdict [:balance :last-unclosed])))))
  (testing "an excess closer is positioned, not only counted"
    (let [verdict (diagnostic/diagnose-source "(def x 1))")]
      (is (= :extra-delimiter (:reason verdict)))
      (is (= "<none>" (:expected verdict)))
      (is (= ")" (:found verdict)))
      (is (= {:delim ")" :line 1 :col 10}
             (get-in verdict [:balance :first-extra]))))))

(hst/deftrifecta-from-schema diagnose-source-always-conforms
  hive-shape.parse.diagnostic/diagnose-source
  {:in :string
   :out sd/ParseDiagnostic
   :rel (fn [_source verdict]
          (and (boolean? (:valid? verdict))
               (if (:valid? verdict)
                 (= #{:valid?} (set (keys verdict)))
                 (and (pos-int? (:line verdict))
                      (pos-int? (:col verdict))
                      (string? (:message verdict))
                      (map? (:context verdict))))))
   :mutation false
   :num-tests 150})
