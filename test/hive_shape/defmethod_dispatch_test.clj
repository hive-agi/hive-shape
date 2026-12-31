;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape.defmethod-dispatch-test
  "Regression for CARTO-DEFMETHOD-DISPATCH-ADDRESSING (2580cc83): a defmethod
   whose dispatch value is a string containing '/' must be addressable via
   ns/fn::dispatch, and a name-keyed edit must never fall back to clobbering
   the defmulti."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape.parse.forms :as pf]
            [hive-shape.fs.ops :as fo]))

(def ^:private src
  (str "(ns demo)\n"
       "(defmulti handle-method (fn [m] (:method m)))\n"
       "(defmethod handle-method \"tools/call\" [m] (do-call m))\n"
       "(defmethod handle-method \"tools/list\" [m] (do-list m))\n"
       "(defmethod handle-method :kw/create [m] (do-create m))\n"
       "(defmethod handle-method :default [m] (fallback m))\n"
       "(defn lonely [x] (* x 2))\n"))

(defn- with-src [f]
  (let [tmp (java.io.File/createTempFile "defm" ".clj")]
    (try (spit tmp src) (f (.getPath tmp))
         (finally (.delete tmp)))))

(deftest dispatch-match-normalises-string-and-keyword
  (testing "string dispatch from ::tools/call matches a stored \"tools/call\" literal"
    (is (true?  (pf/dispatch-match? "tools/call" "\"tools/call\"")))
    (is (false? (pf/dispatch-match? "tools/list" "\"tools/call\"")))
    (is (true?  (pf/dispatch-match? "default"    ":default")))
    (is (true?  (pf/dispatch-match? "kw/create"  ":kw/create")))
    (is (false? (pf/dispatch-match? nil "\"x\"")))
    (is (false? (pf/dispatch-match? "x" nil)))))

(deftest extract-resolves-slash-dispatch-not-defmulti
  (testing "::tools/call resolves the defmethod, never the defmulti"
    (let [call (pf/extract-form-by-name src "demo/handle-method::tools/call")
          list (pf/extract-form-by-name src "demo/handle-method::tools/list")
          bare (pf/extract-form-by-name src "demo/handle-method")]
      (is (= :defmethod (:type call)))
      (is (= 3 (:start-line call)))
      (is (= :defmethod (:type list)))
      (is (= 4 (:start-line list)))
      (is (= :defmulti (:type bare)))
      (is (nil? (pf/extract-form-by-name src "demo/handle-method::tools/nope"))))))

(deftest guard-refuses-dispatch-not-found-and-ambiguous
  (with-src
    (fn [file]
      (testing "valid slash-dispatch is unambiguous → safe (nil)"
        (is (nil? (fo/ambiguous-form-guard {:file file :qn "demo/handle-method::tools/call" :op "write-form"})))
        (is (nil? (fo/ambiguous-form-guard {:file file :qn "demo/handle-method::default" :op "write-form"}))))
      (testing "typo dispatch is refused (would clobber the defmulti)"
        (is (= :dispatch-not-found
               (:reason (fo/ambiguous-form-guard {:file file :qn "demo/handle-method::tools/nope" :op "write-form"})))))
      (testing "bare same-named family is ambiguous"
        (is (= :ambiguous-form
               (:reason (fo/ambiguous-form-guard {:file file :qn "demo/handle-method" :op "write-form"})))))
      (testing "a lonely defn is safe"
        (is (nil? (fo/ambiguous-form-guard {:file file :qn "demo/lonely" :op "write-form"})))))))

(deftest write-form-file-edits-slash-dispatch-without-clobber
  (with-src
    (fn [file]
      (let [r     (fo/write-form-file {:file file :qn "demo/handle-method::tools/call"
                                       :new-body "(defmethod handle-method \"tools/call\" [m] (NEW m))"})
            after (slurp file)]
        (is (:ok r))
        (is (= [3 3] (:replaced-lines r)))
        (is (re-find #"\(defmulti handle-method" after))
        (is (re-find #"NEW m" after))
        (is (re-find #"do-list" after))))))
