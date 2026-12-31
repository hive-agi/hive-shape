(ns hive-shape.fs.raw-splice-tx-test
  (:require [clojure.test :refer [deftest is]]
            [hive-shape.fs.ops :as ops]))

(def ^:private malformed
  "(ns broken)\n(defn x [] [1 2)\n")

(defn- temp-source
  [content]
  (let [file (java.io.File/createTempFile "hive-shape-raw-splice-" ".clj")]
    (.deleteOnExit file)
    (spit file content)
    (.getAbsolutePath file)))

(def ^:private mismatch-range
  {:start {:line 2 :col 16}
   :end {:line 2 :col 17}})

(deftest malformed-file-can-be-repaired-without-a-reader-precondition
  (let [file (temp-source malformed)
        result (ops/transactional-write!
                [{:op :raw-splice
                  :file file
                  :line-range mismatch-range
                  :new-text "])"}])]
    (is (:ok result) (pr-str result))
    (is (= #{file} (:files-touched result)))
    (is (= "(ns broken)\n(defn x [] [1 2])\n" (slurp file)))
    (is (true? (get-in result [:results 0 :diagnostic :valid?])))))

(deftest invalid-post-splice-is-refused-and-restored-byte-identical
  (let [file (temp-source malformed)
        before (slurp file)
        result (ops/transactional-write!
                [{:op :raw-splice
                  :file file
                  :line-range mismatch-range
                  :new-text "]"}])]
    (is (= :post-splice-invalid (:reason result)))
    (is (= :missing-delimiter (get-in result [:diagnostic :reason])))
    (is (= ")" (get-in result [:diagnostic :expected])))
    (is (= "EOF" (get-in result [:diagnostic :found])))
    (is (true? (:rollback-ok? result)))
    (is (= before (slurp file)))))

(deftest raw-splice-preflight-refuses-ambiguous-ranges-before-write
  (let [file (temp-source malformed)
        before (slurp file)
        result (ops/transactional-write!
                [{:op :raw-splice :file file :new-text "]"}])]
    (is (= :invalid-op (:reason result)))
    (is (= before (slurp file)))))
