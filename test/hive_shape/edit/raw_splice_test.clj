(ns hive-shape.edit.raw-splice-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape.edit.operation :as edit-op]
            [hive-shape.edit.raw-splice :as raw-splice]))

(deftest line-ranges-are-one-based-and-end-exclusive
  (let [source "(ns broken)\n(defn x [] [1 2)\n"
        result (raw-splice/splice-source
                source
                {:line-range {:start {:line 2 :col 16}
                              :end {:line 2 :col 17}}
                 :new-text "])"})]
    (is (:ok result))
    (is (= ")" (:deleted-text result)))
    (is (= "(ns broken)\n(defn x [] [1 2])\n" (:source result)))))

(deftest line-only-ranges-use-line-start-and-end-of-line
  (let [source "first\nsecond\nthird\n"
        result (raw-splice/splice-source source
                 {:line-range {:start {:line 2} :end {:line 2}}
                  :new-text "changed"})]
    (is (:ok result))
    (is (= "second" (:deleted-text result)))
    (is (= "first\nchanged\nthird\n" (:source result))))
  (let [result (raw-splice/splice-source "first\nsecond\n"
                 {:line-range {:start {:line 2} :end {:line 3}}
                  :new-text ""})]
    (is (= "second\n" (:deleted-text result)))
    (is (= "first\n" (:source result))))
  (is (= :invalid-range
         (:reason (raw-splice/splice-source "first\n"
                    {:line-range {:start {:line 3} :end {:line 3}}
                     :new-text "x"})))))

(deftest byte-ranges-address-utf8-and-refuse-split-code-points
  (testing "a complete multibyte character can be replaced"
    (let [result (raw-splice/splice-source
                  "aéb" {:byte-range {:start 1 :end 3} :new-text "E"})]
      (is (:ok result))
      (is (= "é" (:deleted-text result)))
      (is (= "aEb" (:source result)))))
  (testing "a byte range cannot bisect a multibyte character"
    (let [result (raw-splice/splice-source
                  "aéb" {:byte-range {:start 2 :end 3} :new-text "E"})]
      (is (= :invalid-range (:reason result)))
      (is (re-find #"UTF-8" (:error result))))))

(deftest exactly-one-range-is-required
  (is (= :invalid-range
         (:reason (raw-splice/splice-source "abc" {:new-text "x"}))))
  (is (= :invalid-range
         (:reason
          (raw-splice/splice-source
           "abc" {:line-range {:start {:line 1 :col 1}
                               :end {:line 1 :col 1}}
                  :byte-range {:start 0 :end 0}
                  :new-text "x"})))))

(deftest raw-splice-promotes-through-the-shared-edit-algebra
  (let [raw {:op :raw-splice
             :file "/tmp/broken.clj"
             :line-range {:start {:line 1 :col 1}
                          :end {:line 1 :col 2}}
             :new-text "("}
        op (edit-op/promote raw)]
    (is (edit-op/edit-op? op))
    (is (= :edit-op/raw-splice (:adt/variant op)))
    (is (= :raw-splice (edit-op/kind op)))
    (is (= raw (edit-op/op-map op)))))
