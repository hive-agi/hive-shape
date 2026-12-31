;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.tx-write-test
  "Contracts pinned for hive-shape.fs.ops/transactional-write!:

   - Phase 0 structural pre-flight refuses the WHOLE transaction before any
     write ({:error str :reason :invalid-op :failed-op op}) for an unknown
     :op, a missing/blank/non-string/non-existent :file, or missing
     op-specific keys (:write-form/:insert-form need :new-body; :write-form/
     :delete-form need :qn unless :target-line; :ensure-require needs :ns;
     :ns-edit needs :ns-op)
   - Phase 1 backup snapshot refuses the whole transaction
     ({:error str :reason :snapshot-failed :failed-files [path ...]}) when
     any backup read fails — a touched file without a backup is unreachable
   - execution failure at op N rolls every touched file back to its
     PRE-transaction bytes (not post-op-1) and reports
     {:error str :failed-op map :rollback-ok? bool :partial-results [...]}
   - success is {:ok true :results [...] :files-touched #{path ...}};
     empty ops is exactly {:ok true :results [] :files-touched #{}}

   Every test creates its own temp dir + files and asserts on real disk
   content via slurp; live-form-count is a clojure.core/read oracle,
   independent of the rewrite-clj machinery under test."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [hive-shape.fs.ops :as ops]))

;; =============================================================================
;; Fixtures + helpers
;; =============================================================================

(def ^:private src-a "(ns tx.a)\n\n(def x 1)\n")
(def ^:private src-b "(ns tx.b)\n\n(def y 2)\n")

(def ^:private src-c
  "Two defs so one can be deleted while the other stays live."
  "(ns tx.c)\n\n(def dead 0)\n\n(def live 1)\n")

(defn- temp-dir!
  "Create a fresh empty temp directory. Returns its absolute path string."
  []
  (let [d (java.nio.file.Files/createTempDirectory
           "tx-write-test"
           (make-array java.nio.file.attribute.FileAttribute 0))]
    (-> d .toFile .deleteOnExit)
    (str d)))

(defn- temp-file!
  "Create `fname` under `dir` with `content`. Returns its absolute path string."
  [dir fname content]
  (let [f (java.io.File. ^String dir ^String fname)]
    (spit f content)
    (.deleteOnExit f)
    (str f)))

(defn- temp-subdir!
  "Create empty subdirectory `dname` under `dir`. Returns its absolute path
   string. Exists on disk but cannot be slurped — a backup-read failure."
  [dir dname]
  (let [d (java.io.File. ^String dir ^String dname)]
    (.mkdir d)
    (.deleteOnExit d)
    (str d)))

(defn- live-form-count
  "Number of top-level forms the Clojure reader still sees in `s`. Comments and
   whitespace do not count, so a form swallowed by a line comment is missing."
  [s]
  (with-open [r (java.io.PushbackReader. (java.io.StringReader. s))]
    (binding [*read-eval* false]
      (loop [n 0]
        (if (= ::eof (read {:eof ::eof :read-cond :allow} r))
          n
          (recur (inc n)))))))

(def ^:private gen-symbol-segment
  "A non-empty alpha-only segment used to mint unknown op keywords."
  (gen/let [n (gen/choose 1 8)
            cs (gen/vector gen/char-alpha n)]
    (apply str cs)))

;; =============================================================================
;; Scenario 1 — all ops succeed across two files
;; =============================================================================

(deftest all-ops-succeed-across-two-files
  (let [dir (temp-dir!)
        a   (temp-file! dir "a.clj" src-a)
        b   (temp-file! dir "b.clj" src-b)
        r   (ops/transactional-write!
             [{:op :write-form  :file a :qn "x" :new-body "(def x 42)"}
              {:op :insert-form :file b :new-body "(defn plus-one [n] (+ n 1))"}])]
    (testing "success shape"
      (is (true? (:ok r)))
      (is (nil? (:error r)))
      (is (= 2 (count (:results r))))
      (is (every? (comp true? :ok) (:results r)))
      (is (= #{a b} (:files-touched r))))
    (testing "both files carry the edits on disk"
      (let [ca (slurp a)
            cb (slurp b)]
        (is (str/includes? ca "(def x 42)"))
        (is (not (str/includes? ca "(def x 1)")))
        (is (= 2 (live-form-count ca)))
        (is (str/includes? cb "(defn plus-one [n] (+ n 1))"))
        (is (= 3 (live-form-count cb)))))))

(deftest mixed-op-kinds-commit-together
  (let [dir (temp-dir!)
        c   (temp-file! dir "c.clj" src-c)
        r   (ops/transactional-write!
             [{:op :delete-form    :file c :qn "dead"}
              {:op :ensure-require :file c :ns "clojure.set" :as "set"}])]
    (is (true? (:ok r)))
    (is (= #{c} (:files-touched r)))
    (is (true? (:changed? (second (:results r)))))
    (let [cc (slurp c)]
      (is (not (str/includes? cc "(def dead 0)")))
      (is (str/includes? cc "(def live 1)"))
      (is (str/includes? cc "clojure.set"))
      (is (= 2 (live-form-count cc))))))

(deftest ns-edit-operation-adapts-sub-operation
  (let [dir (temp-dir!)
        a   (temp-file! dir "a.clj" src-a)
        r   (ops/transactional-write!
             [{:op :ns-edit :file a :ns-op :add-require
               :ns "clojure.set" :as "set"}])]
    (is (true? (:ok r)))
    (is (= #{a} (:files-touched r)))
    (is (= :add-require (-> r :results first :op)))
    (is (true? (-> r :results first :changed?)))
    (is (str/includes? (slurp a) "clojure.set"))))

;; =============================================================================
;; Scenario 2 — mid-batch failure rolls back the committed write
;; =============================================================================

(deftest mid-batch-failure-restores-first-file-byte-identical
  (let [dir (temp-dir!)
        a   (temp-file! dir "a.clj" src-a)
        b   (temp-file! dir "b.clj" src-b)
        r   (ops/transactional-write!
             [{:op :write-form :file a :qn "x" :new-body "(def x 99)"}
              {:op :write-form :file b :qn "no-such-form"
               :new-body "(def no-such-form 0)"}])]
    (testing "execution-error shape, not a pre-flight refusal"
      (is (string? (:error r)))
      (is (not (contains? r :reason)))
      (is (= b (:file (:failed-op r))))
      (is (true? (:rollback-ok? r))))
    (testing "op 1 really ran before the rollback"
      (is (= 1 (count (:partial-results r))))
      (is (true? (:ok (first (:partial-results r))))))
    (testing "both files byte-identical to their originals"
      (is (= src-a (slurp a)))
      (is (= src-b (slurp b))))))

;; =============================================================================
;; Scenario 3 — pre-flight refuses before any mutation
;; =============================================================================

(deftest preflight-missing-file-refuses-before-any-write
  (let [dir   (temp-dir!)
        a     (temp-file! dir "a.clj" src-a)
        ghost (str dir "/ghost.clj")
        r     (ops/transactional-write!
               [{:op :write-form  :file a :qn "x" :new-body "(def x 7)"}
                {:op :insert-form :file ghost :new-body "(def g 1)"}])]
    (is (string? (:error r)))
    (is (= :invalid-op (:reason r)))
    (is (= ghost (:file (:failed-op r))))
    (is (not (contains? r :rollback-ok?)))
    (is (not (contains? r :partial-results)))
    (is (= src-a (slurp a)))
    (is (not (.exists (java.io.File. ghost))))))

(deftest preflight-malformed-ops-refuse-whole-transaction
  (let [dir (temp-dir!)
        a   (temp-file! dir "a.clj" src-a)]
    (doseq [[label bad]
            [["unknown :op keyword"
              {:op :frobnicate :file a}]
             ["missing :file"
              {:op :insert-form :new-body "(def z 1)"}]
             ["blank :file"
              {:op :insert-form :file "" :new-body "(def z 1)"}]
             ["non-string :file"
              {:op :insert-form :file 42 :new-body "(def z 1)"}]
             ["insert-form without :new-body"
              {:op :insert-form :file a}]
             ["write-form without :new-body"
              {:op :write-form :file a :qn "x"}]
             ["write-form without :qn or :target-line"
              {:op :write-form :file a :new-body "(def z 1)"}]
             ["delete-form without :qn or :target-line"
              {:op :delete-form :file a}]
             ["ensure-require without :ns"
              {:op :ensure-require :file a}]
             ["ns-edit without :ns-op"
              {:op :ns-edit :file a}]]]
      (let [r (ops/transactional-write!
               [{:op :write-form :file a :qn "x" :new-body "(def x 8)"}
                bad])]
        (testing label
          (is (string? (:error r)))
          (is (= :invalid-op (:reason r)))
          (is (= bad (:failed-op r)))
          (is (= src-a (slurp a))))))))

(deftest preflight-accepts-positional-ops-without-qn
  (testing ":write-form with :target-line and no :qn is not over-refused"
    (let [dir (temp-dir!)
          a   (temp-file! dir "a.clj" src-a)
          r   (ops/transactional-write!
               [{:op :write-form :file a :target-line 3 :new-body "(def x 5)"}])]
      (is (true? (:ok r)))
      (let [ca (slurp a)]
        (is (str/includes? ca "(def x 5)"))
        (is (= 2 (live-form-count ca))))))
  (testing ":delete-form with :target-line and no :qn is not over-refused"
    (let [dir (temp-dir!)
          a   (temp-file! dir "a.clj" src-a)
          r   (ops/transactional-write!
               [{:op :delete-form :file a :target-line 3}])]
      (is (true? (:ok r)))
      (let [ca (slurp a)]
        (is (not (str/includes? ca "(def x 1)")))
        (is (= 1 (live-form-count ca)))))))

;; =============================================================================
;; Scenario 4 — D2 regression: touched-file-without-backup is unreachable
;; =============================================================================

(deftest d2-unreadable-backup-refuses-whole-transaction
  ;; A directory passes the Phase 0 existence check but its backup slurp
  ;; throws, so Phase 1 must refuse the WHOLE transaction — the old code
  ;; would have proceeded and then claimed a successful rollback for a file
  ;; it never backed up.
  (let [dir (temp-dir!)
        a   (temp-file! dir "a.clj" src-a)
        sub (temp-subdir! dir "sub")
        r   (ops/transactional-write!
             [{:op :write-form  :file a :qn "x" :new-body "(def x 3)"}
              {:op :insert-form :file sub :new-body "(def d 1)"}])]
    (is (string? (:error r)))
    (is (= :snapshot-failed (:reason r)))
    (is (= [sub] (:failed-files r)))
    (is (not (contains? r :rollback-ok?)))
    (is (not (contains? r :partial-results)))
    (is (= src-a (slurp a)))))

;; =============================================================================
;; Scenario 5 — two ops on the same file, second fails
;; =============================================================================

(deftest same-file-second-op-failure-restores-pre-transaction-content
  (let [dir (temp-dir!)
        a   (temp-file! dir "a.clj" src-a)
        r   (ops/transactional-write!
             [{:op :insert-form :file a :new-body "(def added 10)"}
              {:op :write-form  :file a :qn "missing-form"
               :new-body "(def missing-form 0)"}])]
    (is (string? (:error r)))
    (is (true? (:rollback-ok? r)))
    (is (= 1 (count (:partial-results r))))
    (is (true? (:ok (first (:partial-results r)))))
    (testing "restored to PRE-transaction bytes, not post-op-1"
      (let [ca (slurp a)]
        (is (= src-a ca))
        (is (not (str/includes? ca "added")))
        (is (= 2 (live-form-count ca)))))))

;; =============================================================================
;; Scenario 6 — empty ops
;; =============================================================================

(deftest empty-ops-is-a-no-op-success
  (is (= {:ok true :results [] :files-touched #{}}
         (ops/transactional-write! []))))

;; =============================================================================
;; Property — refusal totality: an unknown :op never mutates, whatever it is
;; =============================================================================

(defspec unknown-op-refusal-total-and-non-mutating 50
  (prop/for-all [seg gen-symbol-segment]
    (let [dir (temp-dir!)
          f   (temp-file! dir "p.clj" src-a)
          bad {:op (keyword (str "unknown-" seg)) :file f}
          r   (ops/transactional-write!
               [{:op :write-form :file f :qn "x" :new-body "(def x 777)"}
                bad])]
      (and (string? (:error r))
           (= :invalid-op (:reason r))
           (= bad (:failed-op r))
           (= src-a (slurp f))))))
