;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.project-edn-test
  "walk-parent-chain resolves .hive-project.edn up the filesystem, and the
   ORDER is the whole contract: ROOT FIRST, child last. Callers merge left to
   right, so the deepest descriptor must win. Reversing this seq silently
   inverts every HCR override in the tree, and nothing else would notice.

   The other contract is that a MALFORMED descriptor is treated as ABSENT
   rather than throwing. A parse error three directories up must not make an
   unrelated project unresolvable."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.java.io :as io]
            [hive-shape.fs.project-edn :as pe]))

(defn- mk-tree!
  "Build a temp directory chain and write the given descriptors into it.
   `levels` is a vector of [dir-name content-or-nil], outermost first.
   Returns [root deepest-path]."
  [levels]
  (let [root (doto (io/file (System/getProperty "java.io.tmpdir")
                            (str "hive-shape-pe-" (System/nanoTime)))
               .mkdirs)]
    (loop [dir root, [[nm content] & more] levels]
      (let [d (doto (io/file dir nm) .mkdirs)]
        (when content
          (spit (io/file d ".hive-project.edn") content))
        (if more (recur d more) [root (.getAbsolutePath d)])))))

(defn- rm-rf! [^java.io.File f]
  (when (.isDirectory f) (run! rm-rf! (.listFiles f)))
  (.delete f))

(deftest the-chain-is-root-first-so-the-child-wins-a-merge
  (let [[root deepest] (mk-tree! [["outer" "{:project-id \"outer\"}"]
                                  ["mid"   nil]
                                  ["inner" "{:project-id \"inner\"}"]])]
    (try
      (let [chain (pe/walk-parent-chain deepest)]
        (testing "every descriptor on the path is collected"
          (is (= 2 (count chain))))
        (testing "ROOT FIRST: the outermost comes first, the deepest last"
          (is (= "outer" (:project-id (first chain))))
          (is (= "inner" (:project-id (last chain)))))
        (testing "so a left-to-right merge gives the child the last word"
          (is (= "inner" (:project-id (apply merge chain))))))
      (finally (rm-rf! root)))))

(deftest a-directory-without-a-descriptor-contributes-nothing
  (let [[root deepest] (mk-tree! [["a" nil] ["b" nil] ["c" nil]])]
    (try
      (is (= [] (vec (pe/walk-parent-chain deepest))))
      (finally (rm-rf! root)))))

(deftest a-malformed-descriptor-is-treated-as-absent-not-as-a-failure
  (let [[root deepest] (mk-tree! [["outer" "{:project-id \"outer\"}"]
                                  ["broken" "{:unbalanced "]
                                  ["inner" "{:project-id \"inner\"}"]])]
    (try
      (let [chain (pe/walk-parent-chain deepest)]
        (testing "the unreadable one is skipped"
          (is (= 2 (count chain))))
        (testing "and the readable ones on either side of it still resolve"
          (is (= ["outer" "inner"] (mapv :project-id chain)))))
      (finally (rm-rf! root)))))

(deftest the-walk-starts-at-the-directory-it-is-given
  (let [[root deepest] (mk-tree! [["outer" "{:project-id \"outer\"}"]
                                  ["inner" "{:project-id \"inner\"}"]])]
    (try
      (testing "a descriptor IN start-dir is included"
        (is (some #{"inner"} (map :project-id (pe/walk-parent-chain deepest)))))
      (testing "starting one level up excludes the deeper one"
        (let [parent (.getParent (io/file deepest))]
          (is (= ["outer"] (mapv :project-id (pe/walk-parent-chain parent))))))
      (finally (rm-rf! root)))))

(deftest the-walk-terminates-at-the-filesystem-root
  ;; parent-path answers nil at the root, which is the loop's only exit.
  ;; A regression here hangs rather than fails, so assert it completes.
  (let [chain (pe/walk-parent-chain "/")]
    (is (sequential? chain)))
  (testing "a non-existent path still terminates, collecting nothing from it"
    (is (sequential? (pe/walk-parent-chain "/nonexistent-hive-shape-probe")))))

(deftest start-dir-is-coerced-to-a-string
  (let [[root deepest] (mk-tree! [["outer" "{:project-id \"outer\"}"]])]
    (try
      (is (= (pe/walk-parent-chain deepest)
             (pe/walk-parent-chain (io/file deepest)))
          "a java.io.File start-dir behaves like its path string")
      (finally (rm-rf! root)))))
