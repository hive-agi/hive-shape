;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.roots-project-test
  "The shared project-config readers every hive package uses instead of its own
   slurp + edn/read-string + walk-up copy: `read-manifest`, `read-deps-edn`
   and `project-dir-of`."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest testing is]]
            [hive-shape.fs.ops :as ops]
            [hive-shape.fs.roots :as roots]))

(defn- temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory
            "shape-roots" (make-array java.nio.file.attribute.FileAttribute 0))))

(deftest read-manifest-parses-any-edn-manifest
  (let [dir (temp-dir)]
    (spit (io/file dir "deps.edn") "{:paths [\"src\"] :aliases {:test {}}}")
    (spit (io/file dir "local.deps.edn") "{:deps {demo/x {:local/root \"../x\"}}}")
    (spit (io/file dir "broken.edn") "{:deps")
    (spit (io/file dir "vector.edn") "[1 2 3]")
    (testing "any named manifest, not only deps.edn"
      (is (= '{:deps {demo/x {:local/root "../x"}}}
             (roots/read-manifest (.getPath dir) "local.deps.edn")))
      (is (= ["src"] (:paths (roots/read-deps-edn (.getPath dir))))))
    (testing "missing, malformed and non-map manifests are nil, never a throw"
      (is (nil? (roots/read-manifest (.getPath dir) "absent.edn")))
      (is (nil? (roots/read-manifest (.getPath dir) "broken.edn")))
      (is (nil? (roots/read-manifest (.getPath dir) "vector.edn")))
      (is (nil? (roots/read-manifest nil "deps.edn")))
      (is (nil? (roots/read-manifest (.getPath dir) nil))))))

(deftest project-dir-of-walks-up-to-the-nearest-manifest
  (let [root (temp-dir)
        deep (io/file root "a/b/src/demo")]
    (.mkdirs deep)
    (spit (io/file root "deps.edn") "{:paths [\"src\"]}")
    (spit (io/file root "a/.hive-project.edn") "{:project-id \"a\"}")
    (let [file (io/file deep "core.clj")]
      (spit file "(ns demo.core)")
      (testing "the NEAREST marker wins, deps.edn or .hive-project.edn"
        (is (= (.getCanonicalPath (io/file root "a")) (roots/project-dir-of (.getPath file)))))
      (testing "restricting the markers skips the closer .hive-project.edn"
        (is (= (.getCanonicalPath root)
               (roots/project-dir-of (.getPath file) ["deps.edn"]))))
      (testing "a directory is its own candidate"
        (is (= (.getCanonicalPath root) (roots/project-dir-of (.getPath root)))))
      (testing "no manifest above: nil, and nil in never throws"
        (is (nil? (roots/project-dir-of "/")))
        (is (nil? (roots/project-dir-of nil))))
      (testing "fs.ops re-exports it"
        (is (= (roots/project-dir-of (.getPath file)) (ops/project-dir-of (.getPath file))))))))
