(ns hive-shape.lang.toolchain-contained-test
  "The toolchain suite never writes an operator's config.

   Each test here gives the process a home of its own, holding a config with
   comments and one entry, and compares the file byte for byte afterwards."
  (:require [clojure.java.io :as io]
            [clojure.test :as t :refer [deftest is]]
            [hive-shape.lang.toolchain-test]
            [hive-test.sandbox :as sandbox]))

(def ^:private config-file ".config/hive-mcp/config.edn")

(def ^:private operator-text
  ";; the operator's own words\n{:services {:a 1} ; kept by hand\n }\n")

(defn- with-home
  "Call `f` while `user.home` is `dir`; put the former value back."
  [dir f]
  (let [former (System/getProperty "user.home")]
    (try (System/setProperty "user.home" (str dir))
         (f)
         (finally (System/setProperty "user.home" former)))))

(defn- run-quietly
  "Run every test of `ns-sym`, its reports kept out of the outer run's.
   Answers the counters."
  [ns-sym]
  (binding [t/*test-out* (java.io.StringWriter.)]
    (t/test-ns ns-sym)))

(deftest the-toolchain-suite-leaves-a-commented-config-byte-for-byte
  (sandbox/with-sandbox [home {config-file operator-text}]
    (let [counters (with-home (:dir home)
                     #(run-quietly 'hive-shape.lang.toolchain-test))]
      (is (pos? (:test counters)) "the suite did run")
      (is (= operator-text (slurp (io/file (:dir home) config-file)))
          "a test run is not an edit of the operator's file"))))
