(ns hive-shape.toolchain-host-test
  "The stores behind the toolchain's config port, on files of their own."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [hive-shape.lang.toolchain.config :as config]
            [hive-shape.toolchain-host :as host]
            [hive-test.sandbox :as sandbox]))

(def ^:private path [:formatters :zig :binary])

(def ^:private failing
  (reify config/ToolConfig
    (read-value [_ _] (throw (ex-info "unreadable" {})))
    (write-value! [_ _ _] (throw (ex-info "unwritable" {})))))

(deftest a-file-config-writes-one-entry-and-keeps-the-others
  (sandbox/with-sandbox [sb {"config.edn" "{:services {:a 1}}"}]
    (let [file ((:file sb) "config.edn")
          store (host/file-config file)]
      (is (nil? (config/read-value store path)))
      (is (true? (config/write-value! store path "/opt/zig")))
      (is (= "/opt/zig" (config/read-value store path)))
      (is (= {:services {:a 1} :formatters {:zig {:binary "/opt/zig"}}}
             (edn/read-string (slurp file))))
      (is (= ["config.edn"] (vec (.list (java.io.File. ^String (:dir sb)))))
          "no temporary file stays behind"))))

(deftest a-file-config-never-creates-the-file
  (sandbox/with-sandbox [sb {}]
    (let [file ((:file sb) "config.edn")]
      (is (nil? (config/read-value (host/file-config file) path)))
      (is (false? (config/write-value! (host/file-config file) path "/opt/zig")))
      (is (not (.exists (java.io.File. ^String file)))))))

(deftest the-first-config-that-answers-wins
  (let [second-store (config/in-memory {:formatters {:zig {:binary "second"}}})]
    (testing "a store that throws or holds nothing passes the question on"
      (is (= "second"
             (config/read-value
              (host/first-config failing (config/->NoConfig) second-store) path))))
    (testing "a write lands in the first store that accepts it, and only there"
      (let [first-store (config/in-memory)]
        (is (true? (config/write-value!
                    (host/first-config failing first-store second-store) path "new")))
        (is (= "new" (config/read-value first-store path)))
        (is (= "second" (config/read-value second-store path)))))
    (testing "when every store refuses, the write did not land"
      (is (false? (config/write-value!
                   (host/first-config failing (config/->NoConfig)) path "new"))))))

(deftest the-process-default-reads-the-file-under-user-home
  (sandbox/with-sandbox [sb {".config/hive-mcp/config.edn"
                             "{:formatters {:zig {:binary \"/opt/zig\"}}}"}]
    (let [former (System/getProperty "user.home")]
      (try (System/setProperty "user.home" (:dir sb))
           (is (= ((:file sb) ".config/hive-mcp/config.edn") (str (host/operator-file))))
           (is (= "/opt/zig"
                  (config/read-value (host/->FileConfig host/operator-file) path)))
           (finally (System/setProperty "user.home" former))))))

(deftest a-host-that-installed-its-own-config-keeps-it
  (let [own (config/in-memory)
        former (config/install! own)]
    (try (is (false? (host/install-default!)))
         (is (identical? own (config/install! own)))
         (finally (config/install! former)))))

(deftest an-empty-default-is-replaced-by-the-operators-config
  (let [former (config/install! (config/->NoConfig))]
    (try (is (true? (host/install-default!)))
         (is (= (host/host-then-file) (config/install! former)))
         (finally (config/install! former)))))
