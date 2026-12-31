(ns hive-shape.fs.port-contract-repeat-test
  (:require [clojure.test :refer [deftest is]]
            [hive-shape.fs.port-contract-test :as pct]))

(deftest creates-on-write-holds-for-every-fresh-jvm-adapter
  (dotimes [n 2]
    (is (#'pct/write-makes-it-exist? (#'pct/fresh-jvm-adapter))
        (str "fresh JVM adapter #" (inc n) " saw brand-new.clj before writing it"))))
