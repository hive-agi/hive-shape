(ns hive-shape.validate-ensure-require-merge-test
  "CARTO-TX-SPLICE-REVERT instance 3: add-require for a namespace already
   required must MERGE the requested :as / :refer into that entry, and answer
   :changed? false only when nothing was requested that is missing. Before the
   fix it matched by :ns alone, reported success, and dropped the alias."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape.validate :as v]
            [hive-shape.emit.ns-spec :as ns-spec]))

(def ^:private src
  "(ns demo.git\n  (:require [hive-mcp.tools.core :refer [mcp-error]]\n            clojure.set))\n\n(defn f [] 1)\n")

(deftest alias-merged-into-existing-refer-entry
  (let [r (v/ensure-require {:source src :ns "hive-mcp.tools.core" :as "core"})]
    (is (:changed? r))
    (is (:merged? r))
    (is (re-find #"\[hive-mcp.tools.core :as core :refer \[mcp-error\]\]" (:new-content r)))))

(deftest bare-symbol-entry-gains-alias
  (let [r (v/ensure-require {:source src :ns "clojure.set" :as "set"})]
    (is (:changed? r))
    (is (re-find #"\[clojure.set :as set\]" (:new-content r)))))

(deftest refers-union-without-duplicates
  (let [r (v/ensure-require {:source src :ns "hive-mcp.tools.core" :refer ["a" "mcp-error"]})]
    (is (:changed? r))
    (is (re-find #":refer \[mcp-error a\]" (:new-content r)))))

(deftest honest-noop-when-everything-present
  (testing "nothing requested beyond the ns"
    (is (false? (:changed? (v/ensure-require {:source src :ns "clojure.set"})))))
  (testing "requested refers already there"
    (let [r (v/ensure-require {:source src :ns "hive-mcp.tools.core" :refer ["mcp-error"]})]
      (is (false? (:changed? r)))
      (is (= src (:new-content r))))))

(deftest conflicting-alias-refused
  (let [r (v/ensure-require {:source "(ns x (:require [a.b :as ab]))" :ns "a.b" :as "zz"})]
    (is (:error r))
    (is (= :alias-conflict (:reason r)))))

(deftest ns-edit-add-require-merges-too
  (let [r (v/ns-edit {:source src :op :add-require :ns "hive-mcp.tools.core" :as "core"})]
    (is (:changed? r))
    (is (re-find #":as core" (:new-content r)))))

(deftest merge-libspec-pure
  (is (= {:noop "a already required :as x"}
         (ns-spec/merge-libspec {:ns "a" :as "x"} {:ns "a" :as "x"})))
  (is (= :alias-conflict
         (:reason (ns-spec/merge-libspec {:ns "a" :as "x"} {:ns "a" :as "y"}))))
  (is (:noop (ns-spec/merge-libspec {:ns "a" :refer :all} {:ns "a" :refer ["q"]})))
  (is (= :unmergeable-libspec
         (:reason (ns-spec/merge-libspec {} {:ns "a" :as "x"})))))
