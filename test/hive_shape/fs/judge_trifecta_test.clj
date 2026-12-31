(ns hive-shape.fs.judge-trifecta-test
  "Schema, property and mutation checks for `verdict-judge`: which judge gates
   a write to a path. The cases are the files the frictions named (README,
   CHANGELOG, PHP, shell) beside the Clojure-family files that must stay
   gated by the reader."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-shape.fs.judge :as judge]))

(def ^:private a-tier {:language :reference})

(def ^:private judge-cases
  [{:path "/r/README.md"}
   {:path "/r/CHANGELOG.md"}
   {:path "/r/src/dl_phel.php"}
   {:path "/r/scripts/run_all.sh"}
   {:path "/r/Makefile"}
   {:path "/r/src/a/core.clj"}
   {:path "/r/src/a/core.cljc"}
   {:path "/r/src/a/core.cljs"}
   {:path "/r/deps.edn"}
   {:path "/r/bb.edn"}
   {:path "/r/build.zig" :tier a-tier}
   {:path "/r/README.md" :tier a-tier}])

(def ^:private JudgeCase (into [:enum] judge-cases))

(def ^:private clojure-family #{"clj" "cljc" "cljs" "edn"})

(defn- ext [path] (second (re-find #"\.([^./]+)$" path)))

(defn- judge-law
  "A claimed path goes to its tier whatever its extension; an unclaimed path
   goes to the Clojure reader exactly when it is Clojure-family, and to no
   syntax judge otherwise."
  [{:keys [path tier]} out]
  (cond
    (some? tier)                       (= :tier out)
    (contains? clojure-family (ext path)) (= :clojure out)
    :else                              (= :text out)))

(hst/deftrifecta-from-schema verdict-judge-contract
  #'judge/verdict-judge
  {:in JudgeCase
   :out judge/Judge
   :rel judge-law
   :contract true
   :num-tests 60
   :seed 0
   :n-cases 12})

(defn- claim [input] (assoc input :tier a-tier))

(defn- claimed-goes-to-tier?
  [_unclaimed claimed]
  (= :tier claimed))

(defprop-metamorphic claiming-a-path-always-hands-it-to-the-tier
  judge/verdict-judge
  claim
  claimed-goes-to-tier?
  (gen/elements judge-cases)
  {:num-tests 60})

(defn- move-dir
  "Rename the directory, never the file: the judge reads the extension only."
  [input]
  (update input :path #(str/replace-first % "/r/" "/R-other/")))

(defprop-metamorphic the-judge-depends-on-the-extension-not-the-directory
  judge/verdict-judge
  move-dir
  =
  (gen/elements judge-cases)
  {:num-tests 60})
