(ns hive-shape.effect-scan-test
  "File-local effect-mixed-fn finder (R2 SOLID-recipe discoverability). The
   scanner surfaces defns that directly invoke impure roots as REVIEW-ONLY
   candidates for the law-gated action verbs; it must never emit a rewrite."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-shape.rewrite.effect-scan :as es]))

(defn- temp-clj [content]
  (let [f (doto (java.io.File/createTempFile "effect-scan-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(deftest effects-in-form-detects-direct-impure-calls
  (testing "bare-name impure calls map to their effect tag; pure forms → empty"
    (is (= #{:state} (es/effects-in-form "(defn f [a] (swap! a inc))")))
    (is (= #{}       (es/effects-in-form "(defn g [x] (* x x))")))
    (is (= #{:io :clock}
           (es/effects-in-form "(defn h [] (println (System/currentTimeMillis)))")))
    (is (= #{:io :state}
           (es/effects-in-form "(defn s [u] (spit \"/tmp/x\" u) (swap! c assoc u u))")))))

(def ^:private fixture
  (str "(ns app.svc)\n\n"
       "(defn process [u] (when (valid? u) (do-save u)))\n"
       "(defn save-user! [u] (spit \"/tmp/db\" u) (swap! cache assoc (:id u) u))\n"
       "(defn pure-calc [x y] (+ (* x x) y))\n"
       "(defn now-stamp [m] (assoc m :at (System/currentTimeMillis)))\n"))

(deftest scan-file-finds-effect-mixed-defns-review-only
  (testing "flags the effectful defns, skips pure / indirect-only ones"
    (let [hits (es/scan-file {:file (temp-clj fixture)})
          by-fn (into {} (map (juxt #(get-in % [:classification :details :fn]) identity)) hits)]
      (is (= #{"save-user!" "now-stamp"} (set (keys by-fn)))
          "process (calls non-roots) and pure-calc are NOT flagged")
      (is (= #{:io :state} (get-in by-fn ["save-user!" :classification :details :effects])))
      (is (= #{:clock} (get-in by-fn ["now-stamp" :classification :details :effects])))))
  (testing "every hit is review-only: no new-body, sub-threshold confidence"
    (let [hits (es/scan-file {:file (temp-clj fixture)})]
      (is (every? #(not (contains? (:suggestion %) :new-body)) hits)
          "no auto-rewrite is ever proposed")
      (is (every? #(< (get-in % [:classification :confidence]) 0.85) hits)
          "below the 0.85 review threshold — never auto-approved"))))

;; NOTE: solid-verbs-are-registered-and-discoverable (recipe-registry integration)
;; stays on the carto side — it depends on hive-knowledge.cartography.recipes,
;; not on the hive-shape leaf.
