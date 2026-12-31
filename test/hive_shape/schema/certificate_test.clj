(ns hive-shape.schema.certificate-test
  "The certificate family's substitution law.

   `certificate` is parameterized by a tier schema precisely so a consumer with
   a closed tier vocabulary narrows the family rather than restating the five
   keys. These tests hold that seam honest: the narrowing must be REAL (it
   rejects something), it must be CONFINED to the :tier position, and it must
   preserve membership in `Certificate`."
  (:require
   [clojure.test :refer [deftest is testing]]
   [hive-shape.rewrite.try-catch :as tc]
   [hive-shape.schema.certificate :as cert]
   [malli.core :as m]
   [malli.generator :as mg]))

(def carto-ladder
  "hive-carto's certificate tier vocabulary, transcribed from
   hive-carto/src/hive_carto/cartography/verify/vocabulary.clj `core-tiers`.

   A TRANSCRIPTION on purpose: hive-shape is the leaf and must not depend on
   the consumer, so the real ladder cannot be read from here. What these tests
   check is therefore the SHAPE of the narrowing relation, not that this list
   is current. Drift is caught on carto's side, where the enum is derived from
   the registry rather than written down."
  [:enum :none :structural :malli :typed :generative :proof])

(def single-tier
  "The narrowest non-empty narrowing: the one tier this leaf actually emits."
  [:enum :none])

(defn- tier-entry [form] (first (filter #(and (vector? %) (= :tier (first %))) form)))
(defn- sans-tier [form] (vec (remove #(and (vector? %) (= :tier (first %))) form)))

(deftest the-open-certificate-is-the-family-at-Tier
  (testing "`Certificate` is `certificate` applied to `Tier`, not a second
            statement of the five keys that could drift from it"
    (is (= (m/form (cert/certificate cert/Tier))
           (m/form cert/Certificate)))))

(deftest narrowing-touches-only-the-tier-position
  (testing "the tier schema is the ONLY variable, so no second difference can
            ride along and break substitutability"
    (doseq [narrowing [carto-ladder single-tier [:enum :none :structural]]]
      (is (= (sans-tier (m/form cert/Certificate))
             (sans-tier (m/form (cert/certificate narrowing))))
          (str "keys other than :tier moved under " narrowing))
      (is (= narrowing (second (tier-entry (m/form (cert/certificate narrowing)))))
          (str "the :tier position did not take " narrowing)))))

(deftest narrowing-is-not-vacuous
  (testing "a narrowed certificate REJECTS a tier the open one accepts.
            Otherwise the substitution law below would hold trivially"
    (let [odd {:tier :a-rung-nobody-registered
               :verdict :unknown :obligations #{} :anchors #{} :evidence {}}]
      (is (m/validate cert/Certificate odd))
      (is (not (m/validate (cert/certificate carto-ladder) odd)))
      (is (not (m/validate (cert/certificate single-tier) odd))))))

(deftest a-narrowed-certificate-is-still-a-certificate
  (testing "LSP: every value of a narrowing is a value of the open family, so a
            consumer that tightens the tier vocabulary never produces something
            this leaf's own contracts would reject"
    (doseq [narrowing [carto-ladder single-tier]]
      (let [samples (mg/sample (cert/certificate narrowing) {:size 60 :seed 7})]
        (is (= 60 (count samples)))
        (is (every? #(m/validate cert/Certificate %) samples)
            (str "a value of " narrowing " failed the open Certificate"))))))

(deftest the-emitted-certificate-is-consumable-by-the-ladder
  (testing "what this leaf actually produces validates against the CONSUMER's
            narrowed family. That is the one cross-repo obligation the split
            creates, checked here from data rather than by depending on carto"
    (let [narrowed (cert/certificate carto-ladder)]
      (doseq [kind [:rescue :ignore :needs-review :log-and-rethrow nil]]
        (let [emitted (tc/classification->certificate
                       {:kind kind :confidence 0.9 :details {}})]
          (is (m/validate cert/Certificate emitted))
          (is (m/validate narrowed emitted)
              (str "tier " (:tier emitted) " for kind " kind
                   " is outside the consumer's vocabulary")))))))

(deftest confidence-has-no-path-to-tier
  (testing "a heuristic's self-report stays evidence: high confidence never
            moves the emitted tier off :none"
    (is (= #{:none}
           (into #{}
                 (map #(:tier (tc/classification->certificate
                               {:kind :rescue :confidence % :details {}})))
                 [0.0 0.5 0.9 1.0 nil])))))
