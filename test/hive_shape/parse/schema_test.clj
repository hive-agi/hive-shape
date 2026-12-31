;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.schema-test
  "Coverage for function-schema satellites as a parse citizen
   (parse.schema) and their arrival in the outline (parse.forms/file-outline).

   Facets:
     (1) unit    — one case per Link kind (:local :referred :aliased :qualified
                   :unresolved), per head spelling (m/=>, malli.core/=>, bare
                   =>, s/fdef), and the non-satellite rejections.
     (2) linkage — the CROSS-FILE case: the contract lives in one source, its
                   subject in another, and the satellite still names the subject.
     (3) schema  — hive-schemas free coverage off the SRC value-objects: total
                   over arbitrary sources, and resolution always yields a
                   LinkedSatellite whose :subject-qn is nil exactly when its
                   :link is :unresolved — over ResolutionCase pairs, which are
                   constructed to reach all five Link variants, with the
                   :classify facet holding the generator to every one of them.
     (4) property— strip-satellites removes exactly the targeted satellites;
                   targeting a bare name never touches a foreign subject.
     (5) mutation— an implementation that ignores the ns form, and one that
                   trusts the written spelling, are both caught.
     (6) outline — file-outline lists every satellite and attaches the :local
                   ones to the entry their subject names."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]
            [hive-shape.parse.forms :as forms]
            [hive-shape.parse.schema :as ps]
            [hive-shape.schema.satellite :as sat]
            [clojure.string]))

(def ^:private src
  (str "(ns app.core\n"
       "  (:require [malli.core :as m]\n"
       "            [app.other :as other]\n"
       "            [app.util :refer [helper]]))\n"
       "\n"
       "(defn foo [x] x)\n"
       "\n"
       "(m/=> foo [:=> [:cat :any] :any])\n"
       "(m/=> other/bar [:=> [:cat :int] :int])\n"
       "(m/=> app.deep.ns/baz [:=> [:cat :int] :int])\n"
       "(m/=> helper [:=> [:cat :int] :int])\n"
       "(m/=> nope/qux [:=> [:cat :int] :int])\n"))

(defn- by-written [source]
  (into {} (map (juxt :written identity)) (ps/linked-satellites source)))

;; ============================================================================
;; (1) unit — Link kinds, head spellings, rejections
;; ============================================================================

(deftest every-link-kind-resolves
  (let [sats (by-written src)]
    (testing "bare subject defined here"
      (is (= {:subject-qn "app.core/foo" :link :local}
             (select-keys (get sats "foo") [:subject-qn :link]))))
    (testing "bare subject :refer'd from another ns"
      (is (= {:subject-qn "app.util/helper" :link :referred}
             (select-keys (get sats "helper") [:subject-qn :link]))))
    (testing "alias qualifier expands through the ns form"
      (is (= {:subject-qn "app.other/bar" :link :aliased}
             (select-keys (get sats "other/bar") [:subject-qn :link]))))
    (testing "dotted qualifier is a namespace as written"
      (is (= {:subject-qn "app.deep.ns/baz" :link :qualified}
             (select-keys (get sats "app.deep.ns/baz") [:subject-qn :link]))))
    (testing "a qualifier the ns form never declares names nothing"
      (is (= {:subject-qn nil :link :unresolved}
             (select-keys (get sats "nope/qux") [:subject-qn :link]))))))

(deftest subject-spelling-is-split-not-carried-whole
  (let [{:keys [subject qualifier written]} (get (by-written src) "other/bar")]
    (is (= "bar" subject))
    (is (= "other" qualifier))
    (is (= "other/bar" written))))

(deftest head-spelling-is-alias-agnostic
  (let [source (str "(ns app.core (:require [malli.core :as m :refer [=>]]\n"
                    "                       [clojure.spec.alpha :as s]))\n"
                    "(m/=> a [:=> [:cat :any] :any])\n"
                    "(=> b [:=> [:cat :any] :any])\n"
                    "(malli.core/=> c [:=> [:cat :any] :any])\n"
                    "(s/fdef d :args (s/cat :x int?))\n")]
    (is (= [["=>" "m" "app.core/a"]
            ["=>" nil "app.core/b"]
            ["=>" "malli.core" "app.core/c"]
            ["fdef" "s" "app.core/d"]]
           (mapv (juxt :head-name :head-alias :subject-qn)
                 (ps/linked-satellites source))))))

(deftest satellite-require-names-the-vocabulary
  (is (= {:ns "malli.core" :as "m"}
         (ps/satellite-require {:head-alias "m" :head-name "=>"})))
  (is (= {:ns "malli.core" :refer ["=>"]}
         (ps/satellite-require {:head-alias nil :head-name "=>"})))
  (is (= {:ns "malli.core"}
         (ps/satellite-require {:head-alias "malli.core" :head-name "=>"})))
  (is (= {:ns "clojure.spec.alpha" :as "s"}
         (ps/satellite-require {:head-alias "s" :head-name "fdef"}))))

(deftest non-satellites-are-rejected
  (doseq [source ["(ns a.b)\n(defn foo [x] x)\n"
                  "(ns a.b)\n(m/=> \"not-a-symbol\" [:=> [:cat :any] :any])\n"
                  "(ns a.b)\n(m/=>)\n"
                  "(ns a.b)\n[:=> [:cat :any] :any]\n"]]
    (is (= [] (ps/satellites source)) (str "rejects: " source))))

;; ============================================================================
;; (2) linkage — the contract and its subject live in DIFFERENT sources
;; ============================================================================

(def ^:private subject-src
  "(ns app.core)\n(defn foo [x] x)\n")

(def ^:private contract-src
  (str "(ns app.contracts\n"
       "  (:require [malli.core :as m]\n"
       "            [app.core :as core]))\n"
       "\n"
       "(m/=> core/foo [:=> [:cat :any] :any])\n"))

(deftest a-contract-in-another-file-still-names-its-subject
  (let [[sat] (ps/linked-satellites contract-src)]
    (is (= "app.core/foo" (:subject-qn sat)))
    (is (= :aliased (:link sat)))
    (testing "the subject's own file declares it under that same qn"
      (is (= "app.core"
             (:ns-name (ps/ns-context subject-src))))
      (is (= "foo" (:name (second (:forms (forms/file-outline subject-src)))))))
    (testing "the contract file owns no LOCAL satellite — the subject is elsewhere"
      (is (= {} (ps/local-satellites contract-src))))
    (testing "and the satellite is reachable by the subject's qualified name"
      (is (= 1 (count (ps/attached-satellites contract-src "app.core/foo")))))))

(deftest bare-target-never-matches-a-foreign-subject
  (is (= [] (ps/attached-satellites contract-src "foo")))
  (is (= [] (ps/attached-satellites src "bar")))
  (is (= ["foo"] (mapv :written (ps/attached-satellites src "foo")))))

;; ============================================================================
;; (3) schema — hive-schemas free coverage off the SRC value-objects
;; ============================================================================

;; THEOREM: satellite enumeration is total over every string.
(hst/deftrifecta-from-schema satellites-are-total
  hive-shape.parse.schema/satellites
  {:in  [:maybe :string]
   :out [:sequential sat/Satellite]
   :rel (fn [_in out] (every? #(m/validate sat/Satellite %) out))
   :mutation false
   :num-tests 200})

;; THEOREM: ns-context is total over every string.
(hst/deftrifecta-from-schema ns-context-is-total
  hive-shape.parse.schema/ns-context
  {:in  [:maybe :string]
   :out sat/NsContext
   :mutation false
   :num-tests 200})

;; THEOREM: resolution is total, and :subject-qn is nil EXACTLY when the link
;; is :unresolved — a satellite is either linked to a name or declared unlinked,
;; never silently half-resolved.
;;
;; The :classify facet holds the generator to EVERY Link variant: the property
;; is only as wide as the inputs reach, and a variant the generator never
;; constructs is an untested branch wearing a passing test's clothes. The
;; domain is sat/Link itself, read off its children, so adding a Link variant
;; demands coverage for it instead of silently diluting the property; the
;; floor is a real per-variant count, not pos?.
(hst/deftrifecta-from-schema resolution-is-total-and-decided
  (fn [[ns-ctx satellite]] (ps/resolve-subject ns-ctx satellite))
  {:in  sat/ResolutionCase
   :out [:map [:subject-qn [:maybe :string]] [:link sat/Link]]
   :rel (fn [_in {:keys [subject-qn link]}]
          (= (nil? subject-qn) (= :unresolved link)))
   :classify        (fn [_in out] (:link out))
   :classify-domain sat/Link
   :classify-floor  20
   :mutation false
   :num-tests 300})

;; ============================================================================
;; (4) property — stripping is exact
;; ============================================================================

(defspec stripping-a-subject-removes-exactly-its-satellites 100
  (prop/for-all [target (gen/elements ["foo" "app.other/bar" "app.deep.ns/baz"
                                       "app.util/helper" "unrelated"])]
    (let [before  (ps/linked-satellites src)
          removed (ps/attached-satellites src target)
          after   (ps/linked-satellites (ps/strip-satellites src #{target}))]
      (and (= (- (count before) (count removed)) (count after))
           (= (remove (set (map :text removed)) (map :text before))
              (map :text after))))))

(defspec stripping-an-unknown-subject-is-identity 50
  (prop/for-all [target (gen/such-that #(not (contains? #{"foo" "bar" "baz" "helper" "qux"} %))
                                       gen/string-alphanumeric 100)]
    (= src (ps/strip-satellites src #{target}))))

;; ============================================================================
;; (5) mutation — the two wrong implementations this ns exists to rule out
;; ============================================================================

(mut/deftest-mutations resolution-catches-mutants
  hive-shape.parse.schema/resolve-subject
  [["ignores the ns form — every subject is local"
    (fn [ns-ctx info]
      {:subject-qn (str (:ns-name ns-ctx) "/" (:subject info)) :link :local})]
   ["trusts the written spelling — a qualifier is never an alias"
    (fn [_ns-ctx info]
      {:subject-qn (:written info) :link :qualified})]]
  (fn []
    (let [sats (by-written src)]
      ;; kills mutant 1: an alias must expand to the required namespace
      (is (= "app.other/bar" (:subject-qn (get sats "other/bar"))))
      ;; kills mutant 2: a bare subject must qualify with the file's own ns
      (is (= "app.core/foo" (:subject-qn (get sats "foo"))))
      ;; kills both: an undeclared qualifier resolves to nothing
      (is (nil? (:subject-qn (get sats "nope/qux")))))))

;; ============================================================================
;; (6) outline — satellites arrive as first-class outline facts
;; ============================================================================

(deftest outline-carries-every-satellite
  (let [outline (forms/file-outline src)]
    (is (= 5 (count (:satellites outline))))
    (is (= 5 (get-in outline [:summary :schema-count])))
    (is (every? #(m/validate sat/LinkedSatellite %) (:satellites outline)))))

(deftest outline-attaches-local-satellites-to-their-subject
  (let [outline (forms/file-outline src)
        entries (into {} (map (juxt :name identity)) (:forms outline))]
    (is (= ["(m/=> foo [:=> [:cat :any] :any])"]
           (mapv :text (:schema (get entries "foo")))))
    (testing "a foreign satellite is never attached to a same-named local form"
      (let [source (str "(ns app.core (:require [malli.core :as m] [app.other :as other]))\n"
                        "(defn bar [x] x)\n"
                        "(m/=> other/bar [:=> [:cat :int] :int])\n")
            forms* (:forms (forms/file-outline source))]
        (is (nil? (:schema (first (filter #(= "bar" (:name %)) forms*)))))
        (is (= ["app.other/bar"]
               (mapv :subject-qn (:satellites (forms/file-outline source)))))))))

(deftest a-bare-name-reaches-a-satellite-written-with-the-sources-own-qualifier
  ;; an earlier bug report item (1): `(m/=> my.ns/foo ...)` inside
  ;; `(ns my.ns)` names the local foo, so a caller that knows only the bare
  ;; name must carry and strip it like `(m/=> foo ...)`.
  (let [src (str "(ns my.ns (:require [malli.core :as m] [other.ns :as o]))\n"
                 "(m/=> my.ns/foo [:=> [:cat :int] :int])\n"
                 "(m/=> o/foo [:=> [:cat :int] :int])\n"
                 "(defn foo [x] x)\n")]
    (testing "the bare name finds the self-qualified satellite, and only it"
      (let [hits (ps/attached-satellites src "foo")]
        (is (= 1 (count hits)))
        (is (= "my.ns/foo" (:subject-qn (first hits))))))
    (testing "the qualified name still finds it"
      (is (= 1 (count (ps/attached-satellites src "my.ns/foo")))))
    (testing "stripping the bare name removes the self-qualified satellite and
              leaves the foreign one"
      (let [out (ps/strip-satellites src #{"foo"})]
        (is (not (clojure.string/includes? out "my.ns/foo [")))
        (is (clojure.string/includes? out "(m/=> o/foo"))))
    (testing "a source with no ns form gains no self-qualification"
      (is (empty? (ps/attached-satellites "(m/=> my.ns/foo :any)\n" "foo"))))))
