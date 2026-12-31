(ns hive-shape.parse.forms-trifecta-test
  "Schema, property, metamorphic, and mutation-target coverage for the two
   pure source projections used by protocol resolution."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-shape.parse.forms :as forms]))

(def ^:private record-source
  "(defrecord Invoice [id] p/Payable (pay [this] id) q/Auditable (audit [this] true))")

(def ^:private type-source
  "(deftype Worker [state] p/Runner (run [this] state))")

(def ^:private reify-source
  "(reify p/Runner (run [this] :ok) q/Stoppable (stop [this] :stopped))")

(def ^:private other-source
  "(defn ordinary [x] x)")

(def ^:private malformed-source
  "(defrecord Broken [x] p/Runner")

(def ^:private expected-implementations
  {record-source ["p/Payable" "q/Auditable"]
   type-source ["p/Runner"]
   reify-source ["p/Runner" "q/Stoppable"]
   other-source []
   malformed-source []})

(def ^:private ImplementationSource
  (into [:enum] (keys expected-implementations)))

(def ^:private ImplementationSymbols
  [:vector :string])

(defn- readable-symbols
  [source]
  (try
    (->> (tree-seq coll? seq (read-string source))
         (filter symbol?)
         (map str)
         set)
    (catch Throwable _
      #{})))

(defn- implementation-contract
  [source result]
  (and (= (get expected-implementations source) result)
       (set/subset? (set result) (readable-symbols source))))

(hst/deftrifecta-from-schema implementation-symbol-contract
  #'forms/impl-protocol-symbols
  {:in ImplementationSource
   :out ImplementationSymbols
   :rel implementation-contract
   :contract true
   :mutation false
   :num-tests 60
   :seed 0
   :n-cases 5})

(def ^:private ns-source
  "(ns billing.core (:require [payments.api :as pay] [audit.log] [clock.core :as clock]))")

(def ^:private bare-ns-source
  "(ns billing.empty)")

(def ^:private AliasSource
  [:enum ns-source bare-ns-source "(ns broken"])

(def ^:private AliasMap
  [:map-of :string :string])

(defn- alias-contract
  [source result]
  (let [requires (try
                   (:requires (forms/extract-ns-declaration source))
                   (catch Throwable _
                     nil))
        expected-keys (into #{}
                            (mapcat (fn [{:keys [ns as]}]
                                      (cond-> [ns]
                                        (seq as) (conj as))))
                            requires)]
    (and (= expected-keys (set (keys result)))
         (every? (fn [{:keys [ns as]}]
                   (and (= ns (get result ns))
                        (or (not (seq as))
                            (= ns (get result as)))))
                 requires))))

(hst/deftrifecta-from-schema ns-alias-contract
  #'forms/ns-alias-map
  {:in AliasSource
   :out AliasMap
   :rel alias-contract
   :contract true
   :mutation false
   :num-tests 40
   :seed 0
   :n-cases 3})

(def ^:private protocol-symbol-gen
  (gen/elements ["p/Payable" "q/Auditable" "r/Recoverable"
                 "java.lang.Runnable"]))

(def ^:private implementation-kind-gen
  (gen/elements [:defrecord :deftype :reify]))

(defn- render-implementation
  [kind protocols]
  (let [members (str/join
                 " "
                 (map-indexed
                  (fn [index protocol]
                    (str protocol " (method" index " [this] " index ")"))
                  protocols))]
    (case kind
      :defrecord (str "(defrecord Generated [value] " members ")")
      :deftype (str "(deftype Generated [value] " members ")")
      :reify (str "(reify " members ")"))))

(def ^:private implementation-case-gen
  (gen/let [kind implementation-kind-gen
            protocols (gen/fmap (comp vec distinct)
                                (gen/vector protocol-symbol-gen 1 4))]
    {:source (render-implementation kind protocols)
     :protocols protocols}))

(defn- remove-first-symbol
  [source protocol]
  (str/replace-first source
                     (re-pattern (java.util.regex.Pattern/quote protocol))
                     ""))

(defspec implementation-symbols-obey-source-and-position-laws 160
  (prop/for-all [{:keys [source protocols]} implementation-case-gen]
    (let [result (forms/impl-protocol-symbols source)]
      (and (= protocols result)
           (set/subset? (set result) (readable-symbols source))
           (every? (fn [protocol]
                     (not (some #{protocol}
                                (forms/impl-protocol-symbols
                                 (remove-first-symbol source protocol)))))
                   result)))))

(defn- reprint-source
  [source]
  (pr-str (read-string source)))

(defprop-metamorphic implementation-symbols-survive-reparse
  forms/impl-protocol-symbols
  reprint-source
  =
  (gen/fmap :source implementation-case-gen)
  {:num-tests 100})

(defspec unparseable-and-other-forms-are-total 100
  (prop/for-all [payload gen/string-alphanumeric]
    (and (= [] (forms/impl-protocol-symbols
                (str "(defrecord Broken [x] " payload)))
         (= [] (forms/impl-protocol-symbols other-source))
         (= [] (forms/impl-protocol-symbols nil)))))

(def ^:private require-set-gen
  (gen/elements
   [[{:ns "alpha.core" :as "a"}]
    [{:ns "alpha.core" :as "a"} {:ns "beta.util"}]
    [{:ns "alpha.core"} {:ns "beta.util" :as "b"}
     {:ns "gamma.api" :as "g"}]]))

(defn- render-ns
  [requires]
  (str "(ns generated.core (:require "
       (str/join
        " "
        (map (fn [{:keys [ns as]}]
               (str "[" ns
                    (when as (str " :as " as))
                    "]"))
             requires))
       "))"))

(defspec aliases-and-required-names-share-one-map 120
  (prop/for-all [requires require-set-gen]
    (let [result (forms/ns-alias-map (render-ns requires))]
      (every? (fn [{:keys [ns as]}]
                (and (= ns (get result ns))
                     (or (nil? as)
                         (= ns (get result as)))))
              requires))))

(deftest mutation-target-fixtures
  (testing "starting before the field vector would invent the record name"
    (is (= ["p/Payable" "q/Auditable"]
           (forms/impl-protocol-symbols record-source)))
    (is (not (some #{"Invoice"}
                   (forms/impl-protocol-symbols record-source)))))
  (testing "reify starts immediately; treating it like a record loses protocols"
    (is (= ["p/Runner" "q/Stoppable"]
           (forms/impl-protocol-symbols reify-source))))
  (testing "only direct token symbols are implementation declarations"
    (is (not-any? #{"pay" "audit" "run" "stop"}
                  (concat (forms/impl-protocol-symbols record-source)
                          (forms/impl-protocol-symbols reify-source))))))
