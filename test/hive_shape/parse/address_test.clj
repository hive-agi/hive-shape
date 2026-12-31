(ns hive-shape.parse.address-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape.parse.address :as address]
            [hive-shape.parse.forms :as forms]
            [hive-shape.parse.semantics :as semantics]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.parse.fixtures.dependency-semantics :as dependency-semantics]))

(def ^:private language-fixture
  (str "(ns address.demo)\n"
       "(defmulti calculate :kind)\n"
       "(defmethod calculate :premium [_] {:result [1 2 #{3}]})\n"
       "'(quoted value)\n"
       "^:private [metadata value]\n"
       "#_ (discarded value)\n"
       "(unknown.macro/invoke {:nested (call 1)})\n"))

(deftest defmethods-have-semantic-and-structural-addresses
  (let [entries (address/addressable-syntax "fixture.clj" language-fixture)
        method (some #(when (str/starts-with? (:body-str %) "(defmethod")
                        %)
                     entries)
        spellings (set (address/address-strings (:address method)))]
    (is (contains? spellings "address.demo/calculate::premium"))
    (is (some #(str/starts-with? % "@") spellings))
    (is (= (:body-str method)
           (:body-str
            (address/resolve-address "fixture.clj"
                                     language-fixture
                                     "address.demo/calculate::premium"))))))

(deftest every-syntax-node-round-trips-through-its-structural-address
  (let [entries (address/addressable-syntax "fixture.clj" language-fixture)
        ids (mapv (comp address/structural-id :syntax :address) entries)]
    (is (seq entries))
    (is (= (count ids) (count (distinct ids))))
    (is (every?
         (fn [entry]
           (= (:body-str entry)
              (:body-str
               (address/resolve-address
                "fixture.clj"
                language-fixture
                (address/structural-id (get-in entry [:address :syntax]))))))
         entries))
    (is (every? address/form-address? (map (comp :address) entries)))
    (is (every? address/form-kind? (map :kind entries)))))

(deftest duplicate-semantic-names-retain-distinct-structural-addresses
  (let [source (str "(ns duplicate.core)\n"
                    "(defn same [] 1)\n"
                    "(defn same [] 2)\n")
        definitions
        (->> (address/addressable-syntax "duplicate.clj" source)
             (filter #(str/starts-with? (:body-str %) "(defn same"))
             vec)
        ids (mapv #(address/structural-id
                    (get-in % [:address :syntax]))
                  definitions)]
    (is (= 2 (count definitions)))
    (is (= 2 (count (distinct ids))))
    (is (every? #(contains? (set (address/address-strings (:address %)))
                            "duplicate.core/same")
                definitions))
    (is (= definitions
           (mapv #(address/resolve-address
                   "duplicate.clj" source %)
                 ids)))))

(deftest core-reader-and-cst-families-are-addressable
  (let [source
        (str ";; leading comment\n"
             "^:private [#_gone #?(:clj 1) #'foo @bar 'baz "
             "#(+ % 1) #:app{:x 1} #inst \"2020-01-01\"]\n")
        addressed (address/addressable-syntax "core.clj" source)
        tags       (into #{} (map #(get-in % [:address :syntax :tag]))
                         addressed)
        expected   #{:comment :meta :vector :uneval :reader-macro
                     :var :deref :quote :fn :namespaced-map
                     :map-qualifier :token}]
    (is (every? tags expected))
    (is (some #(str/starts-with? (:body-str %) "#inst") addressed))
    (is (not-any? #{:whitespace :newline :comma} tags))
    (is (= :form-kind/comment
           (->> addressed
                (some #(when (= :comment
                                (get-in % [:address :syntax :tag]))
                         %))
                :kind
                :adt/variant)))
    (is (every?
         (fn [addressed-form]
           (= addressed-form
              (address/resolve-address
               "core.clj"
               source
               (address/structural-id
                (get-in addressed-form [:address :syntax])))))
         addressed))))

(deftest unknown-macros-remain-structurally-addressable
  (let [source "(alien/invoke value)"
        entry (first (address/addressable-syntax source))]
    (is (= #{} (get-in entry [:address :anchors])))
    (is (= :form-kind/invocation (get-in entry [:kind :adt/variant])))
    (is (= source
           (:body-str
            (address/resolve-address
             source
             (address/structural-id (get-in entry [:address :syntax]))))))))

(deftest registered-macro-semantics-promote-without-core-edits
  (let [members [{:type :defroute-method
                  :name "handler"
                  :parent "users"
                  :member? true
                  :line 1
                  :col 1
                  :end-line 1
                  :body-str "(handler [request])"}]
        projector (semantics/positional
                   {:type :defroute
                    :name-index 1
                    :name-style :keyword
                    :signature {:arities [{:args ["request"] :line 1}]
                                :docstring "Route declaration."
                                :private? false}
                    :members members})
        source "(ns routes.core) (my.dsl/defroute ::users (handler [request]))"]
    (semantics/register! 'my.dsl/defroute projector)
    (try
      (let [outlined (some #(when (= :defroute (:type %)) %)
                           (:forms (forms/file-outline source)))
            named (forms/addressable-forms source)
            aliases (into #{}
                          (comp (mapcat :anchors)
                                (map anchor/anchor->string))
                          named)]
        (is (= "users" (:name outlined)))
        (is (= [{:args ["request"] :line 1}] (:arities outlined)))
        (is (= "Route declaration." (:docstring outlined)))
        (is (contains? aliases "routes.core/defroute:users"))
        (is (some #(= "handler" (get-in % [:form :name])) named)))
      (finally
        (semantics/unregister! 'my.dsl/defroute)))))

(deftest dependency-provider-resolves-aliases-and-refers
  (let [provider dependency-semantics/route-semantics
        conflict
        (semantics/provider
         {'routes.dsl/defroute
          (semantics/positional
           {:type :other-route
            :name-index 1
            :name-style :keyword})})
        source
        (str "(ns app.core\n"
             "  (:require [routes.dsl :as route]\n"
             "            [jobs.dsl :refer [defjob]]))\n"
             "(route/defroute :users (fn [_] :ok))\n"
             "(defjob :nightly (fn [] :ok))\n"
             "(let [] (route/defroute :admin (fn [_] :ok)))\n")]
    (semantics/register-provider! provider)
    (try
      (is (= provider (semantics/register-provider! provider)))
      (is (thrown? clojure.lang.ExceptionInfo
                   (semantics/register-provider! conflict)))
      (let [{:keys [ns forms]} (forms/file-outline source)
            route (some #(when (= :defroute (:type %)) %) forms)
            job   (some #(when (= :defjob (:type %)) %) forms)
            addressed (address/addressable-syntax "app.clj" source)
            addresses
            (into #{}
                  (mapcat #(address/address-strings (:address %)))
                  addressed)
            nested
            (some #(when (= (:body-str %)
                            "(route/defroute :admin (fn [_] :ok))")
                     %)
                  addressed)]
        (is (= "users" (:name route)))
        (is (= "nightly" (:name job)))
        (is (= "app.core/defroute:users"
               (forms/primary-form-address ns route)))
        (is (= "app.core/nightly"
               (forms/primary-form-address ns job)))
        (is (contains? addresses "app.core/defroute:users"))
        (is (contains? addresses "app.core/defjob:nightly"))
        (is (contains? addresses "app.core/defroute:admin"))
        (is (= :form-kind/custom (get-in nested [:kind :adt/variant]))))
      (finally
        (semantics/unregister-provider! provider)))))

(deftest malformed-source-still-has-a-repair-address
  (let [source "(defn broken [x]"
        entry (first (address/addressable-syntax "broken.clj" source))
        selector (address/structural-id (get-in entry [:address :syntax]))]
    (is (= 1 (count (address/addressable-syntax source))))
    (is (= :form-kind/invalid (get-in entry [:kind :adt/variant])))
    (is (= source (:body-str (address/resolve-address "broken.clj"
                                                       source
                                                       selector))))))

(deftest address-targeted-replace-and-delete-are-exact-and-stale-safe
  (let [source (str "(ns edit.demo)\n"
                    "(defn calculate []\n"
                    "  ;; preserve neighbors\n"
                    "  (+ 1 2))\n")
        addressed (address/addressable-syntax "edit.clj" source)
        call (some #(when (= "(+ 1 2)" (:body-str %)) %) addressed)
        comment (some #(when (= :comment
                                (get-in % [:address :syntax :tag]))
                         %)
                      addressed)
        call-id (address/structural-id (get-in call [:address :syntax]))
        comment-id (address/structural-id (get-in comment [:address :syntax]))
        replaced (address/replace-address "edit.clj" source call-id "(inc 2)")
        deleted (address/delete-address "edit.clj" source comment-id)]
    (testing "replacement changes exactly the resolved nested node"
      (is (:ok replaced))
      (is (= "(+ 1 2)" (:deleted-text replaced)))
      (is (= "(+ 1 2)" (:body-str replaced)))
      (is (= (str "(ns edit.demo)\n"
                  "(defn calculate []\n"
                  "  ;; preserve neighbors\n"
                  "  (inc 2))\n")
             (:source replaced))))
    (testing "deletion accepts the same address model"
      (is (:ok deleted))
      (is (= (:body-str comment) (:deleted-text deleted)))
      (is (not (str/includes? (:source deleted) "preserve neighbors")))
      (is (str/includes? (:source deleted) "(+ 1 2)")))
    (testing "old fingerprints cannot target changed syntax"
      (is (= :address-not-found
             (:reason (address/replace-address
                       "edit.clj" (:source replaced) call-id "(dec 2)")))))))

(def ^:private atom-gen
  (gen/elements ["nil" "true" ":k" "symbol" "42" "\"text\""]))

(def ^:private nested-source-gen
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of
      [(gen/fmap #(str "[" (str/join " " %) "]")
                 (gen/vector inner 0 4))
       (gen/fmap #(str "(" (str/join " " %) ")")
                 (gen/vector inner 1 4))
       (gen/fmap (fn [[left right]]
                   (str "{" left " " right "}"))
                 (gen/tuple inner inner))]))
   atom-gen))

(defspec universal-structural-addresses-are-unique-and-resolvable 120
  (prop/for-all [source nested-source-gen]
    (let [entries (address/addressable-syntax source)
          ids (mapv (comp address/structural-id :syntax :address) entries)]
      (and (= (count ids) (count (distinct ids)))
           (every?
            (fn [entry]
              (= (:body-str entry)
                 (:body-str
                  (address/resolve-address
                   source
                   (address/structural-id
                    (get-in entry [:address :syntax]))))))
            entries)))))
