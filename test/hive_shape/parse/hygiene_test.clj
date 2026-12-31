(ns hive-shape.parse.hygiene-test
  "Laws of the qualifier-justification chain.

   The chain is a DISJUNCTION of excuses, which gives it a property the
   first-match chain in parse.kind does not have and which these tests hold it
   to: registering a rule is monotonic. A new justification can only shrink the
   report, never grow it, so a consumer extending the policy cannot introduce a
   finding in a file it never looked at."
  (:require
   [clojure.test :refer [deftest is testing]]
   [hive-shape.parse.hygiene :as hyg]))

(def clean
  "Every qualifier justified, one per built-in rule."
  (str "(ns acme.core\n"
       "  (:require [clojure.string :as str] [clojure.set]))\n"
       "(defn f [x] (str/join \",\" x))\n"
       "(defn g [x] (clojure.set/union x #{1}))\n"
       "(defn h [] (acme.core/f [1]))\n"
       "(defn i [] (clojure.core/inc 1))\n"
       "(defn j [] (java.util.Date/new))\n"))

(def dirty
  "`nope/thing` is justified by nothing."
  "(ns acme.core (:require [clojure.string :as str]))\n(defn f [] (nope/thing (str/trim \"a\")))\n")

;; ---------------------------------------------------------------------------

(deftest class-like-recognises-classes-not-namespaces
  (testing "a simple uppercase-initial name, or a dotted name whose LAST
            segment is uppercase-initial"
    (is (hyg/class-like? "String"))
    (is (hyg/class-like? "java.util.Date"))
    (is (not (hyg/class-like? "clojure.string")))
    (is (not (hyg/class-like? "str"))))
  (testing "total over awkward input rather than throwing"
    (is (not (hyg/class-like? "")))
    (is (not (hyg/class-like? "a.")))))

(deftest a-justified-file-reports-nothing
  (is (= [] (hyg/lint clean))))

(deftest an-unjustified-qualifier-is-reported-with-its-symbol
  (let [found (hyg/lint dirty)]
    (is (= 1 (count found)))
    (is (= {:sym 'nope/thing :alias "nope"} (first found)))))

(deftest every-built-in-rule-is-load-bearing
  (testing "each built-in excuses a qualifier that nothing else would, so none
            of the five is dead weight"
    (doseq [[label src] {:declared-alias "(ns a.b (:require [c.d :as e]))\n(def x e/y)\n"
                         :required-ns    "(ns a.b (:require [c.d]))\n(def x c.d/y)\n"
                         :own-ns         "(ns a.b)\n(def x a.b/y)\n"
                         :implicit-core  "(ns a.b)\n(def x (clojure.core/inc 1))\n"
                         :class-like     "(ns a.b)\n(def x (java.util.Date/from nil))\n"}]
      (is (= [] (hyg/lint src)) (str label " was not excused")))))

(deftest registering-a-rule-excuses-without-editing-the-chain
  (testing "OCP: a consumer adds a justification from outside and a previously
            reported qualifier stops being reported"
    (is (seq (hyg/lint dirty)))
    (try
      (hyg/register-rule!
       {:justification/id         ::generated-prefix
        :justification/order      450
        :justification/justifies? (fn [_ q] (= "nope" q))})
      (is (= [] (hyg/lint dirty)))
      (finally (hyg/deregister-rule! ::generated-prefix)))
    (testing "and removing it restores the finding, so the test left no residue"
      (is (seq (hyg/lint dirty))))))

(deftest registering-a-rule-is-monotonic
  (testing "a disjunction can only shrink the report. A rule that excuses
            nothing must leave every file exactly as it was, and one that
            excuses something must never ADD a finding."
    (let [sources [clean dirty
                   "(ns a.b)\n(def x q/y)\n(def z r/w)\n"
                   "(ns a.b (:require [c.d :as e]))\n(def x [e/y f/g])\n"]
          before  (mapv hyg/lint sources)]
      (try
        (hyg/register-rule!
         {:justification/id         ::excuses-nothing
          :justification/order      600
          :justification/justifies? (fn [_ _] false)})
        (is (= before (mapv hyg/lint sources))
            "a rule excusing nothing changed a report")
        (finally (hyg/deregister-rule! ::excuses-nothing)))
      (try
        (hyg/register-rule!
         {:justification/id         ::excuses-q
          :justification/order      610
          :justification/justifies? (fn [_ q] (= "q" q))})
        (let [after (mapv hyg/lint sources)]
          (is (every? true? (map (fn [b a] (<= (count a) (count b))) before after))
              "a new justification GREW a report")
          (is (every? true? (map (fn [b a] (every? (set b) a)) before after))
              "a new justification introduced a finding that was not there before"))
        (finally (hyg/deregister-rule! ::excuses-q))))))

(deftest the-strategy-itself-is-replaceable
  (testing "LSP: reify IQualifierJustifier and the chain is bypassed entirely"
    (let [forms      (hyg/top-level-forms dirty)
          context    (hyg/ns-context forms)
          excuse-all (reify hyg/IQualifierJustifier
                       (-justified? [_ _ _] true))
          excuse-none (reify hyg/IQualifierJustifier
                        (-justified? [_ _ _] false))]
      (is (= [] (hyg/unjustified excuse-all context forms)))
      (is (= #{"nope" "str"}
             (into #{} (map :alias) (hyg/unjustified excuse-none context forms)))
          "excusing nothing must report every qualifier present, including str"))))

(deftest ns-context-reads-requires-through-the-existing-parser
  (testing "prefix lists and :as-alias reach the context, because ns-form-specs
            already handles them and this namespace does not re-parse"
    (let [ctx (hyg/ns-context
               (hyg/top-level-forms
                "(ns a.b (:require [c.d :as e] [f [g :as h] [i]] [j :as-alias k]))"))]
      (is (contains? (:aliases ctx) "e"))
      (is (contains? (:aliases ctx) "h"))
      (is (contains? (:aliases ctx) "k"))
      (is (= "a.b" (:own-ns ctx))))))

(deftest a-file-with-no-ns-form-still-lints
  (testing "empty context, so every qualifier must justify itself or be reported"
    (is (= [] (hyg/lint "(def x (java.util.Date/from nil))\n")))
    (is (= [{:sym 'q/y :alias "q"}] (hyg/lint "(def x q/y)\n")))))
