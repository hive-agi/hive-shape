;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.method-indent-trifecta-test
  "Trifecta contract for emit/render-form over method-carrying heads
   (defrecord, deftype, reify, defprotocol, extend-type, extend-protocol).

   cljfmt gives these heads [:inner 1]: a method form one level down, such as
   `(tick [_] body)`, indents its body two columns like a defn. The kernel used
   to align that body under the method's argument vector (the rule for a
   function CALL), which is what broke the hive-carto formula goldens
. The property is the cljfmt fixpoint law
   restricted to these heads, plus the round-trip and forced-break laws."
  (:require [cljfmt.core :as fmt]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-shape.kernel.emit :as emit]))

(def ^:private long-body
  '(throw (ex-info "the store cannot tick because the underlying clock has stopped"
                   {:store store :reason :stopped})))

(defn- method
  [nm body]
  (list nm '[_] body))

(def ^:private cases
  {:defrecord       (list 'defrecord 'Store '[clock] 'port/Store (method 'tick long-body))
   :deftype         (list 'deftype 'Store '[clock] 'port/Store (method 'tick long-body))
   :reify           (list 'reify 'port/Store (method 'tick long-body))
   :defprotocol     (list 'defprotocol 'Store
                          (list 'tick '[this]
                                "Advance the store by one tick and answer the new version of it."))
   :extend-type     (list 'extend-type 'Store 'port/Store (method 'tick long-body))
   :extend-protocol (list 'extend-protocol 'port/Store 'Store (method 'tick long-body))
   :short-method    (list 'reify 'port/Clock (method 'now-millis '(get seed :now-millis)))})

(def ^:private gen-body
  (gen/elements [long-body
                 '(get seed :now-millis)
                 '(let [x (port/fetch store k) y (assoc x :seen true :at (now))]
                    (when (valid? y) (persist! store k y) (notify! store k y)))]))

(def ^:private gen-form
  (gen/let [head    (gen/elements ['defrecord 'deftype 'reify 'extend-type])
            names   (gen/vector (gen/elements ['tick 'fetch 'put 'now-millis]) 1 3)
            bodies  (gen/vector gen-body 3)]
    (let [methods (map method names bodies)]
      (case head
        (defrecord deftype) (list* head 'Store '[clock] 'port/Store methods)
        reify               (list* head 'port/Store methods)
        extend-type         (list* head 'Store 'port/Store methods)))))

(defn- render-law
  "Pair each input form with its rendered source, so the predicate can check
   round-trip as well as the fixpoint."
  [form]
  {:form form :out (emit/render-form form)})

(defn- lawful?
  [{:keys [form out]}]
  (and (string? out)
       (str/includes? out "\n")
       (= form (read-string out))
       (= out (fmt/reformat-string out))))

(deftrifecta method-body-indent
  hive-shape.kernel.method-indent-trifecta-test/render-law
  {:golden-path   "test/golden/kernel/method-body-indent.edn"
   :cases         cases
   :gen           gen-form
   :pred          lawful?
   :property-type :pred
   :num-tests     60
   :mutations
   [["flat"            (fn [form] {:form form :out (pr-str form)})]
    ["call-aligned"    (fn [form]
                         ;; the regressed layout: children under the first arg,
                         ;; method bodies under the method's argument vector
                         (let [[h a & more] form
                               col (+ 2 (count (str h)))]
                           {:form form
                            :out  (str "(" h " " (pr-str a) "\n"
                                       (str/join (str "\n" (apply str (repeat col " ")))
                                                 (map pr-str more))
                                       ")")}))]]})
