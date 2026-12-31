;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.suggest-rewrite-trifecta-test
  "Trifecta contract for `try-catch/suggest-rewrite` — the pure projection
   from (match-data, classification, enclosing-fn) to a rewrite suggestion.

   Key invariant guarded here (added 2026-06-03): the :try-result branch
   MUST carry a :notes hint flagging the auto-derived / :TODO-category
   error keyword for human review. Other kinds carry no :notes.

   Facets:
     - Golden: snapshots the suggestion map per classification kind.
     - Property: totality + shape — every result is a map with :kind and a
       numeric :confidence, and :try-result always has :notes.
     - Mutation: variants that drop :notes / blank the body / zero the
       confidence must disagree with the golden."
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-shape.rewrite.try-catch :as tc]))

;; deftrifecta drives a 1-arg fn; suggest-rewrite is 2/3-arity, so adapt it.
(defn suggest-rewrite-call
  "1-arg adapter: {:data :classification :enclosing-fn} -> suggestion map."
  [{:keys [data classification enclosing-fn]}]
  (tc/suggest-rewrite data classification enclosing-fn))

(def ^:private gen-kind
  (gen/elements [:rescue :rescue-log :guard :try-effect :try-result :multi :unknown]))

(def ^:private gen-input
  (gen/let [kind gen-kind
            body (gen/elements ["(do-thing)" "(a) (b)" ""])
            fb   (gen/elements ["nil" "{}" ":default"])
            efn  (gen/elements [nil "save-user" "do.ns/handle"])]
    {:data           {:try-body-str body :catches [{}]}
     :classification {:kind kind
                      :details {:fallback fb :catch-class "Exception"
                                :reason "r" :confidence 0.8}}
     :enclosing-fn   efn}))

(defn- suggestion-shape-ok?
  "Totality + the :try-result => :notes invariant the 2026-06-03 fix added."
  [r]
  (and (map? r)
       (contains? r :kind)
       (number? (:confidence r))
       (if (= :try-result (:kind r))
         (some? (:notes r))
         true)))

(deftrifecta suggest-rewrite-contract
  hive-shape.suggest-rewrite-trifecta-test/suggest-rewrite-call
  {:golden-path "test/golden/structural/suggest-rewrite.edn"
   :cases
   {:rescue        {:data {:try-body-str "(do-thing)" :catches [{}]}
                    :classification {:kind :rescue :details {:fallback "nil" :reason "swallow"}}}
    :rescue-log    {:data {:try-body-str "(do-thing)" :catches [{}]}
                    :classification {:kind :rescue-log :details {:fallback "nil" :reason "logged"}}
                    :enclosing-fn "handle"}
    :guard         {:data {:try-body-str "(do-thing)" :catches [{}]}
                    :classification {:kind :guard :details {:catch-class "IOException"
                                                            :fallback "nil" :reason "typed"}}}
    :try-effect    {:data {:try-body-str "(do-thing)" :catches [{}]}
                    :classification {:kind :try-effect :details {:reason "result"}}}
    :try-result-placeholder
    {:data {:try-body-str "(do-thing) (more)" :catches [{}]}
     :classification {:kind :try-result :details {:reason "result-map"}}}
    :try-result-derived
    {:data {:try-body-str "(do-thing)" :catches [{}]}
     :classification {:kind :try-result :details {:reason "result-map"}}
     :enclosing-fn "save-user"}
    :needs-review  {:data {:try-body-str "(do-thing)" :catches [{} {}]}
                    :classification {:kind :multi :details {:reason "complex"}}}}
   :gen           gen-input
   :pred          suggestion-shape-ok?
   :property-type :pred
   :num-tests     150
   :mutations
   [["drop-notes"    (fn [input] (dissoc (suggest-rewrite-call input) :notes))]
    ["blank-body"    (fn [input] (assoc (suggest-rewrite-call input) :new-body ""))]
    ["zero-conf"     (fn [input] (assoc (suggest-rewrite-call input) :confidence 0.0))]
    ["always-rescue" (fn [_] {:kind :rescue :new-body "x" :confidence 0.9 :reason "r"})]]})
