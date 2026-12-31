;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.render-fold-recife-test
  "DEV-only (:recife alias). Stateful/temporal plane for the layout-rules fold.

   Models the single-source registry as a TLA+ safety property: registering a
   macro head is ONE atomic action that writes it into `kernel/layout-rules`
   AND every projection derived from it, so across every interleaving every
   registered head is present in ALL of them. This is the coupling the fold
   removes — the OLD multi-table design could register a head in one table
   only, which this invariant would catch as a reachable violation. A heartbeat
   action keeps the model live (no terminal deadlock) once the head pool is
   saturated.

   The projections are `render/emitted-macros` and `render/break-rules`. A
   third, `emitted-indents`, was dropped when cljfmt left the library; the
   theorem is the same one with one fewer conjunct. Adding a projection back
   means adding a set here, not changing the shape of the action."
  (:require [clojure.test :refer [deftest is]]
            [clojure.set :as set]
            [hive-recife.core :as model-check]
            [recife.core :as r]
            [recife.helpers :as rh]))

(def ^:private initial-state
  {::registered #{}
   ::in-emitted #{}
   ::in-break   #{}
   ::heartbeat  false})

(r/defproc register-emitted-macro
  {:procs #{:registrar}
   :local {:pc ::step}}
  {[::step {:action #{:defspec :for-all :new-head :heartbeat}}]
   (fn [{:keys [action] :as db}]
     (if (= :heartbeat action)
       (update db ::heartbeat not)
       (-> db
           (update ::registered conj action)
           (update ::in-emitted conj action)
           (update ::in-break conj action))))})

(rh/definvariant registered-head-in-every-projection
  [db]
  (and (set/subset? (::registered db) (::in-emitted db))
       (set/subset? (::registered db) (::in-break db))))

(defn- fold-spec []
  {:name       ::layout-rules-fold
   :init-state initial-state
   :components [register-emitted-macro registered-head-in-every-projection]
   :safety     ["registered-head-in-every-projection"]
   :liveness   []})

(deftest layout-rules-fold-keeps-projections-in-sync
  (let [result (model-check/check! (fold-spec))]
    (is (= :ok (:status result)) (pr-str result))))
