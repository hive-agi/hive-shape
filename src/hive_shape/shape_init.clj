;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.shape-init
  "The `hive.shape` IAddon: the structural substrate, published to a host.

   Contributes no tool. What it contributes is the EXTENSION POINT: the
   foreign language-tier registry, reached through the `:shape/lang-tier*`
   hooks so a host or a consumer can ask for a tier without naming any tier
   library.

   The constructor is discovered from META-INF/hive-addons/hive-shape.edn.
   Registering tiers is a TIER library's job, done from its own addon; this
   one only holds the door open.

   Thread-safe, idempotent. Registers nothing at load."
  (:require [hive-addon.protocol :as proto]
            [hive-shape.lang.registry :as tiers]
            [malli.core :as m]))

(defn- make-addon
  "Create the hive-shape IAddon around constructor-time config."
  [_constructor-config]
  (let [state (atom {:initialized? false})]
    (reify
      proto/IAddon

      (addon-id [_] "hive.shape")

      (addon-type [_] :native)

      (capabilities [_] #{:shape/substrate :shape/lang-tiers :health-reporting})

      (initialize! [_ _config]
        (if (:initialized? @state)
          {:success? true :already-initialized? true}
          (do
            (reset! state {:initialized? true})
            {:success? true
             :errors []
             :metadata {:languages (tiers/languages)}})))

      (shutdown! [_]
        ;; The registry is NOT cleared: entries belong to the tier addons that
        ;; registered them, and each retracts its own on its own shutdown.
        (reset! state {:initialized? false})
        nil)

      (tools [_] [])

      (excluded-tools [_] #{})

      (schema-extensions [_] {})

      (health [_]
        (if (:initialized? @state)
          {:status :ok :details {:languages (tiers/languages)}}
          {:status :down :details {:reason "not initialized"}}))

      (hooks [_]
        {:shape/lang-tiers        (fn [] (tiers/tiers))
         :shape/lang-tier         (fn [language] (tiers/tier language))
         :shape/lang-tier-for-path (fn [path] (tiers/tier-for-path path))}))))

(defn addon-ctor
  "Pure manifest constructor: config -> IAddon. The hive-addon mounter or host
   owns registration and lifecycle; hive-shape never self-registers."
  [config]
  (make-addon config))

(m/=> addon-ctor [:=> [:cat [:maybe :map]]
                  [:fn {:error/message "an IAddon"} proto/addon?]])
