;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.nav.cljel
  "cljel reader repair for the outline/read path. Rationale: an earlier design decision."
  (:require [malli.core]
            [clojure.string :as str]))

(def ^:private token-boundary "[\\w+*/<>=!?_.'&%$-]")

(defn- boundaried
  [core]
  (re-pattern (str "(?<!" token-boundary ")" core "(?!" token-boundary ")")))

(defn normalize-source
  "Rewrite standalone elisp tokens 1+/1-/?/ to reader-safe +1/-1/\\/.
   Length-preserving, pure, idempotent; no-op when none present."
  [source]
  (-> source
      (str/replace (boundaried "1\\+") "+1")
      (str/replace (boundaried "1-")   "-1")
      (str/replace (boundaried "\\?/") (fn [_] "\\/"))))

(defn cljel-path?
  [path]
  (and path (str/ends-with? (str path) ".cljel")))

;; =============================================================================
;; Contracts
;; =============================================================================

;; `cljel-path?` answers nil, not false, for a nil path: it is a `some->`-style
;; test whose callers use it in `when`. Measured, not assumed.
(malli.core/=> cljel-path? [:=> [:cat :any] [:maybe :boolean]])

;; LENGTH-PRESERVING, and that is load-bearing rather than incidental: every
;; source coordinate taken from the normalised view is only valid in the raw
;; file because this holds. nav.dialect/span-recoverable? is the runtime check
;; that a given normaliser kept the promise.
;; The length law is NOT expressible here: `m/=>` takes a :=> or :function
;; schema, and a relation between an argument and the return is neither. It is
;; enforced where it can be, at runtime by nav.dialect/span-recoverable? and as
;; a property in the cljel tests.
(malli.core/=> normalize-source [:=> [:cat :string] :string])
