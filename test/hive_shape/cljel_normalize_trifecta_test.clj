;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.cljel-normalize-trifecta-test
  "Trifecta contract for structural.cljel/normalize-source.
   Rationale: an earlier design decision."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-shape.nav.cljel :as cljel]))

(def ^:private hostile
  #"(?<![\w+*/<>=!?_.'&%$-])(?:1\+|1-|\?/)(?![\w+*/<>=!?_.'&%$-])")

(defn- reader-safe?
  [out]
  (and (string? out) (nil? (re-find hostile out))))

(def ^:private gen-source
  (gen/fmap (fn [frags] (str "(" (str/join " " frags) ")"))
            (gen/vector (gen/elements ["1+" "1-" "?/" "x" "foo" "42" "inc" "(dec y)"])
                        1 10)))

(deftrifecta cljel-normalize
  hive-shape.nav.cljel/normalize-source
  {:golden-path "test/golden/structural/cljel-normalize.edn"
   :cases
   {:incr  "(dotimes [i (1+ level)] (recur))"
    :decr  "(forward-line (1- line))"
    :char  "(when (char-equal ch ?/) :slash)"
    :mixed "(list (1+ a) (1- b) ?/)"
    :clean "(defn safe [x] (inc (dec x)))"}
   :gen           gen-source
   :pred          reader-safe?
   :property-type :pred
   :num-tests     100
   :mutations
   [["identity"    (fn [s] s)]
    ["incr-only"   (fn [s] (str/replace s #"(?<![\w+*/<>=!?_.'&%$-])1\+(?![\w+*/<>=!?_.'&%$-])" "+1"))]
    ["over-eager"  (fn [s] (-> s (str/replace #"1\+" "+1") (str/replace #"inc" "1+")))]]})
