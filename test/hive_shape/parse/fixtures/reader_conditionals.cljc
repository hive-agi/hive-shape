;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.fixtures.reader-conditionals
  "READ-SIDE GOLDEN FIXTURE. Not loaded by the runner; read as a source string.
   The .cljc case: a splicing conditional in the ns form, a conditional
   surrounding a whole top-level form, one inside a defn body, and a
   platform-specific defn that exists on exactly one branch."
  (:require [clojure.string :as str]
            #?(:clj  [clojure.edn :as edn]
               :cljs [cljs.reader :as edn])
            #?@(:clj [[clojure.java.io :as io]]
                :cljs [])))

(def platform
  #?(:clj :jvm :cljs :js :default :unknown))

(defn parse-it
  "A conditional INSIDE the body — the outline must still see one defn."
  [s]
  (when-not (str/blank? s)
    #?(:clj  (edn/read-string s)
       :cljs (edn/read-string s))))

#?(:clj
   (defn slurp-it
     "A whole top-level form that exists only on the :clj branch."
     [path]
     (slurp (io/file path))))

#?(:cljs
   (defn fetch-it
     "A whole top-level form that exists only on the :cljs branch."
     [url]
     (js/fetch url)))

(defn ^:export both
  "Present on every branch, and carrying reader metadata."
  []
  [platform])
