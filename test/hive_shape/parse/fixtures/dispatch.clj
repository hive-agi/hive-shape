;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.fixtures.dispatch
  "READ-SIDE GOLDEN FIXTURE. Not loaded by the runner; read as a source string.
   Covers defmulti + defmethod, including a :default method, a composite
   dispatch value, and a defmethod whose dispatch value is a vector.")

(defmulti render
  "Dispatch on :kind."
  :kind)

(defmethod render :box [m] (str "box:" (:w m)))

(defmethod render :circle [m] (str "circle:" (:r m)))

(defmethod render [:pair :box] [m] (str "pair-box:" (:w m)))

(defmethod render :default [m] (str "unknown:" (pr-str m)))

(defmulti coerce
  "Two-arg dispatch — the dispatch fn is an inline fn, not a keyword."
  (fn [from to] [from to]))

(defmethod coerce [:str :int] [_ _] parse-long)

(defmethod coerce [:int :str] [_ _] str)

(defn render-all
  "Ordinary defn beside the multimethods, so the outline mixes both."
  [ms]
  (mapv render ms))
