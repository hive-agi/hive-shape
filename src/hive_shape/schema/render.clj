;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.schema.render
  "Malli value-objects for the data->source renderer.

   `Form`          ICodeAtom-free renderable Clojure form data — the domain of the
                   round-trip law (read-string (render-form form)) = form. The
                   :gen/fmap on the seq branch makes it emit real lists (rendered
                   as calls), not vectors; leaves omit regex + ##NaN (Java-equality
                   artifacts). Malli's :double generator emits neither NaN nor Inf.
   `EmittedMacros` shape of render/emitted-macros: head-symbol ->
                   {:break <break-rule> :indent <cljfmt indent spec>}.")

(def form-registry
  {::leaf [:or :nil :boolean :int :double :string
           :keyword :qualified-keyword :symbol :qualified-symbol]
   ::form [:or
           [:ref ::leaf]
           [:sequential {:gen/fmap #(apply list %)} [:ref ::form]]
           [:vector [:ref ::form]]
           [:set [:ref ::form]]
           [:map-of [:ref ::form] [:ref ::form]]]})

(def Form
  [:schema {:registry form-registry} ::form])

(def EmittedMacros
  [:map-of :symbol
   [:map
    [:break [:map-of :keyword :any]]
    [:indent [:vector [:tuple :keyword :int]]]]])
