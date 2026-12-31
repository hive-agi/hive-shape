;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.emit.render
  "Forms-as-data -> emitted Clojure source: the JVM-facing facade.

   The rendering itself lives in hive-shape.kernel.emit, which places the line
   breaks AND the indentation in one pass with no dependencies, so the emitter
   runs on cljw as well as the JVM. This namespace only re-exports that surface
   and derives the JVM-side projections of the kernel's layout table.

   cljfmt is not a dependency of this namespace nor of the library. It lives
   under the :test alias alone, as the ORACLE the kernel is held to:
   `hive-shape.kernel.emit-law-test/cljfmt-fixpoint-law` asserts that
   reformatting the kernel's output is a no-op, which is what licenses emitting
   without it.

   Contract, unchanged: for ICodeAtom-free data,
   (read-string (render-form form)) = form."
  (:require [hive-shape.kernel.emit :as kernel]
            [malli.core :as m]))

;; =============================================================================
;; Re-exported kernel surface — ONE definition of the leaf escape, so a Raw built
;; through this ns is the same thing the kernel's `satisfies?` recognises.
;; =============================================================================

(def ICodeAtom
  "Leaf node that owns its emitted source text. Defined in the kernel."
  kernel/ICodeAtom)

(def atom-source "Emitted source for an ICodeAtom leaf." kernel/atom-source)
(def ->Raw "Positional constructor for the verbatim-source leaf." kernel/->Raw)
(def ->AutoKw "Positional constructor for the auto-resolved keyword leaf." kernel/->AutoKw)

(defn raw
  "Verbatim pre-formatted source splice owned by the caller."
  [source]
  (kernel/raw source))

(defn auto-kw
  "Auto-resolved keyword literal (::name) resolving in the EMITTED ns."
  [kw-name]
  (kernel/auto-kw kw-name))

;; =============================================================================
;; Projections of the kernel's layout table
;; =============================================================================

(def emitted-macros
  "head symbol -> {:break <break-rule> :indent <cljfmt indent spec>} for macro
   heads cljfmt ships no indent defaults for.

   DERIVED from `kernel/layout-rules` by selecting the rows marked `:emitted?`.
   Registering a new emitted macro is one edit to that table, which is what keeps
   this projection and `break-rules` from drifting apart."
  (into {}
        (for [[head row] kernel/layout-rules
              :when (:emitted? row)]
          [head {:break (dissoc row :indent :emitted?)
                 :indent [(:indent row)]}])))

(def break-rules
  "head symbol -> {:head-args n [:force? true] [:pair-opts? true]
   [:binding-vec? true]}. When the form breaks, n args stay on the head line and
   the rest take one line each. DERIVED from `kernel/layout-rules`."
  (update-vals kernel/layout-rules #(dissoc % :indent :emitted?)))

;; =============================================================================
;; Public entry points
;; =============================================================================

(defn render-form
  "Render one top-level form of data to emitted source."
  [form]
  (kernel/render-form form))

(defn render-forms
  "Render top-level data forms joined by blank lines."
  [forms]
  (kernel/render-forms forms))

(m/=> render-form [:=> [:cat :any] :string])

(m/=> render-forms [:=> [:cat [:sequential :any]] :string])

;; The two ICodeAtom leaf constructors. Both return a value satisfying
;; kernel/ICodeAtom, opaque here: the protocol lives in the kernel and this
;; namespace only re-exports it.
(malli.core/=> raw [:=> [:cat :string] [:fn {:error/message "not an ICodeAtom"} some?]])
(malli.core/=> auto-kw [:=> [:cat :any] [:fn {:error/message "not an ICodeAtom"} some?]])
