;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.emit.generate
  "The two emit stages composed: algebra term -> Clojure form -> source text.

     (generate table term)
       = (emit/render-form (expand/expand-all table term))

   This namespace exists because neither kernel may require the other — the
   portability contract forbids :require inside hive-shape.kernel.* — so the
   composition has to be assembled by something that can see both. It is a
   seam, not a layer: everything here is one call deep.

   It requires the two KERNELS, never the `hive-shape.emit.render` facade, even
   though the facade re-exports exactly these two functions. The facade carries
   malli for its own contracts; requiring it would put malli on the load path
   of every generator. The kernels require nothing at all, which is what makes
   this whole namespace portable — `hive-shape.kernel.expand-check` drives it
   on cljw and the JVM and compares the bytes."
  (:require [hive-shape.kernel.expand :as expand]
            [hive-shape.kernel.emit :as emit]))

(defn generate
  "Source text for `term` under the generator algebra `table`."
  ([table term] (generate table term expand/default-fuel))
  ([table term fuel]
   (emit/render-form (expand/expand-all table term fuel))))

(defn generate-forms
  "Source text for a sequence of terms, blank-line separated — the shape of a
   namespace body."
  ([table terms] (generate-forms table terms expand/default-fuel))
  ([table terms fuel]
   (emit/render-forms (map #(expand/expand-all table % fuel) terms))))

(defn explain
  "Every intermediate of `term`'s HEAD expansion, rendered.

   The audit trail a reader of generated source otherwise cannot reconstruct:
   the output names none of the terms it came from. Descends no further than
   the head, which is the level a person reads a rewrite at."
  ([table term] (explain table term expand/default-fuel))
  ([table term fuel]
   (mapv emit/render-form (expand/expansion table term fuel))))
