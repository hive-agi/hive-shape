;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.schema.balance
  "Malli value-objects for delimiter-balance scanning of a candidate edit body
   — the :new-body of a structural splice / insert.

   Vocabulary (DDD):
     DelimKind — which paired delimiter: :paren () :bracket [] :brace {}.
     DelimPos  — one delimiter occurrence: its literal char + 1-based line/col.
     Mismatch  — an opener closed by the wrong closer.
     Balance   — the scan verdict: :balanced? plus, on imbalance, a :reason, an
                 actionable :error string, and whichever of
                 :missing / :extra / :mismatch / :first-unclosed / :string-open
                 applies.

   Single source: drives the m/=> contract on parse.balance/scan-balance AND the
   hive-schemas.test free coverage — tighten a schema and the tests tighten with
   it, no hand-written generator.")

(def DelimKind
  "Which paired delimiter a report entry counts."
  [:enum :paren :bracket :brace])

(def DelimPos
  "One delimiter occurrence: its literal char (a 1-char string) and its 1-based
   source line/col. Open map — carriers may ride extra keys."
  [:map {:closed false}
   [:delim [:string {:min 1 :max 1}]]
   [:line  [:int {:min 1}]]
   [:col   [:int {:min 1}]]])

(def Mismatch
  "An opener closed by a non-matching closer."
  [:map {:closed false}
   [:open  DelimPos]
   [:close DelimPos]])

(def Reason
  "Why a body is unbalanced."
  [:enum :unbalanced-body :unterminated-string])

(def Balance
  "Verdict of a single delimiter-balance scan. :balanced? is always present; the
   remaining keys appear only on the failure path that :reason names."
  [:map {:closed false}
   [:balanced?      :boolean]
   [:reason         {:optional true} Reason]
   [:error          {:optional true} :string]
   [:missing        {:optional true} [:map-of DelimKind [:int {:min 1}]]]
   [:extra          {:optional true} [:map-of DelimKind [:int {:min 1}]]]
   [:mismatch       {:optional true} Mismatch]
   [:first-extra    {:optional true} DelimPos]
   [:first-unclosed {:optional true} DelimPos]
   [:last-unclosed  {:optional true} DelimPos]
   [:string-open    {:optional true} DelimPos]])

(def schemas
  "Declarative {schema-key malli-form} bundle for registration into a shared
   validation surface when one is wired."
  {:balance/delim-kind DelimKind
   :balance/delim-pos  DelimPos
   :balance/mismatch   Mismatch
   :balance/report     Balance})
