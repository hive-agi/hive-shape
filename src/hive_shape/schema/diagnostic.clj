(ns hive-shape.schema.diagnostic
  "Malli value objects for whole-source Clojure parse diagnostics."
  (:require [hive-shape.schema.balance :as sb]))

(def ContextLine
  "One source line included around a parse failure."
  [:map {:closed false}
   [:line [:int {:min 1}]]
   [:text :string]
   [:focus? {:optional true} :boolean]])

(def ParseContext
  "A small, line-addressed source window enclosing a parse failure."
  [:map {:closed false}
   [:start-line [:int {:min 1}]]
   [:end-line [:int {:min 1}]]
   [:lines [:vector ContextLine]]])

(def DiagnosticReason
  [:enum :delimiter-mismatch
   :extra-delimiter
   :missing-delimiter
   :unterminated-string
   :reader-error])

(def ParseDiagnostic
  "Whole-source parse verdict. Invalid verdicts carry a stable location and
   context; delimiter failures additionally carry expected/found tokens."
  [:map {:closed false}
   [:valid? :boolean]
   [:reason {:optional true} DiagnosticReason]
   [:line {:optional true} [:int {:min 1}]]
   [:col {:optional true} [:int {:min 1}]]
   [:expected {:optional true} :string]
   [:found {:optional true} :string]
   [:opener {:optional true} sb/DelimPos]
   [:context {:optional true} ParseContext]
   [:message {:optional true} :string]
   [:balance {:optional true} sb/Balance]])

(def schemas
  {:diagnostic/context-line ContextLine
   :diagnostic/parse-context ParseContext
   :diagnostic/reason DiagnosticReason
   :diagnostic/parse ParseDiagnostic})
