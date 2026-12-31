(ns hive-shape.parse.diagnostic
  "Whole-source reader diagnostics enriched with delimiter evidence."
  (:require [clojure.string :as str]
            [hive-shape.parse.balance :as balance]
            [hive-shape.schema.diagnostic :as sd]
            [malli.core :as m]
            [rewrite-clj.parser :as rparser]))

(def ^:private closer-for
  {"(" ")" "[" "]" "{" "}"})

(defn- source-context
  [source line]
  (let [lines (str/split source #"\n" -1)
        line (-> line (max 1) (min (max 1 (count lines))))
        start-line (max 1 (dec line))
        end-line (min (count lines) (inc line))]
    {:start-line start-line
     :end-line end-line
     :lines (mapv (fn [n]
                    {:line n
                     :text (nth lines (dec n) "")
                     :focus? (= n line)})
                  (range start-line (inc end-line)))}))

(defn- delimiter-evidence
  [report]
  (cond
    (:mismatch report)
    (let [{:keys [open close]} (:mismatch report)]
      {:reason :delimiter-mismatch
       :expected (get closer-for (:delim open))
       :found (:delim close)
       :opener open})

    (:first-extra report)
    {:reason :extra-delimiter
     :expected "<none>"
     :found (:delim (:first-extra report))}

    (:string-open report)
    {:reason :unterminated-string
     :expected "\""
     :found "EOF"
     :opener (:string-open report)}

    (:last-unclosed report)
    {:reason :missing-delimiter
     :expected (get closer-for (:delim (:last-unclosed report)))
     :found "EOF"
     :opener (:last-unclosed report)}

    :else {:reason :reader-error}))

(defn diagnose-source
  "Parse `source` end-to-end. Returns {:valid? true}, or a structured failure
   with 1-based line/col, enclosing source context, and expected/found delimiter
   evidence when the balance scanner can establish it."
  [source]
  (let [source (str source)]
    (try
      (rparser/parse-string-all source)
      {:valid? true}
      (catch Exception e
        (let [data (ex-data e)
              report (balance/scan-balance source)
              evidence (delimiter-evidence report)
              line (or (:row data)
                       (get-in report [:mismatch :close :line])
                       (get-in report [:first-extra :line])
                       (get-in report [:last-unclosed :line])
                       (get-in report [:string-open :line])
                       1)
              col (or (:col data)
                      (get-in report [:mismatch :close :col])
                      (get-in report [:first-extra :col])
                      (get-in report [:last-unclosed :col])
                      (get-in report [:string-open :col])
                      1)]
          (merge {:valid? false
                  :line line
                  :col col
                  :context (source-context source line)
                  :message (or (ex-message e) (str e))
                  :balance report}
                 evidence))))))

(defn diagnose-file
  "Read and diagnose one source file without requiring it to parse first."
  [file]
  (diagnose-source (slurp file)))

(m/=> diagnose-source [:=> [:cat :string] sd/ParseDiagnostic])

(malli.core/=> delimiter-evidence [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :map])

(malli.core/=> diagnose-file [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] sd/ParseDiagnostic])

(malli.core/=> source-context [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :map])
