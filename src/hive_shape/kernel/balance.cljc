;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.balance
  "Delimiter-balance scan — the pure kernel, bottom layer of the balance stratum.

   scan-balance walks a source string with a single-pass delimiter stack that is
   aware of Clojure string literals, regex literals, line comments and character
   literals, so paired delimiters appearing inside any of those never count. It
   covers () [] {} and reports the FIRST actionable imbalance.

   Contract:
   - returns a value conforming to hive-shape.schema.balance/Balance
   - total over every string; never throws
   - the malli contract is attached one layer up, in hive-shape.parse.balance

   Portability contract — this namespace is the layer that may leave the JVM, so
   it must stay within the intersection of Clojure, ClojureWasm and clojurust:
   - no :require of any kind
   - no host interop (`nth`, never `.charAt`)
   - no clojure.string (interpose + apply str in place of str/join)
   Violating any of the three silently breaks the non-JVM arms; the differential
   test in hive-shape.kernel.balance-test is what catches it.

   Public API:
   - scan-balance — string -> Balance")

(def ^:private opener? #{\( \[ \{})
(def ^:private closer? #{\) \] \}})

(def ^:private closer-for
  {\( \) \[ \] \{ \}})

(def ^:private kind->closer
  {:paren ")" :bracket "]" :brace "}"})

(defn- kind-of [ch]
  (case ch
    (\( \)) :paren
    (\[ \]) :bracket
    (\{ \}) :brace))

(defn- delim-pos [ch line col]
  {:delim (str ch) :line line :col col})

(defn- describe-counts
  "Render a {DelimKind int} count map as \"n closing ')' and m closing '}'\",
   in :paren :bracket :brace order."
  [counts]
  (->> [:paren :bracket :brace]
       (keep (fn [k]
               (when-let [n (get counts k)]
                 (str n " closing '" (kind->closer k) "'"))))
       (interpose " and ")
       (apply str)))

(defn- count-by-kind [positions]
  (frequencies (map #(kind-of (first (:delim %))) positions)))

(defn- build-report
  "Turn the terminal scan state into a Balance verdict. Precedence: a wrong
   closer, then an excess closer, then an unterminated string, then unclosed
   openers — the earliest structural fault a reader would hit wins."
  [stack extras mismatch string-open]
  (cond
    mismatch
    (let [open  (:open mismatch)
          close (:close mismatch)]
      {:balanced? false :reason :unbalanced-body :mismatch mismatch
       :error (str "new-body is unbalanced: '" (:delim open) "' opened at line "
                   (:line open) ", col " (:col open) " closed by '" (:delim close)
                   "' at line " (:line close) ", col " (:col close))})

    (seq extras)
    (let [fe (first extras)]
      {:balanced? false :reason :unbalanced-body :extra (count-by-kind extras)
       :first-extra fe
       :error (str "new-body is unbalanced: " (count extras) " extra '"
                   (:delim fe) "' at line " (:line fe) ", col " (:col fe))})

    string-open
    {:balanced? false :reason :unterminated-string :string-open string-open
     :error (str "new-body is unbalanced: unterminated string opened at line "
                 (:line string-open) ", col " (:col string-open))}

    (seq stack)
    (let [fo (first stack)
          lo (peek stack)]
      {:balanced? false :reason :unbalanced-body :missing (count-by-kind stack)
       :first-unclosed fo
       :last-unclosed lo
       :error (str "new-body is unbalanced: missing " (describe-counts (count-by-kind stack))
                   " — first unclosed '" (:delim fo) "' opened at line "
                   (:line fo) ", col " (:col fo))})

    :else {:balanced? true}))

(defn scan-balance
  "Scan `s` for delimiter balance, returning a Balance. Never throws; total over
   every string. String / regex / comment / char-literal context is respected, so
   delimiters inside those do not count."
  [s]
  (let [s (str s)
        n (count s)]
    (loop [i 0, line 1, col 1, mode :normal
           stack [], extras [], mismatch nil, string-open nil]
      (if (>= i n)
        (build-report stack extras mismatch
                      (when (#{:string :string-escape} mode) string-open))
        (let [c     (nth s i)
              nl?   (= c \newline)
              nline (if nl? (inc line) line)
              ncol  (if nl? 1 (inc col))
              i+    (inc i)]
          (case mode
            :normal-escape
            (recur i+ nline ncol :normal stack extras mismatch string-open)

            :string-escape
            (recur i+ nline ncol :string stack extras mismatch string-open)

            :comment
            (recur i+ nline ncol (if nl? :normal :comment)
                   stack extras mismatch string-open)

            :string
            (cond
              (= c \\) (recur i+ nline ncol :string-escape stack extras mismatch string-open)
              (= c \") (recur i+ nline ncol :normal stack extras mismatch nil)
              :else    (recur i+ nline ncol :string stack extras mismatch string-open))

            :normal
            (cond
              (= c \\) (recur i+ nline ncol :normal-escape stack extras mismatch string-open)
              (= c \;) (recur i+ nline ncol :comment stack extras mismatch string-open)
              (= c \") (recur i+ nline ncol :string stack extras mismatch
                              (delim-pos c line col))
              (opener? c)
              (recur i+ nline ncol :normal
                     (conj stack (delim-pos c line col)) extras mismatch string-open)

              (closer? c)
              (if (empty? stack)
                (recur i+ nline ncol :normal stack
                       (conj extras (delim-pos c line col)) mismatch string-open)
                (let [top (peek stack)]
                  (if (= (closer-for (first (:delim top))) c)
                    (recur i+ nline ncol :normal (pop stack) extras mismatch string-open)
                    (recur i+ nline ncol :normal (pop stack) extras
                           (or mismatch {:open  (select-keys top [:delim :line :col])
                                         :close (delim-pos c line col)})
                           string-open))))

              :else
              (recur i+ nline ncol :normal stack extras mismatch string-open))))))))
