;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.edit
  "Mutating structural edits — splice / insert / delete top-level forms.

   Pure with respect to disk: each fn returns a new-source string plus
   diff metadata, never writing the file itself. Callers own the write
   step.

   Public API:
   - splice-form-at  — replace top-level form containing a line
   - splice-sexp-at  — replace an inner sexp at [line col]
   - insert-form     — insert a form at :after / :before / EOF
   - delete-form     — remove a named top-level form"
  (:require [hive-shape.nav :as nav]
            [hive-shape.parse :as parse]
            [rewrite-clj.zip :as z]
            [rewrite-clj.parser :as rparser]
            [rewrite-clj.node :as rnode]
            [clojure.string :as str]
            [hive-shape.log :as log]
            [hive-shape.parse.balance :as balance]
            [malli.core]
            [hive-shape.schema.edit :as edit-schema]
            [hive-shape.nav.dialect :as dialect]))

;; =============================================================================
;; Shared zipper helpers
;; =============================================================================

(defn- non-trivia-node?
  "True when node is not whitespace/newline/comma/comment — i.e. a real
   top-level form (including uneval/reader-macro/quote/etc)."
  [node]
  (not (contains? #{:whitespace :newline :comma :comment}
                  (rnode/tag node))))

(defn- parses-whole?
  "True when `source` parses end-to-end with the rewrite-clj parser.
   Guards edits that would otherwise emit unparseable content."
  [source]
  (try
    (boolean (rparser/parse-string-all source))
    (catch Exception _ false)))

(defn- unbalanced-body-error
  "When `new-body`'s delimiters do not balance, an enriched error map
   {:error str :reason kw ...} carrying a delimiter-count hint; nil when the
   body is delimiter-balanced. The rewrite-clj parser remains the authority for
   a real edit — this only pre-empts the useless \"Unexpected EOF\" surface on
   the failure path."
  [new-body]
  (let [b (balance/scan-balance new-body)]
    (when-not (:balanced? b)
      (select-keys b [:error :reason :missing :extra :mismatch
                      :first-unclosed :string-open]))))

(defn- body-forms-node
  "Parse `new-body` into a rewrite-clj :forms node holding every top-level
   child, with leading and trailing whitespace / newline / comma trivia
   dropped. Comment nodes are retained as content, so a replacement body
   carrying comments round-trips them into the spliced output."
  [new-body]
  (let [trivia? #(contains? #{:whitespace :newline :comma} (rnode/tag %))]
    (->> (:children (rparser/parse-string-all new-body))
         (drop-while trivia?)
         reverse
         (drop-while trivia?)
         reverse
         vec
         rnode/forms-node)))

(defn- trailing-comment-node?
  "True when the last child of `forms-node` is a comment node whose text does
   not already end with a newline."
  [forms-node]
  (when-let [last-child (peek (vec (rnode/children forms-node)))]
    (and (= :comment (rnode/tag last-child))
         (not (str/ends-with? (rnode/string last-child) "\n")))))

(defn- form-follows-on-line?
  "True when a non-trivia node follows `loc` before the next newline — i.e. the
   form at `loc` shares its last physical line with a later top-level form."
  [loc]
  (loop [l (z/right* loc)]
    (if (nil? l)
      false
      (let [node (z/node l)]
        (cond
          (non-trivia-node? node)                  true
          (str/includes? (rnode/string node) "\n") false
          :else                                    (recur (z/right* l)))))))

(defn- splice-node-for
  "Replacement node to splice over `loc`. When `body-node` ends in an
   unterminated comment and a top-level form follows `loc` on the same
   physical line, a newline is appended so that follower stays live code
   instead of being absorbed into the comment; otherwise `body-node` is
   returned unchanged."
  [body-node loc]
  (if (and (trailing-comment-node? body-node)
           (form-follows-on-line? loc))
    (rnode/forms-node (conj (vec (rnode/children body-node))
                            (rnode/newlines 1)))
    body-node))

(defn- raw-span
  "Zero-based [start end) offsets of `loc`'s text.

   The offsets are computed in `view` and used against RAW, which is sound
   exactly while the two are length-aligned; callers gate on
   `dialect/span-recoverable?` before getting here."
  [view loc]
  (let [[row col] (z/position loc)
        off       (dialect/offset-of view row col)]
    [off (+ off (count (z/string loc)))]))

(defn- raw-body-text
  "The slice of the RAW `new-body` that `node` was parsed out of, where `node`
   came from the normalised `view-body`.

   The caller's :new-body is dialect source too, so emitting the parsed node
   would rewrite the caller's own tokens."
  [new-body view-body node]
  (let [vstr (rnode/string node)
        bidx (or (str/index-of view-body vstr) 0)]
    (subs new-body bidx (min (count new-body) (+ bidx (count vstr))))))

(defn- untouched-by-dialect?
  "True when normalisation changed NEITHER the file nor the replacement body,
   so the parsed tree may be emitted as is.

   Both sides must be checked. A .cljel file with no dialect token normalises
   to itself while a body carrying `1+` does not, and emitting the tree then
   writes the body's reader view (`+1`) to disk. `identical?` is the right
   test: a normaliser that returns an equal but new string only costs the
   raw-coordinate path, which is correct for unchanged text too."
  [raw source new-body view-body]
  (and (identical? raw source)
       (identical? new-body view-body)))

(defn- raw-splice-result
  "Splice result for a DIALECT file, computed entirely in raw coordinates.

   `view` is the normalised file and `view-body` the normalised :new-body.
   Both are length-aligned with their raw counterparts, so the target's span
   and the body's edge-trim carry over unchanged. Emitting the parsed tree
   instead would rewrite every dialect token in the file, and emitting the
   parsed body would rewrite the caller's own."
  [{:keys [raw view new-body view-body target-loc new-node spliced-node base]}]
  (let [[off end-off] (raw-span view target-loc)
        vstr          (rnode/string new-node)
        raw-body      (raw-body-text new-body view-body new-node)
        spliced       (rnode/string spliced-node)
        repl          (str raw-body (subs spliced (min (count spliced)
                                                       (count vstr))))]
    (assoc base
           :new-content  (str (subs raw 0 off) repl (subs raw end-off))
           :new-form-str raw-body
           :old-form-str (subs raw off end-off))))

(defn- loc-at-start
  "First top-level sibling at or right of `zloc` whose start position is `row`
   and — when `col` is non-nil — `col`. nil when none matches. The implicit
   :forms root that a source holding no top-level form parks on never matches,
   so a comment-only or blank source resolves to nil rather than to itself."
  [zloc row col]
  (loop [loc zloc]
    (cond
      (nil? loc)             nil
      (= :forms (z/tag loc)) nil
      (let [[r c] (z/position loc)]
        (and (= row r) (or (nil? col) (= col c)))) loc
      :else (recur (z/right loc)))))

(defn- locate-top-level-loc
  "Top-level zloc addressed by the splice coordinates, or nil.

   nil `col`   — the first form starting at `start-row` (legacy line
                 addressing).
   given `col` — the form starting at (`start-row`, `col`); when `line` is not
                 that form's own start line, (`line`, `col`) is tried next."
  [zloc line start-row col]
  (if (nil? col)
    (loc-at-start zloc start-row nil)
    (or (loc-at-start zloc start-row col)
        (loc-at-start zloc line col))))

(defn- find-node-at-pos
  "Depth-first walk of zloc. Returns first location whose start
   position equals [line col] (1-based), or nil. Skips whitespace /
   newlines / comments via z/next's default movement policy."
  [zloc line col]
  (loop [loc zloc]
    (cond
      (nil? loc)   nil
      (z/end? loc) nil
      :else
      (let [[l c] (z/position loc)]
        (if (and (= l line) (= c col))
          loc
          (recur (z/next loc)))))))

(defn- top-level-of
  "Walk up from loc to the top-level zloc (direct child of the implicit
   :forms root). Rewrite-clj's z/up on a top-level form returns the
   forms-root zloc (tag :forms), so we stop one step before that."
  [loc]
  (loop [l loc]
    (let [parent (z/up l)]
      (cond
        (nil? parent)                 l
        (= :forms (z/tag parent))     l
        :else                         (recur parent)))))

(defn- map-key-target
  "Report `{:key str [:value-line int :value-col int]}` when `loc` sits in KEY
   position of a map literal; nil otherwise. Parity is counted over the
   whitespace-skipping sibling chain, so an `#_`-uneval sibling makes the
   verdict unreliable."
  [loc]
  (let [parent (z/up loc)]
    (when (and parent (= :map (z/tag parent)))
      (let [pos (z/position loc)
            idx (loop [l (z/leftmost loc)
                       i 0]
                  (cond
                    (nil? l)               nil
                    (= pos (z/position l)) i
                    :else                  (recur (z/right l) (inc i))))]
        (when (and idx (even? idx))
          (let [v       (z/right loc)
                [vl vc] (when v (z/position v))]
            (cond-> {:key (z/string loc)}
              v (assoc :value-line vl :value-col vc))))))))

;; =============================================================================
;; splice-form-at
;; =============================================================================

(defn splice-form-at
  "Surgically replace the top-level form containing the given line with
   new-body. Pure — returns new source string + diff metadata, does NOT
   write to disk.

   Supports multi-form new-body: when new-body contains N>1 top-level
   forms, ALL forms are spliced into the file (replacing the single
   target form). Refactors commonly need to split one form into several
   (e.g. extract helper); silently dropping trailing forms is a bug.

   Comment trivia inside new-body — leading, trailing or interleaved — is
   preserved verbatim on every path. Only whitespace/newline/comma trivia
   at the outer edges of new-body is trimmed. A new-body holding comments
   but no parseable form is still refused. When new-body ends in an
   unterminated comment and another top-level form follows the target on
   the same physical line, the spliced comment is newline-terminated so
   that follower stays live code; :new-form-str reports the body without
   that terminator.

   When :col is supplied the target top-level form is matched by column as well
   as line, so two forms sharing one physical line — e.g. a `(m/=> f …)
   (s/fdef f …)` pair — are disambiguated instead of both resolving to the first
   (SCHEMA-AA-7). The match is tried at (start line of the form containing
   :line, :col) first, then at (:line, :col); a :col matching no top-level form
   start is an error, never a splice over a neighbour. This holds whatever
   :new-body's form count is; nil :col keeps the legacy first-form-at-line
   behaviour.

   Only the addressed form is replaced. Text preceding it on its first physical
   line and following it on its last is preserved, so a same-line satellite is
   never collateral damage of a multi-form :new-body.

   DIALECT FILES (hive-shape.nav.dialect, .cljel built in) are normalised on
   BOTH sides before parsing — the file, because the reader cannot read raw
   elisp, and :new-body, because it is elisp too — then spliced entirely in RAW
   coordinates by raw-splice-result. Emitting the parsed tree would rewrite
   every dialect token in the file rather than only the target, and emitting
   the parsed body would rewrite the caller's own. Both carry-overs hold only
   while normalisation preserves length; when it does not the splice is
   REFUSED with :reason :dialect-not-length-preserving.

   Input:  {:file str | :source str
            :line int               ; 1-based line inside the target form
            :col int?               ; optional 1-based start col to disambiguate
            :new-body str}          ; replacement source, one OR MANY
                                    ; top-level forms, e.g.
                                    ;   \"(def a 1)\\n\\n(defn foo [x] (inc x))\"
   Output: {:new-content   str      ; whole updated file content
            :old-form-str  str      ; form text that was replaced
            :new-form-str  str      ; form text that replaced it
            :replaced-lines [start end]  ; the OLD form span, on every path
            :form-count    int      ; number of top-level forms spliced in
            :multi-form?   bool}    ; true when form-count > 1
           or {:error str :reason kw?}  ; :reason :unbalanced-body when :new-body's
                                        ; delimiters don't balance"
  [{:keys [file line col new-body] :as params}]
  (if-let [raw (nav/read-source params)]
    (if (or (nil? line) (nil? new-body))
      {:error "splice-form-at requires :line and :new-body"}
      (let [view-body (dialect/normalize file new-body)]
        (or (unbalanced-body-error view-body)
            (try
              (let [source (dialect/normalize file raw)
                    target (parse/extract-form-at-line source line)]
                (if-not target
                  {:error (str "No top-level form contains line " line)}
                  (let [start      (:start-line target)
                        end        (:end-line target)
                        form-count (->> (rparser/parse-string-all view-body)
                                        :children
                                        (filter non-trivia-node?)
                                        count)]
                    (if (zero? form-count)
                      {:error "new-body contains no parseable top-level forms"}
                      (let [new-node   (body-forms-node view-body)
                            zloc       (z/of-string source {:track-position? true})
                            target-loc (locate-top-level-loc zloc line start col)]
                        (if-not target-loc
                          {:error (str "Could not locate top-level form at line " start
                                       (when col (str " col " col)))}
                          (let [[trow]       (z/position target-loc)
                                tstr         (z/string target-loc)
                                tend         (+ trow (dec (count (str/split tstr #"\n" -1))))
                                spliced-node (splice-node-for new-node target-loc)
                                base         {:replaced-lines (if col [trow tend] [start end])
                                              :form-count     form-count
                                              :multi-form?    (> form-count 1)}]
                            (cond
                              (untouched-by-dialect? raw source new-body view-body)
                              (assoc base
                                     :new-content  (z/root-string
                                                    (z/replace target-loc spliced-node))
                                     :new-form-str (rnode/string new-node)
                                     :old-form-str (if col tstr (:form-str target)))

                              (not (and (dialect/span-recoverable? raw source)
                                        (dialect/span-recoverable? new-body view-body)))
                              {:error  (str "Dialect normaliser for " file
                                            " did not preserve length; refusing to"
                                            " splice at shifted offsets")
                               :reason :dialect-not-length-preserving}

                              :else
                              (raw-splice-result
                               {:raw          raw
                                :view         source
                                :new-body     new-body
                                :view-body    view-body
                                :target-loc   target-loc
                                :new-node     new-node
                                :spliced-node spliced-node
                                :base         base})))))))))
              (catch Exception e
                (log/error "splice-form-at failed:" (ex-message e))
                {:error (str "Splice failed: " (ex-message e))})))))
    {:error (str "Cannot read source" (when file (str ": " file)))}))

;; =============================================================================
;; splice-sexp-at
;; =============================================================================

(defn splice-sexp-at
  "Surgically replace an inner s-expression at [target-line target-col]
   with new-body. Pure — returns new source string + diff metadata,
   does NOT write to disk.

   The containing top-level form is still the unit of file write; the
   caller only specifies the inner replacement. Use this when you need
   to patch a nested sexp (e.g. one arg of a cond branch, or a let
   binding value) without retyping the entire top-level form.

   A coordinate resolving to a map literal's KEY is REFUSED
   (:reason :key-position) — see `map-key-target`.

   DIALECT FILES (hive-shape.nav.dialect, .cljel built in) are normalised on
   BOTH sides before parsing — the file, because the reader cannot read raw
   elisp, and :new-body, because it is elisp too — and the result is then cut
   in RAW coordinates around the target sexp's own span. Emitting the parsed
   tree would rewrite every dialect token in the file rather than only the
   target. That carry-over holds only while normalisation preserves length;
   when it does not the splice is REFUSED with
   :reason :dialect-not-length-preserving.

   Input:  {:file str | :source str
            :target-line int       ; 1-based line of the sexp to replace
            :target-col  int       ; 1-based col of the sexp to replace
            :new-body str}         ; replacement source, exactly ONE form
   Output: {:new-content    str    ; whole updated file content
            :old-form-str   str    ; pre-splice top-level form text
            :new-form-str   str    ; post-splice top-level form text, EXCEPT
                                   ; that it falls back to :old-form-str when
                                   ; the re-parse cannot re-locate the top-level
                                   ; form. Diff :old-sub-str vs :new-sub-str to
                                   ; decide whether a splice happened; equal
                                   ; :old-form-str and :new-form-str do not
                                   ; prove it did not. On the dialect path the
                                   ; form text is cut from the raw file, so it
                                   ; is always exact.
            :old-sub-str    str    ; the inner sexp that was replaced
            :new-sub-str    str    ; the replacement inner sexp
            :replaced-lines [s e]  ; top-level form line range (pre-splice)
            :target-line    int
            :target-col     int
            :sub-form?      true}
           or {:error str :reason kw?}  ; :reason :unbalanced-body when :new-body's
                                        ; delimiters don't balance; :key-position
                                        ; when the coordinate is a map key, then
                                        ; also :key str and :value-target map?"
  [{:keys [file target-line target-col new-body] :as params}]
  (if-let [raw (nav/read-source params)]
    (cond
      (or (nil? target-line) (nil? target-col))
      {:error "splice-sexp-at requires :target-line and :target-col"}

      (str/blank? new-body)
      {:error "splice-sexp-at requires :new-body"}

      :else
      (let [source    (dialect/normalize file raw)
            view-body (dialect/normalize file new-body)]
        (or (when (not (and (dialect/span-recoverable? raw source)
                       (dialect/span-recoverable? new-body view-body)))
              ;; :target-line/:target-col address the RAW file. A normaliser
              ;; that changed length moved them, so the coordinate cannot even
              ;; be resolved, let alone spliced.
              {:error  (str "Dialect normaliser for " file
                            " did not preserve length; refusing to"
                            " splice at shifted offsets")
               :reason :dialect-not-length-preserving})
            (unbalanced-body-error view-body)
            (try
              (let [new-forms  (->> (rparser/parse-string-all view-body)
                                    :children
                                    (filter non-trivia-node?)
                                    vec)
                    form-count (count new-forms)]
                (cond
                  (zero? form-count)
                  {:error "new-body contains no parseable forms"}

                  (> form-count 1)
                  {:error (str "splice-sexp-at requires exactly one form in :new-body, got "
                               form-count)}

                  :else
                  (let [zloc    (z/of-string source {:track-position? true})
                        sub-loc (find-node-at-pos zloc target-line target-col)
                        key-hit (some-> sub-loc map-key-target)]
                    (cond
                      (nil? sub-loc)
                      {:error (str "No sexp at " target-line ":" target-col)}

                      key-hit
                      {:error        (str target-line ":" target-col " is the KEY "
                                          (:key key-hit) " of a map literal, not a value. "
                                          "Replacing a key unpairs the map while the file "
                                          "still parses, so nothing downstream reports it."
                                          (when (:value-line key-hit)
                                            (str " Its value is at "
                                                 (:value-line key-hit) ":"
                                                 (:value-col key-hit) "."))
                                          " To change the key itself, rewrite the whole form "
                                          "by qn or use raw-splice.")
                       :reason       :key-position
                       :key          (:key key-hit)
                       :value-target (when (:value-line key-hit)
                                       {:target-line (:value-line key-hit)
                                        :target-col  (:value-col key-hit)})}

                      :else
                      (let [new-zloc     (z/of-string view-body)
                            _            (when (nil? new-zloc)
                                           (throw (ex-info "new-body is not parseable" {})))
                            top-loc      (top-level-of sub-loc)
                            start-line   (first (z/position top-loc))
                            base         {:target-line    target-line
                                          :target-col     target-col
                                          :sub-form?      true}]
                        (if (untouched-by-dialect? raw source new-body view-body)
                          (let [old-sub-str  (z/string sub-loc)
                                new-sub-str  (z/string new-zloc)
                                old-form-str (z/string top-loc)
                                end-line     (+ start-line
                                                (dec (count (str/split old-form-str #"\n" -1))))
                                replaced-loc (z/replace sub-loc (z/node new-zloc))
                                new-source   (z/root-string replaced-loc)
                                new-root     (z/of-string new-source {:track-position? true})
                                new-top      (loop [l new-root]
                                               (cond
                                                 (nil? l) nil
                                                 (= start-line (first (z/position l))) l
                                                 :else (recur (z/right l))))
                                new-form-str (when new-top (z/string new-top))]
                            (assoc base
                                   :new-content    new-source
                                   :old-form-str   old-form-str
                                   :new-form-str   (or new-form-str old-form-str)
                                   :old-sub-str    old-sub-str
                                   :new-sub-str    new-sub-str
                                   :replaced-lines [start-line end-line]))
                          (let [[soff send]  (raw-span source sub-loc)
                                [toff tend]  (raw-span source top-loc)
                                raw-sub      (raw-body-text new-body view-body (z/node new-zloc))
                                old-form-str (subs raw toff tend)
                                end-line     (+ start-line
                                                (dec (count (str/split old-form-str #"\n" -1))))]
                            (assoc base
                                   :new-content    (str (subs raw 0 soff) raw-sub (subs raw send))
                                   :old-form-str   old-form-str
                                   :new-form-str   (str (subs raw toff soff) raw-sub (subs raw send tend))
                                   :old-sub-str    (subs raw soff send)
                                   :new-sub-str    raw-sub
                                   :replaced-lines [start-line end-line])))))))) 
              (catch Exception e
                (log/error "splice-sexp-at failed:" (ex-message e))
                {:error (str "Splice-sexp failed: " (ex-message e))})))))
    {:error (str "Cannot read source" (when (:file params) (str ": " (:file params))))}))

;; =============================================================================
;; insert-form
;; =============================================================================

(defn- locate-anchor
  "The top-level form `anchor-name` names, or {:error str :reason kw}. Pure.

   The lookup runs in `view`, the reader's view of `raw` (for a dialect file,
   the normalised source; otherwise `raw` itself), because a dialect file's
   raw text is not readable Clojure. The anchor's line numbers are then applied
   to the RAW lines, which is only sound when the view keeps every line break
   where the raw source has it; a view that moved one is refused."
  [raw view anchor-name]
  (let [line-breaks (fn [s] (count (filter #{\newline} s)))]
    (if (not= (line-breaks raw) (line-breaks view))
      {:error  (str "Dialect normaliser moved line breaks; refusing to insert"
                    " relative to '" anchor-name "' at shifted lines")
       :reason :dialect-not-line-preserving}
      (let [anchor (parse/extract-form-by-name view anchor-name)]
        (if (or (nil? anchor) (:error anchor))
          {:error  (str "Anchor form '" anchor-name "' not found"
                        (when (:error anchor) (str ": " (:error anchor))))
           :reason :anchor-not-found}
          anchor)))))

(defn insert-form
  "Insert new top-level content into a source file. Pure — returns new
   source string + metadata, does NOT write to disk.

   Input:  {:file str | :source str
            :new-body str            ; content to insert, one OR MANY
                                     ; top-level forms, e.g.
                                     ;   \"(def a 1)\\n(defn bar [x] x)\"
            :after    str|nil        ; name of form to insert after (nil = EOF)
            :before   str|nil}       ; name of form to insert before
   Output: {:new-content  str        ; whole updated file content
            :new-form-str str        ; the inserted content, edge-trimmed
            :insert-line  int        ; 1-based line of the inserted block; for
                                     ; :after and EOF this is the blank
                                     ; separator line preceding the content
            :form-count   int        ; parseable top-level forms inserted
                                     ; (comment-only content is 0)
            :multi-form?  bool}      ; true when form-count > 1
           or {:error str :reason kw?}

   Exactly one of :after or :before may be specified. When neither is
   given, the content is appended at end of file.

   The source's trailing-newline state is preserved: a POSIX-terminated file
   comes back terminated, an unterminated one comes back unterminated.

   All branches share one precondition: the SOURCE must parse end-to-end,
   otherwise {:error .. :reason :unparseable-source} is returned and nothing
   is inserted. For a .cljel :file the check AND the :after/:before anchor
   lookup run against the reader-normalised source; the emitted :new-content
   always derives from the raw source, so elisp tokens are never rewritten on
   disk.

   Comment-only content is legal and inserted verbatim with :form-count 0."
  [{:keys [file after before new-body] :as params}]
  (cond
    (str/blank? new-body)
    {:error "insert-form requires :new-body"}

    (and after before)
    {:error "Specify :after or :before, not both"}

    :else
    (or (unbalanced-body-error (dialect/normalize file new-body))
        (if-let [source (nav/read-source params)]
          (try
            (let [check-src (dialect/normalize file source)]
              (if-not (parses-whole? check-src)
                {:error  (str "Source does not parse; refusing to insert"
                              (when file (str ": " file)))
                 :reason :unparseable-source}
                (let [form-count  (->> (rparser/parse-string-all (dialect/normalize file new-body))
                                       :children
                                       (filter non-trivia-node?)
                                       count)
                      body-trim   (-> new-body
                                      (str/replace #"\A[\r\n]+" "")
                                      (str/replace #"[\r\n]+\z" ""))
                      base        {:new-form-str body-trim
                                   :form-count   form-count
                                   :multi-form?  (> form-count 1)}
                      anchor-name (or after before)
                      anchor      (when anchor-name
                                    (locate-anchor source check-src anchor-name))]
                  (cond
                ;; Anchor requested but not locatable
                    (:error anchor)
                    anchor

                ;; Insert after anchor
                    after
                    (let [end-line   (:end-line anchor)
                          lines      (str/split source #"\n" -1)
                          before-vec (subvec (vec lines) 0 end-line)
                          after-vec  (subvec (vec lines) end-line)
                          new-lines  (into (vec before-vec)
                                           (into ["" body-trim] after-vec))]
                      (assoc base
                             :new-content (str/join "\n" new-lines)
                             :insert-line (inc end-line)))

                ;; Insert before anchor
                    before
                    (let [start-line (:start-line anchor)
                          lines      (str/split source #"\n" -1)
                          before-vec (subvec (vec lines) 0 (dec start-line))
                          after-vec  (subvec (vec lines) (dec start-line))
                          new-lines  (into (vec before-vec)
                                           (into [body-trim ""] after-vec))]
                      (assoc base
                             :new-content (str/join "\n" new-lines)
                             :insert-line start-line))

                ;; Append at EOF
                    :else
                    (assoc base
                           :new-content (str (str/trimr source) "\n\n" body-trim (when (str/ends-with? source "\n") "\n"))
                           :insert-line (inc (count (str/split-lines source))))))))
            (catch Exception e
              (log/error "insert-form failed:" (ex-message e))
              {:error (str "Insert failed: " (ex-message e))}))
          {:error (str "Cannot read source" (when file (str ": " file)))}))))

;; =============================================================================
;; delete-form
;; =============================================================================

(defn delete-form
  "Remove a named top-level form from a source file. Pure — returns new
   source string + deleted form metadata, does NOT write to disk.

   Input:  {:file str | :source str
            :name str                ; name of the top-level form to delete
            :target-line int?}       ; optional — delete the top-level form
                                     ; whose span covers this line instead of
                                     ; the first same-named one (duplicate
                                     ; disambiguation, symmetric to write-form
                                     ; inline-patch)
   Output: {:new-content    str     ; whole updated file content
            :deleted-source str     ; exact source text of the deleted form
            :deleted-lines  [s e]   ; 1-based line range removed
            :type           kw      ; form type (:defn, :def, etc.)
            :name           str}    ; form name (echoes input)
           or {:error str :reason kw}

   Idempotency: deleting a non-existent form returns
   {:error ... :reason :form-not-found} — never throws. Safe to call
   repeatedly; callers pattern-match on :reason for programmatic flow.

   Whitespace: rewrite-clj's z/remove strips one adjacent newline token,
   so the file never grows double-blank-line gaps after deletion. The
   deleted form's original text is returned verbatim for clipboard /
   move-forms scenarios.

   DIALECT FILES (hive-shape.nav.dialect, .cljel built in) are located in the
   NORMALISED view and the removal is carried back onto the RAW text by
   dialect/reproject, so the rest of the file keeps its elisp tokens. The span
   z/remove actually takes is DISCOVERED rather than computed, because it
   includes rewrite-clj's adjacent-whitespace policy and not just the form.
   A normaliser that did not preserve length makes the carry-over unsound and
   the delete is refused with :reason :dialect-not-length-preserving."
  [{:keys [file name target-line] :as params}]
  (cond
    (and (str/blank? name) (nil? target-line))
    {:error "delete-form requires :name or :target-line" :reason :missing-name}

    :else
    (if-let [raw (nav/read-source params)]
      (try
        (let [source (dialect/normalize file raw)
              target (if target-line
                       (parse/extract-form-at-line source target-line)
                       (parse/extract-form-by-name source name))]
          (if (or (nil? target) (:error target))
            {:error  (if target-line
                       (str "No top-level form at line " target-line)
                       (str "No form named '" name "' found"))
             :reason :form-not-found
             :name   (or name (:name target))}
            (let [start      (:start-line target)
                  zloc       (z/of-string source {:track-position? true})
                  target-loc (loop [loc zloc]
                               (cond
                                 (nil? loc) nil
                                 (= start (first (z/position loc))) loc
                                 :else (recur (z/right loc))))]
              (if-not target-loc
                {:error  (str "Could not locate top-level form at line " start)
                 :reason :zloc-resolution-failed
                 :name   (:name target)}
                (let [new-view (z/root-string (z/remove target-loc))
                      base     {:deleted-lines [(:start-line target) (:end-line target)]
                                :type          (:type target)
                                :name          (:name target)}]
                  (if (identical? raw source)
                    (assoc base
                           :new-content    new-view
                           :deleted-source (:form-str target))
                    (if-let [content (dialect/reproject raw source new-view)]
                      (let [off (dialect/offset-of source
                                                   (first (z/position target-loc))
                                                   (second (z/position target-loc)))
                            len (count (z/string target-loc))]
                        (assoc base
                               :new-content    content
                               :deleted-source (subs raw off (+ off len))))
                      {:error  (str "Dialect normaliser for " file
                                    " did not preserve length; refusing to delete"
                                    " at shifted offsets")
                       :reason :dialect-not-length-preserving
                       :name   (:name target)})))))))
        (catch Exception e
          (log/error "delete-form failed:" (ex-message e))
          {:error  (str "Delete failed: " (ex-message e))
           :reason :exception}))
      {:error  (str "Cannot read source" (when file (str ": " file)))
       :reason :source-unreadable})))

(malli.core/=> non-trivia-node? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> trailing-comment-node? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] [:or :boolean :nil]])

(malli.core/=> insert-form
               [:=> [:cat edit-schema/InsertParams] edit-schema/InsertResult])

(malli.core/=> delete-form
               [:=> [:cat edit-schema/DeleteParams] edit-schema/DeleteResult])

(malli.core/=> splice-form-at
               [:=> [:cat edit-schema/SpliceFormParams] edit-schema/SpliceFormResult])

(malli.core/=> splice-sexp-at
               [:=> [:cat edit-schema/SpliceSexpParams] edit-schema/SpliceSexpResult])
