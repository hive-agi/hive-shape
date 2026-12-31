;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.nav.dialect-test
  "Reader-normalisation is an OPEN set resolved at call time.

   The built-in .cljel behaviour is a REGRESSION surface here: every read path
   that used to ask `cljel-path?` directly now goes through the registry, so
   these tests are what catch a dialect silently ceasing to apply. Silently is
   the operative word — a read path with no normaliser does not throw, it
   reports an empty outline, an empty search and a missing ns declaration."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.string :as str]
            [hive-shape.nav.dialect :as dialect]
            [hive-shape.nav.cljel :as cljel]
            [hive-shape.nav :as nav]
            [hive-shape.nav.match :as match]
            [hive-shape.edit :as edit]))

(defn- restoring-registry [f]
  (let [before (dialect/registrations)]
    (try
      (f)
      (finally
        (doseq [[scope entries] (dialect/registrations)
                [ext _]         entries]
          (when-not (get-in before [scope ext])
            (dialect/unregister! ext scope)))))))

(use-fixtures :each restoring-registry)

(defn- temp-file [ext content]
  (let [f (doto (java.io.File/createTempFile "dialect-" (str "." ext)) .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

;; ---------------------------------------------------------------------------
;; Extension parsing
;; ---------------------------------------------------------------------------

(deftest extension-reads-only-the-basename
  (is (= "cljel" (dialect/extension "/a/b/c.cljel")))
  (is (= "clj"   (dialect/extension "foo.clj")))
  (testing "a dot in a PARENT directory is not an extension"
    (is (nil? (dialect/extension "/home/x.y/Makefile"))))
  (testing "a leading-dot file has no extension"
    (is (nil? (dialect/extension ".bashrc")))
    (is (nil? (dialect/extension "/etc/.bashrc"))))
  (testing "degenerate inputs are nil, not a throw"
    (is (nil? (dialect/extension nil)))
    (is (nil? (dialect/extension "noext")))
    (is (nil? (dialect/extension "trailing."))))
  (testing "matching is case-sensitive, as cljel-path? was"
    (is (= "CLJEL" (dialect/extension "x.CLJEL")))
    (is (nil? (dialect/normalizer-for "x.CLJEL"))
        "an upper-case extension must NOT pick up the cljel dialect")))

;; ---------------------------------------------------------------------------
;; The built-in, and that it still reaches the three call sites
;; ---------------------------------------------------------------------------

(def ^:private elisp "(defun f (n) (1+ n))\n")

(deftest the-builtin-cljel-dialect-is-resolved-through-the-registry
  (is (= cljel/normalize-source (dialect/normalizer-for "x.cljel")))
  (is (= (cljel/normalize-source elisp) (dialect/normalize "x.cljel" elisp)))
  (testing "and agrees with the predicate it replaced"
    (doseq [p ["a.cljel" "/x/y.cljel" "a.clj" "noext" nil]]
      (is (= (boolean (cljel/cljel-path? p))
             (boolean (dialect/normalizer-for p)))
          (str "disagreement on " (pr-str p))))))

(deftest normalize-is-identity-for-an-unregistered-extension
  (is (= elisp (dialect/normalize "x.clj" elisp)))
  (is (= elisp (dialect/normalize nil elisp)))
  (is (= elisp (dialect/normalize "noext" elisp))))

(deftest every-read-path-normalises-a-cljel-file
  (let [f (temp-file "cljel" elisp)]
    (testing "nav/outline reads it as Clojure over the normalised source"
      (let [{:keys [forms error]} (nav/outline {:file f})]
        (is (nil? error))
        (is (some #(= "f" (:name %)) forms))))
    (testing "and hands back each node's RAW :body-str, not the reader's view"
      (let [body (:body-str (first (:forms (nav/outline {:file f}))))]
        (is (str/includes? body "1+"))
        (is (not (str/includes? body "+1")))))
    (testing "nav.match/extract-form returns the RAW span, not the reader's view"
      (let [r (match/extract-form {:file f :name "f"})]
        (is (nil? (:error r)))
        (is (str/includes? (:form-str r) "1+"))
        (is (not (str/includes? (:form-str r) "+1")))
        (is (nil? (:normalised? r))
            "length was preserved, so the raw span was recoverable")))
    (testing "nav.match/search-forms finds the form and reports it raw"
      (let [hits (match/search-forms {:file f :pred-map {:name-pattern "^f$"}})]
        (is (= 1 (count hits)))
        (is (str/includes? (:body-str (first hits)) "1+"))
        (is (not (str/includes? (:body-str (first hits)) "+1")))))
    (testing "nav.match/complexity sees the form"
      (is (= ["f"] (mapv :name (:forms (match/complexity {:file f}))))))
    (testing "edit/insert-form accepts it rather than refusing as unparseable"
      (let [r (edit/insert-form {:file f :new-body "(defn g [n] n)"})]
        (is (nil? (:error r)))
        (is (str/includes? (:new-content r) "1+")
            "elisp tokens are never rewritten on disk")))))

(deftest insert-form-resolves-its-anchor-inside-a-cljel-file
  ;; The raw elisp text is not readable Clojure, so an anchor looked up in it
  ;; is never found; the lookup belongs in the normalised view, as the parse
  ;; check already is, while the splice still lands in the RAW lines.
  (let [f (temp-file "cljel" (str elisp "\n(defun h (n) (1- n))\n"))
        at (fn [content s] (str/index-of content s))]
    (testing ":after lands between the anchor and the next form"
      (let [{:keys [error new-content] :as r}
            (edit/insert-form {:file f :after "f" :new-body "(defn g [n] n)"})]
        (is (nil? error) (pr-str r))
        (is (< (at new-content "(1+ n)") (at new-content "(defn g") (at new-content "(defun h")))
        (is (str/includes? new-content "(1- n)"))
        (is (not (str/includes? new-content "+1"))
            "the reader's view never reaches the emitted content")))
    (testing ":before lands ahead of the anchor"
      (let [{:keys [error new-content] :as r}
            (edit/insert-form {:file f :before "h" :new-body "(defn g [n] n)"})]
        (is (nil? error) (pr-str r))
        (is (< (at new-content "(1+ n)") (at new-content "(defn g") (at new-content "(defun h")))))
    (testing "an anchor that is not there is still refused by name"
      (is (= :anchor-not-found
             (:reason (edit/insert-form {:file f :after "nope" :new-body "(defn g [n] n)"})))))))

(deftest insert-form-refuses-a-dialect-that-moves-line-breaks
  ;; Anchor lines are read off the normalised view and applied to the raw
  ;; lines; a normaliser that joins lines would splice at the wrong place.
  (let [f (temp-file "toy" "(def x 1)\n(def y 2)\n")]
    (dialect/register! "toy" (fn [src] (str/replace src "\n" " ")))
    (is (= :dialect-not-line-preserving
           (:reason (edit/insert-form {:file f :after "x" :new-body "(def z 3)"}))))))

(deftest a-dialect-token-only-in-the-body-is-written-raw
  ;; The fast path emits the parsed tree, which holds the READER view. It was
  ;; gated on the file alone: a .cljel file with no dialect token normalises to
  ;; itself, so a body carrying `1+` took that path and `(+1 attempt)` landed on
  ;; disk. Every write path must look at the body too.
  (let [plain "(ns plain)\n\n(defn a [x]\n  (message \"%s\" x))\n\n(defn b [] 2)\n"
        f     (temp-file "cljel" plain)
        body  "(defn a [x]\n  (c 0 x))\n\n(defn- c [attempt x]\n  (lambda () (c (1+ attempt) x)))"]
    (testing "splice-form-at, multi-form body, second form carries the token"
      (let [{:keys [error new-content] :as r}
            (edit/splice-form-at {:file f :line 3 :new-body body})]
        (is (nil? error) (pr-str r))
        (is (str/includes? new-content "(c (1+ attempt) x)"))
        (is (not (str/includes? new-content "+1")))
        (is (str/includes? new-content "(defn b [] 2)"))))
    (testing "splice-sexp-at, inner patch carries the token"
      (let [{:keys [error new-content new-sub-str] :as r}
            (edit/splice-sexp-at {:file f :target-line 4 :target-col 3
                                  :new-body "(message \"%s\" (1+ x))"})]
        (is (nil? error) (pr-str r))
        (is (= "(message \"%s\" (1+ x))" new-sub-str))
        (is (not (str/includes? new-content "+1")))))
    (testing "insert-form counts the body's forms in the view, writes it raw"
      (let [{:keys [error new-content form-count] :as r}
            (edit/insert-form {:file f :after "a" :new-body "(defn d [n]\n  (1+ n))"})]
        (is (nil? error) (pr-str r))
        (is (= 1 form-count))
        (is (str/includes? new-content "(1+ n)"))
        (is (not (str/includes? new-content "+1")))))
    (testing "a plain .clj file still takes the tree path unchanged"
      (let [g (temp-file "clj" "(ns p)\n\n(defn a [x] x)\n")
            {:keys [error new-content]}
            (edit/splice-form-at {:file g :line 3 :new-body "(defn a [x] (inc x))"})]
        (is (nil? error))
        (is (= "(ns p)\n\n(defn a [x] (inc x))\n" new-content))))))

(deftest a-read-path-that-cannot-parse-a-dialect-file-reports-EMPTY-not-an-error
  ;; The regression these three guard is not a crash. Without the normaliser
  ;; the reader fails on the whole file and each of these returns a perfectly
  ;; plausible "nothing here", which no caller can distinguish from the truth.
  (let [f (temp-file "cljel" (str "(ns my.el)\n\n" elisp))]
    (testing "ns-declaration finds the ns that is really there"
      (is (= "my.el" (:ns-name (nav/ns-declaration {:file f})))))
    (testing "search-forms finds the form that is really there"
      (is (seq (match/search-forms {:file f :pred-map {:name-pattern "^f$"}}))))
    (testing "complexity counts it"
      (is (pos? (count (:forms (match/complexity {:file f}))))))
    (testing "and an extension with NO dialect still reports empty, as it must"
      (let [g (temp-file "toy" elisp)]
        (is (= [] (match/search-forms {:file g :pred-map {:name-pattern "^f$"}})))
        (is (= [] (:forms (match/complexity {:file g}))))))))

;; ---------------------------------------------------------------------------
;; The seam
;; ---------------------------------------------------------------------------

(defn- shout [source] (str/upper-case source))

(deftest a-dialect-registered-after-load-changes-what-outline-does
  (let [f (temp-file "toy" "(def x 1)\n")]
    (testing "unknown extension: source passes through untouched"
      (is (nil? (dialect/normalizer-for f)))
      (is (= "(def x 1)\n" (dialect/normalize f "(def x 1)\n"))))
    (testing "registering reaches nav/outline with no reload"
      (dialect/register! "toy" (fn [src] (str/replace src "def x" "def y")))
      (let [{:keys [forms]} (nav/outline {:file f})]
        (is (some #(= "y" (:name %)) forms)
            "if this fails the dialect table froze at namespace load")))
    (testing "unregistering restores the passthrough"
      (dialect/unregister! "toy")
      (let [{:keys [forms]} (nav/outline {:file f})]
        (is (some #(= "x" (:name %)) forms))))))

(deftest registering-never-mutates-the-builtin-baseline
  (let [snapshot dialect/built-in-dialects]
    (dialect/register! "toy" shout)
    (is (= snapshot dialect/built-in-dialects))
    (is (not (contains? dialect/built-in-dialects "toy")))
    (testing "and a built-in is not removable through unregister!"
      (dialect/unregister! "cljel")
      (is (= cljel/normalize-source (dialect/normalizer-for "x.cljel"))))))

;; ---------------------------------------------------------------------------
;; Scoping and conflict, mirroring effect-vocab
;; ---------------------------------------------------------------------------

(deftest distinct-scopes-never-collide
  (dialect/register! "toy" shout           {:scope :proj/a})
  (dialect/register! "toy" str/lower-case  {:scope :proj/b})
  (is (= shout          (dialect/normalizer-for "x.toy" :proj/a)))
  (is (= str/lower-case (dialect/normalizer-for "x.toy" :proj/b)))
  (is (nil? (dialect/normalizer-for "x.toy")) "neither leaks into ::global")
  (testing "a scope shadows ::global rather than conflicting with it"
    (dialect/register! "toy" str/trim)
    (is (= str/trim (dialect/normalizer-for "x.toy")))
    (is (= shout    (dialect/normalizer-for "x.toy" :proj/a)))))

(deftest same-scope-disagreement-is-refused-unless-replace
  (dialect/register! "toy" shout)
  (testing "idempotence is by FUNCTION IDENTITY"
    (is (= shout (dialect/register! "toy" shout))))
  (testing "a different fn for the same extension is a conflict"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"registration conflict"
                          (dialect/register! "toy" str/trim)))
    (is (= :dialect/conflict
           (try (dialect/register! "toy" str/trim)
                (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))
  (testing "an equivalent but freshly built closure is ALSO a conflict"
    (is (thrown? clojure.lang.ExceptionInfo
                 (dialect/register! "toy" (fn [s] (str/upper-case s)))))
    (is (= shout (dialect/normalizer-for "x.toy"))
        "the incumbent is kept; refusing is the recoverable direction"))
  (testing ":replace? true overrides deliberately"
    (dialect/register! "toy" str/trim {:replace? true})
    (is (= str/trim (dialect/normalizer-for "x.toy")))))

(deftest registration-input-is-validated
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-blank string"
                        (dialect/register! "" shout)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"leading dot"
                        (dialect/register! ".toy" shout))
      "the dot is the caller's most likely mistake, so it is named")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a function"
                        (dialect/register! "toy" "not-a-fn"))))

;; ---------------------------------------------------------------------------
;; The carry-back primitives, on their own
;; ---------------------------------------------------------------------------

(def ^:private raw  "(defn f [] (1+ 1))\n(defn g [] (1- 2))\n")
(def ^:private view (cljel/normalize-source raw))

(deftest denormalise-span-restores-the-raw-slice
  (testing "a span found in the view comes back as the file's own characters"
    (is (= "(defn g [] (1- 2))"
           (:body-str (dialect/denormalise-span
                       {:body-str "(defn g [] (-1 2))" :line 2}
                       raw view :body-str :line)))))
  (testing "the line hint only narrows the search; a wrong one still finds it"
    (is (= "(defn g [] (1- 2))"
           (:body-str (dialect/denormalise-span
                       {:body-str "(defn g [] (-1 2))"}
                       raw view :body-str :line)))))
  (testing "no normalisation means nothing to restore, and the map is identical"
    (let [m {:body-str "(defn f [] (1+ 1))" :line 1}]
      (is (identical? m (dialect/denormalise-span m raw raw :body-str :line)))))
  (testing "an error map is passed through untouched"
    (is (= {:error "x"} (dialect/denormalise-span {:error "x"} raw view :body-str :line))))
  (testing "a length-CHANGING normaliser flags rather than slices"
    (let [grown (str/replace raw "(1+ 1)" "(1+ 1 1)")
          m     (dialect/denormalise-span {:body-str "(defn f [] (1+ 1 1))" :line 1}
                                          raw grown :body-str :line)]
      (is (true? (:normalised? m)))
      (is (= "(defn f [] (1+ 1 1))" (:body-str m))
          "the view's span is kept, because raw has no span to offer")))
  (testing "a span the view does not contain is flagged, never guessed at"
    (is (true? (:normalised? (dialect/denormalise-span
                              {:body-str "(defn nope [])"} raw view :body-str :line))))))

(deftest denormalise-spans-maps-over-a-seq
  (let [ms [{:body-str "(defn f [] (+1 1))" :line 1}
            {:body-str "(defn g [] (-1 2))" :line 2}]]
    (is (= ["(defn f [] (1+ 1))" "(defn g [] (1- 2))"]
           (mapv :body-str (dialect/denormalise-spans ms raw view :body-str :line))))
    (testing "the no-dialect path allocates nothing"
      (is (identical? ms (dialect/denormalise-spans ms raw raw :body-str :line))))))

(deftest reproject-result-carries-one-edit-and-leaves-the-rest-raw
  (let [edited (str/replace view "(+1 1)" "(+1 (+1 1))")
        out    (dialect/reproject-result {:new-content edited} :new-content raw view)]
    (testing "ONLY the changed region comes from the editor's normalised text"
      (is (= "(defn f [] (1+ (+1 1)))\n(defn g [] (1- 2))\n" (:new-content out))
          "the untouched (1+ is the file's; the inserted (+1 1) is the editor's"))
    (testing "and an untouched dialect token elsewhere is still the file's"
      (is (str/includes? (:new-content out) "(1- 2)"))))
  (testing "a no-op result comes back as the raw file, byte for byte"
    (is (= raw (:new-content (dialect/reproject-result {:new-content view}
                                                       :new-content raw view)))))
  (testing "no normalisation means the result is passed straight through"
    (let [r {:new-content "anything"}]
      (is (identical? r (dialect/reproject-result r :new-content raw raw)))))
  (testing "a length-changing normaliser is REFUSED, not written at shifted offsets"
    (let [grown (str raw "(def extra 1)\n")
          out   (dialect/reproject-result {:new-content grown} :new-content raw grown)]
      (is (= :dialect-not-length-preserving (:reason out)))
      (is (nil? (:new-content out))))))
