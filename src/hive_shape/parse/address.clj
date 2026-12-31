(ns hive-shape.parse.address
  "Universal addresses for Clojure CST forms.

   Named syntax carries every compatible semantic Anchor. Every syntax node,
   including unknown macros and anonymous/nested forms, also carries a
   structural path address. Semantic addresses are refactor-stable; structural
   addresses are source-local and fingerprint-guarded."
  (:require [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-dsl.adt :refer [defadt]]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.parse.forms :as forms]
            [hive-shape.parse.tokens :as tokens]
            [hive-shape.parse.zip :as pzip]
            [hive-shape.edit.raw-splice :as raw-splice]
            [malli.core]
            [hive-shape.schema.parse-address :as address-schema]
            [hive-shape.parse.kind :as kind]))

(defadt FormKind
  "Closed syntax-family vocabulary; semantic :type remains open."
  [:form-kind/declaration {:type keyword?}]
  [:form-kind/member      {:type keyword?}]
  [:form-kind/custom      {:type keyword? :head any?}]
  [:form-kind/invocation  {:head any?}]
  [:form-kind/collection  {:tag keyword?}]
  [:form-kind/reader      {:tag keyword?}]
  [:form-kind/comment     {}]
  [:form-kind/literal     {:tag keyword?}]
  [:form-kind/invalid     {:reason keyword?}])

(defrecord SyntaxAddress
  [source-id path line col end-line end-col tag fingerprint])

(defrecord FormAddress
  [anchors syntax])

(defrecord AddressedForm
  [address kind body-str])

(defn syntax-address?
  [x]
  (instance? SyntaxAddress x))

(defn form-address?
  [x]
  (instance? FormAddress x))

(defn addressed-form?
  [x]
  (instance? AddressedForm x))

(defn- sha256
  [text]
  (let [digest (.digest (java.security.MessageDigest/getInstance "SHA-256")
                        (.getBytes (str text) java.nio.charset.StandardCharsets/UTF_8))]
    (->> digest
         (map #(format "%02x" (bit-and (int %) 0xff)))
         (apply str)
         (take 16)
         (apply str))))

(defn- end-position
  [line col source]
  (let [lines (str/split (str source) #"\n" -1)]
    (if (= 1 (count lines))
      [line (+ col (count (first lines)))]
      [(+ line (dec (count lines)))
       (inc (count (last lines)))])))

(defn- syntax-address
  [source-id path zloc]
  (let [{:keys [line col]} (pzip/zloc->position zloc)
        body (z/string zloc)
        [end-line end-col] (end-position line col body)]
    (->SyntaxAddress source-id
                     (vec path)
                     line
                     col
                     end-line
                     end-col
                     (z/tag zloc)
                     (sha256 body))))

(defn- zloc-children
  [zloc]
  (when-let [child (z/down* zloc)]
    (->> child
         (iterate z/right*)
         (take-while some?)
         (remove #(#{:whitespace :newline :comma} (z/tag %))))))

(defn- walk-zloc
  [zloc path]
  (lazy-seq
   (cons [zloc path]
         (mapcat (fn [[index child]]
                   (walk-zloc child (conj path index)))
                 (map-indexed vector (or (zloc-children zloc) []))))))

(defn- walk-source
  [zloc]
  (let [leftmost (last (take-while some? (iterate z/left* zloc)))]
    (->> leftmost
         (iterate z/right*)
         (take-while some?)
         (remove #(#{:whitespace :newline :comma} (z/tag %)))
         (map-indexed vector)
         (mapcat (fn [[index top-level]]
                   (walk-zloc top-level [index]))))))

(defn- position-index
  [source-str root-zloc]
  (let [outline   (forms/file-outline source-str)
        positions
        (reduce
         (fn [index {:keys [form anchors]}]
           (update index
                   [(:line form) (:col form)]
                   (fnil conj [])
                   {:form form :anchors anchors}))
         {}
         (or (forms/addressable-forms source-str) []))]
    {:namespace (:ns outline)
     :head-resolver (forms/source-head-resolver root-zloc)
     :positions positions}))

(defn- semantic-at
  [{:keys [namespace head-resolver positions]} zloc line col]
  (let [entries        (get positions [line col])
        indexed-form   (some :form entries)
        indexed-anchors (into #{} (mapcat :anchors) entries)
        local-form     (when (= :list (z/tag zloc))
                         (forms/semantic-list-form zloc head-resolver))
        local-anchors  (when (:name local-form)
                         (forms/form-anchors namespace local-form))]
    {:anchors (into indexed-anchors (or local-anchors #{}))
     :form (or indexed-form local-form)}))

(defn- list-head
  [zloc]
  (when (= :list (z/tag zloc))
    (some-> zloc z/down tokens/safe-sexpr)))

(defn- semantic-kind
  [{:keys [type member?]} head]
  (cond
    member?
    (form-kind :form-kind/member {:type type})

    (or (= :ns type)
        (= :in-ns type)
        (tokens/def-forms (symbol (name type))))
    (form-kind :form-kind/declaration {:type type})

    :else
    (form-kind :form-kind/custom {:type type :head head})))

(defmulti syntax-kind
  "Classify one CST node into the closed FormKind family.

   OPEN AT BOTH ENDS. The dispatch value comes from
   `hive-shape.parse.kind/classify`, an ordered rule chain a consumer can
   extend, so adding a syntax family is `kind/register-rule!` plus a
   `defmethod` here, and an edit to neither. It used to be a `cond` written
   into this dispatch fn, which left the multimethod open at the tail and
   closed at the head: you could add a method, but nothing could ever dispatch
   to it."
  (fn [zloc semantic-form]
    (kind/classify {:zloc zloc :semantic-form semantic-form})))


(defmethod syntax-kind :semantic
  [zloc semantic-form]
  (semantic-kind semantic-form (list-head zloc)))

(defmethod syntax-kind :list
  [zloc _]
  (form-kind :form-kind/invocation {:head (list-head zloc)}))

(defmethod syntax-kind :collection
  [zloc _]
  (form-kind :form-kind/collection {:tag (z/tag zloc)}))

(defmethod syntax-kind :reader
  [zloc _]
  (form-kind :form-kind/reader {:tag (z/tag zloc)}))

(defmethod syntax-kind :literal
  [zloc _]
  (form-kind :form-kind/literal {:tag (z/tag zloc)}))

(defn- address-zloc
  [source-id semantic-index [zloc path]]
  (let [syntax (syntax-address source-id path zloc)
        {:keys [anchors form]}
        (semantic-at semantic-index zloc (:line syntax) (:col syntax))]
    (->AddressedForm
     (->FormAddress anchors syntax)
     (syntax-kind zloc form)
     (z/string zloc))))

(defmethod syntax-kind :comment
  [_zloc _semantic-form]
  (form-kind :form-kind/comment {}))

(defn- invalid-source
  [source-id source-str]
  (let [[end-line end-col] (end-position 1 1 source-str)
        syntax (->SyntaxAddress source-id [0] 1 1 end-line end-col
                                :invalid (sha256 source-str))]
    [(->AddressedForm
      (->FormAddress #{} syntax)
      (form-kind :form-kind/invalid {:reason :reader-error})
      source-str)]))

(defn addressable-syntax
  "Enumerate every non-whitespace rewrite-clj syntax node in source order.

   Arity 1 uses a nil source-id. Arity 2 binds an opaque source/file identity.
   Malformed non-blank source degrades to one addressable :invalid source node."
  ([source-str]
   (addressable-syntax nil source-str))
  ([source-id source-str]
   (cond
     (str/blank? (str source-str))
     []

     :else
     (rescue (invalid-source source-id source-str)
       (let [zloc (z/of-string source-str {:track-position? true})
             semantic-index (position-index source-str zloc)]
         (mapv (partial address-zloc source-id semantic-index)
               (walk-source zloc)))))))

(defn structural-id
  "Render a source-local, fingerprint-guarded structural address."
  [syntax]
  (when (syntax-address? syntax)
    (str "@"
         (str/join "." (:path syntax))
         "~"
         (:fingerprint syntax))))

(defn parse-structural-id
  "Parse @0.2.1~fingerprint into a structural selector map."
  [text]
  (when-let [[_ path fingerprint]
             (re-matches #"^@([0-9]+(?:\.[0-9]+)*)(?:~([0-9a-f]+))?$"
                         (str text))]
    {:path (mapv parse-long (str/split path #"\."))
     :fingerprint fingerprint}))

(defn address-strings
  "All user-facing spellings for FormAddress: semantic aliases plus structural."
  [{:keys [anchors syntax]}]
  (into [(structural-id syntax)]
        (->> anchors
             (keep anchor/anchor->string)
             (remove str/blank?)
             distinct
             sort)))

(defn primary-address-string
  "Prefer a qualified semantic Anchor, then any semantic Anchor, then structural."
  [{:keys [anchors syntax]}]
  (or (some (fn [candidate]
              (when (anchor/anchor->qn candidate)
                (anchor/anchor->string candidate)))
            (sort-by anchor/anchor->string anchors))
      (some->> anchors
               (sort-by anchor/anchor->string)
               first
               anchor/anchor->string)
      (structural-id syntax)))

(defn- matches-structural?
  [selector addressed]
  (let [syntax (get-in addressed [:address :syntax])]
    (and (= (:path selector) (:path syntax))
         (or (nil? (:fingerprint selector))
             (= (:fingerprint selector) (:fingerprint syntax))))))

(defn- matches-semantic?
  [requested addressed]
  (contains? (get-in addressed [:address :anchors]) requested))

(defn resolve-address
  "Resolve FormAddress, SyntaxAddress, Anchor, or address string in source.

   Structural strings use @path~fingerprint. Semantic strings retain existing
   Anchor/qn/qn::dispatch compatibility."
  ([source-str requested]
   (resolve-address nil source-str requested))
  ([source-id source-str requested]
   (let [addressed (addressable-syntax source-id source-str)
         selector (cond
                    (form-address? requested)
                    {:path (get-in requested [:syntax :path])
                     :fingerprint (get-in requested [:syntax :fingerprint])}

                    (syntax-address? requested)
                    {:path (:path requested)
                     :fingerprint (:fingerprint requested)}

                    :else
                    (parse-structural-id requested))]
     (if selector
       (some #(when (matches-structural? selector %) %) addressed)
       (when-let [semantic (anchor/parse-anchor requested)]
         (some #(when (matches-semantic? semantic %) %) addressed))))))

(defn splice-address
  "Replace the syntax selected by an address without touching the filesystem.

   The structural fingerprint is checked by resolve-address before coordinates
   reach raw-splice. Returns raw-splice's result enriched with the resolved
   address, kind, and old body; a stale or unknown address is refused."
  ([source-str requested new-text]
   (splice-address nil source-str requested new-text))
  ([source-id source-str requested new-text]
   (if-let [resolved (resolve-address source-id source-str requested)]
     (let [{:keys [line col end-line end-col]}
           (get-in resolved [:address :syntax])]
       (assoc
        (raw-splice/splice-source
         source-str
         {:line-range {:start {:line line :col col}
                       :end {:line end-line :col end-col}}
          :new-text (str (or new-text ""))})
        :address (:address resolved)
        :kind (:kind resolved)
        :body-str (:body-str resolved)))
     {:error (str "Address not found or fingerprint is stale: " requested)
      :reason :address-not-found
      :requested requested})))

(defn replace-address
  "Pure address-targeted replacement. Alias kept semantic at call sites."
  ([source-str requested new-text]
   (splice-address source-str requested new-text))
  ([source-id source-str requested new-text]
   (splice-address source-id source-str requested new-text)))

(defn delete-address
  "Pure address-targeted deletion."
  ([source-str requested]
   (splice-address source-str requested ""))
  ([source-id source-str requested]
   (splice-address source-id source-str requested "")))

(malli.core/=> addressed-form? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> end-position [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any :any] [:vector :any]])

(malli.core/=> form-address? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> invalid-source [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] [:vector :any]])

(malli.core/=> matches-semantic? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :boolean])

(malli.core/=> matches-structural? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :boolean])

(malli.core/=> parse-structural-id [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] [:or :map :nil]])

(malli.core/=> position-index [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :map])

(malli.core/=> semantic-at [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map :any :any :any] :map])

(malli.core/=> syntax-address? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> addressable-syntax
               [:function
                [:=> [:cat address-schema/SourceText] address-schema/AddressableSyntax]
                [:=> [:cat address-schema/SourceId address-schema/SourceText] address-schema/AddressableSyntax]])

(malli.core/=> resolve-address
               [:function
                [:=> [:cat address-schema/SourceText address-schema/AddressRequest] [:maybe address-schema/AddressedForm]]
                [:=> [:cat address-schema/SourceId address-schema/SourceText address-schema/AddressRequest] [:maybe address-schema/AddressedForm]]])

(malli.core/=> structural-id
               [:=> [:cat address-schema/SyntaxAddressArg] [:maybe :string]])

(malli.core/=> address-strings
               [:=> [:cat address-schema/FormAddressArg] address-schema/AddressStrings])

(malli.core/=> primary-address-string
               [:=> [:cat address-schema/FormAddressArg] [:maybe :string]])

(malli.core/=> splice-address
               [:function
                [:=> [:cat address-schema/SourceText address-schema/AddressRequest [:maybe :string]] address-schema/SpliceResult]
                [:=> [:cat address-schema/SourceId address-schema/SourceText address-schema/AddressRequest [:maybe :string]] address-schema/SpliceResult]])

(malli.core/=> replace-address
               [:function
                [:=> [:cat address-schema/SourceText address-schema/AddressRequest [:maybe :string]] address-schema/SpliceResult]
                [:=> [:cat address-schema/SourceId address-schema/SourceText address-schema/AddressRequest [:maybe :string]] address-schema/SpliceResult]])

(malli.core/=> delete-address
               [:function
                [:=> [:cat address-schema/SourceText address-schema/AddressRequest] address-schema/SpliceResult]
                [:=> [:cat address-schema/SourceId address-schema/SourceText address-schema/AddressRequest] address-schema/SpliceResult]])
