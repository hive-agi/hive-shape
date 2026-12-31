;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.edn
  "EDN source -> addressable node tree + containment + config->code ref
   candidates for carto scan. Pure. rewrite-clj with :track-position?; the walk
   is STRUCTURAL (z/tag / z/string / z/position) and NEVER calls z/sexpr, so
   tagged literals (#inst / #uuid / #app/foo) and namespaced maps never throw.

   Emits the same {:ns :forms :summary} shape as parse.forms/file-outline (via
   `edn-outline`) so the scan worker + collect path index EDN nodes unchanged.
   Design rationale (node model, /-free name encoding, re-parse-in-Phase-3 edge
   threading, :contains vs :depends-on split) lives in hive memory."
  (:require [rewrite-clj.zip :as z]
            [rewrite-clj.node :as n]
            [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [malli.core]))

;; =============================================================================
;; Constants (structural, not config — nav/Phase-1 and scan/Phase-3 must agree
;; on the same bounds; opts override is for TESTS only).
;; =============================================================================

(def ^:const default-max-depth
  "Deepest node-ified key path. A real alias coord chain
   (:aliases>alias>:extra-deps>coord>:mvn~version) is ~5; +1 headroom." 6)
(def ^:const default-max-nodes  "Per-file node cap (wide-map guard)." 500)
(def ^:const default-max-chars  "Skip the tree walk above this src length." 2000000)
(def ^:const path-sep "Key-path segment separator (never '/')." ">")
(def ^:const body-max "Max chars of a value rendered into :body-str." 300)
(def ^:const file-body-max "Max chars of the file node :body-str." 200)

(def ^:private coll-tags "rewrite-clj tags for non-map collections." #{:vector :list :set})
(def ^:private mapish-tags "rewrite-clj tags carto descends into as node spine." #{:map :namespaced-map})

;; =============================================================================
;; Public path helpers
;; =============================================================================

(defn edn-path?
  "True when path ends in .edn. Same-stratum dispatch predicate for nav/outline."
  [path]
  (boolean (and path (str/ends-with? (str path) ".edn"))))

(defn edn-file->ns
  "Path-derived pseudo-namespace for an .edn FILE under PROJECT-DIR: the
   project-relative POSIX path with '/'->'.', RETAINING the '.edn' suffix and
   with NO source-root strip. Bijective on the relative path and can never
   collide with a real code ns (whose dotted form never ends in a .edn segment).

   deps.edn -> \"deps.edn\"; resources/config.edn -> \"resources.config.edn\";
   .hive-project.edn -> \".hive-project.edn\"."
  [file project-dir]
  (let [s   (str file)
        rel (if (and project-dir (str/starts-with? s (str project-dir)))
              (str/replace (subs s (count (str project-dir))) #"^/+" "")
              s)]
    (str/replace rel "/" ".")))

;; =============================================================================
;; Ref-candidate extraction (config -> code)
;; =============================================================================

(def ^:private sym-ref-re
  "A qualified symbol / namespaced-keyword body: <ns>/<name>."
  #"[A-Za-z_$][\w.$*+!?<>=%-]*/[\w.$*+!?<>=%-]+")

(defn- token->ref
  "Return the code-qn a scalar token names, or nil. Lexical (via z/string),
   never sexpr: qualified symbol a.b/c -> \"a.b/c\"; namespaced keyword :a.b/c
   -> \"a.b/c\"; strings / numbers / auto-resolved ::kw / plain names -> nil."
  [s]
  (cond
    (str/blank? s)               nil
    (str/starts-with? s "::")    nil
    (str/starts-with? s ":")     (let [b (subs s 1)] (when (re-matches sym-ref-re b) b))
    (str/starts-with? s "\"")    nil
    (re-matches #"[+-]?\d.*" s)  nil
    (re-matches sym-ref-re s)    s
    :else                        nil))

(defn- ws-node? [nd] (or (n/whitespace? nd) (n/comment? nd)))

(defn- node-refs
  "Distinct code-qn ref candidates in a value NODE subtree. Structural walk:
   :token -> token->ref; :uneval dropped; :reader-macro/:meta skip their leading
   tag/meta child so #app/foo's TAG is never mistaken for a ref; collections
   descend."
  [nd]
  (letfn [(kids [x] (remove ws-node? (n/children x)))
          (walk [x]
            (case (n/tag x)
              :token        (if-let [r (token->ref (n/string x))] [r] [])
              :uneval       []
              :reader-macro (mapcat walk (rest (kids x)))
              :meta         (mapcat walk (rest (kids x)))
              (if (n/inner? x) (mapcat walk (kids x)) [])))]
    (vec (distinct (walk nd)))))

;; =============================================================================
;; Structural map walk
;; =============================================================================

(defn- encode-seg
  "Render a key zloc into a path-safe segment: '/'->'~', whitespace->'_',
   '^'->'_', quotes stripped, and the path separator ('>') ->'_' so a key that
   literally contains '>' can never collide with a real path boundary. For a
   bare keyword inside a namespaced map #:pfx{...}, re-qualifies to :pfx/<name>
   first. Lexical (z/string), never sexpr."
  [keyloc prefix]
  (let [s0 (z/string keyloc)
        s  (if (and prefix (str/starts-with? s0 ":") (not (str/includes? s0 "/")))
             (str ":" prefix "/" (subs s0 1))
             s0)]
    (-> s
        (str/replace "/" "~")
        (str/replace #"\s+" "_")
        (str/replace "^" "_")
        (str/replace "\"" "")
        (str/replace path-sep "_"))))

(defn- qualified-symbol-key?
  "True when the key zloc is a qualified symbol (a deps coordinate like
   org.clojure/clojure), not a keyword or string."
  [keyloc]
  (and (= :token (z/tag keyloc))
       (let [s (z/string keyloc)]
         (and (not (str/starts-with? s ":"))
              (not (str/starts-with? s "\""))
              (str/includes? s "/")))))

(defn- real-zlocs
  "Flat vec of a map's non-:uneval child zlocs (whitespace auto-skipped by
   z/right); drops #_ / #_#_ discards before k/v pairing."
  [maploc]
  (loop [loc (z/down maploc) acc []]
    (if (nil? loc)
      acc
      (recur (z/right loc)
             (if (= :uneval (z/tag loc)) acc (conj acc loc))))))

(defn- map-parts
  "Return {:prefix qualifier-or-nil :entries ([keyloc valloc] ...)} for a map or
   namespaced-map zloc. #:pfx{...} yields :prefix \"pfx\" + the inner map's pairs."
  [maploc]
  (case (z/tag maploc)
    :map            {:prefix nil :entries (partition 2 (real-zlocs maploc))}
    :namespaced-map (let [q     (z/down maploc)
                          pfx   (str/replace (z/string q) #"^:" "")
                          inner (z/right q)]
                      {:prefix pfx :entries (partition 2 (real-zlocs inner))})
    {:prefix nil :entries []}))

;; =============================================================================
;; Core: parse-edn-tree
;; =============================================================================

(defn parse-edn-tree
  "Pure EDN -> {:nodes [node-map] :containment [[parent child]] :refs [[owner target-qn]]}.

   One ':edn-file' node always; one node per map-spine key entry down to
   :max-depth, capped at :max-nodes. node-map = {:name :type :line :col :private?
   :docstring :body-str}; :name is '/'-free (see encode-seg); :type is one of
   :edn-file / :edn-coordinate / :edn-map / :edn-vector / :edn-entry. Containment
   = file->topkey + parentkey->childkey. Refs = [[owner-key-name target-qn]] for
   qualifying scalars in non-spine values (incl. deep values at the depth cap).

   opts (TESTS): {:max-depth :max-nodes :max-chars}. Oversize (> :max-chars),
   malformed, or a rewrite-clj parse StackOverflowError all degrade to the lone
   :edn-file node (never throws, never silently loses the file)."
  ([src] (parse-edn-tree src nil))
  ([src {:keys [max-depth max-nodes max-chars]
         :or   {max-depth default-max-depth
                max-nodes default-max-nodes
                max-chars default-max-chars}}]
   (let [safe-src  (if (string? src) src "")
         file-node {:name ":edn-file" :type :edn-file :line 1 :col 1
                    :private? false :docstring nil
                    :body-str (subs safe-src 0 (min file-body-max (count safe-src)))}
         degraded  {:nodes [file-node] :containment [] :refs []}]
     ;; rescue catches Throwable (incl. a deep-collection StackOverflowError from
     ;; z/of-string) -> at least the file node survives; file-node is built
     ;; OUTSIDE the rescue so the fallback can carry it.
     (rescue degraded
       (if (> (count safe-src) max-chars)
         degraded
         (let [st (atom {:nodes [file-node] :containment [] :refs []})
               n-nodes  (fn [] (count (:nodes @st)))
               add-refs (fn [owner rs]
                          (when (seq rs)
                            (swap! st update :refs into (map (fn [r] [owner r]) rs))))]
           (letfn [(node-pass [maploc owner path depth]
                     (let [{:keys [prefix entries]} (map-parts maploc)]
                       (doseq [[keyloc valloc] entries
                               :when (< (n-nodes) max-nodes)]
                         (let [seg   (encode-seg keyloc prefix)
                               kpath (if (str/blank? path) seg (str path path-sep seg))
                               vtag  (z/tag valloc)
                               mapish? (contains? mapish-tags vtag)
                               typ   (cond (qualified-symbol-key? keyloc) :edn-coordinate
                                           mapish?                        :edn-map
                                           (contains? coll-tags vtag)     :edn-vector
                                           :else                          :edn-entry)
                               pos   (z/position keyloc)
                               body  (let [s (z/string valloc)]
                                       (subs s 0 (min body-max (count s))))]
                           (swap! st update :nodes conj
                                  {:name kpath :type typ
                                   :line (first pos) :col (second pos)
                                   :private? false :docstring nil :body-str body})
                           (swap! st update :containment conj [owner kpath])
                           (if (and mapish? (< depth max-depth))
                             (node-pass valloc kpath kpath (inc depth))
                             (add-refs kpath (node-refs (z/node valloc))))))))]
             (loop [root (z/of-string safe-src {:track-position? true})]
               (when root
                 (if (contains? mapish-tags (z/tag root))
                   (node-pass root ":edn-file" "" 0)
                   (add-refs ":edn-file" (node-refs (z/node root))))
                 (recur (z/right root))))
             @st)))))))

(defn locate-key-path
  "Find the map entry addressed by an encoded key path (parse-edn-tree's
   `:name` for the node, '>'-joined encode-seg segments). Walks the SAME
   map spine as parse-edn-tree, so every indexed :edn-* node is locatable.
   Returns {:key-line :key-col :val-line :val-col :key-str :val-str} or nil.
   opts: {:max-depth} (TESTS; must match the indexing walk's bound)."
  ([src kpath] (locate-key-path src kpath nil))
  ([src kpath {:keys [max-depth] :or {max-depth default-max-depth}}]
   (when (and (string? src) (string? kpath) (seq kpath))
     (rescue nil
       (letfn [(find-in [maploc path depth]
                 (let [{:keys [prefix entries]} (map-parts maploc)]
                   (some (fn [[keyloc valloc]]
                           (let [seg    (encode-seg keyloc prefix)
                                 kpath' (if (str/blank? path) seg (str path path-sep seg))]
                             (cond
                               (= kpath kpath')
                               (let [[kl kc] (z/position keyloc)
                                     [vl vc] (z/position valloc)]
                                 {:key-line kl :key-col kc
                                  :val-line vl :val-col vc
                                  :key-str (z/string keyloc)
                                  :val-str (z/string valloc)})

                               (and (str/starts-with? kpath (str kpath' path-sep))
                                    (contains? mapish-tags (z/tag valloc))
                                    (< depth max-depth))
                               (find-in valloc kpath' (inc depth))

                               :else nil)))
                         entries)))]
         (loop [root (z/of-string src {:track-position? true})]
           (when root
             (or (when (contains? mapish-tags (z/tag root))
                   (find-in root "" 0))
                 (recur (z/right root))))))))))

;; =============================================================================
;; Outline (node half) — file-outline shape for the scan worker/collect path
;; =============================================================================

(defn edn-outline
  "EDN source -> {:ns nil :forms [node-map] :summary {...}} — the same TOP-LEVEL
   keys parse.forms/file-outline emits, so the parser-pool worker + scan.collect
   index EDN nodes with no change to the node path. :forms = (:nodes
   (parse-edn-tree ...)).

   The :summary and node CONTENTS differ from the Clojure outline: :summary
   carries :coordinate-count/:map-count in place of the def/defn/protocol/record
   counts, and nodes carry no :end-line, arity or complexity keys."
  ([src] (edn-outline src nil))
  ([src opts]
   (let [{:keys [nodes]} (parse-edn-tree src opts)]
     {:ns    nil
      :forms nodes
      :summary {:total-forms      (count nodes)
                :coordinate-count (count (filter #(= :edn-coordinate (:type %)) nodes))
                :map-count        (count (filter #(= :edn-map (:type %)) nodes))
                :max-nesting      (reduce max 0 (map (fn [nd]
                                                       (count (re-seq (re-pattern path-sep)
                                                                      (:name nd))))
                                                     nodes))
                :loc              (count (str/split-lines src))}})))

(malli.core/=> edn-path? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> qualified-symbol-key? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> ws-node? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

;; Path-derived pseudo-namespace, RETAINING the .edn suffix so an EDN file can
;; never collide with a Clojure namespace of the same path.
(malli.core/=> edn-file->ns [:=> [:cat :any :any] [:maybe :string]])

;; The same TOP-LEVEL keys parse.forms/file-outline emits (:ns :forms :summary),
;; which is what lets the parser-pool worker and scan.collect treat an EDN file
;; and a Clojure file through one code path.
(malli.core/=> edn-outline
               [:function
                [:=> [:cat :any] [:maybe :map]]
                [:=> [:cat :any [:maybe :map]] [:maybe :map]]])

(malli.core/=> locate-key-path
               [:function
                [:=> [:cat :any :any] [:maybe :map]]
                [:=> [:cat :any :any [:maybe :map]] [:maybe :map]]])

;; {:nodes :containment :refs} — pure, and bounded by :max-depth / :max-nodes /
;; :max-chars so a pathological EDN file cannot exhaust the scanner.
(malli.core/=> parse-edn-tree
               [:function
                [:=> [:cat :any] :map]
                [:=> [:cat :any [:maybe :map]] :map]])
