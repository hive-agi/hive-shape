(ns hive-shape.fs.port-contract-test
  "The law suite every IFilesystem adapter must pass, via hive-schemas.port.

   `hive-shape.fs.port` is the seam the whole on-disk edit path funnels through,
   and `edit.guard` takes its two filesystem functions from it. Until now the
   only thing holding an adapter to the protocol's docstrings was the docstrings.

   The suite is run against TWO independent adapters over the SAME paths and the
   SAME spec: the shipped `JvmFilesystem` on a temp directory, and an in-memory
   map. Two adapters is the point. One would only prove the spec matches that
   one implementation; two proves the spec is about the PORT, and that a
   substituted adapter is interchangeable with the real one, which is exactly
   what `*fs*` promises callers.

   Preconditions are declared rather than worked around: `-read` is specified
   only on paths that exist, because the protocol says it throws otherwise, as
   slurp does. `:pre` is where that belongs, not a try/catch in the adapter."
  (:require
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is testing]]
   [hive-schemas.port :refer [deftest-port-contract]]
   [hive-shape.fs.port :as port :refer [-read -write! -exists?]]))

;; ---------------------------------------------------------------------------
;; One sandbox, shared by both adapters so the spec can be shared too
;; ---------------------------------------------------------------------------

(def ^:private sandbox
  (doto (io/file (System/getProperty "java.io.tmpdir")
                 (str "shape-port-contract-" (System/currentTimeMillis)))
    (.mkdirs)
    (.deleteOnExit)))

(defn- p [n] (.getAbsolutePath (io/file sandbox n)))

(def ^:private present-a (p "a.clj"))
(def ^:private present-b (p "b.clj"))
(def ^:private absent    (p "absent.clj"))

(def ^:private seed-content
  {present-a "(ns a)\n(def x 1)\n"
   present-b "(ns b)\n(def y 2)\n"})

;; ---------------------------------------------------------------------------
;; Adapter 2: the same port over a map
;; ---------------------------------------------------------------------------

(defrecord MemoryFilesystem [state]
  port/IFilesystem
  (-read [_ path]
    (if-let [c (get @state path)]
      c
      (throw (ex-info "no such file" {:path path}))))
  (-write! [_ path content] (swap! state assoc path content) nil)
  (-exists? [_ path] (contains? @state path)))

(defn- fresh-jvm-adapter []
  (doseq [[path content] seed-content] (spit path content))
  (io/delete-file absent true)
  (io/delete-file (p "brand-new.clj") true)
  (port/->JvmFilesystem))

(defn- fresh-memory-adapter []
  (->MemoryFilesystem (atom seed-content)))

;; ---------------------------------------------------------------------------
;; The spec, shared by both adapters
;; ---------------------------------------------------------------------------

(def ^:private PresentPath
  "Only paths that exist. `-read` is undefined elsewhere by contract."
  [:string {:gen/elements [present-a present-b]}])

(def ^:private AnyPath
  "Existing and absent alike, which `-write!` and `-exists?` both admit."
  [:string {:gen/elements [present-a present-b absent]}])

(def ^:private Content
  [:string {:gen/elements ["(ns c)\n" "" "(def z 3)\n(def w 4)\n"]}])

;; What an IFilesystem adapter must do, independent of where the bytes live.
;; The three method specs are shared; only the literal `{:port/methods ...}`
;; shell is repeated, because `deftest-port-contract` reads the method SYMBOLS
;; off the form while macroexpanding and emits nothing at all for a spec passed
;; by var. It fails loud when that happens rather than passing vacuously, which
;; is how this was caught.
(def ^:private read-spec    {:in [:cat PresentPath] :out :string})
(def ^:private write-spec   {:in [:cat AnyPath Content] :out :nil})
(def ^:private exists-spec  {:in [:cat AnyPath] :out :boolean})

(deftest-port-contract jvm-filesystem
  {:port/methods {-read read-spec -write! write-spec -exists? exists-spec}}
  (fresh-jvm-adapter))

(deftest-port-contract memory-filesystem
  {:port/methods {-read read-spec -write! write-spec -exists? exists-spec}}
  (fresh-memory-adapter))

;; ---------------------------------------------------------------------------
;; The relations the generated suite cannot state, because they span two calls
;; ---------------------------------------------------------------------------

(defn- round-trips?
  "Writing then reading returns what was written, for any adapter."
  [fs]
  (let [content "(ns round)\n(def t 1)\n"]
    (-write! fs absent content)
    (= content (-read fs absent))))

(defn- write-makes-it-exist?
  [fs]
  (and (not (-exists? fs (p "brand-new.clj")))
       (do (-write! fs (p "brand-new.clj") "(ns n)\n")
           (-exists? fs (p "brand-new.clj")))))

(deftest every-adapter-round-trips
  (testing "read-after-write returns the written bytes, which is the one law
            that makes the port substitutable at all"
    (doseq [[label fs] {:jvm (fresh-jvm-adapter) :memory (fresh-memory-adapter)}]
      (is (round-trips? fs) (str label " lost content across write then read")))))

(deftest every-adapter-creates-on-write
  (doseq [[label fs] {:jvm (fresh-jvm-adapter) :memory (fresh-memory-adapter)}]
    (is (write-makes-it-exist? fs)
        (str label " did not report a written path as existing"))))

(deftest read-of-an-absent-path-throws-on-every-adapter
  (testing "the precondition the spec declares with :pre is real, not an
            accident of the JVM adapter"
    (doseq [[label fs] {:jvm (fresh-jvm-adapter) :memory (fresh-memory-adapter)}]
      (io/delete-file absent true)
      (when (= :memory label)
        (swap! (:state fs) dissoc absent))
      (is (thrown? Exception (-read fs absent))
          (str label " returned rather than threw for an absent path")))))

(deftest the-facade-resolves-through-the-dynamic-var-at-call-time
  (testing "Capture-by-Var: rebinding *fs* must reach a caller that was
            compiled long before the binding existed"
    (let [mem (fresh-memory-adapter)]
      (binding [port/*fs* mem]
        (port/write-file! absent "(ns via-facade)\n")
        (is (= "(ns via-facade)\n" (port/read-file absent)))
        (is (port/exists? absent)))
      (testing "and the binding does not leak out of its scope"
        (io/delete-file absent true)
        (is (false? (port/exists? absent)))))))
