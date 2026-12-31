(ns hive-shape.emit.generate-portability-test
  "`hive-shape.emit.generate` must keep running off the JVM.

   It is the seam that composes the two portable kernels, and it is the reason
   those kernels are exempt from the contract-coverage gate one level up: a
   malli contract here would drag a JVM-only dependency into the portable
   stack. That exemption was justified by a comment, and a comment does not
   fail when someone adds a `:require`.

   This does. Measured before writing it: `malli.core` cannot be located by
   cljw's require resolver, and emit.generate loads and runs there today. So
   the exemption is not hypothetical, and the day it stops being true this arm
   goes red rather than the portability quietly going away.

   Skips when no cljw binary resolves, like every other native arm; set
   HIVE_REQUIRE_NATIVE_ARMS=1 to turn that skip into a failure."
  (:require
   [clojure.test :refer [deftest testing is]]
   [hive-shape.emit.generate :as generate]
   [hive-shape.kernel.runtime-arm :as arm]))

(def ^:private terminator "GENERATE-PORTABILITY-DONE")

(def ^:private corpus
  "Terms exercising both stages: a term the algebra rewrites, and one it leaves
   alone so the renderer is the only thing acting."
  '[(def x 1)
    (defn f [a b] (+ a b))
    (ns acme.core (:require [clojure.string :as str]))])

(defn- jvm-replay
  "The reference text, produced in-process."
  []
  (str (generate/generate-forms {} corpus) "\n" terminator "\n"))

(deftest jvm-arm-is-complete
  (is (.contains ^String (jvm-replay) terminator)))

(deftest ^:integration cljw-arm-agrees
  (testing "generate composes the kernels identically on cljw, which is only
            possible while this namespace stays free of JVM-only deps"
    (let [entry (doto (java.io.File/createTempFile "generate-portability" ".cljc")
                  (.deleteOnExit))]
      (spit entry
            (str "(require '[hive-shape.emit.generate :as generate])\n"
                 "(println (generate/generate-forms {} '" (pr-str corpus) "))\n"
                 "(println \"" terminator "\")\n"))
      (arm/check-arm :cljw "HIVE_CLJW_BIN"
                     ["-cp" "src" (.getAbsolutePath entry)]
                     (jvm-replay) terminator))))
