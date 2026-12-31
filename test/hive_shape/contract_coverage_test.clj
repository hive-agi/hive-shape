(ns hive-shape.contract-coverage-test
  "Every function in src carries an m/=> contract or a REASONED exemption.

   A ratchet, not a report. hive-shape was at 0.708 when this was first
   measured, and the gap was invisible because nothing measured it: a namespace
   could be written with no contracts at all and no test would notice.

   The nineteen exemptions are not a backlog. They are the functions that
   CANNOT carry a malli contract without breaking something real, and each says
   which thing. hive-schemas fails an exemption with no reason, and one that
   has gone STALE (absent from the universe, or since contracted), so this list
   cannot rot into a list of excuses.

   It also fails on a source it could not READ. An unreadable file contributes
   nothing to the universe, so its functions count neither as covered nor as
   missing and the ratio is measured against a quietly smaller denominator.
   That happened here: hive-schemas 0.1.28 and earlier could not read
   src/hive_shape/validate.clj,
   because `::r/error` is an alias-qualified auto-resolved keyword and the
   scanner read with no `*ns*` binding; the file dropped out silently and both
   0.708 and 0.940 were computed without it. Fixed in hive-schemas 0.1.29,
   which this pins."
  (:require
   [clojure.test]
   [hive-schemas.coverage :refer [deftest-contract-coverage]]))

(def ^:private kernel-reason
  "The kernel's portability contract forbids :require of any kind, which is
   what lets it run on ClojureWasm and clojurust as well as the JVM. Adding
   malli.core would end that, and running off the JVM is the kernel's whole
   reason to exist. Its laws are enforced instead by the cross-runtime replay
   gates, which are stronger than a contract: every runtime must reproduce the
   JVM's output byte for byte.")

(def ^:private generate-reason
  "Sits directly over the two portable kernels and composes them; it is a seam,
   not a layer. Measured, not assumed: `malli.core` cannot be located by cljw's
   require resolver, and emit.generate loads and runs there today. Requiring it
   would put a JVM-only dependency in the composition seam of the portable
   stack, and emit.generate-portability-test is the arm that would go red.")

(def ^:private log-reason
  "The logging seam exists to cost nothing to load. hive-shape.log declares NO
   :require at all, which is what lets `hive-shape.edit` report a swallowed
   exception without dragging a logging library, and previously timbre, onto
   every consumer's load path: measured 2029 ms and 16 namespaces. Contracting
   these would mean requiring malli here, which is 2.4 s of the very cost the
   namespace was written to remove. The functions take `& args` and return nil;
   there is no shape left for a contract to constrain.")

(deftest-contract-coverage every-function-is-contracted-or-exempt
  {:paths  ["src"]
   :exempt {'hive-shape.kernel.balance/scan-balance   kernel-reason
            'hive-shape.kernel.emit/auto-kw           kernel-reason
            'hive-shape.kernel.emit/inline            kernel-reason
            'hive-shape.kernel.emit/layout-for        kernel-reason
            'hive-shape.kernel.emit/raw               kernel-reason
            'hive-shape.kernel.emit/render-form       kernel-reason
            'hive-shape.kernel.emit/render-forms      kernel-reason
            'hive-shape.kernel.emit/set-order         kernel-reason
            'hive-shape.kernel.expand/compose         kernel-reason
            'hive-shape.kernel.expand/expand          kernel-reason
            'hive-shape.kernel.expand/expand-1        kernel-reason
            'hive-shape.kernel.expand/expand-all      kernel-reason
            'hive-shape.kernel.expand/expander        kernel-reason
            'hive-shape.kernel.expand/expands?        kernel-reason
            'hive-shape.kernel.expand/expansion       kernel-reason
            'hive-shape.kernel.expand/heads           kernel-reason
            'hive-shape.emit.generate/explain         generate-reason
            'hive-shape.emit.generate/generate        generate-reason
            'hive-shape.emit.generate/generate-forms  generate-reason
            'hive-shape.log/default-sink              log-reason
            'hive-shape.log/set-sink!                 log-reason
            'hive-shape.log/reset-sink!               log-reason
            'hive-shape.log/warn                      log-reason
            'hive-shape.log/error                     log-reason}})
