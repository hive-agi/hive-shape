;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.log
  "Where hive-shape's diagnostics go, as a seam rather than a dependency.

   hive-shape reports twelve things, all of them a caught exception on an edit
   or navigation path. Reaching for a logging library to say twelve sentences
   made every consumer of the substrate load one: measured 2029 ms and 16
   namespaces, in a warm JVM, paid by anyone who so much as required
   `hive-shape.edit`.

   So the levels are functions here and the destination is a VAR. A host that
   wants these lines in its own logging installs a sink once; a host that says
   nothing gets them on `*err*`, which is what a library that just swallowed
   an exception owes its caller. hive-shape names no logging library either
   way.

   NO :require, deliberately. A logging seam whose whole purpose is to cost
   nothing to load must not itself pull a dependency in, malli included. That
   is why the two public levels are exempt in
   `hive-shape.contract-coverage-test` rather than contracted.

   Installing timbre, from a host that already has it:

       (require '[taoensso.timbre :as timbre])
       (hive-shape.log/set-sink!
         (fn [level parts] (timbre/log level (clojure.string/join \" \" parts))))

   Silencing it entirely:

       (hive-shape.log/set-sink! (fn [_ _] nil))")

(defn default-sink
  "Write one line to `*err*`, tagged with hive-shape and the level.

   `*err*` and not `*out*` because these are all reports of a swallowed
   exception, and a caller parsing this process's stdout must not find them
   in the middle of its data."
  [level parts]
  (binding [*out* *err*]
    (println (str "[hive-shape/" (name level) "]")
             (clojure.string/join " " (map str parts)))
    (flush)))

(defonce ^{:doc "The installed sink: `(fn [level parts] ...)`, where `level` is
   :warn or :error and `parts` the arguments as given. An atom, so a host may
   install one after hive-shape's namespaces have already loaded, and read
   through the var at CALL time so installing it takes effect immediately."}
  sink
  (atom default-sink))

(defn set-sink!
  "Install `f` as the sink and return it.

   `f` is called as `(f level parts)` and its return value is discarded. A sink
   that throws is not caught here: a logging destination that fails is the
   host's bug, and hiding it would make the next diagnostic disappear too."
  [f]
  (reset! sink f)
  f)

(defn reset-sink!
  "Restore `default-sink`. Returns it."
  []
  (reset! sink default-sink)
  default-sink)

(defn warn
  "Report `args` at :warn through the installed sink. Returns nil."
  [& args]
  (@sink :warn args)
  nil)

(defn error
  "Report `args` at :error through the installed sink. Returns nil."
  [& args]
  (@sink :error args)
  nil)
