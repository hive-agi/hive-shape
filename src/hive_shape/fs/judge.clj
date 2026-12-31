;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.judge
  "Which judge gates a write to a file: a foreign tier, the Clojure reader, or
   none at all.

   Pure. `hive-shape.fs.ops/source-verdict` looks the tier up and runs the
   judge this namespace names; nothing here touches the registry or a file."
  (:require [malli.core :as m]
            [hive-shape.fs.source-exts :as ext]))

(def Judge
  "The judges a write can be gated by."
  [:enum :tier :clojure :text])

(def JudgeInput
  "A path, and the tier that claims it (nil when none does)."
  [:map
   [:path :string]
   [:tier {:optional true} :any]])

(defn verdict-judge
  "Which judge gates a write to `path`, given the `tier` that claims it.

     :tier     a foreign LangTier claims the path, so it judges.
     :clojure  no tier claims it and the extension is Clojure syntax or a file
               carto tracks (EDN included), so the Clojure reader judges.
     :text     neither: Markdown, PHP, shell, a CHANGELOG. No syntax judge
               exists for it here, so the write is not gated on syntax.

   The :text arm is the fix. A file no tier claims used to fall through to the
   Clojure reader, which refused valid Markdown (a backtick reads as a
   syntax-quote with no form) and valid PHP (`*/` is an invalid symbol): 13
   recorded refusals on README and CHANGELOG edits in one day. Judging prose by
   a Lisp reader did not make the write safer, it made it unreachable."
  [{:keys [path tier]}]
  (cond
    (some? tier)                        :tier
    (or (ext/clojure-syntax-ext? path)
        (ext/tracked-source-ext? path)) :clojure
    :else                               :text))

(m/=> verdict-judge [:=> [:cat JudgeInput] Judge])

(def text-verdict
  "The verdict for a file no syntax judge covers: accepted, and named, so a
   reporter can say no parser ran rather than imply one approved it."
  {:valid? true :lang/language :text :lang/reason :no-syntax-judge})
