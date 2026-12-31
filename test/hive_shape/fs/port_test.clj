;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.port-test
  "The IFilesystem seam: that the stub is FAITHFUL to the port, and that the
   edit path actually goes through it.

   A stub is a claim about a port. The conformance test discharges the claim by
   running one case list against both implementations and demanding one answer;
   without it the stub would be free to drift and nothing would fail."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [hive-shape.fs.port :as port]
            [hive-shape.fs.ops :as ops]))

(defrecord MapFilesystem [store]
  port/IFilesystem
  (-read [_ path]
    (let [k (str path)]
      (if (contains? @store k)
        (get @store k)
        (throw (java.io.FileNotFoundException. k)))))
  (-write! [_ path content] (swap! store assoc (str path) content) nil)
  (-exists? [_ path] (contains? @store (str path))))

(defrecord RecordingFilesystem [inner log]
  port/IFilesystem
  (-read [_ path]
    (swap! log conj [:read (str path)])
    (port/-read inner path))
  (-write! [_ path content]
    (swap! log conj [:write (str path)])
    (port/-write! inner path content))
  (-exists? [_ path]
    (swap! log conj [:exists (str path)])
    (port/-exists? inner path)))

(defn- contract-cases
  "The port's observable contract as one ordered case list. Every implementation
   must answer these identically."
  [fs path]
  [[:absent-exists?    (port/-exists? fs path)]
   [:write-returns     (port/-write! fs path "(ns a)\n")]
   [:present-exists?   (port/-exists? fs path)]
   [:read-back         (port/-read fs path)]
   [:overwrite-returns (port/-write! fs path "(ns b)\n")]
   [:read-after        (port/-read fs path)]
   [:missing-read      (try (port/-read fs (str path ".nope"))
                            :no-throw
                            (catch java.io.FileNotFoundException _ :threw-fnf))]])

(deftest the-stub-conforms-to-the-real-filesystem
  (testing "MapFilesystem answers the port exactly as JvmFilesystem does"
    (let [dir (io/file (System/getProperty "java.io.tmpdir")
                       (str "hive-shape-port-" (System/nanoTime)))]
      (.mkdirs dir)
      (try
        (let [real (contract-cases (port/->JvmFilesystem)
                                   (str (io/file dir "a.clj")))
              mem  (contract-cases (->MapFilesystem (atom {})) "/virtual/a.clj")]
          (is (= real mem)
              "the stub drifted from the port it stands in for"))
        (finally
          (doseq [f (reverse (file-seq dir))] (.delete ^java.io.File f)))))))

(deftest the-edit-path-goes-through-the-port
  (testing "write-form-file reads and writes only through *fs*, never raw disk"
    (let [path  "/virtual/x.clj"
          store (atom {path "(ns x)\n\n(defn f [a] a)\n"})
          log   (atom [])
          fs    (->RecordingFilesystem (->MapFilesystem store) log)
          result (binding [port/*fs* fs]
                   (ops/write-form-file {:file path
                                         :qn "x/f"
                                         :new-body "(defn f [a] (inc a))"}))]
      (is (:ok result) (str "edit refused: " (pr-str result)))
      (testing "the write reached the injected filesystem"
        (is (some #(= [:write path] %) @log))
        (is (re-find #"inc a" (get @store path))
            "the stub never received the edited content"))
      (testing "and nothing touched the real disk"
        (is (not (.exists (io/file path))))))))

(deftest a-preview-writes-nothing-through-the-port
  (testing "preview? is honoured at the seam, not merely upstream of it"
    (let [path  "/virtual/y.clj"
          store (atom {path "(ns y)\n\n(defn g [a] a)\n"})
          log   (atom [])
          fs    (->RecordingFilesystem (->MapFilesystem store) log)
          result (binding [port/*fs* fs]
                   (ops/write-form-file {:file path :qn "y/g"
                                         :new-body "(defn g [a] (dec a))"
                                         :preview? true}))]
      ;; Assert the edit SUCCEEDED first: a refused edit also writes nothing,
      ;; which would make every assertion below pass for the wrong reason.
      (is (:ok result) (str "preview refused: " (pr-str result)))
      (is (:preview? result))
      (is (re-find #"dec a" (:new-content result))
          "preview did not render the edit it was asked for")
      (is (seq (filter #(= :read (first %)) @log))
          "preview never reached the port at all")
      (is (empty? (filter #(= :write (first %)) @log))
          "preview reached the filesystem port with a write")
      (is (= "(ns y)\n\n(defn g [a] a)\n" (get @store path))
          "preview mutated the store"))))

(deftest install-then-inverse-is-byte-exact
  (testing "the action algebra claims actions are invertible; that means BYTE
            exact, not content exact, or a workspace cannot be restored"
    (doseq [[label src] [[:unterminated "(ns t)\n\n(defn f [a] a)"]
                         [:terminated   "(ns t)\n\n(defn f [a] a)\n"]]]
      (let [path  "/virtual/rt.clj"
            store (atom {path src})
            fs    (->MapFilesystem store)]
        (binding [port/*fs* fs]
          (let [installed (ops/insert-form-file {:file path :new-body "(defn g [b] b)"})
                mid       (get @store path)
                inverted  (ops/delete-form-file {:file path :qn "t/g"})]
            (is (:ok installed) (str label " install refused"))
            (is (:ok inverted) (str label " inverse refused"))
            (is (not= src mid) (str label " install was a no-op — nothing was tested"))
            (is (= src (get @store path))
                (str label " round trip was not byte-exact"))))))))
