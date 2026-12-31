(ns hive-shape.emit.render-perf-test
  "Throughput floors for the emitter, so [SHAPE-RENDER-PERF] cannot come back.

   These are REGRESSION FLOORS, not benchmarks. They assert an order of
   magnitude with several times the measured headroom, so a real regression
   trips them and a loaded machine does not.

   What they are defending. `render-node` asks every node for its flat source
   before deciding whether to break it, and a node's flat source already
   contains every descendant's. Without the `*inline-memo*` cache each subtree
   is re-flattened once per ancestor, which costs the product of size and
   depth: a depth-40 form took 22 ms and ran at ~41 us/char, against ~1.8
   us/char once cached. The first test pins ordinary throughput; the second
   pins the shape of the curve, which is the half that actually regressed.

   Two things keep them honest. The corpora are BUILT, not read from disk, so
   no working directory or editable file is involved. And each measurement is
   BEST-OF several runs rather than a mean, because the fastest observed run is
   the one least contaminated by the scheduler."
  (:require
   [clojure.test :refer [deftest is testing]]
   [hive-shape.emit.render :as render]))

(def ^:private floor-kb-per-s
  "Roughly a quarter of the measured throughput on this corpus (~895 KB/s) and
   nearly thirty times the ~32 KB/s that made this a problem. Anything under
   it is a regression in kind, not in degree."
  200.0)

(defn- realistic-form
  "A function shape like the ones actually in this repo: a docstring, a
   destructured argument, a binding vector, a guard, and a threaded map. Depth
   about five, which is where real source lives."
  [i]
  (list 'defn (symbol (str "handle-" i)) (str "Doc for handler " i)
        ['{:keys [a b c]} 'opts]
        (list 'let ['n (list '+ 'a i) 'm (list '* 'b 2) 's (list 'str "prefix-" 'c)]
              (list 'when (list 'and (list 'pos? 'n) (list 'seq 's))
                    (list 'cond-> {:id i :n 'n :m 'm :s 's}
                          (list :verbose 'opts) (list 'assoc :trace 'true)
                          (list :dry-run 'opts) (list 'assoc :effect nil))))))

(defn- nested
  "A form nested `d` deep, ending in `tag`. The shape whose cost was quadratic.

   `tag` exists so a corpus can be made of DISTINCT forms. A corpus of
   identical ones would share the render's memo, and the measurement would be
   of cache hits rather than of rendering, which is the opposite of what the
   depth test is asking about."
  [d tag]
  (reduce (fn [acc _] (list 'f acc)) tag (range d)))

(defn- nested-corpus
  "`n` distinct forms, each nested `d` deep, sharing no subtree."
  [d n]
  (mapv #(nested d (symbol (str "x" %))) (range n)))

(defn- best-us-per-char
  "Microseconds per emitted character, taken from the fastest of `runs`
   renders, after a warm-up pass."
  [forms runs]
  (render/render-forms forms)
  (let [chars (count (render/render-forms forms))]
    (->> (repeatedly runs
                     (fn []
                       (let [t0 (System/nanoTime)
                             _  (render/render-forms forms)
                             dt (/ (- (System/nanoTime) t0) 1e9)]
                         (/ (* dt 1e6) chars))))
         (reduce min))))

(def ^:private corpus (mapv realistic-form (range 200)))

(deftest the-corpus-is-the-size-this-test-claims
  (testing "a floor measured on a trivial input would prove nothing"
    (let [emitted (render/render-forms corpus)]
      (is (< 40000 (count emitted))
          (str "corpus emitted only " (count emitted) " chars")))))

(deftest emitter-throughput-stays-off-the-floor
  (let [kb-per-s (/ 1000.0 (best-us-per-char corpus 5))]
    (is (> kb-per-s floor-kb-per-s)
        (format
         (str "emitter throughput %.1f KB/s is at or below the %.1f KB/s floor. "
              "The uncached emitter ran at ~96 KB/s on this corpus, so this is "
              "the shape of a lost *inline-memo* rather than a slow machine.")
         kb-per-s floor-kb-per-s))))

(deftest per-character-cost-does-not-grow-with-nesting-depth
  (testing "the regression that mattered was not slowness, it was a cost that
            grew with the product of size and depth. Flattening once per
            ancestor showed up as per-character cost climbing steeply with
            depth: it was ~7 us/char at depth 10 and ~41 us/char at depth 40, a
            ratio of 5.8. Cached, it does not climb at all: ~4.1 at depth 10
            and ~2.5 at depth 40, a ratio of 0.6."
    (let [shallow (best-us-per-char (nested-corpus 10 50) 5)
          deep    (best-us-per-char (nested-corpus 40 50) 5)]
      (is (< deep (* 4.0 shallow))
          (format
           (str "per-character cost rose from %.2f us/char at depth 10 to "
                "%.2f us/char at depth 40. That is the signature of subtrees "
                "being re-flattened once per ancestor.")
           shallow deep)))))
