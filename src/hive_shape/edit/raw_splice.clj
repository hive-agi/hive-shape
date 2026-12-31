(ns hive-shape.edit.raw-splice
  "Pure positional source splicing for recovery when structural readers fail."
  (:import [java.nio ByteBuffer]
           [java.nio.charset CodingErrorAction StandardCharsets])
  (:require [malli.core]))

(defn- refuse [message data]
  (merge {:error message :reason :invalid-range} data))

(defn- line-starts
  [^String source]
  (loop [i 0 starts [0]]
    (let [newline (.indexOf source "\n" i)]
      (if (neg? newline)
        starts
        (recur (inc newline) (conj starts (inc newline)))))))

(defn- line-col->index
  [^String source starts {:keys [line col] :as position}]
  (let [line-count (count starts)]
    (cond
      (not (and (integer? line) (pos? line)
                (integer? col) (pos? col)))
      (refuse "Line positions require positive integer :line and :col"
              {:position position})

      (> line line-count)
      (refuse "Line position is outside source"
              {:position position :line-count line-count})

      :else
      (let [start (nth starts (dec line))
            newline (.indexOf source "\n" start)
            end (if (neg? newline) (count source) newline)
            index (+ start (dec col))]
        (if (<= start index end)
          {:ok index}
          (refuse "Column position is outside source line"
                  {:position position :max-col (inc (- end start))}))))))

(defn- strict-utf8
  [^bytes bytes]
  (let [decoder (doto (.newDecoder StandardCharsets/UTF_8)
                  (.onMalformedInput CodingErrorAction/REPORT)
                  (.onUnmappableCharacter CodingErrorAction/REPORT))]
    (str (.decode decoder (ByteBuffer/wrap bytes)))))

(defn- splice-line-range
  [^String source {:keys [start end] :as line-range} new-text]
  (let [starts (line-starts source)
        end-line (:line end)
        end-start (when (and (integer? end-line) (pos? end-line)
                             (<= end-line (count starts)))
                    (nth starts (dec end-line)))
        end-newline (when end-start (.indexOf source "\n" end-start))
        end-position (if (and (map? end) (nil? (:col end)) end-start)
                       (assoc end :col (inc (- (if (neg? end-newline)
                                                    (count source)
                                                    end-newline)
                                                end-start)))
                       end)
        start-result (line-col->index source starts (if (and (map? start) (nil? (:col start)))
                                                       (assoc start :col 1)
                                                       start))
        end-result (line-col->index source starts end-position)]
    (cond
      (:error start-result) start-result
      (:error end-result) end-result
      (> (:ok start-result) (:ok end-result))
      (refuse "Line range start must not follow end" {:line-range line-range})
      :else
      (let [start-index (:ok start-result)
            end-index (:ok end-result)]
        {:ok true
         :source (str (subs source 0 start-index) new-text (subs source end-index))
         :deleted-text (subs source start-index end-index)
         :line-range line-range}))))

(defn- splice-byte-range
  [^String source {:keys [start end] :as byte-range} new-text]
  (let [source-bytes (.getBytes source StandardCharsets/UTF_8)
        replacement (.getBytes ^String new-text StandardCharsets/UTF_8)
        n (alength source-bytes)]
    (cond
      (not (and (integer? start) (<= 0 start)
                (integer? end) (<= 0 end)))
      (refuse "Byte range requires non-negative integer :start and :end"
              {:byte-range byte-range})
      (> start end)
      (refuse "Byte range start must not follow end" {:byte-range byte-range})
      (> end n)
      (refuse "Byte range is outside UTF-8 source" {:byte-range byte-range
                                                    :byte-count n})
      :else
      (try
        (let [result (byte-array (+ start (alength replacement) (- n end)))]
          (System/arraycopy source-bytes 0 result 0 start)
          (System/arraycopy replacement 0 result start (alength replacement))
          (System/arraycopy source-bytes end result (+ start (alength replacement))
                            (- n end))
          {:ok true
           :source (strict-utf8 result)
           :deleted-text (strict-utf8
                          (java.util.Arrays/copyOfRange source-bytes start end))
           :byte-range byte-range})
        (catch java.nio.charset.CharacterCodingException _
          (refuse "Byte range splits an UTF-8 code point"
                  {:byte-range byte-range}))))))

(defn splice-source
  "Preview one end-exclusive positional replacement. Exactly one of
   :line-range (1-based line/col positions) or :byte-range (0-based UTF-8 byte
   offsets) is required. Returns the candidate source without filesystem IO."
  [source {:keys [line-range byte-range new-text]}]
  (cond
    (not (string? source))
    {:error "Source must be a string" :reason :invalid-source}
    (not (string? new-text))
    {:error ":new-text must be a string" :reason :invalid-replacement}
    (= (boolean line-range) (boolean byte-range))
    (refuse "Exactly one of :line-range or :byte-range is required"
            {:line-range line-range :byte-range byte-range})
    line-range (splice-line-range source line-range new-text)
    :else (splice-byte-range source byte-range new-text)))

;; =============================================================================
;; Contracts
;; =============================================================================

;; A PREVIEW: answers the spliced source plus the range it replaced, or an
;; :error map. It never writes, which is why fs.ops is the layer that reads
;; back and rolls back.
(malli.core/=> splice-source [:=> [:cat :string :map] :map])
