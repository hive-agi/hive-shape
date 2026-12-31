(ns hive-shape.parse.phel-outline-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-shape.parse.forms :as forms]))

(def ^:private phel-src
  (str "(ns a.b)\n"
       "\n"
       "(defn greet []\n"
       "  #?(:phel (php/ :hello)\n"
       "     :clj  :hello))\n"))

(deftest bare-php-interop-still-outlines
  (let [hit (forms/extract-form-at-line phel-src 4)]
    (is (= 3 (:start-line hit)))
    (is (= 5 (:end-line hit)))
    (is (str/includes? (:form-str hit) "(php/ :hello)"))
    (is (not (str/includes? (:form-str hit) "php/_")))))

(deftest ordinary-sources-are-untouched
  (let [src "(ns a.c)\n(defn f [] 1)\n"]
    (is (= 2 (:start-line (forms/extract-form-at-line src 2))))))
