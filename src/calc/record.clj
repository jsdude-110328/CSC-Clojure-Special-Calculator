(ns calc.record
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]))

(def record-path "record.edn")

(defn record-load []
  (if (.exists (io/file record-path))
    (edn/read-string (slurp record-path))
    []))

(defn record-write! [data]
  (if (.exists (io/file record-path))
    (spit record-path (pr-str data))
    []))