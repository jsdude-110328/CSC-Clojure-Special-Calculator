(ns calc.record
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]))

(def record-path "resources/record.edn")

(defn record-load []
  (if (.exists (io/file record-path))
    (edn/read-string (slurp record-path))
    []))

(def history-atom (atom (record-load)))

(defn record-add! [cmd result]
  (swap! history-atom conj {:command cmd :result result}))

(add-watch history-atom :auto-save
           (fn [_key _ref _old-state new-state]
             (spit record-path (pr-str new-state))))