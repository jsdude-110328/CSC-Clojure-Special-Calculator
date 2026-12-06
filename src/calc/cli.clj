(ns calc.cli
  (:require [calc.funs :as funs]
            [calc.record :as rec]
            [clojure.string :as str]))

(defn- output! [vecs ans]
  (println ans)
  (rec/record-add! vecs ans))

(defn final-print! [vecs func]
  (if-let [number (some-> (get vecs 1) parse-long)]
    (if (>= number 1) 
      (output! (take 2 vecs) (str (last (take number (func)))))
      (println "Enter a positive integer."))
    (println "Enter an integer."))) ; 피보나치, 팩토리얼 출력 단축용 함수

(defn rsa-print! [vecs func]
  (let [key-size (some-> (get vecs 1) parse-long #{1024 2048})
        message (some-> (get vecs 2) parse-long)]
    (if (and key-size message (<= 0 message key-size))
      (output! (take 3 vecs) (str (func key-size message)))
      (println "Enter a valid command. Please check your public key and message.")))) ; RSA 관련 기능 출력 함수

(defn str-rsa-print! [vecs]
  (if (>= (count vecs) 3) 
    (let [type (some-> (get vecs 1) str/lower-case) 
          message (subvec vecs 2)] 
      (case type 
        "encode" (output! vecs (->> message
                                    (map #(funs/str-rsa % 7))
                                    (str/join " ")))
        "decode" (output! vecs (->> message
                                    (map #(funs/str-rsa % 31))
                                    (str/join " ")))
        (println "Enter a valid command. Commands must be 'str (encode/decode) message'.")))
    (println "Enter a valid command. Commands must be 'str (encode/decode) message'.")))

(defn gcd-lcm-print! [vecs func]
  (let [nums (map parse-long (rest vecs))]
    (cond
      (< (count nums) 2) (println "Enter at least 2 integers.")
      (not-every? pos-int? nums) (println "Enter positive integers.")
      :else (output! vecs (str (reduce func nums))))))

(defn prime-print! [vecs]
  (let [number (parse-long (get vecs 1))
        final-ans (funs/prime? number)]
    (cond
      (boolean? final-ans) (output! (take 2 vecs) (str final-ans))
      (= final-ans :too-small) (println "Enter an integer which is bigger than 1.")
      (= final-ans :not-an-int) (println "Enter an integer."))))

(defn base-print! [vecs]
  (let [origin-input (get vecs 1)
        base-input (get vecs 2)]
    (if (and origin-input base-input)
      (case (funs/convert-base origin-input base-input)
        :invalid-input (println "Enter a valid command. Please check your number and base.")
        (output! (take 3 vecs) (str (funs/convert-base origin-input base-input))))
      (println "Please enter two numbers."))))

(defn history-print! [vecs]
  (let [args (get vecs 1)
        index (some-> args (parse-long))
        history @rec/history-atom]
    (cond
      (empty? history) (println "There is no history yet.")
      (nil? args) (doseq [item history] (println item))
      (not (pos-int? index)) (println "Index must be a positive integer.")
      :else (doseq [item (take index history)] (println item)))))