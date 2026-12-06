(ns calc.cli
  (:require [calc.funs :as funs]
            [clojure.string :as str]))

(defn final-print! [vecs func]
  (if-let [number (parse-long (get vecs 1))]
    (if (>= number 1)
      (println (str (last (take number (func)))))
      (println "Enter a positive integer."))
    (println "Enter an integer."))) ; 피보나치, 팩토리얼 출력 단축용 함수

(defn rsa-print! [vecs func]
  (let [key-size (some-> (get vecs 1) parse-long #{1024 2048})
        message (some-> (get vecs 2) parse-long)]
    (if (and key-size message (<= 0 message key-size))
      (println (str (func key-size message)))
      (println "Enter a valid command. Please check your public key and message.")))) ; RSA 관련 기능 출력 함수

(defn str-rsa-print! [vecs]
  (if (>= (count vecs) 3) 
    (let [type (get vecs 1) 
          message (subvec vecs 2)] 
      (case type 
        "encode" (->> message
                    (map #(funs/str-rsa % 7))
                    (str/join " ")
                    (println)) 
        "decode" (->> message
                    (map #(funs/str-rsa % 31))
                    (str/join " ")
                    (println)) 
        (println "Enter a valid command. Commands must be 'str (encode/decode) message'.")))
    (println "Enter a valid command. Commands must be 'str (encode/decode) message'.")))

(defn gcd-lcm-print! [vecs func]
  (let [nums (map parse-long (rest vecs))]
    (cond
      (< (count nums) 2) (println "Enter at least 2 integers.")
      (not-every? pos-int? nums) (println "Enter positive integers.")
      :else (println (str (reduce func nums))))))

(defn prime-print! [vecs]
  (let [number (parse-long (get vecs 1))
        final-ans (funs/prime? number)]
    (cond
      (boolean? final-ans) (println (str final-ans))
      (= final-ans :too-small) (println "Enter an integer which is bigger than 1.")
      (= final-ans :not-an-int) (println "Enter an integer."))))

(defn base-print! [vecs]
  (let [origin-input (get vecs 1)
        base-input (get vecs 2)]
    (if (and origin-input base-input)
      (case (funs/convert-base origin-input base-input)
        :invalid-input (println "Enter a valid command. Please check your number and base.")
        (println (str (funs/convert-base origin-input base-input))))
      (println "Please enter two numbers."))))