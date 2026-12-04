(ns calc.cli
  (:require [calc.funs :as funs]))

(defn final-print! [vecs func]
  (if-let [number (parse-long (get vecs 1))]
    (if (>= number 1)
      (println (str (last (take number (func)))))
      (println "Enter a positive integer."))
    (println "Enter an integer."))) ; 피보나치, 팩토리얼 출력 단축용 함수

(defn rsa-print! [vecs func]
  (if-let [key-size (some-> (get vecs 1) parse-long #{1024 2048})]
    (if-let [message (some-> (get vecs 2) parse-long)]
      (if (<= 0 message key-size)
        (println (str (func key-size message)))
        (println "Enter a message which is smaller than the public key."))
      (println "Enter a valid message."))
    (println "Enter a valid public key.")))

(defn gcd-lcm-print! [vecs func]
  (let [a (some-> (get vecs 1) parse-long)
        b (some-> (get vecs 2) parse-long)]
    (if (and a b (pos? a) (pos? b))
      (println (str (func a b)))
      (println "Enter a positive integer."))))

(defn prime-print! [vecs]
  (let [number (parse-long (get vecs 1))
        final-ans (funs/prime? number)]
    (cond
      (boolean? final-ans) (println (str final-ans))
      (= final-ans :too-small) (println "Enter an integer which is bigger than 1.")
      (= final-ans :not-an-int) (println "Enter an integer."))))

(defn base-print! [vecs]
  (let [origin-input (get vecs 1)
        base-input (get vecs 2)
        converted (funs/convert-base origin-input base-input)]
    (case converted
      :invalid-input (println "Enter a valid command.")
      (println converted))))
