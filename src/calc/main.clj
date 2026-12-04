(ns calc.main
  (:require [clojure.string :as str]
            [clojure.math :as math])
  (:gen-class))

(defn fibbo
  ([] (fibbo 1 1))
  ([a b]
   (lazy-seq
    (cons a (fibbo b (+' a b)))))) ; 피보나치 수열 연산

(defn fact
  ([] (fact 1 1))
  ([n final]
   (lazy-seq
    (cons final (fact (inc n) (*' final (inc n))))))) ; 팩토리얼 연산

(defn gcd [a b]
  (loop [x (abs a)
         y (abs b)]
    (if (zero? y)
      x
      (recur y (rem x y))))) ; 최대공약수

(defn lcm [a b]
  (let [g (gcd a b)]
    (/ (*' a b) g))) ; 최소공배수

(defn positives
  ([] (positives 1))
  ([n]
   (lazy-seq
    (cons n (positives (inc n)))))) ; 소수 판별용 정수 리스트 생성

(defn convert-base [n base]
  (let [k (some-> n parse-long)
        int-base (some-> base parse-long)
        digits "0123456789ABCDEF"]
    (if (and k int-base (pos? k) (<= 2 int-base 16))
      (loop [object k
             bits '()]
        (if (zero? object)
          (apply str bits)
          (recur (quot object int-base) (conj bits (nth digits (mod object int-base))))))
      :invalid-input)))

(defn prime? [n]
  (cond
    (not (integer? n)) :not-an-int
    (<= n 1) :too-small
    :else (let [num-list (rest (take (long (math/floor (math/sqrt n))) (positives)))
                filtered (filter #(= (mod n %) 0) num-list)]
            (empty? filtered))))

(defn modpow [base exp m]
  (long (.modPow (biginteger base) (biginteger exp) (biginteger m)))) ; RSA 연산의 밑바탕

(defn rsa-encode [n m]
  (case n
    1024 (modpow m 5 1027)
    2048 (modpow m 13 2049))) ; RSA 암호화

(defn rsa-decode [n m]
  (case n
    1024 (modpow m 749 1027)
    2048 (modpow m 105 2049))) ; RSA 복호화

(def prompt
"fibbo n : Calculates nth Fibbonacci Number.
fact n : Calculates Factorial of n.
encode type message : Encodes message by RSA. The size of the public key is similar with the type.
decode type message : Decodes n by RSA. The size of the public key is similar with the type.
gcd a b : Calculates GCD of a and b.
lcm a b : Calculates LCM of a and b.
prime n : Check if n is a prime number.
base n k : Convert n to base k.
q : Ends the program.") ; help 입력 시 출력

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
        final-ans (prime? number)]
    (cond
      (boolean? final-ans) (println (str final-ans))
      (= final-ans :too-small) (println "Enter an integer which is bigger than 1.")
      (= final-ans :not-an-int) (println "Enter an integer."))))

(defn base-print! [vecs]
  (let [origin-input (get vecs 1)
        base-input (get vecs 2)
        converted (convert-base origin-input base-input)]
    (case converted
      :invalid-input (println "Enter a valid command.")
      (println converted))))

(defn -main [& _args]
  (println "Welcome to the Special Calculator. Enter help for help.\n")
  (loop []
    (print "> ")
    (flush)
    (let [answer (->
                  (read-line)
                  (str/lower-case)
                  (str/split #"\s+"))]
      (case (first answer)
        "help" (do
                 (println prompt)
                 (recur))
        "fibbo" (do
                  (final-print! answer fibbo)
                  (recur))
        "fact" (do
                 (final-print! answer fact)
                 (recur))
        "encode" (do
                   (rsa-print! answer rsa-encode)
                   (recur))
        "decode" (do
                   (rsa-print! answer rsa-decode)
                   (recur))
        "gcd" (do
                (gcd-lcm-print! answer gcd)
                (recur))
        "lcm" (do
                (gcd-lcm-print! answer lcm)
                (recur))
        "prime" (do
                  (prime-print! answer)
                  (recur))
        "base" (do
                 (base-print! answer)
                 (recur))
        "q" (do
              (println "Ending the program...")
              (Thread/sleep 1000))

        (do
          (println "Enter a valid command.")
          (recur))))))