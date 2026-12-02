(ns calc.main
  (:require [clojure.string :as str])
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

(defn lcn [a b]
  (let [g (gcd a b)]
    (/ (*' a b) g))) ; 최소공배수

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
q : Ends the program.") ; help 입력 시 출력

(defn final-print! [vecs func]
  (if-let [number (parse-long (get vecs 1 nil))]
    (println (-> number
                 (take (func))
                 (last)
                 (str)))
    (println "Enter an integer."))) ; 피보나치, 팩토리얼 출력 단축용 함수

(defn rsa-print! [vecs func]
  (if-let [key-size (some-> (get vecs 1) parse-long #{1024 2048})]
    (if-let [message (some-> (get vecs 2) parse-long)]
      (if (< message key-size)
        (println (str (func key-size message)))
        (println "Enter a message which is smaller than type."))
      (println "Enter a valid command.")) 
    (println "Enter a valid command.")))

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
        "q" (do
              (println "Ending the program...")
              (Thread/sleep 1000)) 

        (do
          (println "Enter a valid command.")
          (recur))))))