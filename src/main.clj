(ns src.main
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

(defn modpow [base exp m]
  (long (.modPow (biginteger base) (biginteger exp) (biginteger m)))) ; RSA 연산의 밑바탕

(def prompt 
"fibbo n : Calculates nth Fibbonacci Number.
fact n : Calculates Factorial of n.
encode type n : Encodes n by RSA. (Will be added)
decode type n : Decodes n by RSA. (Will be added)
q : Ends the program.\n") ; help 입력 시 출력

(defn final-print! [vec func]
  (if-let [number (parse-long (get vec 1 nil))]
    (println (str (last (take number (func))) "\n"))
    (println "Enter an integer.\n"))) ; 일부 기능들 출력 단축용 출력 함수

(defn -main [& _args]
  (loop []
    (println "Welcome to the Special Calculator. Enter help for help.\n")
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
        "q" (println "Ending the program...") 

        (do
          (println "Enter a valid command.")
          (recur))))))