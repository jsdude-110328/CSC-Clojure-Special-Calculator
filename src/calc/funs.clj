(ns calc.funs
  (:require [clojure.math :as math]))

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

(defn rsa-encode [n m]
  (case n
    1024 (modpow m 5 1027)
    2048 (modpow m 13 2049))) ; 수를 RSA 암호화

(defn rsa-decode [n m]
  (case n
    1024 (modpow m 749 1027)
    2048 (modpow m 105 2049))) ; 수를 RSA 복호화

(defn str-rsa [message key]
  (->> message
        (map #(-> % (int) (- 33) (modpow key 95) (+ 33) char))
        (apply str))) ; 암호화 key는 7, 복호화 key는 31. 문자열을 RSA로 암호화/복호화해 문자열 반환.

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

(defn prime? [n]
  (cond
    (not (integer? n)) :not-an-int
    (<= n 1) :too-small
    :else (let [num-list (rest (take (long (math/floor (math/sqrt n))) (positives)))
                filtered (filter #(= (mod n %) 0) num-list)]
            (empty? filtered))))

(defn convert-base [n base]
  (let [k (some-> n parse-long)
        int-base (some-> base parse-long)
        digits "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ"]
    (if (and k int-base (not (neg-int? k)) (<= 2 int-base 36))
      (loop [object k
             bits '()]
        (if (zero? object)
          (apply str bits)
          (recur (quot object int-base) (conj bits (nth digits (mod object int-base))))))
      :invalid-input)))