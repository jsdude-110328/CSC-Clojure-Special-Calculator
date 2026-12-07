(ns calc.main
  (:require [calc.funs :as funs]
            [calc.cli :as cli]
            [clojure.string :as str]
            [calc.record :as rec])
  (:gen-class))

(def prompt
"fibbo n : Calculates nth Fibbonacci Number.
fact n : Calculates Factorial of n.

encode/decode type num : Encodes/Decodes number by RSA. The size of the public key is similar with the type.
str encode/decode message: Encodes/Decodes message by RSA.

gcd/lcm (multiple numbers) : Calculates GCD/LCM of inputted numbers.
prime n : Check if n is a prime number.
base n k l: Convert a k-base number n to an l-base number.
 
history n : Prints the history. You don't have to input n, but it will print all the history.
ans : You can use the keyword 'ans' to use the former number while inputting command. Remember to enter single quotation marks while using 'ans'!
q : Ends the program.") ; help 입력 시 출력

(defn -main [& _args]
  (println "Welcome to the Special Calculator. Enter help for help.\n")
  (loop []
    (print "> ")
    (flush)
    (if-let [line (some-> (read-line))]
      (let [former-one (some->> @rec/history-atom (first) (:result))
            raw-answer (-> 
                        line
                        (str/trim) 
                        (str/split #"\s+"))
            answer (mapv #(if (and (= % "'ans'") former-one) former-one %) raw-answer)]
        (case (-> (first answer) (str/lower-case))
          "help" (do
                   (println prompt) (recur))
          "fibbo" (do
                    (cli/final-print! answer funs/fibbo) (recur))
          "fact" (do
                   (cli/final-print! answer funs/fact) (recur))
          "encode" (do
                     (cli/rsa-print! answer funs/rsa-encode) (recur))
          "decode" (do
                     (cli/rsa-print! answer funs/rsa-decode) (recur))
          "str" (do
                  (cli/str-rsa-print! answer) (recur))
          "gcd" (do
                  (cli/gcd-lcm-print! answer funs/gcd) (recur))
          "lcm" (do
                  (cli/gcd-lcm-print! answer funs/lcm) (recur))
          "prime" (do
                    (cli/prime-print! answer) (recur))
          "base" (do
                   (cli/base-print! answer) (recur))
          "history" (do
                      (cli/history-print! answer) (recur))
          "q" (do
                (println "Ending the program...") (Thread/sleep 1000))
          (do
            (println "Enter a valid command.") (recur))))
      (do
        (println "\nNil input error. Ending the program...") (Thread/sleep 1000)))))
