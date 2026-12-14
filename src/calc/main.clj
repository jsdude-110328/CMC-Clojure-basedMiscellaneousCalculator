(ns calc.main
  (:require [calc.funs :as funs]
            [calc.cli :as cli]
            [calc.record :as rec]
            [clojure.string :as str])
  (:gen-class))

(def prompt
"fibbo n : Calculates nth Fibbonacci Number.
fact n : Calculates Factorial of n.
npr n r: Calculates permutation.
ncr n r: Calculates combination.

encode/decode type num : Encodes/Decodes number by RSA. The size of the public key is similar with the type.
str encode/decode message: Encodes/Decodes message by RSA.

gcd/lcm (multiple numbers) : Calculates GCD/LCM of inputted numbers.
prime n : Check if n is a prime number.
base n k l: Convert a k-base number n to an l-base number.
 
differ/integ k [polynomic-function] : Differentiate/Integrate the entered function for k times.
For the function, input only the coefficients, starting from the term with the highest power.

temp first-type second-type n : Converts between Celsius, Fahrenheit, and absolute temperature.

history n : Prints the history. You don't have to input n, but it will print all the history.
delete n : Deletes the history. You don't have to input n, but it will delete all the history.
ans : You can use the keyword 'ans' to use the former number while inputting command. Remember to enter single quotation marks while using 'ans'!

q : Ends the program.") ; help 입력 시 출력

(def command-map 
  {"fibbo" #(cli/final-print! % funs/fibbo)
   "fact" #(cli/final-print! % funs/fact)
   "npr" #(cli/npr-ncr-print! % funs/npr)
   "ncr" #(cli/npr-ncr-print! % funs/ncr)

   "encode" #(cli/rsa-print! % funs/rsa-encode)
   "decode" #(cli/rsa-print! % funs/rsa-decode) 
   "str" cli/str-print!
   
   "gcd" #(cli/gcd-lcm-print! % funs/gcd)
   "lcm" #(cli/gcd-lcm-print! % funs/lcm)
   "prime" cli/prime-print!
   "base" cli/base-print!

   "differ" #(cli/differ-integ-print! % funs/differ)
   "integ" #(cli/differ-integ-print! % funs/integrate)

   "temp" cli/temp-print!
   
   "history" cli/history-print!
   "delete" cli/history-delete!})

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
            answer (mapv #(if (and (= % "'ans'") former-one) former-one %) raw-answer)
            cmd-str (str/lower-case (first answer))
            cmd-fn (get command-map cmd-str)

            history-length (count @rec/history-atom)
            ran-num (rand)] ; ran-num은 history가 너무 길 경우 삭제 권유용으로 출력. 
        (when (and (> history-length 100) (> ran-num 0.9))
          (println "It is recommended to delete your history to make the program faster."))
        (cond
          cmd-fn (do (cmd-fn answer) (recur)) 
          (= cmd-str "") (recur)
          (= cmd-str "help") (do (println prompt) (recur))
          (= cmd-str "q") (do (println "Ending the program...") (Thread/sleep 1000)) 
          :else (do (println "Enter a valid command.") (recur))))
      (do
        (println "\nNil input error. Ending the program...") (Thread/sleep 1000)))))