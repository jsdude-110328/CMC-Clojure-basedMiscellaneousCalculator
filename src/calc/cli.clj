(ns calc.cli
  (:require [calc.funs :as funs]
            [calc.record :as rec]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(defn- output! [vecs ans]
  (println ans)
  (rec/record-add! vecs ans))

(defn final-print! [vecs func]
  (if-let [number (some-> (get vecs 1) parse-long)]
    (cond
      (and (= func funs/fibbo) (pos-int? number)) (output! (take 2 vecs) (str (nth (funs/fibbo) (dec number))))
      (and (= func funs/fact) (not (neg-int? number))) (output! (take 2 vecs) (str (nth (funs/fact) number)))
      :else (println "Enter a valid integer."))
    (println "Enter an integer."))) ; 피보나치, 팩토리얼 출력 단축용 함수

(defn npr-ncr-print! [vecs func]
  (let [num1 (some-> (get vecs 1) parse-long)
        num2 (some-> (get vecs 2) parse-long)]
    (if (and num1 num2)
      (let [ans (func num1 num2)]
        (case ans
          :invalid-input (println "Please check your two numbers.")
          (output! vecs (str ans))))
      (println "Enter two integers which are not negative."))))

(defn rsa-print! [vecs func]
  (let [key-size (some-> (get vecs 1) parse-long #{1024 2048})
        message (some-> (get vecs 2) parse-long)]
    (if (and key-size message (<= 0 message key-size))
      (output! (subvec vecs 0 3) (str (func key-size message)))
      (println "Enter a valid command. Please check your public key and message.")))) ; RSA 관련 기능 출력 함수

(defn str-print! [vecs]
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
      (boolean? final-ans) (output! (subvec vecs 0 2) (str final-ans))
      (= final-ans :too-small) (println "Enter an integer which is bigger than 1.")
      (= final-ans :not-an-int) (println "Enter an integer."))))

(defn base-print! [vecs]
  (let [first-num (funs/to-decimal (get vecs 1) (get vecs 2))
        second-num (when-not (= first-num :invalid-input) (funs/convert-base first-num (get vecs 3)))]
    (if (or (nil? second-num) (= second-num :invalid-input) (< (count vecs) 4))
      (println "Enter a valid command. Please check your number and bases.")
      (output! (take 4 vecs) second-num))))

(defn differ-integ-print! [vecs func] ; differ는 미분, integ는 적분. 편한 입력 위해 단순화.
  (if (>= (count vecs) 3)
    (let [raw-input (some->> (subvec vecs 2) (str/join " "))
          func-vec (try
                     (edn/read-string raw-input)
                     (catch Exception _ nil))]
      (if (vector? func-vec)
        (let [final-answer (func func-vec)]
          (if (not= final-answer :invalid-input)
            (if-let [loop-amount (some-> (get vecs 1) (parse-long))]
              (loop [k loop-amount
                     ans func-vec]
                (cond
                  (pos? k) (recur (dec k) (func ans))
                  (zero? k) (output! vecs (str ans))
                  (neg? k) (println "Enter a valid repeating number.")))
              (println "Please enter how many times it should be repeated."))
            (println "Enter a valid polynomical function.")))
        (println "Enter a valid function vector.")))
    (println "Enter a valid command, which is differ/integ n [].")))

(defn temp-print! [vecs]
  (if (>= (count vecs) 3)
    (let [temp-type (get funs/temp-map (vec (map str/lower-case (subvec vecs 1 3))))
          temp (some-> (get vecs 3) (parse-double))]
      (if (and temp-type temp)
        (output! vecs (str (temp-type temp)))
        (println "Enter a valid temperature type and temperature.")))
    (println "Enter a valid command.")))

(defn history-print! [vecs]
  (let [index (some-> (get vecs 1) (parse-long))
        history @rec/history-atom]
    (cond
      (empty? history) (println "There is no history yet.")
      (nil? (get vecs 1)) (do (println "\n") (doseq [[idx item] (map-indexed vector history)] (println (str (inc idx) ": " item))))
      (not (pos-int? index)) (println "Index must be a positive integer.")
      :else (do (println "\n") (doseq [[idx item] (map-indexed vector (take index history))] (println (str (inc idx) ": " item)))))))

(defn history-delete! [vecs]
  (let [index (some-> (get vecs 1) (parse-long))
        history rec/history-atom]
    (println "Are you sure to delete the history? y/n.")
    (flush)
    (let [fin-input (some-> (read-line) (str/trim) (str/lower-case))]
      (case fin-input
        "y" (cond
              (empty? @history) (println "There is no history yet.")
              (nil? (get vecs 1)) (do (reset! history '()) (Thread/sleep 500) (println "Successfully deleted."))
              (not (pos-int? index)) (println "Index must be a postive integer.")
              :else (do (swap! history #(apply list (drop index %))) (Thread/sleep 500) (println "Successfully deleted.")))
        (println "History not deleted. Enter a valid command.")))))