(ns calc.funs
  (:require [clojure.math :as math]
            [clojure.string :as str]))

(defn fibbo
  ([] (fibbo 1 1))
  ([a b]
   (lazy-seq
    (cons a (fibbo b (+' a b)))))) ; 피보나치 수열 연산

(defn fact
  ([] (fact 1 1))
  ([n final]
   (lazy-seq
    (cons final (fact (inc n) (*' final n)))))) ; 팩토리얼 연산

(defn npr [n r]
  (let [facts (fact)]
    (if (<= 0 r n)
    (/ (nth facts n) (nth facts (- n r)))
    :invalid-input)))

(defn ncr [n r]
  (let [foo (npr n r)]
    (when-not (= foo :invalid-input)
      (/ foo (nth (fact) r)))))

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
        (map #(-> % (int) (- 33) (modpow key 95) (+ 33) char)) ; ASCII 코드에 맞추기 위해 아스키코드화 후 33 뺀 뒤 RSA 암호화.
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
            (empty? filtered)))) ; 소수 판정 함수 (루트 n보다 작거나 같은 수들로 다 나눠서 한개라도 약수 있나 확인)

(def digits "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ")

(defn to-decimal [n first-base] ; n진법 수를 10진법으로 변환
  (let [k (some->> n (str/upper-case) (mapv str))
        int-first (some-> first-base parse-long)]
    (if (and int-first (seq k) (every? (set (map str (take int-first digits))) (set k)) (<= 2 int-first 36))
      ;int-first, k가 있는지, int-first 진법에서 가능한 문자들 집합에 입력받은 문자열의 집합이 포함되는지, int-first가 진법 범위 내인지 검사
      (let [reversed-k (map #(str/index-of digits %) (reverse k))]
        (->> reversed-k
             (map-indexed #(* (long (.pow (biginteger int-first) %1)) %2))
             (apply +)
             (str)))
      :invalid-input)))

(defn convert-base [n sec-base] ; 10진법 수를 k진법으로 변환
  (let [k (some-> n parse-long)
        int-base (some-> sec-base parse-long)]
    (if (and k int-base (int? k) (<= 2 int-base 36))
      (loop [object (abs k)
             bits '()]
        (if (zero? object)
          (if (empty? bits) 0 (apply str bits))
          (recur (quot object int-base) (conj bits (nth digits (mod object int-base))))))
      :invalid-input)))

(defn differ [vecs] ; 다항함수 미분. x^2 + 2x + 1 -> 2x + 2는 [1 2 1] -> [2 2]
  (let [no0-vecs (vec (drop-while zero? vecs))
        count-no0 (count no0-vecs)]
    (if (and (seq no0-vecs) (every? number? no0-vecs))
      (vec (map-indexed #(* %2 (- count-no0 %1 1)) (butlast no0-vecs)))
      :invalid-input)))

(defn integrate [vecs] ; 다항함수 적분. 2x + 2 -> x^2 + 2x, 3x^2 -> x^3 (적분상수 C는 파싱 과정의 불편함 줄이기 위해 미구현.) 
  ; 위의 경우 각각 표현시 [2 2] -> [1 2 0], [3 0 0] -> [1 0 0 0]
  (let [no0-vecs (vec (drop-while zero? vecs))
        count-no0 (count no0-vecs)]
    (if (and (seq no0-vecs) (every? number? no0-vecs))
      (conj (vec (map-indexed #(/ %2 (- count-no0 %1)) no0-vecs)) 0)
      :invalid-input)))

(def temp-map
  {["c" "k"] #(+ % 273)
   ["k" "c"] #(- % 273)
   ["c" "f"] #(+ (* % 1.8) 32)
   ["f" "c"] #(/ (- % 32) 1.8)
   ["k" "f"] #(+ (* (- % 273) 1.8) 32)
   ["f" "k"] #(+ (/ (- % 32) 1.8) 273)})