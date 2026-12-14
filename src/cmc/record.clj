(ns cmc.record
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]))

(def record-path (io/file (System/getProperty "user.home") ".results.edn")) ; OS, 실행 파일 경로 상관없이 잘 실행되도록.

(defn record-load []
  (if (.exists record-path)
    (or (edn/read-string (slurp record-path)) '())
    '())) ; 파일 읽어오기

(def history-atom (atom (record-load))) ; 기록 출력 및 ans 저장용 atom.

(defn record-add! [cmd result]
  (swap! history-atom conj {:command cmd :result result})) ; 유효한 명령어 입력때마다 atom 변경.

(add-watch history-atom :auto-save
           (fn [_key _ref _old-state new-state]
             (spit record-path (pr-str new-state)))) ; atom값 바뀌는 즉시 기록 파일에 업데이트.