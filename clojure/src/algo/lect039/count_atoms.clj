(ns algo.lect039.count-atoms
  (:require [clojure.string :as string]))

(defn collect [atoms sub ele cnt]
  (let [factor (if (zero? cnt) 1 cnt)]
    (cond
      (not (string/blank? ele)) (update atoms ele (fnil + 0) factor)
      (seq sub) (reduce (fn [ret [k v]] (update ret k + (get ret k 0) (* v factor)))
                        atoms
                        sub))))

(defn parse [cs]
  (loop [[c & more] cs, cnt 0, ele "", atoms {}, sub {}]
    (cond
      ;; exit loop
      (or (nil? c) (= c \)))
      {:atoms (collect atoms sub ele cnt) :sub {}}

      ;; merge
      (or (Character/isUpperCase c) (= c \())
      (if (Character/isUpperCase c)
        (recur more 0 (str ele c) (collect atoms sub ele cnt) {})
        (let [{:keys [atoms sub]} (parse more)]
          (recur more 0 "" atoms sub)))

      ;; keep building ele
      (Character/isLowerCase c)
      (recur more cnt (str ele c) atoms sub)
      
      :else
      (recur more (+ (* 10 cnt) (Character/digit c 10)) ele atoms sub))))

(defn count-atoms [s]
  (:atoms (parse s)))

(comment (count-atoms "Mg(OH)2"))

