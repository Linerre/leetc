(ns algo.lect039.count-atoms
  (:require [clojure.string :as string]))

(defn collect [atoms sub ele cnt]
  (let [factor (if (zero? cnt) 1 cnt)
        atoms  (if (string/blank? ele)
                 atoms
                 (update atoms ele (fnil + 0) factor))]
    (reduce (fn [ret [k v]]
              (update ret k (fnil + 0) (* v factor)))
            atoms
            sub)))

(defn parse [cs]
  (loop [[c & more] cs, cnt 0, ele "", atoms {}, sub {}]
    (cond
      ;; exit loop
      (or (nil? c) (= c \)))
      [(collect atoms sub ele cnt) more]

      ;; merge
      (or (Character/isUpperCase c) (= c \())
      (let [new-atoms (collect atoms sub ele cnt)]
        (if (Character/isUpperCase c)
          (recur more 0 (str c) new-atoms {})
          (let [[sub-map rest] (parse more)]
            (recur rest 0 "" new-atoms sub-map))))
      
      ;; keep building ele
      (Character/isLowerCase c)
      (recur more cnt (str ele c) atoms sub)
      
      :else
      (recur more (+ (* 10 cnt) (Character/digit c 10)) ele atoms sub))))

(defn count-atoms [s]
  (->> s
       parse
       first
       (into (sorted-map))
       (reduce-kv (fn [acc k v] (str acc k (when (not= v 1) v))) "")))

(comment (count-atoms "Mg(OH)2"))       ;=> H2MgO2
(comment (count-atoms "K4(ON(SO3)2)2")) ;=> K4N2O14S4

