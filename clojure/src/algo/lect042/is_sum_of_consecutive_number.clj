(ns algo.lect042.is-sum-of-consecutive-number)

(defn is-sum1 [num]
  (boolean
    (some
      (fn [start]
        (loop [sum start
               j   (inc start)]
          (cond (> j num)         false
                (> (+ sum j) num) false ; break
                (= (+ sum j) num) true
                :else             (recur (+ sum j) (inc j)))))
      (range 1 (inc num)))))

(comment (is-sum1 16))                  ;=> false
(comment (is-sum1 12))                  ;=> true

(defn is-sum2 [num]
  (not= (bit-and num (- num 1)) 0))

(comment (is-sum2 16))                  ;=> false
(comment (is-sum2 12))                  ;=> true
