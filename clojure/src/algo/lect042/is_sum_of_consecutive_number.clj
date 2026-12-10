(ns algo.lect042.is-sum-of-consecutive-number)

(defn is-sum1 [num]
  (reduce (fn [_ i]
            (loop [sum i
                   j (inc i)]
              (if (<= j num)
                (cond (> (+ sum j) num) false
                      (= (+ sum j) num) true
                      :else (recur (+ sum j) (inc i)))
                false)))
          (take num (range 1 (inc num)))))

(comment (is-sum1 12))
