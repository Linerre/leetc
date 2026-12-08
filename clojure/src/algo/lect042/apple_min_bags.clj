(ns algo.lect042.apple-min-bags)

(defn bags1 [apple]
  (cond
    (< apple 0) -1
    (zero? apple) 0
    :else (let [b1 (bags1 (- apple 8))
                b2 (bags1 (- apple 6))]
            (->> [b1 b2]
                 (reduce (fn [s i] (if (neg? i) (conj s i) (conj s (inc i)))) [])
                 (apply max)))))

(comment (bags1 40))

(defn bags2 [apple]
  (cond
    (odd? apple) -1
    (< apple 18) (cond (zero? apple) 0
                       (or (= 6 apple) (= 8 apple)) 1
                       (or (= 12 apple) (= 14 apple) (= 16 apple)) 2
                       :else -1)
    :else (-> apple (- 18) (quot 8) (+ 3))))

(comment (bags2 40))
(comment
  (let [a 100]
    (= (bags1 a) (bags2 a))))
