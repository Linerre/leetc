(ns algo.lect042.apple-min-bags)

(defn bags1 [apple]
  (cond
    (< apple 0) -1
    (zero? apple) 0
    :else (let [candidates (->> [(bags1 (- apple 8))
                                 (bags1 (- apple 6))]
                                (remove neg?) ; drop impossible branches
                                (map inc))]   ; add one bag
            (if (empty? candidates)
              -1
              (apply min candidates)))))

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
