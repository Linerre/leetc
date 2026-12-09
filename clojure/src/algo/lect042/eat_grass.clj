(ns algo.lect042.eat-grass)

(defn eat1 [grass, me]
  (let [opp (if (= me "A") "B" "A")]
    (if (< grass 5)
      (if (or (= grass 0) (= grass 2)) opp me)
      (loop [pick 1
             rest grass]
        (if (< pick rest)
          (if (= (eat1 (- rest pick) opp) me) me (recur (* pick 4) rest))
          opp)))))

(comment (eat1 10 "A"))                 ;=> "B"
(comment (eat1 11 "A"))                 ;=> "A"
(comment (eat1 18 "A"))                 ;=> "A"
(comment (eat1 19 "A"))                 ;=> "A"
(comment (eat1 20 "A"))                 ;=> "B"

(defn eat2 [grass]
  (if (or (= (rem grass 5) 0)
          (= (rem grass 5) 2))
    "B"
    "A"))

(comment (eat2 10))                 ;=> "B"
(comment (eat2 11))                 ;=> "A"
(comment (eat2 18))                 ;=> "A"
(comment (eat2 19))                 ;=> "A"
(comment (eat2 20))                 ;=> "B"
