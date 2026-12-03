(ns advent-of-code.2026.03
  (:require [advent-of-code.utils :as u]
            [advent-of-code.points :as p]))

(def path (u/get-input 2026 3))
(def tpath (u/test-path 2026 3))

(defn part1 [path]
  (let [input     (u/read-file-list path vec)
        grid      (p/->grid input)
        width     (count (first input))
        height    (count input)
        trees     (->> (keep (fn [[coord v]] (when (= v \#) coord)) grid)
                       set)]
    (reduce (fn [acc [r c]]
              (reduce (fn [acc1 radius]
                        (cond-> acc1
                          (and (trees [(+ r radius) c])
                               (trees [r (+ c radius)])
                               (trees [(+ r radius) (+ c radius)]))
                          inc))
                      acc
                      (range 1 (min (- height r) (- width c))))) 0 trees)))

(comment
  (part1 tpath)
  (part1 path)

  (let [input  (u/read-file-list path vec)
        grid   (p/->grid input)
        width  (count (first input))
        height (count input)
        trees  (->> (keep (fn [[coord v]] (when (= v \#) coord)) grid)
                    sort)
        tree-set (set trees)]
    (loop [[[r c :as h] & t] trees
           count             0]
      (if (nil? h)
        count
        (let [c (reduce (fn [acc [a b]]
                          (let [ar (- a r)
                                bc (- b c)]
                            (cond-> acc
                              (and (tree-set []))
                              inc)))
                        0 t)]
          ))))

  )