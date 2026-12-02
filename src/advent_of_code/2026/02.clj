(ns advent-of-code.2026.02
  (:require [advent-of-code.utils :as u]))

(def path (u/get-input 2026 2))
(def tpath (u/test-path 2026 2))

(def indexes {\r 0
              \o 1
              \y 2
              \g 3
              \b 4
              \v 5})

(defn dist [a b]
  (let [calc (mod (- 6 (- a b)) 6)]
    (if (= 0 calc) 6 calc)))

(defn part1 [path]
  (->> (u/read-file-line path vec)
       (map indexes)
       (reduce (fn [acc goal] (+ acc (dist (mod acc 6) goal))))))

(defn find-farthest-waypoint [curr program]
  (->> (map #(vector % (dist curr %)) (keys program))
       (apply max-key second)))

(defn part2 [path]
  (loop [program (->> (u/read-file-line path frequencies)
                      (map (fn [[k v]] [(indexes k) v]))
                      (into {}))
         curr    0]
    (if (empty? program)
      curr
      (let [[k dist] (find-farthest-waypoint (mod curr 6) program)]
        (recur (if (> (get program k) 1)
                 (update program k dec)
                 (dissoc program k))
               (+ curr dist))))))

(comment
  (part1 path)
  (part2 path))
