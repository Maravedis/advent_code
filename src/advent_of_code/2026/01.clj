(ns advent-of-code.2026.01
  (:require [advent-of-code.utils :as u]))


(def path (u/get-input 2026 1))
(def tpath (u/test-path 2026 1))

(defn solve [path ord]
  (->> (u/read-file-list path parse-long)
       (frequencies)
       (sort-by second ord)
       (take 3)
       (map first)
       (apply *)))

(comment
  (solve tpath >)
  (solve path >)
  (solve tpath <)
  (solve path <)
  )

