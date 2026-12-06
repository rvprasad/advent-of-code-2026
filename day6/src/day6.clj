(ns day6
  (:require
   [clojure.string :as str]
   [clojure.set :as set]))

(defn- read-grid [f]
  (->> f
       slurp
       str/split-lines
       (map #(str/split % #"[-,]"))
       (mapcat (fn [[n & nodes]] (mapcat (fn [x] [[x n] [n x]]) nodes)))
       (group-by first)
       ((fn [x] (update-vals x #(map second %))))))

(defn- get-frontier [grid steps corner]
  (loop [frontier #{corner} step steps seen #{}]
    (if (zero? step)
      frontier
      (recur (set (remove seen (mapcat #(grid %) frontier)))
             (dec step)
             (set/union seen frontier)))))

(defn- solve-1 [grid]
  (let [steps (inc (/ (count (filter #(= 3 (count %)) (vals grid))) 4))
        corners (filter #(= 2 (count (grid %))) (keys grid))
        frontiers (map #(get-frontier grid steps %) corners)]
    (apply set/intersection frontiers)))

(defn- solve-2 [grid]
  nil)

(defn -main [filename]
  (let [grid (read-grid filename)]
    (println (solve-1 grid))
    (println (solve-2 grid))))
