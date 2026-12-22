(ns day10
  (:require [clojure.string :as str]))

(defn- read-grids [f]
  (let [process-row #(map-indexed (fn [c e] [[%1 c] e]) %2)
        process-grid (fn [row] (->> row
                                    (map-indexed process-row)
                                    (apply concat)
                                    (into {})))]
    (->> (slurp f)
         str/split-lines
         (partition-by count)
         (map process-grid)
         (remove empty?)
         vec)))

(defn- neighbors-of1 [[r c] grid]
  (filter #(not= \# (grid %))
          [[(dec r) c] [(inc r) c] [r (dec c)] [r (inc c)]]))

(defn- update-distances [distances nodes dist]
  (reduce (fn [m k] (assoc m k (min (m k dist) dist))) distances nodes))

(defn- bfs [grid currs distances dist]
  (let [succs (->> currs
                   (mapcat #(neighbors-of1 % grid))
                   (remove #(contains? distances %)))]
    (if (empty? succs)
      distances
      (bfs grid succs (update-distances distances succs dist) (inc dist)))))

(defn- find-cells [c grid] (map first (filter #(= (second %) c) grid)))

(defn- solver1 [grid]
  (let [starts (find-cells \S grid)
        init-distances (into {} (zipmap starts (repeat 0)))
        distances (bfs grid starts init-distances 1)]
    (reduce + (map distances (find-cells \@ grid)))))

(defn- neighbors-of2 [state grid]
  (->> [[(- 1) 0] [1 0] [0 (- 1)] [0 1]]
       (map (fn [[rd cd]]
              (map (fn [[r c :as n]]
                     (let [new-n [(+ r rd) (+ c cd)]]
                       (if (= \# (grid new-n)) n new-n)))
                   state)))
       distinct))

(defn- priority-q-get [pq]
  (let [[p elements] (first pq)
        e (first elements)]
    (if (<= (count elements) 1)
      [e (dissoc pq p)]
      [e (assoc pq p (disj elements e))])))

(defn- priority-q-add [pq e p old-p]
  (let [pq1 (assoc pq p (conj (pq p #{}) e))]
    (if (contains? pq1 old-p)
      (assoc pq1 old-p (disj (pq1 old-p) e))
      pq1)))

(defn- update-g-and-f [curr succs open g f h maxx]
  (let [new-g-s (inc (g curr))
        affected (filter #(< new-g-s (g % maxx)) succs)]
    (if (empty? affected)
      [g f open]
      (let [new-f (apply assoc f (interleave affected
                                             (map #(+ new-g-s (h %)) affected)))]
        [(apply assoc g (interleave affected (repeat new-g-s)))
         new-f
         (reduce #(priority-q-add %1 %2 (new-f %2) (f %2)) open affected)]))))

(defn- solver2 [grid]
  (let [shelters (vec (sort (filter #(= \S (grid %)) (keys grid))))
        cell-2-distance (bfs grid 
                             shelters 
                             (into {} (zipmap shelters (repeat 0))) 1)
        maxx (count grid)
        h (fn [c] (apply max (map cell-2-distance c)))
        start (vec (sort (find-cells \@ grid)))]
    (loop [open1 (sorted-map (h start) #{start}) g {start 0} f {start (h start)}]
      (let [[curr open2] (priority-q-get open1)
            succs (neighbors-of2 curr grid)
            [new-g new-f open3] (update-g-and-f curr succs open2 g f h maxx)]
        (if (= curr shelters)
          (g curr)
          (recur open3 new-g new-f))))))

(defn -main [filename]
  (let [grids (read-grids filename)
        solve (fn [grids solver] (reduce * (map solver grids)))]
    (println (solve grids solver1))
    (println (solve grids solver2))))
