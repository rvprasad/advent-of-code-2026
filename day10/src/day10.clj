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

(defn- priority-q-add [[p-map e-map] e p]
  (let [p-map'  (if-some [old-p (e-map e)]
                  (let [elements (disj (p-map old-p) e)]
                    (if (empty? elements)
                      (dissoc p-map old-p)
                      (assoc p-map old-p elements)))
                  p-map)]
    [(assoc p-map' p (conj (p-map' p #{}) e)) (assoc e-map e p)]))

(defn- priority-q-get [[p-map e-map]]
  (let [[p elements] (first p-map)
        e (first elements)
        elements' (disj elements e)
        p-map' (if (empty? elements') (dissoc p-map p) (assoc p-map p elements'))]
    [e [p-map' (dissoc e-map e)]]))

(defn- update-g [curr succs open g h maxx]
  (let [new-g-s (inc (g curr maxx))]
    (->> succs
         (filter #(< new-g-s (g % maxx)))
         (reduce (fn [[g' open'] s]
                   [(assoc g' s new-g-s)
                    (priority-q-add open' s [(+ new-g-s (h s)) (h s)])])
                 [g open]))))

(defn- solver2 [grid]
  (let [shelters (vec (sort (filter #(= \S (grid %)) (keys grid))))
        cell-2-distance (bfs grid shelters (zipmap shelters (repeat 0)) 1)
        maxx (count grid)
        h (fn [c] (apply max (map cell-2-distance c)))
        start (vec (sort (find-cells \@ grid)))
        pq [(sorted-map-by (fn [[a b] [c d]] (if (= a c) (- b d) (- a c)))) {}]]
    (loop [open1 (priority-q-add pq start [(h start) (h start)]) g {start 0}]
      (let [[curr open2] (priority-q-get open1)
            succs (neighbors-of2 curr grid)
            [new-g open3] (update-g curr succs open2 g h maxx)]
        (if (= curr shelters)
          (g curr)
          (recur open3 new-g))))))

(defn -main [filename]
  (let [grids (read-grids filename)
        solve (fn [grids solver] (reduce * (map solver grids)))]
    (println (solve grids solver1))
    (println (solve grids solver2))))
