(ns day10
  (:require
   [clojure.pprint :as prn]
   [clojure.set :as set]
   [clojure.string :as str]))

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

(defn- spy [a b] (do (println a) (prn/pprint b) b))

(defn- neighbors-of1 [[r c] grid]
  (filter #(contains? #{\S \.} (grid %))
          [[(dec r) c] [(inc r) c] [r (dec c)] [r (inc c)]]))

(defn- update-distances [distances nodes dist]
  (reduce (fn [m k] (assoc m k (min (m k dist) dist))) distances nodes))

(defn- bfs [grid currs distances dist]
  (let [succs (->> currs
                   (mapcat #(neighbors-of1 % grid))
                   (filter #(contains? #{\S \.} (grid %)))
                   (remove #(contains? distances %)))]
    (if (empty? succs)
      distances
      (bfs grid succs (update-distances distances succs dist) (inc dist)))))

(defn- find-cells [c grid] (map first (filter #(= (second %) c) grid)))

(defn- solver1 [grid]
  (let [starts (find-cells \@ grid)
        init-distances (into {} (zipmap starts (repeat 0)))
        distances (bfs grid starts {} 1)]
    (reduce + (map distances (find-cells \S grid)))))

(defn- neighbors-of2 [state grid]
  (->> [[(- 1) 0] [1 0] [0 (- 1)] [0 1]]
       (map (fn [[rd cd]]
              (map (fn [[r c]]
                     [[r c] [(+ r rd) (+ c cd)]]) state)))
       (map #(map (fn [[oc nc]] (if (= \# (grid nc)) oc nc)) %))
       set))

(defn- solver2 [grid]
  (let [start (vec (sort (find-cells \@ grid)))
        shelters (vec (sort (filter #(= \S (grid %)) (keys grid))))]
    (loop [currs [start] seen #{} dist 1]
      (let [succs (->> currs
                       (mapcat #(neighbors-of2 % grid))
                       (remove #(contains? seen %))
                       set)]
        (if (zero? (rem dist 5)) (println (count succs) (count seen) dist))
        (if (some #(= shelters %) succs)
          (do (println "Found!" dist) 
              dist)
          (recur succs (set/union seen succs) (inc dist)))))))

(defn -main [filename]
  (let [grids (read-grids filename)
        solve (fn [grids solver] (reduce * (map solver grids)))]
    (println (solve grids solver1))
    (println (solve grids solver2))))
