(ns day10
  (:require
   [clojure.string :as str]))

(defn- read-grids [f]
  (let [process-row #(map-indexed (fn [c e] [[%1 c] e]) %2)
        process-grid (fn [row] (->> row
                                    (map-indexed process-row)
                                    (apply concat)
                                    (remove (fn [[_ e]] (= \# e)))
                                    (into {})))]
    (->> (slurp f)
         str/split-lines
         (partition-by count)
         (map process-grid)
         (remove empty?)
         vec)))

(defn- neighbors-of [[r c]] [[(dec r) c] [(inc r) c] [r (dec c)] [r (inc c)]])

(defn- update-distances [distances nodes dist]
  (reduce (fn [m k] (assoc m k (min (m k dist) dist))) distances nodes))

(defn- bfs [grid currs distances dist]
  (let [succs (->> currs
                   (mapcat #(filter grid (neighbors-of %)))
                   (remove #(contains? distances %)))]
    (if (seq succs)
      (bfs grid succs (update-distances distances succs dist) (inc dist))
      distances)))

(defn- find-cells [c grid] (map first (filter #(= (second %) c) grid)))

(defn- solver1 [grid]
  (let [starts (find-cells \S grid)
        init-distances (into {} (zipmap starts (repeat 0)))
        distances (bfs grid starts init-distances 1)]
    (reduce + (map distances (find-cells \@ grid)))))

(defn- priority-q-add [[p-map e-map] e p]
  (let [p-map' (if-some [old-p (e-map e)]
                 (let [elements (disj (p-map old-p) e)]
                   (if (empty? elements)
                     (dissoc p-map old-p)
                     (assoc p-map old-p elements)))
                 p-map)]
    [(assoc p-map' p (conj (p-map' p #{}) e)) (assoc e-map e p)]))

(defn- priority-q-get [[p-map e-map]]
  (let [[p elements] (first p-map)
        e (first elements)
        elements' (rest elements)
        p-map' (if (empty? elements')
                 (dissoc p-map p)
                 (assoc p-map p elements'))]
    [e [p-map' (dissoc e-map e)]]))

(defn- priority [a b] (+ b (* a 100)))

(defn- update-g [open g h maxx neighors-of]
  (let [[fat-cell open'] (priority-q-get open)
        new-g-s (inc (g fat-cell maxx))]
    (->> (neighors-of fat-cell)
         (filter #(< new-g-s (g % maxx)))
         (reduce (fn [[g' open''] s]
                   (let [hs (h s)]
                     [(assoc g' s new-g-s)
                      (priority-q-add open'' s (priority (+ new-g-s hs) hs))]))
                 [g open'])
         (vector fat-cell))))

(defn- solver2 [grid]
  (let [shelters (sort-by second (find-cells \S grid))
        cell-2-distance (bfs grid shelters (zipmap shelters (repeat 0)) 1)
        h (fn [c] (apply max (map cell-2-distance c)))
        helper (memoize (fn [c] (map #(if (grid %) % c) (neighbors-of c))))
        neighbors-of-fat-cell #(apply map vector (map helper %))
        maxx (count grid)
        start (sort-by second (find-cells \@ grid))
        pq [(sorted-map) {}]]
    (loop [open (priority-q-add pq start (priority (h start) (h start)))
           g {start 0}]
      (let [[curr [new-g open']] (update-g open g h maxx neighbors-of-fat-cell)]
        (if (= curr shelters)
          (g curr)
          (recur open' new-g))))))

(defn -main [filename]
  (let [grids (read-grids filename)
        solve (fn [grids solver] (reduce * (map solver grids)))]
    (println (solve grids solver1))
    (println (solve grids solver2))))
