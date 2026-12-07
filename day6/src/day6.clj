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
       ((fn [x] (update-vals x #(set (map second %)))))))

(defn- find-an-edge [grid]
  (let [corners (set (filter #(= 2 (count (grid %))) (keys grid)))]
    (loop [[m & _ :as edge] (take 1 corners) seen #{}]
      (let [next-seen (conj seen m)
            n (->> (grid m)
                   (remove next-seen)
                   (filter #(<= (count (grid %)) 3))
                   first)
            edge' (cons n edge)]
        (if (corners n) edge' (recur edge' next-seen))))))

(defn- get-coordinates [grid]
  (let [gen-coords (fn [xs r] (into {} (map-indexed (fn [i e] [e [r i]]) xs)))]
    (loop [edge (find-an-edge grid) coords {} row 0 seen #{}]
      (let [next-coords (merge coords (gen-coords edge row))
            next-seen (set/union seen (set edge))
            next-edge (map #(first (remove next-seen (grid %))) edge)]
        (if (every? nil? next-edge)
          next-coords
          (recur next-edge next-coords (inc row) next-seen))))))

(defn- solve-1 [coords]
  (let [m (/ (apply max (map first (vals coords))) 2)]
    (ffirst (filter (fn [[_ [r c]]] (= m r c)) coords))))

(defn- solve-2 [coords trg-coords node]
  (let [diff-coords (fn [[r1 c1] [r2 c2]] [(- r1 r2) (- c1 c2)])
        diff-anchors (fn [coords]
                       [(diff-coords (coords "1") (coords "2"))
                        (diff-coords (coords "1") (coords "3"))])
        flip #(update-vals % (fn [[r c]] [(- r) c]))
        rotate #(update-vals % (fn [[r c]] [c (- r)]))
        target-diffs (diff-anchors trg-coords)
        transformed-coords (->> coords
                                (iterate rotate)
                                (take 4)
                                (mapcat (fn [x] [x (flip x)]))
                                (filter #(= (diff-anchors %) target-diffs ))
                                first)
        [rd cd] (diff-coords (trg-coords "1") (transformed-coords "1"))
        [r c] (transformed-coords node)]
    [(+ r rd) (+ c cd)]))

(defn -main [filename]
  (let [coords (get-coordinates (read-grid filename))]
    (println (solve-1 coords))
    ;(println (solve-2 coords {"1" [11,20] "2" [10,22] "3" [12,20]} "7"))
    (println (solve-2 coords {"1" [47,30] "2" [29,59] "3" [56,35]} "2026"))))
