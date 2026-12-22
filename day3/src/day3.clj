(ns day3
  (:require
   [clojure.string :as str]))

(defn- read-grid [f]
  (->> f
       slurp
       str/split-lines
       (map str/trim)
       (map-indexed #(map-indexed (fn [c e] [%1 c e]) %2))
       (apply concat)))

(defn- solve [positions square?]
  (let [sorted (sort positions)]
    (->> sorted
         (map-indexed
          (fn [i [r1 c1]]
            (->> sorted
                 (drop (inc i))
                 (filter
                  (fn [[r2 c2]]
                    (and (<= c1 c2) (square? r1 c1 r2 c2 positions)))))))
         (map count)
         (reduce +))))

(defn- square-1? [r1 c1 r2 c2 positions]
  (and (= (- r2 r1) (- c2 c1)) (positions [r1 c2]) (positions [r2 c1])))

(defn- square-2? [r1 c1 r2 c2 positions]
  (let [dr (- r2 r1)
        dc (- c2 c1)]
    (and (< r1 r2)
         (contains? positions [(+ r2 dc) (- c2 dr)])
         (contains? positions [(+ r1 dc) (- c1 dr)]))))

(defn -main [filename]
  (let [positions (->> (read-grid filename)
                       (filter #(= \# (last %)))
                       (map (fn [[r c _]] [r c]))
                       set)]
    (println (solve positions square-1?))
    (println (solve positions square-2?))))
