(ns day2
  (:require
   [clojure.string :as str]))

(defn- read-program [f]
  (->> f
       slurp
       str/trim
       vec))

(defn- solve-1 [program]
  (let [rotate (fn [v n] (vec (concat (drop n v) (take n v))))
        insts (vec "oygbvr")
        dists [1 2 3 4 5 6]
        curr-2-inst-2-dist {\r (zipmap insts dists)
                            \o (zipmap (rotate insts 1) dists)
                            \y (zipmap (rotate insts 2) dists)
                            \g (zipmap (rotate insts 3) dists)
                            \b (zipmap (rotate insts 4) dists)
                            \v (zipmap (rotate insts 5) dists)}
        acc-dist (fn [[dist c] i]
                   [(+ dist (get-in curr-2-inst-2-dist [c i])) i])]
    (first (reduce acc-dist [0 \r] program))))

(defn- solve-2 [program]
  (let [freqs (frequencies program)]
    (->> "rvbgyo"
         vec
         (mapcat #(repeat (get freqs % 0) %))
         solve-1)))

(defn -main [filename]
  (let [program (read-program filename)]
    (println (solve-1 program))
    (println (solve-2 program))))
