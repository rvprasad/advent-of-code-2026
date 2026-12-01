(ns day1
  (:require
   [clojure.string :as str]))

(defn- read-ids [f]
  (->> f
       slurp
       str/split-lines
       (mapv Integer/parseInt)))

(defn- solve [ids taker]
  (->> ids
       frequencies
       (sort-by second)
       taker
       (map first)
       (reduce *)))

(defn -main [filename]
  (let [ids (read-ids filename)]
    (println (solve ids #(take-last 3 %)))
    (println (solve ids #(take 3 %)))))
