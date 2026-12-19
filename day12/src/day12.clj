(ns day12
  (:require
   [clojure.pprint :as prn]
   [clojure.set :as set]
   [clojure.string :as str]))

(defn- neighbors-of [[r c] grid]
  (cond-> #{}
    (= \. (get (get grid (dec r) []) c)) (conj [(dec r) c])
    (= \. (get (get grid (inc r) []) c)) (conj [(inc r) c])
    (= \. (get (get grid r []) (dec c))) (conj [r (dec c)])
    (= \. (get (get grid r []) (inc c))) (conj [r (inc c)])))

(defn- find-path-to-doors [d grid doors]
  (loop [currs #{d} visited #{} dist 0 door-to-dist {}]
    (if (empty? currs)
      (dissoc door-to-dist d)
      (let [succs (set (mapcat #(neighbors-of % grid) currs))]
        (recur (set/difference succs visited)
               (set/union visited (set currs))
               (inc dist)
               (merge door-to-dist (into {}
                                         (map (fn [d] [d dist])
                                              (filter currs doors)))))))))

(defn- find-doors [grid]
  [[0 (.indexOf (mapv first grid) \.)]
   [(dec (count grid)) (.indexOf (mapv last grid) \.)]
   [(.indexOf (mapv first grid) \.) 0]
   [(.indexOf (mapv last grid) \.) (dec (count (first grid)))]])

(defn- read-schemas [f]
  (let [to-grid (fn [lines] (mapv vec (str/split-lines
                                       (str/trim-newline lines))))
        paths-in (fn [grid]
                   (let [doors (find-doors grid)]
                     (->> doors
                          (map (fn [d] [d (find-path-to-doors d grid doors)]))
                          (remove #(empty? (second %)))
                          (into {}))))]
    (->> (slurp f)
         (re-seq #"Room (\w):\s+([\d\w\n]+)\n([#\.\n]+)\s*")
         (map #(drop 1 %))
         (map (fn [[room rm mm]]
                {:room (first room)
                 :recursive (to-grid rm)
                 :mundane (paths-in (to-grid mm))})))))

(defn- solve [schemas]
  (prn/pprint schemas))

(defn -main [filename]
  (println (solve (read-schemas filename))))
