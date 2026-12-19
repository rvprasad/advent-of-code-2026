(ns day12
  (:require
   [clojure.math :as math]
   [clojure.set :as set]
   [clojure.string :as str]))

(defn- find-doors [grid]
  [[0 (.indexOf (first grid) \.)]
   [(dec (count grid)) (.indexOf (last grid) \.)]
   [(.indexOf (mapv first grid) \.) 0]
   [(.indexOf (mapv last grid) \.) (dec (count (first grid)))]])

(defn- neighbors-of [[r c]] [[(dec r) c] [(inc r) c] [r (dec c)] [r (inc c)]])

(defn- find-path-to-doors [s grid doors]
  (let [empty-neighbors #(->> (neighbors-of %)
                              (filter (fn [[r c]] (= \. (get (get grid r []) c))))
                              set)]
    (loop [currs #{s} visited #{s} dist 1 door-to-dist {}]
      (if (empty? currs)
        door-to-dist
        (let [succs (->> currs
                         (mapcat #(empty-neighbors %))
                         (remove visited)
                         set)
              door-to-dist' (merge door-to-dist
                                   (zipmap (filter doors succs) (repeat dist)))]
          (recur succs (set/union visited currs) (inc dist) door-to-dist'))))))

(defn- read-rooms [f]
  (let [to-grid (fn [lines] (mapv vec (str/split-lines
                                       (str/trim-newline lines))))
        paths-in (fn [grid]
                   (let [doors (set (find-doors grid))]
                     (->> doors
                          (map (fn [d] [d (find-path-to-doors d grid doors)]))
                          (remove #(empty? (second %)))
                          (into {}))))]
    (->> (slurp f)
         (re-seq #"Room (\w):\s+([\d\w\n]+)\n([#\.\n]+)\s*")
         (map #(drop 1 %))
         (map (fn [[room rm mm]]
                [(first room) {:recursive (to-grid rm)
                               :paths (paths-in (to-grid mm))}]))
         (into {}))))

(defn- translate [paths org-r org-c]
  (let [f (fn [[r c]] [(+ r org-r) (+ c org-c)])]
    (reduce-kv (fn [acc k v] (assoc acc (f k) (update-keys v f))) {} paths)))

(defn- translate-paths [paths-matrix width]
  (map-indexed
   (fn [r row]
     (map-indexed (fn [c paths] (translate paths (* r width) (* c width))) row))
   paths-matrix))

(defn- extended-paths-from [src paths]
  (let [extend-path-from (fn [[s l1]]
                           (->> s
                                neighbors-of
                                (filter #(contains? paths %))
                                (mapcat (fn [n]
                                          (map (fn [[t l2]] [t (+ l1 l2 1)])
                                               (paths n))))))]
    (loop [[[n l :as curr] & others] (seq (paths src)) visited #{src} trgs {}]
      (if (nil? curr)
        trgs
        (if (contains? visited n)
          (recur others visited trgs)
          (let [succs (extend-path-from curr)]
            (recur (concat others succs)
                   (conj visited n)
                   (if (empty? succs) (assoc trgs n l) trgs))))))))

(defn- combine-paths [paths width]
  (let [edge #{0 (dec width)}
        on-edge? #(some edge %)
        merged-paths (apply merge (apply concat paths))]
    (->> merged-paths
         (filter #(on-edge? (first %)))
         (map (fn [[s _]] [s (extended-paths-from s merged-paths)]))
         (map (fn [[s trgs]] [s (filter #(on-edge? (first %)) trgs)]))
         (remove #(empty? (second %)))
         (map (fn [[f s]] [f (into {} s)]))
         (into {}))))

(def do-expansion
  (memoize
   (fn [room-name num-recs rooms]
     (let [room (rooms room-name)
           rec-mode (room :recursive)
           expander (if (zero? num-recs)
                      (fn [row] (map #(get-in rooms [% :paths]) row))
                      (fn [row] (map #(do-expansion % (dec num-recs) rooms) row)))
           paths-matrix (map expander rec-mode)
           room-width (count rec-mode)
           expanded-cell-width (long (math/pow room-width (inc num-recs)))
           translated-paths (translate-paths paths-matrix expanded-cell-width)]
       (combine-paths translated-paths (* expanded-cell-width room-width))))))

(defn- solve [rooms room num-rec-expansions]
  (let [max-cols (dec (long (math/pow (count (get-in rooms [\T :recursive]))
                                      (+ num-rec-expansions 2))))]
    (->> (do-expansion room num-rec-expansions rooms)
         (mapcat (fn [[s m]] (map (fn [[t l]] [s t l]) m)))
         (filter (fn [[[_ b] [_ d] _]] (and (zero? b) (= max-cols d))))
         (sort-by #(nth % 2))
         first
         last)))

(defn -main [filename]
  (let [rooms (read-rooms filename)]
    (println (solve rooms \T 8))))
