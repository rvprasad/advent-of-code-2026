(ns day9
  (:require
   [clojure.math :as math]
   [clojure.string :as str]))

(defn- read-board [f]
  (->> f
       slurp
       str/split-lines
       (map-indexed (fn [r l] (map-indexed (fn [c e] [[r c] e]) l)))
       (apply concat)
       (into {})))

(defn- isFree? [e] (= e \.))

(defn- get-neighbors [board [r c]]
  {:u (board [(dec r) c])
   :d (board [(inc r) c])
   :l (board [r (dec c)])
   :r (board [r (inc c)])})

(defn- can-fill? [board pos]
  (> (count (remove isFree? (vals (get-neighbors board pos)))) 1))

(defn- is-fillable? [board pos]
  (and (isFree? (board pos)) (can-fill? board pos)))

(defn- get-filling [board pos]
  (let [n (get-neighbors board pos)]
    (cond-> []
      (or (and (contains? #{nil \# \| \7 \J} (n :l))
               (contains? #{nil \# \| \F \L} (n :r)))
          (and (contains? #{\| \7 \F} (n :u))
               (contains? #{\| \L \J} (n :d)))) (conj [pos \|])
      (or (and (contains? #{nil \# \- \J \L} (n :u))
               (contains? #{nil \# \- \F \7} (n :d)))
          (and (contains? #{\- \L \F} (n :l))
               (contains? #{\- \7 \J} (n :r)))) (conj [pos \-])
      (or (and (contains? #{nil \# \- \J \L} (n :u))
               (contains? #{nil \# \| \J \7} (n :l)))
          (and (contains? #{\| \L \J} (n :d))
               (contains? #{\- \7 \J} (n :r)))) (conj [pos \F])
      (or (and (contains? #{nil \# \- \J \L} (n :u))
               (contains? #{nil \# \| \F \L} (n :r)))
          (and (contains? #{\| \L \J} (n :d))
               (contains? #{\- \L \F} (n :l)))) (conj [pos \7])
      (or (and (contains? #{nil \# \- \F \7} (n :d))
               (contains? #{nil \# \| \J \7} (n :l)))
          (and (contains? #{\| \F \7} (n :u))
               (contains? #{\- \J \7} (n :r)))) (conj [pos \L])
      (or (and (contains? #{nil \# \- \F \7} (n :d))
               (contains? #{nil \# \| \F \L} (n :r)))
          (and (contains? #{\| \F \7} (n :u))
               (contains? #{\- \F \L} (n :l)))) (conj [pos \J]))))

(defn- print-board [board]
  (let [t (inc (apply max (map first (keys board))))]
    (->> (range t)
         (mapv (fn [r] (println (str/join (map #(board [r %]) (range t)))))))))

(defn- calculate-time [board]
  (print-board board)
  (->> board
       (remove #(or (isFree? (second %)) (= (second %) \#)))
       (reduce (fn [acc [[r c] e]]
                 (+ acc
                    (* (+ 1 r (* c 1000))
                       (case e
                         \| 2
                         \- 3
                         \F 5
                         \7 7
                         \L 11
                         \J 13))))
               0)))

(defn- solve [board]
  (let [fillings (->> board
                      keys
                      (filter #(is-fillable? board %))
                      (map #(get-filling board %))
                      (filter #(= (count %) 1))
                      (apply concat))]
    (if (seq fillings)
      (solve (merge board (into {} fillings)))
      (calculate-time board))))

(defn -main [filename]
  (let [board (read-board filename)]
    (println (solve board))))
