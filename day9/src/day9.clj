(ns day9
  (:require
   [clojure.set :as set]
   [clojure.string :as str]))

(defn- read-board [f]
  (->> f
       slurp
       str/split-lines
       (map-indexed (fn [r l] (map-indexed (fn [c e] [[r c] e]) l)))
       (apply concat)
       (into {})))

(defn- is-free? [x] (= x \.))

(defn- calculate-time [board]
  (let [m {\| 2 \- 3 \F 5 \7 7 \L 11 \J 13}]
    (->> board
         (filter #(m (second %)))
         (mapv (fn [[[r c] e]] (* (+ 1 r (* c 1000)) (m e))))
         (reduce +))))

(defn- get-neighbor-tiles [board [r c]]
  {:u (board [(dec r) c] \#)
   :d (board [(inc r) c] \#)
   :l (board [r (dec c)] \#)
   :r (board [r (inc c)] \#)})

(defn- can-fill? [board pos]
  (> (count (remove is-free? (vals (get-neighbor-tiles board pos)))) 1))

(defn- is-fillable? [board pos] (and (is-free? (board pos)) (can-fill? board pos)))

(defn- non-conflicting-neighbors [n only-filled]
  (let [e (if only-filled \. nil)]
    (cond-> #{}
      (contains? (disj #{\. \# \| \7 \J} e) (n :l)) (conj :l)
      (contains? (disj #{\. \# \| \F \L} e) (n :r)) (conj :r)
      (contains? (disj #{\. \# \- \J \L} e) (n :u)) (conj :u)
      (contains? (disj #{\. \# \- \F \7} e) (n :d)) (conj :d))))

(defn- connectable-neighbors [n only-filled]
  (let [e (if only-filled \. nil)]
    (cond-> #{}
      (contains? (disj #{\. \- \L \F} e) (n :l)) (conj :l)
      (contains? (disj #{\. \- \7 \J} e) (n :r)) (conj :r)
      (contains? (disj #{\. \| \7 \F} e) (n :u)) (conj :u)
      (contains? (disj #{\. \| \L \J} e) (n :d)) (conj :d))))

(defn- get-filling1 [board pos]
  (let [n (get-neighbor-tiles board pos)
        block (non-conflicting-neighbors n true)
        conn (connectable-neighbors n true)]
    (if (= 2 (count block))
      [pos ({#{:l :r} \| #{:u :d} \- #{:l :u} \F #{:r :u} \7 #{:l :d} \L #{:r :d} \J} block)]
      (if (= 2 (count conn))
        [pos ({#{:u :d} \| #{:l :r} \- #{:r :d} \F #{:l :d} \7 #{:r :u} \L #{:l :u} \J} conn)]
        nil))))

(defn- get-free-cells [board]
  (set (filter #(is-free? (board %)) (keys board))))

(defn- get-constrained-fillings [board]
  (->> board
       get-free-cells
       (filter #(is-fillable? board %))
       (map #(get-filling1 board %))
       (filter some?)))

(defn- solve1 [board]
  (let [fillings (into {} (get-constrained-fillings board))]
    (if (empty? fillings) board (solve1 (merge board fillings)))))

(defn- get-fillings2 [board cell]
  (when (is-free? (board cell))
    (let [n (get-neighbor-tiles board cell)
          conn (connectable-neighbors n false)
          non-cnflt (non-conflicting-neighbors n false)]
      (cond-> '()
        (and (set/superset? conn #{:u :d}) (set/superset? non-cnflt #{:l :r})) (conj [cell \|])
        (and (set/superset? conn #{:l :r}) (set/superset? non-cnflt #{:u :d})) (conj [cell \-])
        (and (set/superset? conn #{:r :d}) (set/superset? non-cnflt #{:l :u})) (conj [cell \F])
        (and (set/superset? conn #{:l :d}) (set/superset? non-cnflt #{:r :u})) (conj [cell \7])
        (and (set/superset? conn #{:r :u}) (set/superset? non-cnflt #{:l :d})) (conj [cell \L])
        (and (set/superset? conn #{:l :u}) (set/superset? non-cnflt #{:r :d})) (conj [cell \J])))))

(def connects-in-dirs {\| #{:u :d} \- #{:l :r} \F #{:d :r} \7 #{:d :l} \J #{:u :l} \L #{:u :r}})

(defn- get-connected-cells [board [r c :as cell]]
  (let [neighbors (connectable-neighbors (get-neighbor-tiles board cell) true)]
    (cond-> []
      (contains? neighbors :u) (conj [(dec r) c])
      (contains? neighbors :d) (conj [(inc r) c])
      (contains? neighbors :l) (conj [r (dec c)])
      (contains? neighbors :r) (conj [r (inc c)]))))

(defn- find-trace-end [board cell]
  (loop [curr cell prev nil]
    (let [xs (set (get-connected-cells board curr))]
      (if-some [nxt (first (disj xs curr prev))]
        (recur nxt curr)
        curr))))

(defn- is-end-cell? [board [cell _]]
  (let [n (get-neighbor-tiles board cell)
        dirs (connects-in-dirs (board cell))]
    (and (not= (board cell) \#)
         (not (is-free? (board cell)))
         (some #(is-free? (n %)) dirs))))

(defn- get-traces [board]
  (reduce (fn [acc [cell _]]
            (if (contains? acc cell)
              acc
              (let [end-cell (find-trace-end board cell)]
                (assoc acc cell end-cell end-cell cell))))
          {}
          (filter #(is-end-cell? board %) board)))

(defn- creates-cycle? [[nxt _] board traces]
  (let [[n1 n2] (get-connected-cells board nxt)]
    (and (some? n1) (some? n2) (= (traces n1) n2))))

(defn- extend-board [board traces curr]
  (if-some [fillings (seq (get-fillings2 board curr))]
    (let [cycle-group (group-by #(creates-cycle? % (conj board %) traces) fillings)
          cycles (cycle-group true)]
      (if (and (seq cycles)
               (= 2 (count traces))
               (= 1 (count (filter is-free? (vals board)))))
        [[(conj board (first cycles)) nil]]
        (as-> (cycle-group false) v
          (map (fn [[c _]]
                 (let [[n1 n2] (get-connected-cells board c)
                       n1-end (traces n1)
                       n2-end (traces n2)]
                   (cond
                     (and (some? n1) (some? n2)) (-> traces
                                                     (dissoc n1 n2)
                                                     (assoc n1-end n2-end n2-end n1-end))
                     (some? n1) (-> traces
                                    (dissoc n1)
                                    (assoc n1-end c c n1-end))
                     (some? n2) (-> traces
                                    (dissoc n2)
                                    (assoc n2-end c c n2-end))
                     :else (assoc traces curr curr))))
               v)
          (zipmap fillings v)
          (map (fn [[f t]] [(conj board f) t]) v))))
    (if (is-free? (board curr)) [] [[board traces]])))

(defn- solve2-2 [board]
  (let [board1 (solve1 board)
        width (inc (apply max (map first (keys board1))))]
    (->> (for [r (range width) c (range width)] [r c])
         (reduce (fn [acc [r c]] (mapcat (fn [[b t]] (extend-board b t [r c]))
                                         acc))
                 [[board1 (get-traces board1)]])
         (filter #(nil? (second %)))
         ffirst)))

(defn -main [filename]
  (let [board (read-board filename)]
    (println (calculate-time (solve1 board)))
    (println (calculate-time (solve2-2 board)))))
