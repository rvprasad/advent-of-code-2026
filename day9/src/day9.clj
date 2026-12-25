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

(defn- neighboring-tiles-of [board [r c]]
  {:u (board [(dec r) c] \#)
   :d (board [(inc r) c] \#)
   :l (board [r (dec c)] \#)
   :r (board [r (inc c)] \#)})

(defn- is-fillable? [board pos]
  (and (is-free? (board pos))
       (seq (remove is-free? (vals (neighboring-tiles-of board pos))))))

(defn- non-conflicting-neighbors-of [n only-filled]
  (let [e (if only-filled nil \.)]
    (cond-> #{}
      (str/index-of (str "#|7J" e) (n :l)) (conj :l)
      (str/index-of (str "#|FL" e) (n :r)) (conj :r)
      (str/index-of (str "#-JL" e) (n :u)) (conj :u)
      (str/index-of (str "#-F7" e) (n :d)) (conj :d))))

(defn- connectable-neighbors-of [n only-filled]
  (let [e (if only-filled nil \.)]
    (cond-> #{}
      (str/index-of (str "-LF" e) (n :l)) (conj :l)
      (str/index-of (str "-7J" e) (n :r)) (conj :r)
      (str/index-of (str "|7F" e) (n :u)) (conj :u)
      (str/index-of (str "|LJ" e) (n :d)) (conj :d))))

(defn- fillings-for-part1 [board pos]
  (let [n (neighboring-tiles-of board pos)
        block (non-conflicting-neighbors-of n true)
        conn (connectable-neighbors-of n true)]
    (if (= 2 (count block))
      [pos ({#{:l :r} \| #{:u :d} \- #{:l :u} \F #{:r :u} \7 #{:l :d}
             \L #{:r :d} \J}
            block)]
      (if (= 2 (count conn))
        [pos ({#{:u :d} \| #{:l :r} \- #{:r :d} \F #{:l :d} \7 #{:r :u}
               \L #{:l :u} \J}
              conn)]
        nil))))

(defn- solve1 [board]
  (let [fillings (->> (keys board)
                      (filter #(is-fillable? board %))
                      (map #(fillings-for-part1 board %))
                      (filter some?)
                      (into {}))]
    (if (empty? fillings) board (solve1 (merge board fillings)))))

(defn- fillings-for-part2 [board cell]
  (when (is-free? (board cell))
    (let [n (neighboring-tiles-of board cell)
          connecting (connectable-neighbors-of n false)
          non-conflicting (non-conflicting-neighbors-of n false)
          helper #(and (set/superset? connecting %1)
                       (set/superset? non-conflicting %2))]
      (cond-> '()
        (helper #{:u :d} #{:l :r}) (conj [cell \|])
        (helper #{:l :r} #{:u :d}) (conj [cell \-])
        (helper #{:r :d} #{:l :u}) (conj [cell \F])
        (helper #{:l :d} #{:r :u}) (conj [cell \7])
        (helper #{:r :u} #{:l :d}) (conj [cell \L])
        (helper #{:l :u} #{:r :d}) (conj [cell \J])))))

(defn- connected-cells-of [board [r c :as cell]]
  (let [neighbors (connectable-neighbors-of (neighboring-tiles-of board cell)
                                            true)]
    (cond-> []
      (contains? neighbors :u) (conj [(dec r) c])
      (contains? neighbors :d) (conj [(inc r) c])
      (contains? neighbors :l) (conj [r (dec c)])
      (contains? neighbors :r) (conj [r (inc c)]))))

(defn- find-trace-end [board cell]
  (loop [curr cell prev nil]
    (let [xs (set (connected-cells-of board curr))]
      (if-some [nxt (first (disj xs curr prev))]
        (recur nxt curr)
        curr))))

(defn- is-end-cell? [board [cell e]]
  (let [dirs ({\| #{:u :d} \- #{:l :r} \F #{:d :r} \7 #{:d :l} \J #{:u :l}
               \L #{:u :r}} e)
        n (neighboring-tiles-of board cell)]
    (and (not= e \#) (not (is-free? e)) (some #(is-free? (n %)) dirs))))

(defn- calculate-traces-in [board]
  (persistent!
   (reduce (fn [acc [cell _]]
             (if (contains? acc cell)
               acc
               (let [end-cell (find-trace-end board cell)]
                 (assoc! acc cell end-cell end-cell cell))))
           (transient {})
           (filter #(is-end-cell? board %) board))))

(defn- creates-cycle? [[nxt _] board traces]
  (let [[n1 n2] (connected-cells-of board nxt)]
    (and (some? n1) (some? n2) (= (traces n1) n2))))

(defn- extend-board [board traces curr]
  (if-some [fillings (seq (fillings-for-part2 board curr))]
    (let [cycle-group (group-by #(creates-cycle? % (conj board %) traces)
                                fillings)
          cycles (cycle-group true)]
      (if (and (seq cycles)
               (= 2 (count traces))
               (= 1 (count (filter is-free? (vals board)))))
        [[(conj board (first cycles)) nil]]
        (->> (cycle-group false)
             (map (fn [[c _]]
                    (let [connected (connected-cells-of board c)]
                      (case (count connected)
                        2 (let [[n1 n2] connected
                                n1-end (traces n1)
                                n2-end (traces n2)]
                            (-> traces
                                (dissoc n1 n2)
                                (assoc n1-end n2-end n2-end n1-end)))
                        1 (let [n (first connected)
                                n-end (traces n)]
                            (-> traces
                                (dissoc n)
                                (assoc n-end c c n-end)))
                        0 (assoc traces curr curr)))))
             (zipmap fillings)
             (map (fn [[f t]] [(conj board f) t])))))
    (if (is-free? (board curr)) [] [[board traces]])))

(defn- solve2 [board]
  (let [width (inc (apply max (map first (keys board))))]
    (->> (for [r (range width) c (range width)] [r c])
         (reduce #(mapcat (fn [[b t]] (extend-board b t %2)) %1)
                 [[board (calculate-traces-in board)]])
         (filter #(empty? (second %)))
         ffirst)))

(defn -main [filename]
  (let [board (read-board filename)
        board1 (solve1 board)]
    (println (calculate-time board1))
    (println (calculate-time (solve2 board1)))))
