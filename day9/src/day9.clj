(ns day9
  (:require
   [medley.core :as medley]
   [clojure.string :as str]))

(defn- read-board [f]
  (->> f
       slurp
       str/split-lines
       (map-indexed (fn [r l] (map-indexed (fn [c e] [[r c] e]) l)))
       (apply concat)
       (into {})))

(defn- is-free? [x] (= x \.))

(def ^:private tile-2-cost {\| 2 \- 3 \F 5 \7 7 \L 11 \J 13})

(defn- calculate-time [board]
  (->> board
       (mapv (fn [[[r c] e]] (* (+ 1 r (* c 1000)) (tile-2-cost e 0))))
       (reduce +)))

(defn- neighbors-of [[r c]]
  {:u [(dec r) c] :d [(inc r) c] :l [r (dec c)] :r [r (inc c)]})

(defn- neighboring-tiles-of [board pos]
  (medley/map-vals #(board % \#) (neighbors-of pos)))

(defn- is-fillable? [board pos]
  (and (is-free? (board pos))
       (seq (remove is-free? (neighboring-tiles-of board pos)))))

(def ^:private dir-map
  {:l {:non-conflicting (set "#|7J") :connecting (set "-FL")}
   :r {:non-conflicting (set "#|FL") :connecting (set "-7J")}
   :u {:non-conflicting (set "#-JL") :connecting (set "|7F")}
   :d {:non-conflicting (set "#-7F") :connecting (set "|JL")}})

(def ^:private tile-map
  {\| {:non-conflicting [:l :r] :connecting [:u :d]}
   \- {:non-conflicting [:u :d] :connecting [:l :r]}
   \F {:non-conflicting [:l :u] :connecting [:r :d]}
   \L {:non-conflicting [:l :d] :connecting [:r :u]}
   \7 {:non-conflicting [:r :u] :connecting [:l :d]}
   \J {:non-conflicting [:r :d] :connecting [:l :u]}})

(defn- fillings-for-part1 [board cell]
  (let [n (neighboring-tiles-of board cell)
        h (fn [k m] (every? #((get-in dir-map [% k]) (n %)) (m k)))]
    (->> tile-map
         (medley/filter-vals #(or (h :non-conflicting %) (h :connecting %)))
         (map #(vector cell (first %))))))

(defn- solve1 [board]
  (loop [fillable (keys board) board board]
    (let [fillings (->> fillable
                        (filter #(is-fillable? board %))
                        (mapcat #(fillings-for-part1 board %))
                        (remove empty?)
                        (into {}))]
      (if (empty? fillings)
        board
        (recur (remove #(contains? fillings %) fillable)
               (merge board fillings))))))

(defn- fillings-for-part2 [board cell]
  (let [n (neighboring-tiles-of board cell)
        h (fn [k m] (every? #(or (= \. (n %))
                                 ((get-in dir-map [% k]) (n %))) (m k)))]
    (->> tile-map
         (medley/filter-vals #(and (h :non-conflicting %) (h :connecting %)))
         (map #(vector cell (first %))))))

(defn- connected-cells-of [board cell]
  (let [n (neighboring-tiles-of board cell)]
    (->> dir-map
         (medley/filter-kv (fn [k v] ((v :connecting) (n k))))
         keys
         (select-keys (neighbors-of cell))
         vals)))

(defn- find-trace-end [board cell]
  (loop [curr cell prev nil]
    (let [xs (connected-cells-of board curr)]
      (if-some [nxt (first (filter #(not= prev %) xs))]
        (recur nxt curr)
        curr))))

(defn- is-end-cell? [board [cell e]]
  (let [n (neighboring-tiles-of board cell)]
    (and (contains? tile-map e)
         (some #(is-free? (n %)) (get-in tile-map [e :connecting])))))

(defn- calculate-traces-in [board]
  (reduce (fn [acc cell]
            (if (contains? acc cell)
              acc
              (let [end-cell (find-trace-end board cell)]
                (assoc acc cell end-cell end-cell cell))))
          {}
          (map first (filter #(is-end-cell? board %) board))))

(defn- creates-cycle? [nxt board traces]
  (let [[n1 n2] (connected-cells-of board nxt)]
    (and (some? n1) (some? n2) (= (traces n1) n2))))

(defn- extend-board [board traces curr]
  (if (not (is-free? (board curr)))
    [[board traces]]
    (let [fillings (fillings-for-part2 board curr)
          cycles-group (group-by
                        #(creates-cycle? (first %) (conj board %) traces)
                        fillings)
          cycles (cycles-group true)]
      (if (and (seq cycles)
               (= 2 (count traces))
               (= 1 (count (filter is-free? (vals board)))))
        [[(conj board (first cycles)) nil]]
        (->> (cycles-group false)
             (map first)
             (map (fn [c]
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
             (map (fn [[f t]] [(conj board f) t])))))))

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
