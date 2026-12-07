(ns day7
  (:require
   [clojure.set :as set]
   [clojure.string :as str]))

(defn- parse [l]
  (let [[w0 w1 w2 w3] (str/split (str/replace l #"(and|is) " "") #" ")
        between (fn [a b] (/ (+ a b) 2))
        between-inv (fn [a b] (- (* 2 a) b))
        between-fn (fn [l1 l2 f]
                     (fn [state]
                       (let [[x1 y1] (state l1)
                             [x2 y2] (state l2)]
                         (when (and (some? x1) (some? x2))
                           [(f x1 x2) (f y1 y2)]))))
        relative-fn (fn [l xd yd]
                      (fn [state]
                        (when-some [[x y] (state l)] [(+ x xd) (+ y yd)])))]
    (case w1
      "at" [[w0 {:op :at
                 :fn (let [l (map parse-long (str/split w2 #","))]
                       (fn [_] l))}]]
      "between" [[w0 {:op :between
                      :locs #{w2 w3}
                      :fn (between-fn w2 w3 between)}]
                 [w2 {:op :between
                      :locs #{w0 w3}
                      :fn (between-fn w0 w3 between-inv)}]
                 [w3 {:op :between
                      :locs #{w0 w2}
                      :fn (between-fn w0 w2 between-inv)}]]
      (let [[xd yd] (map parse-long (str/split w1 #","))]
        [[w0 {:op :from
              :locs #{w3}
              :fn (relative-fn w3 xd yd)}]
         [w3 {:op :from
              :locs #{w0}
              :fn (relative-fn w0 (- xd) (- yd))}]]))))

(defn- read-loc-info-pairs [f]
  (->> f
       slurp
       str/split-lines
       (map str/trim)
       (mapcat parse)))

(defn- get-coords [loc-info-pairs]
  (let [loc-2-deps (->> loc-info-pairs
                        (filter (fn [[_ v]] (#{:from :between} (v :op))))
                        (mapcat (fn [[k v]] (map (fn [e] [e k]) (v :locs))))
                        (group-by first)
                        ((fn [m] (update-vals m #(set (map second %))))))
        loc-2-infos (->> loc-info-pairs
                         (group-by first)
                         (#(update-vals % (fn [v] (map second v)))))
        leaves (->> loc-info-pairs
                    (filter #(= :at ((second %) :op)))
                    (map first))
        calculate (fn [l s]
                    (->> (loc-2-infos l)
                         (map #((% :fn) s))
                         (filter some?)
                         first))]
    (loop [state {} worklist leaves]
      (if (empty? worklist)
        state
        (let [[l & locs] worklist]
          (if-some [v (calculate l state)]
            (recur (assoc state l v)
                   (concat locs (filter #(nil? (state %)) (loc-2-deps l))))
            (recur state locs)))))))

(defn -main [filename]
  (let [loc-info-pairs (read-loc-info-pairs filename)
        coords (get-coords loc-info-pairs)]
    (println (coords "SHOVEL"))
    (println (coords "X"))))
