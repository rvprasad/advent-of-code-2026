(ns day7
  (:require
   [clojure.set :as set]
   [clojure.string :as str]))

(defn- read-equations [f]
  (let [lines (->> f
                   slurp
                   str/split-lines
                   (map str/trim)
                   (map #(str/split (str/replace % #"(and|is) " "") #"[ ,]")))
        add-variable (fn [l2i v] (assoc l2i v (get l2i v (count l2i))))
        l2i (reduce (fn [acc [w0 w1 w2 w3 w4]]
                      (let [acc1 (add-variable acc w0)]
                        (case w1
                          "at" acc1
                          "between" (add-variable (add-variable acc1 w2) w3)
                          (add-variable acc1 w4))))
                    {}
                    lines)
        num-vars (count l2i)
        translate (fn [[w0 w1 w2 w3 w4]]
                    (let [equation (vec (repeat (inc num-vars) 0))]
                      (case w1
                        "at" (assoc equation
                                    (l2i w0) 1
                                    num-vars [(parse-long w2)
                                              (parse-long w3)])
                        "between" (assoc equation
                                         (l2i w0) 2
                                         (l2i w2) -1
                                         (l2i w3) -1
                                         num-vars [0 0])
                        (assoc equation
                               (l2i w0) 1
                               (l2i w4) -1
                               num-vars (mapv parse-long [w1 w2])))))]
    [(map translate lines) l2i]))

(defn- cadd [[x1 y1] [x2 y2]] [(+ x1 x2) (+ y1 y2)])
(defn- csub [[x1 y1] [x2 y2]] [(- x1 x2) (- y1 y2)])
(defn- cmul [[x1 y1] c] [(* x1 c) (* y1 c)])
(defn- cdiv [[x1 y1] c] [(/ x1 c) (/ y1 c)])

(defn- find-idx-of-1st-non-zero-coeff [xs]
  (first (keep-indexed #(when (not (zero? %2)) %1) (butlast xs))))

(defn- solve-var [eqt idx-2-val]
  (let [idx (find-idx-of-1st-non-zero-coeff eqt)
        lhs (->> idx-2-val
                 (map (fn [[i v]] (cmul v (eqt i))))
                 (reduce cadd [0 0]))]
    (assoc idx-2-val idx (cdiv (csub (last eqt) lhs) (eqt idx)))))

(defn- eliminate [eqt1 equations]
  (let [idx (find-idx-of-1st-non-zero-coeff eqt1)
        coeff1 (eqt1 idx)
        lhs1 (butlast eqt1)
        rhs1 (last eqt1)
        non-zero-coeff2 (group-by #(zero? (% idx)) equations)]
    (concat
     (non-zero-coeff2 true)
     (->> (non-zero-coeff2 false)
          (map (fn [eqt2]
                 (let [scale (/ (eqt2 idx) coeff1)
                       lhs2 (mapv (fn [[c1 c2]] (- c2 (* c1 scale)))
                                  (map vector lhs1 (butlast eqt2)))
                       rhs2 (csub (last eqt2) (cmul rhs1 scale))]
                   (conj lhs2 rhs2))))))))

(defn- solve [[eqt & others]]
  (if (empty? others)
    (solve-var eqt {})
    (solve-var eqt (solve (eliminate eqt others)))))

(defn -main [filename]
  (let [[equations loc-2-idx] (read-equations filename)
        idx-2-val (solve equations)]
    (println (idx-2-val (loc-2-idx "SHOVEL")))
    (println (idx-2-val (loc-2-idx "X")))))
