(ns day11
  (:require
   [clojure.string :as str]))

(defn- read-program [f]
  (let [parse #(->> %
                    (re-matcher
                     #"acc = (\S+) ([+-]) (\S+)(?: if acc ([<>]) ([-\d]+))?")
                    re-find
                    rest
                    (remove nil?)
                    (map (fn [s]
                           (if (.matches (re-matcher #".*\d.*" s))
                             (parse-long s)
                             s))))]
    (->> f
         slurp
         str/split-lines
         (map str/trim)
         (map parse))))

(defn- solve1 [program init]
  (let [cond-fn (fn [op op1 op2]
                  (case op
                    ">" (> op1 op2)
                    "<" (< op1 op2)))
        op-fn (fn [op op1 op2]
                (case op
                  "+" (+ op1 op2)
                  "-" (- op1 op2)))]
    (reduce (fn [acc [op1 op op2 cop op3]]
              (if (or (nil? cop) (cond-fn cop acc op3))
                (if (= op1 "acc") (op-fn op acc op2) (op-fn op op1 acc))
                acc))
            init
            program)))

(defn- spy [a b] (do (println a b) b))

(defn- solve2 [program result]
  (letfn [(math-op [mop op1 op2 [a b]]
            (case mop
              "+" [(- a op2) (- b op2)]
              "-" [(- op1 b) (- op1 a)]))
          (lt-op [d [a b]]
            (let [dec-d (dec d)]
              (cond
                (< b d) [a b]
                (< dec-d a) []
                :else [a (min b dec-d)])))
          (gt-op [d [a b]]
            (let [inc-d (inc d)]
              (cond
                (< d a) [a b]
                (< b inc-d) []
                :else [(max a inc-d) b])))
          (process [op op1 op2 cop op3 interval]
            (let [int1 (math-op op op1 op2 interval)]
              (->> (case cop
                     nil [int1]
                     "<" [(lt-op op3 int1) (gt-op (dec op3) interval)]
                     ">" [(gt-op op3 int1) (lt-op (inc op3) interval)])
                   (remove empty?))))
          (minimize [intervals]
            (reduce (fn [[hd & tl :as acc] e]
                      (if (nil? hd)
                        [e]
                        (if (<= (first e) (inc (second hd)))
                          (cons [(first hd) (second e)] tl)
                          (cons e acc))))
                    []
                    (sort intervals)))]
    (->> (reverse program)
         (reduce (fn [acc [op1 op op2 cop op3]]
                   (->> acc
                        (mapcat #(process op op1 op2 cop op3 %))
                        minimize))
                 [[result result]])
         (map (fn [[a b]] (inc (- b a))))
         (reduce +))))

(defn -main [filename]
  (let [program (read-program filename)]
    (println (solve1 program 2026))
    (println (solve2 program 2026))))
