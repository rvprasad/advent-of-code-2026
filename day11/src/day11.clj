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

(defn- solve2 [program result]
  (letfn [(math-op [mop opd1 opd2 [a b]]
            (case mop
              "+" [(- a opd2) (- b opd2)]
              "-" [(- opd1 b) (- opd1 a)]))
          (lt-op [d [a b]]
            (let [d-1 (dec d)]
              (cond
                (< b d) [a b]
                (< d-1 a) []
                :else [a (min b d-1)])))
          (gt-op [d [a b]]
            (let [d+1 (inc d)]
              (cond
                (< d a) [a b]
                (< b d+1) []
                :else [(max a d+1) b])))
          (process [op opd1 opd2 cop copd interval]
            (let [int1 (math-op op opd1 opd2 interval)]
              (->> (case cop
                     nil [int1]
                     "<" [(lt-op copd int1) (gt-op (dec copd) interval)]
                     ">" [(gt-op copd int1) (lt-op (inc copd) interval)])
                   (remove empty?))))
          (shrink [intervals]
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
                        shrink))
                 [[result result]])
         (map (fn [[a b]] (inc (- b a))))
         (reduce +))))

(defn -main [filename]
  (let [program (read-program filename)]
    (println (solve1 program 2026))
    (println (solve2 program 2026))))
