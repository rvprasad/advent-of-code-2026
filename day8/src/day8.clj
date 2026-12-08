(ns day8
  (:require
   [clojure.math :as math]
   [clojure.string :as str]))

(defn- read-input [f]
  (->> f
       slurp
       (re-matcher #"Seed: (\w+)\nPassword start: (\d+)\nPassword length: (\d+)")
       re-find
       rest))

(defn- perform-n-steps [seed n]
  (reduce (fn [s i] (str/join (concat s (reverse (subs s i (+ i i 1))))))
          seed
          (range (inc n))))

(defn- get-step-at [start seed-len]
  ; solve for n in (n * (n + 1)) / 2 = sum of numbers
  (let [sum (* (- start seed-len) 2)
        n  (/ (dec (math/sqrt (+ 1 (* 4 sum)))) 2)]
    (math/ceil n)))

(defn- get-step-start [step seed-len]
  (long (+ seed-len (/ (* step (dec step)) 2))))

(def solve
  (memoize
   (fn [seed p-start p-len]
     ; After first five steps, string will be 10 + orig_len long
     (if (< (+ p-start p-len) (+ 10 (count seed)))
       (let [start (dec p-start)]
         (subs (perform-n-steps seed 4) start (+ start p-len)))
       (let [seed-len (count seed)
             steps (range (get-step-at p-start seed-len)
                          (inc (get-step-at (+ p-start p-len) seed-len)))
             step-strings (map #(solve seed % %) steps)
             span (str/join (mapv str/reverse step-strings))
             start-in-span (- p-start (get-step-start (first steps) seed-len) 1)]
         (subs span start-in-span (+ start-in-span p-len)))))))

(defn -main [filename]
  (let [[seed start len] (read-input filename)
        start (parse-long start)
        len (parse-long len)]
    (println (solve seed start len))
    (println (solve seed (+ 100000000000000 start) len))))
