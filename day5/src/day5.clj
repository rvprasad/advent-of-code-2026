(ns day5
  (:require
   [clojure.string :as str]
   [clojure.set :as set]))

(defn- read-insts [f]
  (->> (str/split (slurp f) #" ")
       (map
        (fn [s]
          (let [inst (str/trim (str/replace s #"[\[\]]" ""))
                get-num #(parse-long (subs % 1))]
            (case (first inst)
              \b #(long (/ % 10))
              \o #(parse-long (format "%o" %))
              \* (let [v (get-num inst)] #(long (* % v)))
              \/ (let [v (get-num inst)] #(long (/ % v)))
              (if (str/index-of inst "->")
                (let [[a b] (str/split inst #"->")]
                  #(parse-long (str/replace (str %) a b)))
                (let [v (parse-long inst)]
                  #(+ (* % 10) v)))))))))

(defn- solve [insts presses limit?]
  (loop [seen #{0} worklist [0] n presses]
    (if (or (zero? n) (empty? worklist))
      (reduce + seen)
      (let [next-nums (->> worklist
                           (mapcat (fn [i] (map #(% i) insts)))
                           (filter limit?)
                           (remove seen))]
        (recur (set/union seen (set next-nums))
               (distinct next-nums)
               (dec n))))))

(defn -main [filename]
  (let [insts (read-insts filename)]
    (println (solve insts 3 any?))
    (println (solve insts -1 #(<= % 9999)))))
