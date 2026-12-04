(ns day4
  (:require
   [clojure.string :as str]))

(defn- read-barcodes [f]
  (->> f
       slurp
       str/split-lines
       (map str/trim)))

(defn- count-min-insts [barcode]
  (let [uniform? #(let [l (count %)] (or (= l 1) (and (= l 2) (% \?))))
        can-fold? (fn [barcode span]
                    (->> (range span)
                         (map #(take-nth span (drop % barcode)))
                         (map set)
                         (every? uniform?)))]
    (->> (range 1 (inc (count barcode)))
         (filter #(can-fold? barcode %))
         first)))

(defn- solve-1 [barcodes]
  (reduce + (map count-min-insts barcodes)))

(defn- solve-2 [barcodes]
  (count-min-insts (str/join "" barcodes)))

(defn -main [filename]
  (let [barcodes (read-barcodes filename)]
    (println (solve-1 barcodes))
    (println (solve-2 barcodes))))
