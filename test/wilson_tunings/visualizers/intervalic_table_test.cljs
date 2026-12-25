(ns wilson-tunings.visualizers.intervalic-table-test
  (:require
   [clojure.test :refer [deftest is]]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [wilson-tunings.visualizers.intervalic-table :as intervalic-table]))

(defn- scale-data
  [ratios*]
  {:meta {:period 2}
   :scale (ratios/ratios->scale 2 (map exact/parse-ratio ratios*))})

(defn- repeated-cells
  [data]
  (for [{:keys [cells]} (:rows data)
        cell cells
        :when (:repeated? cell)]
    cell))

(deftest constant-structure-table-test
  (let [data (intervalic-table/table-data
              (scale-data ["1" "5/4" "3/2"]))]
    (is (= 3 (:mode-count data)))
    (is (= 3 (count (:rows data))))
    (is (empty? (repeated-cells data)))
    (is (= [1 3 3] (:variety data)))
    (is (= "1200.0" (:period-text data)))))

(deftest non-constant-structure-table-test
  (let [data (intervalic-table/table-data
              (scale-data ["1" "9/8" "5/4" "11/8" "3/2" "5/3"]))]
    (is (= 6 (:mode-count data)))
    (is (= 10 (count (repeated-cells data))))
    (is (= [1 5 6 4 6 5] (:variety data)))
    (is (some #(> % 1) (:variety data)))))

(deftest degree-highlight-columns-test
  (let [size 6]
    (is (= [0 5 4 3 2 1]
           (mapv #(intervalic-table/degree-column 0 % size)
                 (range size))))
    (doseq [degree (range size)]
      (is (= (set (range size))
             (set (mapv #(intervalic-table/degree-column
                          degree % size)
                        (range size))))))))
