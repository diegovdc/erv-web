(ns wilson-tunings.marwa-test
  (:require
   [clojure.test :refer [deftest is]]
   [wilson-tunings.marwa :as marwa]))

(deftest permutation-options-test
  (let [input-scale [1 2 2 1 2 2 2]
        sequences (marwa/best-generator-sequences input-scale)
        permutation-data (marwa/permutation-options input-scale
                                                    (first sequences)
                                                    false)
        options (:options permutation-data)]
    (is (= 2 (count sequences)))
    (is (true? (:original? (first options))))
    (is (= (dec (count options))
           (count (:permutations permutation-data))))
    (is (every? #(= 12 (apply + (:scale %))) options))
    (is (<= (count (:options (marwa/permutation-options
                              input-scale
                              (first sequences)
                              true)))
            (count options)))))
