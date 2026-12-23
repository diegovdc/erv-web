(ns wilson-tunings.cps-inputs-test
  (:require
   [clojure.test :refer [deftest is]]
   [wilson-tunings.cps-inputs :as cps-inputs]))

(deftest valid-inputs-test
  (is (cps-inputs/valid-inputs? "2" "1,3,5,7" 2))
  (is (not (cps-inputs/valid-inputs? "2" "" 2)))
  (is (not (cps-inputs/valid-inputs? "0" "1,3,5,7" 2)))
  (is (not (cps-inputs/valid-inputs? "2" "1,3,5,7" 1))))

(deftest generate-test
  (let [scale-data (cps-inputs/generate "2" "1,3,5,7" 2)
        meta* (:meta scale-data)]
    (is (= 6 (count (:scale scale-data))))
    (is (= 2 (:cps/size meta*)))
    (is (= [1 3 5 7] (:cps/factors meta*)))
    (is (= 2 (:period meta*)))
    (is (not (:cps/deduped? meta*)))))

(deftest deduped-scale-test
  (let [scale-data (cps-inputs/generate "2" "1,2,3,4" 2)]
    (is (:cps/deduped? (:meta scale-data)))
    (is (= 2 (count (:scale scale-data))))))
