(ns wilson-tunings.editor.transform-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.edo.core :as edo]
   [wilson-tunings.editor.transform :as transform]))

(defn- approx=
  [a b]
  (< (js/Math.abs (- a b)) 1e-12))

(deftest intervals->degrees-test
  (is (= [0 2 4]
         (transform/intervals->degrees [2 2 3])))
  (is (= [0 3 5 8 10]
         (transform/intervals->degrees [3 2 3 2 2]))))

(deftest apply-mos-test
  (let [parent (edo/from-pattern [3 2 3 2 2])]
    (testing "Selected intervals become degrees and select the parent scale"
      (let [{:keys [degrees scale-data]}
            (transform/apply-mos parent
                                 {:pattern [2 3]
                                  :rotation 0})]
        (is (= [0 2] degrees))
        (is (= [0 2]
               (mapv :rotated-scale/original-degree (:scale scale-data))))
        (is (= 2 (get-in scale-data [:meta :period])))
        (is (every? true?
                    (map approx=
                         (mapv :bounded-ratio (:scale scale-data))
                         [1 (js/Math.pow 2 (/ 5 12))])))))

    (testing "Rotation happens before get-degrees"
      (let [{:keys [scale-data]}
            (transform/apply-mos parent
                                 {:pattern [2 3]
                                  :rotation 1})]
        (is (= [1 3]
               (mapv :rotated-scale/original-degree (:scale scale-data))))))))
