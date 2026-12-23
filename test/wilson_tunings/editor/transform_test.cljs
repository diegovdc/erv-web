(ns wilson-tunings.editor.transform-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.edo.core :as edo]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [wilson-tunings.editor.transform :as transform]))

(defn- approx=
  [a b]
  (< (js/Math.abs (- a b)) 1e-12))

(defn- scale-data
  [ratios*]
  {:meta {:period 2}
   :scale (ratios/ratios->scale 2 ratios*)})

(defn- bounded-ratios
  [result]
  (mapv (comp exact/->native :bounded-ratio)
        (get-in result [:scale-data :scale])))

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

(deftest add-notes-test
  (let [result (transform/add-notes
                (scale-data [1 1.25 1.5])
                [1.25 1.5 (/ 5 3)])
        ratios (bounded-ratios result)]
    (is (= 4 (count ratios)))
    (is (every? true?
                (map approx=
                     ratios
                     [1 1.25 1.5 (/ 5 3)])))
    (is (= 2 (get-in result [:scale-data :meta :period])))
    (is (= :add-notes (get-in result [:scale-data :meta :editor/transform-type])))))

(deftest select-and-remove-degrees-test
  (let [parent (scale-data [1 1.25 1.5])
        selected (transform/select-degrees parent [0 2])
        removed (transform/remove-degrees parent [1])]
    (is (= [1 1.5] (bounded-ratios selected)))
    (is (= [1 1.5] (bounded-ratios removed)))
    (is (= :select-degrees
           (get-in selected [:scale-data :meta :editor/transform-type])))
    (is (= :remove-degrees
           (get-in removed [:scale-data :meta :editor/transform-type])))))

(deftest normalize-scale-test
  (let [result (transform/normalize-scale (scale-data [1 1.25 1.5]) 1.25)
        ratios (bounded-ratios result)]
    (is (= 3 (count ratios)))
    (is (every? true?
                (map approx= ratios [1 1.2 1.6])))
    (is (= 2 (get-in result [:scale-data :meta :period])))
    (is (= :normalize-scale
           (get-in result [:scale-data :meta :editor/transform-type])))))
