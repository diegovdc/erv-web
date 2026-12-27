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

(defn- supertuning-ratios
  [result]
  (mapv (comp exact/->native :bounded-ratio)
        (transform/supertuning-notes (:scale-data result))))

(defn- added-ratios
  [result]
  (mapv exact/->native
        (transform/added-note-ratios (:scale-data result))))

(defn- subset-of?
  [small large]
  (every? (fn [ratio]
            (some #(approx= ratio %) large))
          small))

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
               (mapv :rotated-scale/original-degree (:scale scale-data))))))

    (testing "Degrees rotation rotates the selected pattern"
      (let [{:keys [degrees scale-data]}
            (transform/apply-mos parent
                                 {:pattern [2 3]
                                  :rotation 0
                                  :degrees-rotation 1})]
        (is (= [0 3] degrees))
        (is (= [0 3]
               (mapv :rotated-scale/original-degree (:scale scale-data))))
        (is (= 1 (get-in scale-data
                         [:meta :editor/degrees-rotation])))))))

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
    (is (= 4 (count (supertuning-ratios result))))
    (is (every? true?
                (map approx= (added-ratios result) [(/ 5 3)])))
    (is (= 2 (get-in result [:scale-data :meta :period])))
    (is (= :add-notes (get-in result [:scale-data :meta :editor/transform-type])))))

(deftest every-transform-deduplicates-scale-test
  (let [parent (scale-data [1 1.25 1.25 1.5 1.75])
        cases
        [[:select (transform/select-degrees parent [0 1 2 3 4]) 1]
         [:remove (transform/remove-degrees parent [4]) 1]
         [:invert (transform/invert-scale parent) 1]
         [:normalize (transform/normalize-scale parent 1.25) 1]
         [:mos (transform/apply-mos parent
                                    {:pattern [1 1 1 1 1]
                                     :rotation 0}) 1]
         [:add-notes (transform/add-notes parent [1.25]) 2]]]
    (doseq [[label result expected] cases]
      (testing (name label)
        (let [scale-data (:scale-data result)]
          (is (= expected
                 (get-in scale-data [:meta :editor/deduplicated])))
          (is (apply distinct? (bounded-ratios result))))))))

(deftest select-and-remove-degrees-test
  (let [parent (scale-data [1 1.25 1.5])
        selected (transform/select-degrees parent [0 2])
        removed (transform/remove-degrees parent [1])]
    (is (= [1 1.5] (bounded-ratios selected)))
    (is (= [1 1.5] (bounded-ratios removed)))
    (is (= :select-degrees
           (get-in selected [:scale-data :meta :editor/transform-type])))
    (is (= :remove-degrees
           (get-in removed [:scale-data :meta :editor/transform-type])))
    (is (= [1 1.25 1.5] (supertuning-ratios selected)))
    (is (= [1 1.25 1.5] (supertuning-ratios removed)))))

(deftest normalize-scale-test
  (let [result (transform/normalize-scale (scale-data [1 1.25 1.5]) 1.25)
        ratios (bounded-ratios result)]
    (is (= 3 (count ratios)))
    (is (every? true?
                (map approx= ratios [1 1.2 1.6])))
    (is (= 2 (get-in result [:scale-data :meta :period])))
    (is (= :normalize-scale
           (get-in result [:scale-data :meta :editor/transform-type])))))

(deftest invert-scale-test
  (let [result (transform/invert-scale (scale-data [1 1.25 1.5]))
        ratios (bounded-ratios result)]
    (is (= 3 (count ratios)))
    (is (every? true?
                (map approx= ratios [1 (/ 4 3) (/ 8 5)])))
    (is (= 2 (get-in result [:scale-data :meta :period])))
    (is (= :invert-scale
           (get-in result [:scale-data :meta :editor/transform-type]))))
  (let [parent (scale-data [1 1.25 1.5])
        added (transform/add-notes parent [(exact/parse-ratio "7/4")])
        result (transform/invert-scale (:scale-data added))]
    (is (every? true?
                (map approx= (bounded-ratios result)
                     [1 (/ 8 7) (/ 4 3) (/ 8 5)])))
    (is (every? true?
                (map approx= (added-ratios result) [(/ 8 7)])))))

(deftest normalize-scale-preserves-exact-ratios-test
  (let [parent {:meta {:period 2}
                :scale (ratios/ratios->scale
                        2
                        [(exact/parse-ratio "1")
                         (exact/parse-ratio "5/4")
                         (exact/parse-ratio "3/2")])}
        result (transform/normalize-scale parent (exact/parse-ratio "5/4"))
        notes (get-in result [:scale-data :scale])]
    (is (every? #(exact/exact? (:bounded-ratio %)) notes))
    (is (every? true?
                (map approx=
                     (mapv (comp exact/->native :bounded-ratio) notes)
                     [1 1.2 1.6])))))

(deftest supertuning-tracks-selection-additions-and-normalization-test
  (let [parent (scale-data [1 1.25 1.5])
        added (transform/add-notes parent [(exact/parse-ratio "7/4")])
        selected (transform/select-degrees (:scale-data added) [0 1 2])
        normalized (transform/normalize-scale (:scale-data selected) 1.25)]
    (testing "Selecting degrees leaves the supertuning intact"
      (is (= [1 1.25 1.5] (bounded-ratios selected)))
      (is (= [1 1.25 1.5 1.75] (supertuning-ratios selected)))
      (is (= [1.75] (added-ratios selected))))

    (testing "Normalization transforms the current scale and supertuning together"
      (is (every? true?
                  (map approx= (bounded-ratios normalized)
                       [1 1.2 1.6])))
      (is (every? true?
                  (map approx= (supertuning-ratios normalized)
                       [1 1.2 1.4 1.6])))
      (is (every? true?
                  (map approx= (added-ratios normalized) [1.4]))))))

(deftest source-tuning-display-test
  (let [parent (scale-data (mapv exact/parse-ratio ["1" "5/4" "3/2" "7/4"]))
        selected (transform/select-degrees parent [0 2])
        selected-scale-data (:scale-data selected)
        lattice-data
        (transform/source-tuning-lattice-scale-data selected-scale-data)
        lattice-notes (:scale lattice-data)]
    (is (empty? (transform/source-tuning-missing-notes parent)))
    (is (= [1.25 1.75]
           (mapv (comp exact/->native :bounded-ratio)
                 (transform/source-tuning-missing-notes
                  selected-scale-data))))
    (is (= [1 1.25 1.5 1.75]
           (mapv (comp exact/->native :bounded-ratio) lattice-notes)))
    (is (nil? (:lattice/config (first lattice-notes))))
    (is (= :virtual (:lattice/config (nth lattice-notes 1))))
    (is (nil? (:lattice/config (nth lattice-notes 2))))
    (is (= :virtual (:lattice/config (nth lattice-notes 3))))))

(deftest mos-rotation-updates-the-supertuning-test
  (let [parent (scale-data [1 1.25 1.5])
        result (transform/apply-mos parent {:pattern [2 3]
                                            :rotation 1})]
    (is (every? true?
                (map approx= (bounded-ratios result) [1 1.6])))
    (is (every? true?
                (map approx= (supertuning-ratios result) [1 1.2 1.6])))
    (is (subset-of? (bounded-ratios result)
                    (supertuning-ratios result))))

  (let [parent (scale-data [1 1.25 1.5])
        added (transform/add-notes parent [(exact/parse-ratio "7/4")])
        result (transform/apply-mos (:scale-data added)
                                    {:pattern [2 3]
                                     :rotation 1})]
    (is (every? true?
                (map approx= (bounded-ratios result) [1 1.4])))
    (is (every? true?
                (map approx= (supertuning-ratios result)
                     [1 1.2 1.4 1.6])))
    (is (every? true?
                (map approx= (added-ratios result) [1.4])))
    (is (subset-of? (bounded-ratios result)
                    (supertuning-ratios result)))))
