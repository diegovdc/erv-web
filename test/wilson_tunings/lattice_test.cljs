(ns wilson-tunings.lattice-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.edo.core :as edo]
   [erv.lattice.v2 :as lattice-core]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [wilson-tunings.lattice :as lattice]))

(defn- ratio-scale-data
  [ratios-str]
  (let [period (exact/parse-ratio "2")]
    {:meta {:period period}
     :scale (vec (ratios/ratios->scale
                  period
                  (exact/parse-ratios ratios-str)))}))

(deftest ratio-based-scale-test
  (is (lattice/ratio-based-scale?
       (ratio-scale-data "1 5/4 3/2")))
  (is (not (lattice/ratio-based-scale?
            (edo/from-pattern [3 2 3 2 2])))))

(deftest prime-limit-test
  (is (= 5 (lattice/prime-limit (ratio-scale-data "1 5/4 3/2"))))
  (is (= 31 (lattice/prime-limit (ratio-scale-data "1 31/28 3/2"))))
  (testing "The period is included in the subgroup"
    (is (= 3 (lattice/prime-limit
              {:meta {:period (exact/parse-ratio "3")}
               :scale (vec (ratios/ratios->scale
                            (exact/parse-ratio "3")
                            (exact/parse-ratios "1 4/3")))})))))

(deftest coords-by-mode-test
  (let [low (ratio-scale-data "1 5/4 3/2")
        high (ratio-scale-data "1 31/28 3/2")]
    (is (= lattice-core/base-coords
           (:coords (lattice/coords-for-mode low :default))))
    (is (nil? (:error (lattice/coords-for-mode low :default))))
    (is (some? (:error (lattice/coords-for-mode high :default))))
    (let [coords (:coords (lattice/coords-for-mode high :limitless))]
      (is (map? coords))
      (is (some? (lattice-core/ratio->lattice-point
                  (exact/parse-ratio "31/28")
                  coords))))
  (let [coords (:coords (lattice/coords-for-mode
                         (ratio-scale-data "1 31/16")
                         :limitless))]
    (is (map? coords))
    (is (some? (lattice-core/ratio->lattice-point
                (exact/parse-ratio "31/16")
                coords))))))

(deftest scale-intervals-test
  (is (= 3 (count (lattice/scale-intervals
                   (ratio-scale-data "1 5/4 3/2"))))))
