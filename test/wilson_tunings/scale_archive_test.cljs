(ns wilson-tunings.scale-archive-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.utils.exact :as exact]
   [wilson-tunings.scale-archive :as archive]))

(deftest parse-scale-data-preserves-exact-ratios-test
  (let [scale (archive/parse-scale-data
               (str "({:bounded-ratio 1, :bounding-period 2}"
                    " {:bounded-ratio 15/14, :bounding-period 87/32}"
                    " {:bounded-ratio 1.0714285714285714, :bounding-period 2})"))]
    (is (= 3 (count scale)))
    (is (exact/exact? (:bounded-ratio (first scale))))
    (is (= (exact/parse-ratio "15/14")
           (:bounded-ratio (second scale))))
    (is (= (exact/parse-ratio "87/32")
           (:bounding-period (second scale))))
    (is (not (exact/exact? (:bounded-ratio (nth scale 2)))))
    (is (= 1.0714285714285714
           (:bounded-ratio (nth scale 2))))))

(deftest parse-scale-data-normalizes-ratios-with-native-periods-test
  (let [scale (archive/parse-scale-data
               (str "({:bounded-ratio 1, :bounding-period 2.25}"
                    " {:bounded-ratio 15/14, :bounding-period 2.25}"
                    " {:bounded-ratio 9/8, :bounding-period 2.25})"))]
    (is (= 3 (count scale)))
    (is (every? (fn [note]
                  (not (exact/exact? (:bounded-ratio note))))
                scale))
    (is (= [1 1.0714285714285714 1.125]
           (mapv :bounded-ratio scale)))
    (is (= [2.25 2.25 2.25]
           (mapv :bounding-period scale)))))

(def sample-entries
  [{:filename "alpha.scl"
    :description "Alpha just scale"
    :size 7
    :rational? true}
   {:filename "beta.scl"
    :description "Beta tempered scale"
    :size 12
    :rational? false}
   {:filename "gamma.scl"
    :description "Gamma just scale"
    :size 7
    :rational? true}
   {:filename "delta.scl"
    :description "Delta scale"
    :size 19
    :rational? false}])

(defn- filters
  [overrides]
  (merge archive/default-filters overrides))

(deftest filter-entries-test
  (is (= ["alpha.scl" "beta.scl" "gamma.scl" "delta.scl"]
         (map :filename
              (archive/filter-entries
               sample-entries
               (filters {})))))
  (is (= ["alpha.scl" "gamma.scl"]
         (map :filename
              (archive/filter-entries
               sample-entries
               (filters {:description "JUST"})))))
  (is (= ["beta.scl"]
         (map :filename
              (archive/filter-entries
               sample-entries
               (filters {:filename "BETA"})))))
  (is (= ["alpha.scl" "gamma.scl"]
         (map :filename
              (archive/filter-entries
               sample-entries
               (filters {:size "7"})))))
  (is (= ["alpha.scl" "gamma.scl"]
         (map :filename
              (archive/filter-entries
               sample-entries
               (filters {:rational true})))))
  (is (= ["beta.scl" "delta.scl"]
         (map :filename
              (archive/filter-entries
               sample-entries
               (filters {:rational false})))))
  (is (empty?
       (archive/filter-entries
        sample-entries
        (filters {:size "not-a-size"})))))

(deftest blank-filenames-are-ignored-test
  (testing "Entries without a filename are not valid archive entries"
    (is (not (archive/valid-entry? {:filename ""})))
    (is (not (archive/valid-entry? {:filename "   "})))
    (is (not (archive/valid-entry? {})))
    (is (archive/valid-entry? {:filename "alpha.scl"}))))

(deftest pagination-test
  (let [entries (mapv (fn [index]
                        {:filename (str "scale-" index ".scl")})
                      (range 25))]
    (is (= 3 (archive/page-count entries)))
    (is (= 10 (count (archive/page-slice entries 0))))
    (is (= "scale-10.scl"
           (:filename (first (archive/page-slice entries 1)))))
    (is (= 5 (count (archive/page-slice entries 2))))
    (is (= 2 (archive/page-index entries 999)))
    (is (= 0 (archive/page-index entries -1)))))
