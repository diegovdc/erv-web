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

(deftest parse-archive-file-preserves-meta-and-scale-test
  (let [content (str "! fokker_12.scl\r\n!\r\n"
                     " 12 tones {test} \"quoted\"\r\n 15/14\r\n")
        text (str "{:meta {:id \"abc\" :filename \"fokker_12.scl\""
                  " :description \"12 tones {test}\" :size 12 :content "
                  (pr-str content)
                  "} :scale ({:bounded-ratio 1, :bounding-period 2}"
                  " {:bounded-ratio 15/14, :bounding-period 2})}")
        parsed (archive/parse-archive-file text)]
    (is (= content (get-in parsed [:meta :content])))
    (is (= 12 (get-in parsed [:meta :size])))
    (is (= 2 (count (:scale parsed))))
    (is (exact/exact? (:bounded-ratio (first (:scale parsed)))))
    (is (= (exact/parse-ratio "15/14")
           (:bounded-ratio (second (:scale parsed)))))))

(deftest archive-scale-data-preserves-file-meta-test
  (let [entry {:id "abc"
               :scale :scala-archive
               :filename "fokker_12.scl"
               :description "Fokker's 7-limit 12-tone just scale"
               :rational? true
               :size 2}
        scale (archive/parse-scale-data
               (str "({:bounded-ratio 1, :bounding-period 2}"
                    " {:bounded-ratio 15/14, :bounding-period 2})"))
        scale-data (archive/archive-scale-data
                    entry
                    scale
                    {:id "abc"
                     :filename "fokker_12.scl"
                     :content "! original\r\n"})]
    (is (= "abc" (get-in scale-data [:meta :scale-archive/id])))
    (is (= "! original\r\n"
           (get-in scale-data [:meta :scale-archive/content])))
    (is (= 0 (get-in scale-data [:meta :scale-archive/rotation])))))

(deftest archive-scale-data-uses-id-as-label-for-unnamed-scale-test
  (let [entry {:id "abc"
               :scale :scala-archive
               :filename ""
               :description "Unnamed scale"
               :rational? false
               :size 2}
        scale (archive/parse-scale-data
               (str "({:bounded-ratio 1, :bounding-period 2}"
                    " {:bounded-ratio 15/14, :bounding-period 2})"))
        scale-data (archive/archive-scale-data entry scale)]
    (is (= "abc" (get-in scale-data [:meta :scale-archive/filename])))
    (is (= "abc" (get-in scale-data [:meta :scale-archive/id])))))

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

(deftest filename-filter-matches-unnamed-entry-id-test
  (let [entries [{:id "deadbeef" :filename "" :description "Unnamed"}]]
    (is (= ["deadbeef"]
           (map archive/entry-label
                (archive/filter-entries entries
                                        (filters {:filename "deadbeef"})))))))

(deftest required-entry-fields-test
  (testing "Entries need a non-blank ID; empty filenames are allowed"
    (is (archive/valid-entry? {:id "abc" :filename ""}))
    (is (archive/valid-entry? {:id "abc" :filename "   "}))
    (is (archive/valid-entry? {:id "abc" :filename nil}))
    (is (not (archive/valid-entry? {:filename "alpha.scl"})))
    (is (not (archive/valid-entry? {:id "" :filename "alpha.scl"})))
    (is (not (archive/valid-entry? {})))
    (is (archive/valid-entry? {:id "abc" :filename "alpha.scl"}))))

(deftest entry-label-test
  (is (= "alpha.scl" (archive/entry-label {:id "abc" :filename "alpha.scl"})))
  (is (= "abc" (archive/entry-label {:id "abc" :filename ""})))
  (is (= "abc" (archive/entry-label {:id "abc"}))))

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
