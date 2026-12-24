(ns wilson-tunings.scale-explorer-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [wilson-tunings.scale-explorer :as explorer]))

(defn- saved-entry
  [name description size rational?]
  (let [scale-data (if rational?
                     {:meta {:period 2}
                      :scale (ratios/ratios->scale
                              2
                              (map exact/parse-ratio
                                   (take size ["1" "5/4" "3/2" "7/4" "2"])))}
                     {:meta {:period 2}
                      :scale (mapv (fn [_]
                                     {:bounded-ratio 1.125
                                      :bounding-period 2})
                                   (range size))})]
    {:name name
     :description description
     :state {:scale-data scale-data}}))

(deftest explorer-metadata-and-filters-test
  (let [edo (saved-entry "EDO 12" "equal divisions" 12 false)
        ji (saved-entry "JI" "just scale" 3 true)
        entries [edo ji]]
    (testing "Metadata is derived from the saved scale"
      (is (= 12 (explorer/entry-size edo)))
      (is (false? (explorer/entry-rational? edo)))
      (is (true? (explorer/entry-rational? ji))))

    (testing "Filters match size, text, and rational status"
      (is (= ["EDO 12"]
             (mapv :name (explorer/filtered-entries
                          entries
                          {:size "12" :text "" :rational :any}))))
      (is (= ["JI"]
             (mapv :name (explorer/filtered-entries
                          entries
                          {:size "" :text "JUST" :rational :any}))))
      (is (= ["JI"]
             (mapv :name (explorer/filtered-entries
                          entries
                          {:size "" :text "" :rational true}))))
      (is (= ["EDO 12"]
             (mapv :name (explorer/filtered-entries
                          entries
                          {:size "" :text "" :rational false})))))))

(deftest explorer-pagination-test
  (let [entries (mapv (fn [index]
                        {:name (str "Scale " index)
                         :description ""
                         :state {:scale-data {:scale []}}})
                      (range 23))]
    (is (= 3 (explorer/page-count entries)))
    (is (= 10 (count (explorer/page-entries entries 0))))
    (is (= 10 (count (explorer/page-entries entries 1))))
    (is (= 3 (count (explorer/page-entries entries 2))))
    (is (= "Scale 20"
           (:name (first (explorer/page-entries entries 2)))))))
