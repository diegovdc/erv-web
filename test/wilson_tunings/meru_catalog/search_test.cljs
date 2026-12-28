(ns wilson-tunings.meru-catalog.search-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [wilson-tunings.meru-catalog.search :as search]))

(defn parsed
  [fields]
  (search/parse-formula-fields fields))

(deftest coefs->formula-test
  (testing "Existing formula formatting is unchanged"
    (is (= "Hn = Hn-2 + Hn-1"
           (search/coefs->formula {1 1, 2 1})))
    (is (= "Hn = 2Hn-2 + Hn-1"
           (search/coefs->formula {1 1, 2 2}))))
  (testing "Negative coefficients and multiple terms"
    (is (= "Hn = Hn-2 - Hn-1"
           (search/coefs->formula {1 -1, 2 1})))
    (is (= "Hn = -2Hn-2 + Hn-1"
           (search/coefs->formula {1 1, 2 -2})))
    (is (= "Hn = 3Hn-3 + 2Hn-2 + Hn-1"
           (search/coefs->formula {1 1, 2 2, 3 3})))))

(deftest parse-formula-fields-test
  (testing "All four fields produce a canonical coefs map"
    (let [result (parsed {:formula-a "1"
                          :formula-x "2"
                          :formula-b "-1"
                          :formula-y "1"})]
      (is (nil? (:error result)))
      (is (:full? result))
      (is (= {2 1, 1 -1} (:coefs result)))
      (is (= [{:coefficient 1 :lag 2}
              {:coefficient -1 :lag 1}]
             (:slots result)))))
  (testing "Fields are optional and partial term constraints are preserved"
    (is (= [] (:slots (parsed {}))))
    (is (= [{:coefficient 1 :lag nil}]
           (:slots (parsed {:formula-a "1"}))))
    (is (= [{:coefficient nil :lag 5}]
           (:slots (parsed {:formula-x "5"}))))
    (is (= [{:coefficient 1 :lag nil}
            {:coefficient nil :lag 2}]
           (:slots (parsed {:formula-a "1" :formula-y "2"})))))
  (testing "Invalid coefficient and lag values are rejected"
    (doseq [fields [{:formula-a "0"}
                    {:formula-b "0"}
                    {:formula-x "0"}
                    {:formula-y "-1"}
                    {:formula-x "1" :formula-y "1"}
                    {:formula-a "1.5"}]]
      (is (some? (:error (parsed fields)))))))

(deftest formula-matching-test
  (let [formula {1 1, 2 2}]
    (testing "A full search matches either term order"
      (is (search/formula-matches?
           formula
           (parsed {:formula-a "2" :formula-x "2"
                    :formula-b "1" :formula-y "1"})))
      (is (not (search/formula-matches?
                formula
                (parsed {:formula-a "1" :formula-x "2"
                         :formula-b "2" :formula-y "1"})))))
    (testing "Partial terms constrain only their own coefficient/lag pair"
      (is (search/formula-matches? formula (parsed {:formula-a "2" :formula-x "2"})))
      (is (not (search/formula-matches? formula (parsed {:formula-a "1" :formula-x "2"}))))
      (is (search/formula-matches? formula (parsed {:formula-a "1"})))
      (is (search/formula-matches? formula (parsed {:formula-x "1"})))
      (is (not (search/formula-matches? formula (parsed {:formula-x "3"}))))
      (is (search/formula-matches? formula (parsed {:formula-a "1" :formula-b "2"})))
      (is (not (search/formula-matches? formula (parsed {:formula-a "1" :formula-b "1"})))))
    (testing "A and y do not form a cross-term"
      ;; Both values occur in the same term, but A and y belong to different term slots.
      (is (not (search/formula-matches?
                {1 2, 2 1}
                (parsed {:formula-a "2" :formula-y "1"}))))))
  (testing "Matching remains generic for more than two terms"
    (is (search/formula-matches?
         {1 1, 2 2, 3 3}
         (parsed {:formula-a "2" :formula-x "2"})))))

(deftest search-formula-test
  (let [data [{:coefs {1 1, 2 1} :g 1.5}
              {:coefs {1 1, 2 2} :g 1.6}]
        result (search/search-formula data (parsed {:formula-x "2"}))]
    (is (= 2 (count result)))
    (is (search/find-exact-formula result {1 1, 2 2}))))

(deftest mos-analysis-test
  (let [analysis (search/build-mos-analysis 1.618033988749895)]
    (is (= 10 (count analysis)))
    (is (= {:size 2
            :Ls-pattern "Ls"
            :Ls "1L1s"
            :Ls-diff 466.11
            :s 366.95
            :L 833.05}
           (first analysis))))
  (testing "period-equivalent generators use the same reduced sequence"
    (is (= [2 3 5 7 12 17 29 41 53 94]
           (mapv :size (search/build-mos-analysis 3.000000015)))))
  (testing "generators that round to the unison have no MOS analysis"
    (is (= [] (search/build-mos-analysis 2.0)))
    (is (= [] (search/build-mos-analysis 4.0)))))

(deftest formula-entry-from-convergence-test
  (testing "Forward-convergent formulas get a generator and MOS analysis"
    (let [{:keys [formula]}
          (search/formula-entry-from-convergence
           {1 1, 3 2}
           {:forward {:converges? true
                      :dominant-value 1.695620769559862}})]
      (is (some? formula))
      (is (= 1.695620769559862 (:g formula)))
      (is (seq (:mos/analysis formula)))))
  (testing "Backward-only and non-convergent formulas are rejected"
    (is (= :not-forward-convergent
           (:error (search/formula-entry-from-convergence
                    {1 -2, 2 1}
                    {:forward {:converges? false, :dominant-value 0}
                     :backward {:converges? true, :dominant-value 2.4}}))))
    (is (= :not-forward-convergent
           (:error (search/formula-entry-from-convergence
                    {1 -2, 2 -2}
                    {:forward {:converges? false, :dominant-value nil}
                     :backward {:converges? false, :dominant-value nil}}))))))

(deftest generator-filter-test
  (testing "Center is required and range defaults by unit"
    (is (some? (:error (search/parse-generator-filter {}))))
    (is (= {:center 700 :range 10 :units :cents}
           (search/parse-generator-filter {:generator-center "700"})))
    (is (= {:center 1.5 :range 1.01 :units :ratio}
           (search/parse-generator-filter
            {:generator-center "3/2"
             :generator-units :ratio}))))
  (testing "Ratio inputs accept fractions and decimals"
    (let [parsed (search/parse-generator-filter
                  {:generator-center "3/2"
                   :generator-range "16/15"
                   :generator-units :ratio})]
      (is (= :ratio (:units parsed)))
      (is (= 1.5 (:center parsed)))
      (is (< (js/Math.abs (- (/ 16 15) (:range parsed))) 1e-9)))
    (is (= {:center 1.5 :range 1.5 :units :ratio}
           (search/parse-generator-filter
            {:generator-center " 3 / 2 "
             :generator-range "3/2"
             :generator-units :ratio}))))
  (testing "Ratio validation prevents negative cents"
    (is (some? (:error (search/parse-generator-filter
                        {:generator-center "3/0"
                         :generator-units :ratio}))))
    (is (some? (:error (search/parse-generator-filter
                        {:generator-center "1/2"
                         :generator-range "16/15"
                         :generator-units :ratio}))))
    (is (some? (:error (search/parse-generator-filter
                        {:generator-center "3/2"
                         :generator-range "0.01"
                         :generator-units :ratio}))))
    (is (some? (:error (search/parse-generator-filter
                        {:generator-center "3/2"
                         :generator-range "3/1"
                         :generator-units :ratio}))))
    (is (some? (:error (search/parse-generator-filter
                        {:generator-center "300"
                         :generator-range "400"})))))
  (testing "Cents validation and input mode"
    (is (some? (:error (search/parse-generator-filter
                        {:generator-center "3/2"
                         :generator-units :cents}))))
    (is (some? (:error (search/parse-generator-filter
                        {:generator-center "700"
                         :generator-range "-1"}))))
    (is (some? (:error (search/parse-generator-filter
                        {:generator-center "not-a-number"})))))
  (testing "Generator ranges are inclusive"
    (let [cents (search/parse-generator-filter {:generator-center "700"})
          ratio (search/parse-generator-filter
                 {:generator-center "3/2"
                  :generator-range "16/15"
                  :generator-units :ratio})
          ratio-zero (search/parse-generator-filter
                      {:generator-center "3/2"
                       :generator-range "3/2"
                       :generator-units :ratio})]
      (is (search/generator-in-range? 1.5 cents))
      (is (not (search/generator-in-range? 1.6 cents)))
      (is (search/generator-in-range? 1.5 ratio))
      (is (search/generator-in-range? 1.6 ratio))
      (is (not (search/generator-in-range? 1.4 ratio)))
      (is (search/generator-in-range? 1.0 ratio-zero))
      (is (not (search/generator-in-range? 2.5 ratio-zero))))))

(deftest generator-preview-test
  (testing "Ratio input shows decimal and cents equivalents"
    (is (= "3/2 = 1.5 = 701.96¢; range 1.01 = 17.23¢; search 684.73–719.18¢"
           (search/generator-preview {:generator-center "3/2"
                                      :generator-units :ratio})))
    (is (= "1.5 = 701.96¢; range 1.01 = 17.23¢; search 684.73–719.18¢"
           (search/generator-preview {:generator-center "1.5"
                                      :generator-units :ratio}))))
  (testing "Ratio range also shows its cents value and search bounds"
    (is (= "3/2 = 1.5 = 701.96¢; range 16/15 = 1.0667 = 111.73¢; search 590.22–813.69¢"
           (search/generator-preview {:generator-center "3/2"
                                      :generator-range "16/15"
                                      :generator-units :ratio})))
    (is (= "3/2 = 1.5 = 701.96¢; range 3/2 = 1.5 = 701.96¢; search 0–1403.91¢"
           (search/generator-preview {:generator-center "3/2"
                                      :generator-range "3/2"
                                      :generator-units :ratio}))))
  (testing "Cents input shows the ratio equivalent"
    (is (= "701.955¢ ≈ ratio 1.5"
           (search/generator-preview {:generator-center "701.955"
                                      :generator-units :cents}))))
  (testing "Missing or invalid centers have no preview"
    (is (nil? (search/generator-preview {:generator-center ""})))
    (is (nil? (search/generator-preview {:generator-center "3/0"
                                         :generator-units :ratio})))))

(deftest filter-results-test
  (let [data [{:coefs {1 1, 2 1}
               :g 1.5
               :mos/analysis [{:Ls "1L1s" :size 2}]}
              {:coefs {1 1, 2 2}
               :g 1.6
               :mos/analysis [{:Ls "1L2s" :size 3}]}]
        generator (search/parse-generator-filter
                   {:generator-center "760"
                    :generator-range "100"})]
    (is (= [1.5 1.6]
           (map :g (search/filter-results data {:generator generator}))))
    (is (= [1.6]
           (map :g (search/filter-results data
                                          {:generator generator
                                           :Ls-pattern "1L2s"}))))
    (is (= [1.5]
           (map :g (search/filter-results data
                                          {:generator generator
                                           :size 2}))))))

(deftest favorite-results-test
  (let [data [{:coefs {1 1, 2 1} :g 1.5}
              {:coefs {1 1, 2 2} :g 1.6}]]
    (is (= [{:coefs {1 1, 2 1} :g 1.5}]
           (search/favorite-results data #{"Hn = Hn-2 + Hn-1"})))
    (is (empty? (search/favorite-results data #{"Hn = 3Hn-3"})))
    (is (empty? (search/favorite-results data #{})))))

(deftest merge-generated-formulas-test
  (let [db-formula {:coefs {1 1, 2 1} :g 1.0 :mos/analysis []}
        stored-duplicate (assoc db-formula :g 99.0)
        invalid {:coefs {1 0, 2 1} :g 1.0 :mos/analysis []}
        created {:coefs {1 1, 3 2} :g 1.69 :mos/analysis []}
        merged (search/merge-generated-formulas [db-formula]
                                                [stored-duplicate
                                                 invalid
                                                 created
                                                 created])]
    (is (= [db-formula created] (:data merged)))
    (is (= [created] (:generated merged)))
    (is (nil? (search/find-exact-formula [created]
                                         {1 1, 2 1})))))
