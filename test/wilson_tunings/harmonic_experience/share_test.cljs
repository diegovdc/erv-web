(ns wilson-tunings.harmonic-experience.share-test
  (:require
   [clojure.test :refer [deftest is]]
   [erv.utils.exact :as exact]
   [wilson-tunings.editor.session :as session]
   [wilson-tunings.harmonic-experience.share :as share]
   [wilson-tunings.harmonic-experience.tuning :as tuning]))

(defn- base-state
  []
  {:scale-data (tuning/default-scale-data)
   :root-midi 60
   :applied-source :custom
   :tuning-name nil
   :tuning-description nil
   :library {:selected-name nil}})

(defn- legacy-scale
  [scale-data]
  (mapv #(select-keys % [:bounded-ratio :bounding-period])
        (:scale scale-data)))

(defn- scale-labels
  [scale-data]
  (mapv (comp tuning/ratio-label :bounded-ratio)
        (:scale scale-data)))

(deftest custom-tuning-url-roundtrip-test
  (let [state (-> (base-state)
                  (assoc :root-midi 69)
                  (assoc-in [:custom :period] "3"))
        params (share/tuning-params state)
        decoded (share/decode-tuning-url params)]
    (is (= {:tuning "1, 9/8, 5/4, 4/3, 3/2, 5/3, 15/8"
            :mode 0}
           params))
    (is (not (contains? params :root-midi)))
    (is (some? decoded))
    (is (= :custom (:source decoded)))
    (is (= 7 (tuning/scale-size (:scale-data decoded))))
    (is (tuning/rational-scale? (:scale-data decoded)))
    (is (= "1, 9/8, 5/4, 4/3, 3/2, 5/3, 15/8"
           (:custom-ratios decoded)))
    (is (= "2" (:custom-period decoded)))
    (is (not (contains? decoded :root-midi)))))

(deftest custom-mode-rotates-ratios-test
  (let [params {:tuning "1, 5/4, 3/2"
                :mode "1"}
        decoded (share/decode-tuning-url params)]
    (is (some? decoded))
    (is (= ["1" "6/5" "8/5"]
           (scale-labels (:scale-data decoded))))
    (is (= "1, 6/5, 8/5" (:custom-ratios decoded)))
    (is (= "2" (:custom-period decoded)))))

(deftest library-tuning-url-uses-ratios-test
  (let [state (-> (base-state)
                  (assoc :applied-source :library
                         :tuning-name "HX Library Scale"
                         :library {:selected-name "HX Library Scale"}))
        params (share/tuning-params state)
        decoded (share/decode-tuning-url params)]
    (is (= {:tuning "1, 9/8, 5/4, 4/3, 3/2, 5/3, 15/8"
            :mode 0}
           params))
    (is (not (contains? params :name)))
    (is (= :custom (:source decoded)))
    (is (not (contains? decoded :library-name)))))

(deftest archive-tuning-url-uses-filename-and-mode-test
  (let [state (-> (base-state)
                  (assoc :applied-source :archive
                         :root-midi 69)
                  (assoc-in [:scale-data :meta :scale-archive/id] "abc")
                  (assoc-in [:scale-data :meta :scale-archive/source]
                            :scala-archive)
                  (assoc-in [:scale-data :meta :scale-archive/filename]
                            "fokker_12.scl")
                  (assoc-in [:scale-data :meta :scale-archive/rotation] 3))
        params (share/tuning-params state)
        decoded (share/decode-tuning-url params)]
    (is (= {:tuning "fokker_12.scl"
            :mode 3
            :archive "scala-archive"}
           params))
    (is (= {:source :archive
            :archive :scala-archive
            :archive-filename "fokker_12.scl"
            :archive-rotation 3}
           decoded))))

(deftest non-scala-archive-tuning-url-keeps-archive-id-test
  (let [state (-> (base-state)
                  (assoc :applied-source :archive))
        state (-> state
                  (assoc-in [:scale-data :meta :scale-archive/source]
                            :semantic-danielou-53)
                  (assoc-in [:scale-data :meta :scale-archive/filename]
                            "semantic-12.scl"))
        params (share/tuning-params state)
        decoded (share/decode-tuning-url params)]
    (is (= {:tuning "semantic-12.scl"
            :mode 0
            :archive "semantic-danielou-53"}
           params))
    (is (= {:source :archive
            :archive :semantic-danielou-53
            :archive-filename "semantic-12.scl"
            :archive-rotation 0}
           decoded))))

(deftest archive-tuning-url-defaults-missing-archive-to-scala-test
  (let [decoded (share/decode-tuning-url
                 {:tuning "fokker_12.scl"
                  :mode "3"})]
    (is (= {:source :archive
            :archive :scala-archive
            :archive-filename "fokker_12.scl"
            :archive-rotation 3}
           decoded))))

(deftest legacy-full-token-still-decodes-test
  (let [scale-data (tuning/default-scale-data)
        legacy-payload {:version 1
                        :scale (legacy-scale scale-data)
                        :period (tuning/scale-period scale-data)
                        :root-midi 69
                        :source :custom
                        :name "Legacy Name"
                        :description "Legacy description"}
        decoded (share/decode-tuning-url
                 {:tuning (session/encode-data legacy-payload)})]
    (is (some? decoded))
    (is (= :custom (:source decoded)))
    (is (= 69 (:root-midi decoded)))
    (is (= "Legacy Name" (:tuning-name decoded)))
    (is (= "Legacy description" (:tuning-description decoded)))
    (is (= (count (:scale scale-data))
           (tuning/scale-size (:scale-data decoded))))
    (is (= "1, 9/8, 5/4, 4/3, 3/2, 5/3, 15/8"
           (:custom-ratios decoded)))))

(deftest legacy-archive-token-preserves-archive-metadata-test
  (let [scale-data (tuning/default-scale-data)
        legacy-payload {:version 1
                        :scale (legacy-scale scale-data)
                        :period (tuning/scale-period scale-data)
                        :root-midi 60
                        :source :archive
                        :archive-meta {:scale-archive/id "abc"
                                       :scale-archive/filename "fokker_12.scl"
                                       :scale-archive/rotation 3}}
        decoded (share/decode-tuning-url
                 {:tuning (session/encode-data legacy-payload)})]
    (is (some? decoded))
    (is (= "abc" (get-in decoded
                        [:scale-data :meta :scale-archive/id])))
    (is (= "fokker_12.scl"
           (get-in decoded [:scale-data :meta :scale-archive/filename])))
    (is (= 3 (get-in decoded
                    [:scale-data :meta :scale-archive/rotation])))))

(deftest invalid-simple-tuning-url-is-rejected-test
  (doseq [params [{:tuning "1, 3/2" :mode "not-a-number"}
                  {:tuning "" :mode "0"}]]
    (is (nil? (share/decode-tuning-url params)))))

(deftest non-rational-legacy-tuning-token-is-rejected-test
  (let [payload {:version 1
                 :scale [{:bounded-ratio (exact/parse-ratio "1")
                          :bounding-period (exact/parse-ratio "2")}
                         {:bounded-ratio 1.5
                          :bounding-period (exact/parse-ratio "2")}]
                 :period (exact/parse-ratio "2")
                 :root-midi 60
                 :source :custom
                 :name nil
                 :description nil}
        token (session/encode-data payload)]
    (is (nil? (share/decode-tuning-token token)))))
