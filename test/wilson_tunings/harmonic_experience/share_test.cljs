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

(deftest tuning-token-roundtrip-test
  (let [state (assoc (base-state)
                     :root-midi 69
                     :tuning-name "My Tuning"
                     :tuning-description "Shared description")
        decoded (share/decode-tuning-token (share/encode-tuning state))]
    (is (some? decoded))
    (is (= :custom (:source decoded)))
    (is (= 69 (:root-midi decoded)))
    (is (= "My Tuning" (:tuning-name decoded)))
    (is (= "Shared description" (:tuning-description decoded)))
    (is (= 7 (tuning/scale-size (:scale-data decoded))))
    (is (tuning/rational-scale? (:scale-data decoded)))
    (is (= (tuning/scale-period (:scale-data state))
           (tuning/scale-period (:scale-data decoded))))
    (is (= "1, 9/8, 5/4, 4/3, 3/2, 5/3, 15/8"
           (:custom-ratios decoded)))
    (is (= "2" (:custom-period decoded)))))

(deftest tuning-payload-only-contains-tuning-test
  (let [state (-> (base-state)
                  (assoc :source :archive
                         :drone {:pitches []}
                         :trainer {:degrees #{}}
                         :master-volume 0.2))
        payload (share/tuning-payload state)]
    (is (= #{:version :scale :period :root-midi :source
             :name :description}
           (set (keys payload))))
    (is (= :custom (:source payload)))))

(deftest archive-and-library-metadata-roundtrip-test
  (let [archive-state (-> (base-state)
                          (assoc :applied-source :archive
                                 :tuning-name "fokker_12.scl"
                                 :tuning-description "Fokker scale")
                          (assoc-in [:scale-data :meta :scale-archive/id] "abc")
                          (assoc-in [:scale-data :meta :scale-archive/filename]
                                    "fokker_12.scl")
                          (assoc-in [:scale-data :meta :scale-archive/rotation]
                                    3))
        archive-decoded (share/decode-tuning-token
                         (share/encode-tuning archive-state))
        library-state (-> (base-state)
                          (assoc :applied-source :library
                                 :library {:selected-name "My Library"})
                          (assoc-in [:scale-data :meta :scale-archive/rotation]
                                    1))
        library-decoded (share/decode-tuning-token
                         (share/encode-tuning library-state))]
    (is (= "abc" (get-in archive-decoded
                        [:scale-data :meta :scale-archive/id])))
    (is (= "fokker_12.scl"
           (get-in archive-decoded
                   [:scale-data :meta :scale-archive/filename])))
    (is (= 3 (get-in archive-decoded
                    [:scale-data :meta :scale-archive/rotation])))
    (is (= "My Library" (:library-name library-decoded)))
    (is (= :library (:source library-decoded)))))

(deftest non-rational-tuning-token-is-rejected-test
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
