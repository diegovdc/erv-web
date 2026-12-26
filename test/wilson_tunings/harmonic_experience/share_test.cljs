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

(deftest tuning-token-roundtrip-test
  (let [state (assoc (base-state) :root-midi 69)
        payload (share/tuning-payload state)
        decoded (share/decode-tuning-token (share/encode-tuning state))]
    (is (= #{:v :source :ratios :period :root-midi} (set (keys payload))))
    (is (some? decoded))
    (is (= :custom (:source decoded)))
    (is (= 69 (:root-midi decoded)))
    (is (= 7 (tuning/scale-size (:scale-data decoded))))
    (is (tuning/rational-scale? (:scale-data decoded)))
    (is (= (tuning/scale-period (:scale-data state))
           (tuning/scale-period (:scale-data decoded))))
    (is (= "1, 9/8, 5/4, 4/3, 3/2, 5/3, 15/8"
           (:custom-ratios decoded)))
    (is (= "2" (:custom-period decoded)))
    (is (nil? (:tuning-name decoded)))))

(deftest custom-ratio-token-roundtrips-reduced-ratios-test
  (let [{:keys [scale-data]} (tuning/generate-custom "1, 3/2, 9/4" "2")
        state (assoc (base-state) :scale-data scale-data)
        decoded (share/decode-tuning-token (share/encode-tuning state))]
    (is (some? decoded))
    (is (= (:scale scale-data) (:scale (:scale-data decoded))))
    (is (= (tuning/scale-period scale-data)
           (tuning/scale-period (:scale-data decoded))))))

(deftest tuning-payload-only-contains-tuning-test
  (let [state (-> (base-state)
                  (assoc :source :archive
                         :drone {:pitches []}
                         :trainer {:degrees #{}}
                         :master-volume 0.2))
        payload (share/tuning-payload state)]
    (is (= :custom (:source payload)))
    (is (= #{:v :source :ratios :period :root-midi} (set (keys payload))))
    (is (not (contains? payload :scale)))))

(deftest archive-and-library-payloads-use-references-test
  (let [archive-state (-> (base-state)
                          (assoc :applied-source :archive)
                          (assoc-in [:scale-data :meta :scale-archive/id] "abc")
                          (assoc-in [:scale-data :meta :scale-archive/filename]
                                    "fokker_12.scl")
                          (assoc-in [:scale-data :meta :scale-archive/rotation] 3))
        archive-payload (share/tuning-payload archive-state)
        archive-decoded (share/decode-tuning-token
                         (share/encode-tuning archive-state))
        library-state (-> (base-state)
                          (assoc :applied-source :library
                                 :library {:selected-name "My Library"}))
        library-payload (share/tuning-payload library-state)
        library-decoded (share/decode-tuning-token
                         (share/encode-tuning library-state))]
    (is (= #{:v :source :id :rotation :root-midi}
           (set (keys archive-payload))))
    (is (= "abc" (:id archive-payload)))
    (is (= 3 (:rotation archive-payload)))
    (is (= {:source :archive
            :root-midi 60
            :archive-id "abc"
            :archive-rotation 3}
           archive-decoded))
    (is (= #{:v :source :name :root-midi}
           (set (keys library-payload))))
    (is (= "My Library" (:name library-payload)))
    (is (= {:source :library
            :root-midi 60
            :library-name "My Library"}
           library-decoded))))

(deftest legacy-full-token-still-decodes-test
  (let [scale-data (tuning/default-scale-data)
        legacy-payload {:version 1
                        :scale (legacy-scale scale-data)
                        :period (tuning/scale-period scale-data)
                        :root-midi 69
                        :source :custom
                        :name "Legacy Name"
                        :description "Legacy description"}
        decoded (share/decode-tuning-token
                 (session/encode-data legacy-payload))]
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
        decoded (share/decode-tuning-token
                 (session/encode-data legacy-payload))]
    (is (some? decoded))
    (is (= "abc" (get-in decoded
                        [:scale-data :meta :scale-archive/id])))
    (is (= "fokker_12.scl"
           (get-in decoded [:scale-data :meta :scale-archive/filename])))
    (is (= 3 (get-in decoded
                    [:scale-data :meta :scale-archive/rotation])))))

(deftest compact-token-requires-source-reference-test
  (doseq [payload [{:v 2 :source :archive :root-midi 60}
                   {:v 2 :source :archive :id "" :root-midi 60}
                   {:v 2 :source :library :name "" :root-midi 60}
                   {:v 2 :source :custom :ratios "" :period "2" :root-midi 60}
                   {:v 2 :source :custom :ratios "1, 3/2" :period "2"
                    :root-midi 128}]]
    (is (nil? (share/decode-tuning-token (session/encode-data payload))))))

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
