(ns wilson-tunings.harmonic-experience.storage-test
  (:require
   [clojure.test :refer [deftest is]]
   [erv.utils.exact :as exact]
   [wilson-tunings.harmonic-experience.storage :as storage]
   [wilson-tunings.harmonic-experience.tuning :as tuning]))

(defn- base-state
  []
  (let [scale-data (tuning/default-scale-data)]
    {:source :custom
     :applied-source :custom
     :scale-data scale-data
     :rotation 0
     :tuning-name nil
     :tuning-description nil
     :root-midi 60
     :custom {:ratios tuning/default-ratios
              :period tuning/default-period
              :error nil}
     :library {:entries []
               :filters {:size ""
                         :text ""
                         :rational :any}
               :selected-name nil}
     :drone {:pitches [{:id 1
                        :degree 0
                        :period-shift 0
                        :octave-shift 0
                        :amp 0.5}]
             :next-id 2
             :running? false}
     :trainer {:degrees (set (range 7))
               :periods #{:half :unison :double}
               :timbre :tuning-monitor
               :octave-shift 0
               :running? false
               :last-note nil
               :last-interval nil}
     :master-volume 0.7
     :lattice-fullscreen? false
     :tuning-error nil
     :audio-error nil}))

(defn- configured-state
  []
  (let [scale-data (:scale-data (tuning/generate-custom "1, 5/4, 3/2" "2"))]
    (-> (base-state)
        (assoc :scale-data scale-data
               :rotation 2
               :tuning-name "Configured"
               :tuning-description "Saved description"
               :root-midi 69
               :master-volume 0.25
               :lattice-fullscreen? true)
        (assoc-in [:custom :ratios] "1, 3/2")
        (assoc-in [:custom :error] "transient")
        (assoc-in [:library :entries] [{:name "Library Entry"}])
        (assoc-in [:library :filters :size] "7")
        (assoc-in [:library :filters :text] "fokker")
        (assoc-in [:library :selected-name] "Library Entry")
        (assoc-in [:drone :pitches]
                  [{:id 1 :degree 0 :period-shift 1 :octave-shift 2 :amp 0.5}
                   {:id 2 :degree 1 :period-shift 0 :octave-shift -1 :amp 0.25}])
        (assoc-in [:drone :next-id] 3)
        (assoc-in [:drone :running?] true)
        (assoc-in [:trainer :degrees] #{1 2})
        (assoc-in [:trainer :periods] #{:unison})
        (assoc-in [:trainer :timbre] :sine)
        (assoc-in [:trainer :octave-shift] 2)
        (assoc-in [:trainer :running?] true)
        (assoc-in [:trainer :last-note] {:ratio (exact/parse-ratio "3/2")})
        (assoc-in [:trainer :last-interval] (exact/parse-ratio "5/4"))
        (assoc :tuning-error "transient" :audio-error "transient"))))

(deftest snapshot-excludes-transient-state-test
  (let [snapshot (storage/state-snapshot (configured-state))]
    (is (= "1, 3/2" (get-in snapshot [:custom :ratios])))
    (is (not (contains? (:custom snapshot) :error)))
    (is (not (contains? (:library snapshot) :entries)))
    (is (= "7" (get-in snapshot [:library :filters :size])))
    (is (not (contains? (:drone snapshot) :running?)))
    (is (not (contains? (:trainer snapshot) :running?)))
    (is (not (contains? (:trainer snapshot) :last-note)))
    (is (not (contains? (:trainer snapshot) :last-interval)))
    (is (not (contains? snapshot :tuning-error)))
    (is (not (contains? snapshot :audio-error)))
    (is (= 2 (:rotation snapshot)))
    (is (true? (:lattice-fullscreen? snapshot)))))

(deftest restore-state-roundtrip-test
  (let [configured (configured-state)
        restored (storage/restore-state (base-state)
                                        (storage/state-snapshot configured))]
    (is (some? restored))
    (is (= (:scale-data configured) (:scale-data restored)))
    (is (= "Configured" (:tuning-name restored)))
    (is (= "Saved description" (:tuning-description restored)))
    (is (= 69 (:root-midi restored)))
    (is (= 2 (:rotation restored)))
    (is (= 0.25 (:master-volume restored)))
    (is (true? (:lattice-fullscreen? restored)))
    (is (= "1, 3/2" (get-in restored [:custom :ratios])))
    (is (= "2" (get-in restored [:custom :period])))
    (is (nil? (get-in restored [:custom :error])))
    (is (= "Library Entry" (get-in restored [:library :selected-name])))
    (is (= "7" (get-in restored [:library :filters :size])))
    (is (= "fokker" (get-in restored [:library :filters :text])))
    (is (= [] (get-in restored [:library :entries])))
    (is (= (:pitches (:drone configured)) (get-in restored [:drone :pitches])))
    (is (= 3 (get-in restored [:drone :next-id])))
    (is (false? (get-in restored [:drone :running?])))
    (is (= #{1 2} (get-in restored [:trainer :degrees])))
    (is (= #{:unison} (get-in restored [:trainer :periods])))
    (is (= :sine (get-in restored [:trainer :timbre])))
    (is (= 2 (get-in restored [:trainer :octave-shift])))
    (is (false? (get-in restored [:trainer :running?])))
    (is (nil? (get-in restored [:trainer :last-note])))
    (is (nil? (get-in restored [:trainer :last-interval])))
    (is (nil? (:tuning-error restored)))
    (is (nil? (:audio-error restored)))))

(deftest restore-state-rejects-invalid-scale-test
  (let [snapshot (storage/state-snapshot (configured-state))
        invalid-scale {:meta {:period (exact/parse-ratio "2")}
                       :scale [{:bounded-ratio (exact/parse-ratio "1")
                                :bounding-period (exact/parse-ratio "2")}
                               {:bounded-ratio 1.5
                                :bounding-period (exact/parse-ratio "2")}]}]
    (is (nil? (storage/restore-state (base-state)
                                     (assoc snapshot :scale-data invalid-scale))))
    (is (nil? (storage/restore-state (base-state)
                                     (assoc snapshot :scale-data nil))))))

(deftest restore-state-validates-top-level-settings-test
  (let [snapshot (-> (storage/state-snapshot (configured-state))
                     (assoc :root-midi 200
                            :rotation -2
                            :master-volume 2
                            :source :bogus))
        restored (storage/restore-state (base-state) snapshot)]
    (is (some? restored))
    (is (= 60 (:root-midi restored)))
    (is (= 0 (:rotation restored)))
    (is (= 0.7 (:master-volume restored)))
    (is (= :custom (:source restored)))))
