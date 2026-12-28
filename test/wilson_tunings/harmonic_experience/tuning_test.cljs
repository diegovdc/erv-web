(ns wilson-tunings.harmonic-experience.tuning-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.utils.exact :as exact]
   [wilson-tunings.harmonic-experience.tuning :as tuning]))

(defn- close?
  [a b]
  (< (Math/abs (- a b)) 1e-6))

(deftest default-scale-and-degree-math-test
  (let [scale-data (tuning/default-scale-data)
        root (tuning/root-frequency 60)]
    (testing "the default custom scale is a seven-note rational octave scale"
      (is (= 7 (tuning/scale-size scale-data)))
      (is (tuning/rational-scale? scale-data))
      (is (= 2 (exact/->native (tuning/scale-period scale-data)))))

    (testing "degree frequencies use the root and period"
      (is (close? root (tuning/degree-frequency scale-data 60 0)))
      (is (close? (* 2 root) (tuning/degree-frequency scale-data 60 7)))
      (is (close? (* root (exact/->native
                           (tuning/degree-ratio scale-data 2)))
                  (tuning/degree-frequency scale-data 60 2)))
      (is (= "5/4" (tuning/ratio-label
                    (tuning/degree-ratio scale-data 2)))))

    (testing "trainer periods multiply the selected degree frequency"
      (is (close? (* root 0.5 1.25)
                  (tuning/trainer-frequency scale-data 60 2 0.5))))

    (testing "octave transposition doubles or halves without changing the ratio"
      (is (close? (* 2 root) (tuning/transpose-octaves root 1)))
      (is (close? (* root 0.5) (tuning/transpose-octaves root -1)))
      (is (close? (* 4 root) (tuning/transpose-octaves root 2)))
      (is (= 0.25 (tuning/octave-factor -2))))

    (testing "the keyboard wrapper maps MIDI notes across scale periods"
      (let [base (tuning/keyboard-note-data scale-data 60 60)
            wrapped (tuning/keyboard-note-data scale-data 60 67)]
        (is (= 0 (:degree base)))
        (is (= 0 (:rational-degree base)))
        (is (= "1" (tuning/ratio-label (:ratio base))))
        (is (= 7 (:degree wrapped)))
        (is (= 0 (:rational-degree wrapped)))
        (is (close? (* 2 root) (:frequency wrapped)))))

    (testing "a MIDI note can be converted to a sounding frequency"
      (is (close? 440.0 (tuning/root-frequency 69))))))

(deftest ratio-interval-and-rationality-test
  (testing "intervals are calculated from the two played ratios"
    (let [interval (tuning/interval-between
                    (exact/parse-ratio "5/4")
                    (exact/parse-ratio "3/2"))]
      (is (= 1.2 (exact/->native interval)))
      (is (close? 315.641287 (tuning/ratio-cents interval)))))

  (testing "non-rational scales are rejected for lattice use"
    (is (false? (tuning/rational-scale?
                 {:scale [{:bounded-ratio 1.0
                           :bounding-period 2.0}]}))))

  (testing "custom ratio generation produces a normalized scale"
    (let [{:keys [scale-data error]}
          (tuning/generate-custom "1, 5/4, 3/2" "2")]
      (is (nil? error))
      (is (= 3 (tuning/scale-size scale-data)))
      (is (tuning/rational-scale? scale-data)))))

(deftest scale-remapping-test
  (let [old-scale (:scale-data (tuning/generate-custom "1, 5/4, 3/2" "2"))
        added-scale (:scale-data (tuning/generate-custom
                                  "1, 5/4, 3/2, 7/4" "2"))
        inserted-scale (:scale-data (tuning/generate-custom
                                     "1, 9/8, 5/4, 3/2" "2"))
        removed-scale (:scale-data (tuning/generate-custom "1, 3/2" "2"))]
    (testing "added notes are not checked"
      (is (= #{0 1 2}
             (tuning/remap-degrees old-scale added-scale #{0 1 2})))
      (is (= #{0 2}
             (tuning/remap-degrees old-scale added-scale #{0 2}))))
    (testing "inserted notes shift the surviving checked degrees"
      (is (= #{2 3}
             (tuning/remap-degrees old-scale inserted-scale #{1 2}))))
    (testing "removed notes disappear from the selection"
      (is (= #{0}
             (tuning/remap-degrees old-scale removed-scale #{0 1}))))
    (testing "drone pitches follow their ratios and removed pitches are dropped"
      (let [pitches [{:id 1
                      :degree 0
                      :period-shift 0
                      :octave-shift 0
                      :amp 0.5}
                     {:id 2
                      :degree 1
                      :period-shift 1
                      :octave-shift 2
                      :amp 0.25}]]
        (is (= [{:id 1
                 :degree 0
                 :period-shift 0
                 :octave-shift 0
                 :amp 0.5}
                {:id 2
                 :degree 1
                 :period-shift 1
                 :octave-shift 2
                 :amp 0.25}]
               (tuning/remap-drone-pitches old-scale added-scale pitches)))
        (is (= [{:id 1
                 :degree 0
                 :period-shift 0
                 :octave-shift 0
                 :amp 0.5}]
               (tuning/remap-drone-pitches old-scale removed-scale pitches))))
      (is (= "1, 6/5, 8/5"
             (tuning/scale-ratios-text
              (tuning/rotate-scale 1 old-scale)))))))
