(ns wilson-tunings.i18n-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [wilson-tunings.i18n :as i18n]
   [wilson-tunings.i18n-data :as data]))

(deftest normalize-locale-test
  (testing "base language prefixes are supported"
    (is (= :es (i18n/normalize-locale "es-MX")))
    (is (= :es (i18n/normalize-locale :es)))
    (is (= :en (i18n/normalize-locale "en-GB"))))
  (testing "unsupported or empty values are ignored"
    (is (nil? (i18n/normalize-locale "fr-FR")))
    (is (nil? (i18n/normalize-locale nil)))
    (is (nil? (i18n/normalize-locale "")))))

(deftest interpolate-test
  (is (= "Hello Ada, {missing}"
         (i18n/interpolate "Hello {name}, {missing}" {:name "Ada"})))
  (is (= "X 5 and 5" (i18n/interpolate "X {a} and {a}" {:a 5})))
  (is (= "No placeholders" (i18n/interpolate "No placeholders" nil))))

(deftest translation-test
  (let [original-locale @i18n/current-locale]
    (try
      (reset! i18n/current-locale :en)
      (is (= "Erv Wilson's Tunings Explorer" (i18n/tr :app.title)))
      (is (= "Error: problem"
             (i18n/tr :player.midi.error {:message "problem"})))

      (reset! i18n/current-locale :es)
      (is (= "Explorador de afinaciones de Erv Wilson" (i18n/tr :app.title)))
      (is (= "Error: problema"
             (i18n/tr :player.midi.error {:message "problema"})))
      (finally
        (reset! i18n/current-locale original-locale)))))

(deftest missing-translation-fallback-test
  (let [original-locale @i18n/current-locale
        original-warned @i18n/warned-ids]
    (try
      (reset! i18n/warned-ids #{:test.english-only :test.missing})
      (with-redefs [data/strings {:en {:test.english-only "English fallback"}
                                  :es {}}]
        (reset! i18n/current-locale :es)
        (is (= "English fallback" (i18n/tr :test.english-only)))
        (is (= "test.missing" (i18n/tr :test.missing))))
      (finally
        (reset! i18n/current-locale original-locale)
        (reset! i18n/warned-ids original-warned)))))
