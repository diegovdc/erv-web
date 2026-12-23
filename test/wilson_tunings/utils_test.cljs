(ns wilson-tunings.utils-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [wilson-tunings.utils :as utils]))

(deftest format-test
  (testing "formats common Clojure-style format specifiers"
    (is (= "note 1, ratio 1.50, label A"
           (utils/format "note %d, ratio %.2f, label %s" 1 1.5 "A")))
    (is (= "100%" (utils/format "100%%")))
    (is (= "plain" (utils/format "plain")))))
