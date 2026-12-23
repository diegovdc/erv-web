(ns wilson-tunings.mos-inputs-test
  (:require
   [clojure.test :refer [deftest is]]
   [erv.mos.core :as mos]
   [wilson-tunings.mos-inputs :as mos-inputs]))

(deftest generate-mos-test
  (is (= (mos/make-mos 12 7)
         (mos-inputs/generate 12 7))))
