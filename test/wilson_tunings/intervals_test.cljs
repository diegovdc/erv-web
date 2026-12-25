(ns wilson-tunings.intervals-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.utils.conversions :as conv]
   [erv.utils.exact :as exact]
   [wilson-tunings.intervals :as intervals]))

(defn- exact-string
  [value]
  (some-> value exact/exact->string))

(deftest parse-ratio-test
  (testing "Integers and slash ratios"
    (is (= "3" (exact-string (intervals/parse-ratio "3"))))
    (is (= "3/2" (exact-string (intervals/parse-ratio "3/2"))))
    (is (= "3/2" (exact-string (intervals/parse-ratio " 3 / 2 "))))
    (is (= "3/2" (exact-string (intervals/parse-ratio "+3/2"))))
    (is (= "-3/2" (exact-string (intervals/parse-ratio "-3/2"))))
    (is (= "-3/2" (exact-string (intervals/parse-ratio "3/-2")))))
  (testing "Decimal and scientific input is rationalized exactly"
    (is (= "3/2" (exact-string (intervals/parse-ratio "1.5"))))
    (is (= "3/4" (exact-string (intervals/parse-ratio "1.5/2"))))
    (is (= 150 (exact/->native (intervals/parse-ratio "1.5e2"))))
    (is (= 0.5 (exact/->native (intervals/parse-ratio ".5")))))
  (testing "Invalid forms are rejected"
    (doseq [value ["" "abc" "3/0" "3/2/1" "0x10" "Infinity" "1 1/2" "3/"]]
      (is (nil? (intervals/parse-ratio value)) (pr-str value)))))

(deftest parse-number-test
  (is (= 700 (intervals/parse-number "700")))
  (is (= 100 (intervals/parse-number "1e2")))
  (is (= -0.5 (intervals/parse-number "-.5")))
  (is (nil? (intervals/parse-number "3/2")))
  (is (nil? (intervals/parse-number "abc")))
  (is (nil? (intervals/parse-number "Infinity"))))

(deftest parse-interval-test
  (testing "Ratios and decimals"
    (is (= "3/2" (exact-string (intervals/parse-interval "3/2"))))
    (is (= "3/2" (exact-string (intervals/parse-interval "1.5"))))
    (is (= "1" (exact-string (intervals/parse-interval "1")))))
  (testing "Cents notation"
    (is (= (exact-string
            (exact/rationalize (conv/cents->ratio 700)))
           (exact-string (intervals/parse-interval "700c"))))
    (is (= (exact-string
            (exact/rationalize (conv/cents->ratio 700)))
           (exact-string (intervals/parse-interval "700C")))))
  (testing "Intervals must be positive and malformed cents are rejected"
    (doseq [value ["0" "-3/2" "0c" "-10c" "" "3/2c" "abc"]]
      (is (nil? (intervals/parse-interval value)) (pr-str value)))))

(deftest list-parsers-test
  (testing "Comma/whitespace-separated ratio lists"
    (is (= ["1" "3/2" "3/2"]
           (mapv exact-string
                 (intervals/parse-ratio-list "1, 3/2\n1.5"))))
    (is (nil? (intervals/parse-ratio-list "1, bad")))
    (is (nil? (intervals/parse-ratio-list "")))
    (is (nil? (intervals/parse-ratio-list "1|2"))))
  (testing "Positive ratio lists reject nonpositive values"
    (is (nil? (intervals/parse-positive-ratio-list "1 -2")))
    (is (= ["1" "3/2"]
           (mapv exact-string
                 (intervals/parse-positive-ratio-list "1 3/2")))))
  (testing "Interval lists accept cents"
    (is (= 3 (count (intervals/parse-interval-list "1 3/2 700c"))))
    (is (nil? (intervals/parse-interval-list "1 700c bogus")))))
