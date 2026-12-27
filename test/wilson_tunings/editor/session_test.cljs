(ns wilson-tunings.editor.session-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.utils.exact :as exact]
   [wilson-tunings.editor.session :as session]))

(deftest encode-decode-data-test
  (let [five-four (exact/parse-ratio "5/4")
        three (exact/parse-ratio "3")
        data {:name "Test name"
              :description "Description with unicode: escala"
              :native 1.5
              :scale-data {:meta {:period three}
                           :scale [{:bounded-ratio five-four
                                    :bounding-period three}
                                   {:bounded-ratio three
                                    :bounding-period three}]}
              :custom-edges #{five-four}}
        encoded (session/encode-data data)
        decoded (session/decode-data encoded)]
    (is (string? encoded))
    (is (map? decoded))
    (is (= "Test name" (:name decoded)))
    (is (= "Description with unicode: escala" (:description decoded)))
    (is (= 1.5 (:native decoded)))
    (is (= (get-in decoded [:scale-data :meta :period]) three))
    (is (exact/exact?
         (get-in decoded [:scale-data :scale 0 :bounded-ratio])))
    (is (contains? (:custom-edges decoded) five-four))))

(deftest invalid-data-decodes-to-nil
  (is (nil? (session/decode-data "not base64"))))

(deftest tab-share-payload-test
  (let [tab {:name "Legacy"}
        synth {:volume -17}]
    (testing "legacy bare-tab payloads stay readable"
      (is (= {:tab tab} (session/unpack-tab-share tab))))
    (testing "new payloads carry synth settings"
      (let [payload (session/tab-share-payload tab synth)]
        (is (= {:tab tab :synth-settings synth} payload))
        (is (= {:tab tab :synth-settings synth}
               (session/unpack-tab-share payload)))))
    (testing "payloads without synth settings omit the key"
      (is (= {:tab tab} (session/tab-share-payload tab nil))))))
