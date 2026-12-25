(ns wilson-tunings.scale-collection-export-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   ["fflate" :refer [strFromU8 unzipSync]]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [wilson-tunings.scale-collection-export :as collection]))

(defn- ratio
  [text]
  (exact/parse-ratio text))

(defn- scale-data
  []
  {:meta {:period (ratio "2")}
   :scale (ratios/ratios->scale
           2
           [(ratio "1")
            (ratio "5/4")
            (ratio "3/2")])})

(defn- native-scale-data
  []
  {:meta {:period 2}
   :scale [{:bounded-ratio 1.5
            :bounding-period 2}]})

(defn- entry
  [name description scale-data]
  {:name name
   :description description
   :state {:scale-data scale-data}})

(defn- entries
  []
  [(entry "Just major" "A just scale" (scale-data))
   (entry "Another scale" "Another description" (scale-data))])

(defn- note-with-exact-ratio
  [notes ratio-string]
  (some (fn [note]
          (when (= ratio-string
                   (:erv/exact-bounded-ratio note))
            note))
        notes))

(deftest collection-data-test
  (let [data (collection/collection-data
              (conj (entries)
                    (entry "Native" "Native ratios" (native-scale-data))))
        scales (:scales data)
        just (first scales)
        just-notes (:scale just)]
    (is (= :erv-web/scale-collection (:format data)))
    (is (= 1 (:version data)))
    (is (= ["Just major" "Another scale" "Native"]
           (mapv :name scales)))
    (is (= ["A just scale" "Another description" "Native ratios"]
           (mapv :description scales)))
    (is (= [true true false] (mapv :rational? scales)))
    (is (= (:meta (scale-data)) (:meta just)))
    (is (= 3 (count just-notes)))
    (testing "Exact ratio fields get exact-string backups"
      (let [note (note-with-exact-ratio just-notes "3/2")]
        (is (some? note))
        (is (exact/exact? (:bounded-ratio note)))
        (is (exact/exact? (:bounding-period note)))
        (is (exact/exact? (:ratio note)))
        (is (= "2" (:erv/exact-bounding-period note)))
        (is (= "3/2" (:erv/exact-ratio note)))))
    (testing "Native note ratios stay native and have no exact backup"
      (let [note (first (:scale (last scales)))]
        (is (not (exact/exact? (:bounded-ratio note))))
        (is (nil? (:erv/exact-bounded-ratio note)))))))

(deftest collection-edn-test
  (let [edn (collection/collection-edn
             (conj (entries)
                   (entry "Native" "Native ratios" (native-scale-data))))]
    (is (str/includes? edn ":format :erv-web/scale-collection"))
    (is (str/includes? edn ":rational? true"))
    (is (str/includes? edn ":rational? false"))
    (is (str/includes? edn ":bounded-ratio 3/2"))
    (is (str/includes? edn ":erv/exact-bounded-ratio \"3/2\""))
    (is (str/includes? edn ":bounding-period 2"))
    (is (str/includes? edn ":erv/exact-bounding-period \"2\""))
    (is (str/includes? edn ":ratio 3/2"))
    (is (str/includes? edn ":erv/exact-ratio \"3/2\""))
    (is (str/includes? edn ":bounded-ratio 1.5"))))

(deftest collection-json-test
  (let [json (collection/collection-json
              (conj (entries)
                    (entry "Native" "Native ratios" (native-scale-data))))
        parsed (-> json js/JSON.parse (js->clj :keywordize-keys true))
        scales (:scales parsed)
        just (first scales)
        notes (:scale just)
        note (note-with-exact-ratio notes "3/2")]
    (is (= "erv-web/scale-collection" (:format parsed)))
    (is (= 1 (:version parsed)))
    (is (= ["Just major" "Another scale" "Native"]
           (mapv :name scales)))
    (is (= [true true false] (mapv :rational? scales)))
    (is (= 2 (:period (:meta just))))
    (testing "Numeric ratio fields stay numbers with exact backups"
      (is (some? note))
      (is (number? (:bounded-ratio note)))
      (is (= 1.5 (:bounded-ratio note)))
      (is (= 2 (:bounding-period note)))
      (is (= "3/2" (:erv/exact-bounded-ratio note)))
      (is (= "2" (:erv/exact-bounding-period note)))
      (is (= "3/2" (:erv/exact-ratio note))))
    (testing "Native ratios have no exact backup"
      (let [note (first (:scale (last scales)))]
        (is (number? (:bounded-ratio note)))
        (is (nil? (:erv/exact-bounded-ratio note)))))))

(deftest scl-kbm-collection-test
  (let [valid (entry "A/B" "First" (scale-data))
        colliding (entry "A-B" "Second" (scale-data))
        invalid (entry "No root" "Needs normalizing"
                       {:meta {:period (ratio "2")}
                        :scale (vec (rest (:scale (scale-data))))})
        result (collection/scl-kbm-files [valid colliding invalid])
        filenames (set (map :filename (:files result)))
        skipped (:skipped result)]
    (testing "Only complete scales become files"
      (is (= 4 (count (:files result))))
      (is (= 1 (count skipped)))
      (is (= "No root" (:name (first skipped))))
      (is (= "missing 1/1" (:reason (first skipped)))))
    (testing "Filenames stay unique after sanitization"
      (is (= #{"A-B.scl" "A-B.kbm" "A-B-1.scl" "A-B-1.kbm"}
             filenames)))
    (testing "The zip contains the generated files"
      (let [zip (collection/collection-zip [valid colliding invalid])
            unzipped (unzipSync (:bytes zip))]
        (is (= filenames
               (set (map str (array-seq (js/Object.keys unzipped))))))
        (is (str/includes?
             (strFromU8 (aget unzipped "A-B.scl"))
             "! A-B.scl"))
        (is (str/includes?
             (strFromU8 (aget unzipped "A-B-1.kbm"))
             "! A-B-1.kbm"))))))
