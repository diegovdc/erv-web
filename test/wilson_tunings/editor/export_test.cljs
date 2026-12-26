(ns wilson-tunings.editor.export-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [erv.scale.scl :as scl]
   [erv.utils.conversions :as conv]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [wilson-tunings.editor.export :as export]
   [wilson-tunings.editor.transform :as transform]))

(defn- ratio
  [text]
  (exact/parse-ratio text))

(defn- scale-data
  []
  {:meta {:period 2}
   :scale (ratios/ratios->scale
           2
           [(ratio "1")
            (ratio "5/4")
            (ratio "3/2")])})

(deftest period-note-test
  (let [parent (scale-data)
        without-root (transform/remove-degrees parent [0])]
    (is (export/has-period-note? parent))
    (is (not (export/has-period-note? (:scale-data without-root))))))

(deftest kbm-degrees-test
  (let [parent (scale-data)
        with-added (transform/add-notes parent [(ratio "7/4")])
        selected (transform/select-degrees (:scale-data with-added) [0 1 2])]
    (is (= [0 1 2] (export/kbm-degrees (:scale-data selected))))))

(deftest export-warning-test
  (let [parent (scale-data)
        without-root (:scale-data
                      (transform/remove-degrees parent [0]))]
    (is (nil? (export/export-warning parent :scl)))
    (is (string? (export/export-warning without-root :scl)))))

(deftest kbm-options-test
  (let [parent (scale-data)
        valid {:kbm-middle-note "69"
               :kbm-frequency "440"
               :kbm-degrees "0, 1, 2"}]
    (is (= {:middle-note 69
            :frequency 440
            :degrees [0 1 2]}
           (export/parse-kbm-export-options valid parent)))
    (is (string? (export/parse-kbm-export-options
                  (assoc valid :kbm-middle-note "bad")
                  parent)))
    (is (string? (export/parse-kbm-export-options
                  (assoc valid :kbm-degrees "3")
                  parent)))))

(deftest scl-and-kbm-file-test
  (let [parent (scale-data)
        with-added (transform/add-notes parent [(ratio "7/4")])
        selected (transform/select-degrees (:scale-data with-added) [0 1])
        scale-data* (:scale-data selected)
        scl (export/make-supertuning-scl-file
             scale-data*
             {:name "my-scale"
              :description "An exported scale"})
        kbm (export/make-kbm-file
             scale-data*
             {:name "my-scale"
              :description "An exported scale"
              :degrees [0 1]
              :middle-note 69
              :frequency 440})]
    (testing "The SCL file uses the supertuning and supplied metadata"
      (is (= "my-scale.scl" (:filename scl)))
      (is (str/starts-with? (:content scl) "! my-scale.scl"))
      (is (str/includes? (:content scl) "An exported scale"))
      (is (str/includes? (:content scl) "\n 4\n")))

    (testing "The KBM file uses the selected KBM options and final degrees"
      (is (= "my-scale.kbm" (:filename kbm)))
      (is (str/starts-with? (:content kbm) "! my-scale.kbm"))
      (is (str/includes? (:content kbm) "An exported scale"))
      (is (str/includes? (:content kbm) "\n69\n"))
      (is (str/includes? (:content kbm) "\n440\n"))
      (is (str/includes? (:content kbm) "\n0\n1\n")))))

(deftest scl-name-normalization-test
  (is (= "scale.scl" (export/ensure-scl-name "")))
  (is (= "my-scale.scl" (export/ensure-scl-name "my-scale")))
  (is (= "my-scale.SCL" (export/ensure-scl-name "my-scale.SCL")))
  (is (= "my-scale.kbm" (export/kbm-name "my-scale"))))

(deftest scl-ratio-format-test
  (let [small (exact/parse-ratio "5/4")
        large (exact/parse-ratio "1000001/1000000")]
    (is (= "5/4" (scl/format-ratio small)))
    (is (= (str (conv/ratio->cents large))
           (scl/format-ratio large)))))

(deftest scl-exact-root-becomes-the-period-test
  (let [content (:content (export/make-scl-file
                           (scale-data)
                           {:name "test-scale"
                            :description ""}))]
    (is (str/includes? content "\n2/1"))
    (is (not (str/includes? content "\n1/1")))))

(deftest original-archive-content-test
  (let [content "! original\r\n"
        archive-scale (assoc-in (scale-data)
                                [:meta :scale-archive/content]
                                content)]
    (is (= content
           (export/original-archive-content
            {:steps []}
            archive-scale
            :scl)))
    (is (nil? (export/original-archive-content
               {:steps [{:type :test}]}
               archive-scale
               :scl)))
    (is (nil? (export/original-archive-content
               {:steps []}
               archive-scale
               :scl-kbm)))
    (is (nil? (export/original-archive-content
               {:steps []}
               (assoc-in archive-scale
                         [:meta :scale-archive/rotation]
                         1)
               :scl)))
    (is (nil? (export/original-archive-content
               {:steps []}
               (assoc-in archive-scale
                         [:meta :generator/rotation]
                         1)
               :scl)))
    (is (nil? (export/original-archive-content
               {:steps []}
               (scale-data)
               :scl)))))
