(ns wilson-tunings.themes-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [wilson-tunings.themes :as themes]))

(defn- rgb?
  [color]
  (and (vector? color)
       (= 3 (count color))
       (every? #(and (number? %) (<= 0 % 255)) color)))

(deftest theme-registry-test
  (testing "every ordered theme is registered with an id, label, and scope"
    (is (= (set themes/theme-order) (set (keys themes/themes))))
    (doseq [theme-id themes/theme-order]
      (let [theme (themes/theme theme-id)]
        (is (= theme-id (:id theme)))
        (is (string? (:label theme)))
        (is (string? (:scope theme))))))
  (testing "random selection returns a registered theme"
    (dotimes [_ 50]
      (is (contains? themes/themes (themes/random-theme-id))))))

(deftest visualizer-colors-test
  (doseq [theme-id themes/theme-order]
    (testing (str "theme " theme-id)
      (let [colors (themes/visualizer-colors theme-id)
            roles (select-keys colors
                               [:line :base-small :base-large
                                :highlight-cool :highlight-warm :selected-ring])
            cycle (:highlight-cycle colors)]
        (is (= 6 (count roles)))
        (is (every? rgb? (vals roles)))
        (is (= 6 (count (set (vals roles)))))
        (is (= 4 (count cycle)))
        (is (every? rgb? cycle))
        (is (every? (set cycle)
                    (mapv (partial themes/highlight-color theme-id)
                          (range 8))))
        (is (= (themes/highlight-color theme-id 1)
               (themes/highlight-color theme-id 5)))))))
