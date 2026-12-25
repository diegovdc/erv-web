(ns wilson-tunings.editor.ui-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.editor.ui :as ui]))

(defn- tab
  [id]
  (assoc model/initial-tab-state :id id))

(deftest active-ui-test
  (let [tab-list [(tab 1) (tab 2)]
        db {:editor {:tabs tab-list
                     :active-tab-id 1}}]
    (testing "missing tab UI falls back to defaults"
      (is (= :generator (:open-item (ui/active-ui db))))
      (is (true? (:scale-panel-open? (ui/active-ui db))))
      (is (false? (:generator-modal-open? (ui/active-ui db))))
      (is (nil? (:generator-preview (ui/active-ui db)))))

    (testing "updates only the active tab UI"
      (let [db* (-> db
                    (ui/assoc-active-ui-in [:generator-modal-open?] true)
                    (ui/update-active-ui-in [:open-item] (constantly 2))
                    (ui/update-active-ui assoc :export {:format :scl}))]
        (is (true? (:generator-modal-open? (ui/active-ui db*))))
        (is (= 2 (:open-item (ui/active-ui db*))))
        (is (= {:format :scl} (:export (ui/active-ui db*))))
        (is (nil? (get-in db* [:editor :ui :tabs 2])))))

    (testing "tab UI entries are isolated and removable"
      (let [db* (-> db
                    (ui/set-tab-ui 2 {:open-item 99})
                    (assoc-in [:editor :active-tab-id] 2))]
        (is (= 99 (:open-item (ui/active-ui db*))))
        (let [db** (ui/remove-tab-ui db* 2)]
          (is (nil? (get-in db** [:editor :ui :tabs 2])))
          (is (= :generator (:open-item (ui/active-ui db**)))))))

    (testing "generator preview state is per tab and clearable"
      (let [db* (ui/set-generator-preview db :edo)
            db** (-> db*
                     (ui/set-tab-ui 2 {:generator-preview :cps})
                     (assoc-in [:editor :active-tab-id] 2))
            db*** (ui/clear-generator-preview-for db** 2)]
        (is (= :edo (:generator-preview (ui/active-ui db*))))
        (is (= :cps (:generator-preview (ui/active-ui db**))))
        (is (nil? (:generator-preview (ui/active-ui db***))))
        (is (= :edo (:generator-preview
                     (ui/active-ui (assoc-in db*** [:editor :active-tab-id] 1)))))))

    (testing "new sessions start with default UI per tab"
      (is (= {1 ui/initial-tab-ui
              2 ui/initial-tab-ui}
             (ui/initial-tabs-ui tab-list))))))
