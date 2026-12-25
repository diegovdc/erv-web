(ns wilson-tunings.editor.event-registration-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [wilson-tunings.editor.event-registration :as registration]
   [wilson-tunings.editor.model :as model]))

(defn- tab
  [id name]
  (assoc model/initial-tab-state
         :id id
         :name name))

(deftest active-document-projection-test
  (let [tab-list [(tab 1 "One") (tab 2 "Two")]
        db {:editor {:tabs tab-list
                     :active-tab-id 1}}
        context ((:before registration/active-document-interceptor)
                 {:coeffects {:db db}})
        projected-db (get-in context [:coeffects :db])
        updated-db (assoc-in projected-db
                             [:editor :document :name]
                             "Edited")
        context* ((:after registration/active-document-interceptor)
                  {:effects {:db updated-db}})
        final-db (get-in context* [:effects :db])]
    (testing "the active tab is projected for the handler"
      (is (= "One" (get-in projected-db [:editor :document :name])))
      (is (= 1 (get-in projected-db [:editor :document :id]))))
    (testing "the edited document is committed back to the active tab"
      (is (= "Edited" (get-in final-db [:editor :tabs 0 :name])))
      (is (= "Two" (get-in final-db [:editor :tabs 1 :name])))
      (is (not (contains? (:editor final-db) :document)))))
  (testing "events without a db effect leave the effects untouched"
    (let [context {:effects {:fx [[:dispatch [:noop]]]}}]
      (is (identical? context
                      ((:after registration/active-document-interceptor)
                       context))))))
