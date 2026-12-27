(ns wilson-tunings.editor.tabs-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.editor.tabs :as tabs]))

(defn- tab
  [id name]
  (assoc model/initial-tab-state
         :id id
         :name name))

(def session-metadata
  {:session-name "Session"
   :session-description "Description"
   :initialized? true})

(deftest add-tab-test
  (testing "adds a fresh tab with the next stable id"
    (let [tab-list [(tab 1 "One") (tab 2 "Two")]
          result (tabs/add-tab tab-list)]
      (is (= 3 (:active-tab-id result)))
      (is (= 3 (:id (:document result))))
      (is (= 3 (count (:tabs result))))
      (is (= ["One" "Two" ""] (mapv :name (:tabs result)))))))

(deftest switch-tab-test
  (testing "switching only changes the active tab id"
    (let [tab-list [(tab 1 "One") (tab 2 "Two")]]
      (is (= {:active-tab-id 2
              :document (tab 2 "Two")}
             (tabs/switch-tab tab-list 1 2)))
      (is (nil? (tabs/switch-tab tab-list 2 2)))
      (is (nil? (tabs/switch-tab tab-list 1 99))))))

(deftest delete-current-tab-test
  (testing "deletes only the active tab and picks a valid neighbour"
    (let [tab-list [(tab 1 "One") (tab 2 "Two") (tab 3 "Three")]
          result (tabs/delete-current-tab tab-list 2)]
      (is (= [1 3] (mapv :id (:tabs result))))
      (is (= 3 (:active-tab-id result)))
      (is (= 3 (:id (:document result)))))
    (is (nil? (tabs/delete-current-tab [(tab 1 "One")] 1)))))

(deftest load-scale-state-test
  (testing "replaces the active tab document without changing its id"
    (let [tab-list [(tab 1 "One") (tab 2 "Two")]
          loaded (assoc model/initial-tab-state :name "Loaded")
          result (tabs/load-scale-state tab-list 2 loaded)]
      (is (= 2 (:id (:document result))))
      (is (= "Loaded" (:name (:document result))))
      (is (= ["One" "Loaded"] (mapv :name (:tabs result))))
      (is (= 2 (:active-tab-id result))))
    (is (nil? (tabs/load-scale-state [(tab 1 "One")] 99
                                     model/initial-tab-state)))))

(deftest session-data-roundtrip-test
  (testing "session data contains tab snapshots and recreates stable ids"
    (let [tab-list [(assoc (tab 1 "One") :export-modal-open? true)
                    (assoc (tab 2 "Two") :export-modal-open? true)]
          data (tabs/session-data session-metadata tab-list 2)
          loaded (tabs/load-session-data session-metadata data)]
      (is (= "Session" (:name data)))
      (is (= "Description" (:description data)))
      (is (= 1 (:active-tab data)))
      (is (every? nil? (map :id (:tabs data))))
      (is (not-any? #(contains? % :export-modal-open?) (:tabs data)))
      (is (= [1 2] (mapv :id (:tabs loaded))))
      (is (= 2 (:active-tab-id loaded)))
      (is (= 2 (:id (:document loaded))))
      (is (= "Session" (:session-name (:session loaded)))))))

(deftest save-scale-entry-test
  (testing "saves the active tab into the scale library"
    (let [tab-list [(tab 1 "One") (tab 2 "Two")]
          result (tabs/save-scale-entry tab-list 2 [] "Saved" "Fresh")]
      (is (= "Saved" (:name (:document result))))
      (is (= "Fresh" (:description (:document result))))
      (is (= "Saved" (:name (first (:library result)))))
      (is (= ["One" "Saved"] (mapv :name (:tabs result))))
      (is (= 2 (:id (:document result)))))))

(deftest save-session-entry-test
  (testing "saves all tabs and session metadata"
    (let [tab-list [(tab 1 "One") (tab 2 "Two")]
          result (tabs/save-session-entry
                  session-metadata tab-list 2 [] "Saved session" "Notes"
                  {:volume -17})]
      (is (= "Saved session" (:session-name (:session result))))
      (is (= "Notes" (:session-description (:session result))))
      (is (= "Saved session" (:name (first (:library result)))))
      (is (= 2 (count (:tabs (:session-data result)))))
      (is (= 1 (:active-tab (:session-data result))))
      (is (= {:volume -17} (:synth-settings (:session-data result)))))))

(deftest synth-settings-session-test
  (testing "session data carries synth settings when provided"
    (let [tab-list [(tab 1 "One")]
          synth {:volume -17
                 :filterEnvelope {:baseFrequency 20}}
          data (tabs/session-data session-metadata tab-list 1 synth)
          loaded (tabs/load-session-data session-metadata data)]
      (is (= synth (:synth-settings data)))
      (is (= synth (:synth-settings loaded)))))
  (testing "legacy session data without synth settings remains valid"
    (let [data (tabs/session-data session-metadata [(tab 1 "One")] 1)
          loaded (tabs/load-session-data session-metadata data)]
      (is (not (contains? data :synth-settings)))
      (is (nil? (:synth-settings loaded))))))

(deftest db-document-helpers-test
  (let [tab-list [(tab 1 "One") (tab 2 "Two")]
        db {:editor {:tabs tab-list
                     :active-tab-id 1}}]
    (testing "reads the active tab document"
      (is (= "One" (:name (tabs/document db)))))
    (testing "replaces the active document while preserving its id"
      (let [document* (assoc (tabs/document db) :name "Edited")
            db* (tabs/put-document db document*)]
        (is (= "Edited" (:name (tabs/document db*))))
        (is (= 1 (:id (tabs/document db*))))
        (is (= "Two" (:name (tabs/tab-by-id
                             (get-in db* [:editor :tabs])
                             2))))))
    (testing "assoc/update helpers target only the active tab"
      (let [db* (-> db
                    (tabs/assoc-document-in [:name] "Assoc")
                    (tabs/update-document-in [:next-step-id] inc)
                    (tabs/update-document assoc :description "Updated"))]
        (is (= "Assoc" (:name (tabs/document db*))))
        (is (= 2 (:next-step-id (tabs/document db*))))
        (is (= "Updated" (:description (tabs/document db*))))))))
