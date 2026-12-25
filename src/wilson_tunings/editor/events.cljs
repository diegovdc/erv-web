(ns wilson-tunings.editor.events
  (:require
   [re-frame.core :as rf]
   [wilson-tunings.editor.model :as model]))

(rf/reg-event-db
 :editor/open-share-dialog
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :share-dialog-open?] true)
       (assoc-in [:editor :ui :share-requests] {}))))

(rf/reg-event-db
 :editor/close-share-dialog
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :share-dialog-open?] false)
       (assoc-in [:editor :ui :share-requests] {}))))

(rf/reg-event-db
 :editor/share-request-started
 (fn [db [_ kind token]]
   (update-in db
              [:editor :ui :share-requests]
              model/share-request-started
              kind
              token)))

(rf/reg-event-db
 :editor/share-request-succeeded
 (fn [db [_ kind token url]]
   (update-in db
              [:editor :ui :share-requests]
              model/share-request-succeeded
              kind
              token
              url)))

(rf/reg-event-db
 :editor/share-request-failed
 (fn [db [_ kind token message]]
   (update-in db
              [:editor :ui :share-requests]
              model/share-request-failed
              kind
              token
              message)))

(def default-scale-explorer-filters
  {:size "" :text "" :rational :any})

(rf/reg-event-db
 :editor/open-scale-explorer
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :scale-library-open?] true)
       (assoc-in [:editor :ui :scale-explorer-filters]
                 default-scale-explorer-filters)
       (assoc-in [:editor :ui :scale-explorer-page] 0)
       (assoc-in [:editor :ui :collection-export-status] nil))))

(rf/reg-event-db
 :editor/close-scale-explorer
 (fn [db _]
   (assoc-in db [:editor :ui :scale-library-open?] false)))

(rf/reg-event-db
 :editor/set-scale-explorer-filter
 (fn [db [_ key value]]
   (let [filters (or (get-in db [:editor :ui :scale-explorer-filters])
                     default-scale-explorer-filters)]
     (-> db
         (assoc-in [:editor :ui :scale-explorer-filters]
                   (assoc filters key value))
         (assoc-in [:editor :ui :scale-explorer-page] 0)))))

(rf/reg-event-db
 :editor/set-scale-explorer-page
 (fn [db [_ page]]
   (assoc-in db [:editor :ui :scale-explorer-page] page)))

(rf/reg-event-db
 :editor/open-session-library
 (fn [db _]
   (assoc-in db [:editor :ui :session-library-open?] true)))

(rf/reg-event-db
 :editor/close-session-library
 (fn [db _]
   (assoc-in db [:editor :ui :session-library-open?] false)))

(rf/reg-event-db
 :editor/set-collection-export-status
 (fn [db [_ status]]
   (assoc-in db [:editor :ui :collection-export-status] status)))

(rf/reg-event-db
 :editor/open-scale-save-dialog
 (fn [db [_ description]]
   (assoc-in db [:editor :ui :scale-save-dialog]
             {:description (or description "")
              :error nil
              :confirm? false})))

(rf/reg-event-db
 :editor/close-scale-save-dialog
 (fn [db _]
   (assoc-in db [:editor :ui :scale-save-dialog] nil)))

(rf/reg-event-db
 :editor/set-scale-save-description
 (fn [db [_ description]]
   (assoc-in db [:editor :ui :scale-save-dialog :description] description)))

(rf/reg-event-db
 :editor/fail-scale-save
 (fn [db [_ message]]
   (-> db
       (assoc-in [:editor :ui :scale-save-dialog :error] message)
       (assoc-in [:editor :ui :scale-save-dialog :confirm?] false))))

(rf/reg-event-db
 :editor/confirm-scale-save
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :scale-save-dialog :confirm?] true)
       (assoc-in [:editor :ui :scale-save-dialog :error] nil))))

(rf/reg-event-db
 :editor/open-session-save-dialog
 (fn [db [_ name description]]
   (assoc-in db [:editor :ui :session-save-dialog]
             {:name (or name "")
              :description (or description "")
              :error nil
              :confirm? false})))

(rf/reg-event-db
 :editor/close-session-save-dialog
 (fn [db _]
   (assoc-in db [:editor :ui :session-save-dialog] nil)))

(rf/reg-event-db
 :editor/set-session-save-name
 (fn [db [_ name]]
   (assoc-in db [:editor :ui :session-save-dialog :name] name)))

(rf/reg-event-db
 :editor/set-session-save-description
 (fn [db [_ description]]
   (assoc-in db [:editor :ui :session-save-dialog :description] description)))

(rf/reg-event-db
 :editor/fail-session-save
 (fn [db [_ message]]
   (-> db
       (assoc-in [:editor :ui :session-save-dialog :error] message)
       (assoc-in [:editor :ui :session-save-dialog :confirm?] false))))

(rf/reg-event-db
 :editor/confirm-session-save
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :session-save-dialog :confirm?] true)
       (assoc-in [:editor :ui :session-save-dialog :error] nil))))

(rf/reg-event-fx
 :editor/load-libraries
 (fn [_ _]
   {:fx [[:editor/read-libraries]]}))

(rf/reg-event-db
 :editor/libraries-loaded
 (fn [db [_ scale-library session-library]]
   (-> db
       (assoc-in [:editor :resources :scale-library] scale-library)
       (assoc-in [:editor :resources :session-library] session-library))))

(rf/reg-event-fx
 :editor/replace-scale-library
 (fn [{:keys [db]} [_ entries]]
   {:db (assoc-in db [:editor :resources :scale-library] entries)
    :fx [[:editor/persist-scale-library entries]]}))

(rf/reg-event-fx
 :editor/replace-session-library
 (fn [{:keys [db]} [_ entries]]
   {:db (assoc-in db [:editor :resources :session-library] entries)
    :fx [[:editor/persist-session-library entries]]}))

(rf/reg-event-fx
 :editor/delete-scale-entry
 (fn [{:keys [db]} [_ entry]]
   (let [entries (model/remove-entry
                  (or (get-in db [:editor :resources :scale-library]) [])
                  (:name entry))]
     {:db (assoc-in db [:editor :resources :scale-library] entries)
      :fx [[:editor/persist-scale-library entries]]})))

(rf/reg-event-fx
 :editor/delete-session-entry
 (fn [{:keys [db]} [_ entry]]
   (let [entries (model/remove-entry
                  (or (get-in db [:editor :resources :session-library]) [])
                  (:name entry))]
     {:db (assoc-in db [:editor :resources :session-library] entries)
      :fx [[:editor/persist-session-library entries]]})))
