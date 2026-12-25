(ns wilson-tunings.editor.event-registration
  "Editor event registration with active-tab projection.

  The document is stored inside the tab collection. During event handling it
  is projected at :editor/document and committed back to the active tab."
  (:require
   [re-frame.core :as rf]
   [wilson-tunings.editor.tabs :as tabs]))

(defn- project-document
  [db]
  (let [tab-list (get-in db [:editor :tabs])
        active-id (get-in db [:editor :active-tab-id])]
    (assoc-in db [:editor :document]
              (tabs/active-tab tab-list active-id))))

(defn- commit-document
  [db]
  (let [tab-list (get-in db [:editor :tabs])
        active-id (get-in db [:editor :active-tab-id])
        document (get-in db [:editor :document])]
    (cond-> (update db :editor dissoc :document)
      (and active-id (some? document) (seq tab-list))
      (assoc-in [:editor :tabs]
                (tabs/set-active-document tab-list active-id document)))))

(def active-document-interceptor
  {:id :editor/active-document-projection
   :before (fn [context]
             (update-in context [:coeffects :db] project-document))
   :after (fn [context]
            (if (contains? (:effects context) :db)
              (update-in context [:effects :db] commit-document)
              context))})

(defn reg-editor-event-db
  [id handler]
  (rf/reg-event-db id [active-document-interceptor] handler))

(defn reg-editor-event-fx
  [id handler]
  (rf/reg-event-fx id [active-document-interceptor] handler))
