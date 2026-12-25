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
