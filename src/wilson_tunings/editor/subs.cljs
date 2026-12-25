(ns wilson-tunings.editor.subs
  (:require
   [re-frame.core :as rf]
   [wilson-tunings.editor.tabs :as tabs]
   [wilson-tunings.editor.ui :as ui]))

(rf/reg-sub
 :editor/share-dialog-open?
 (fn [db _]
   (get-in db [:editor :ui :share-dialog-open?] false)))

(rf/reg-sub
 :editor/share-requests
 (fn [db _]
   (get-in db [:editor :ui :share-requests] {})))

(rf/reg-sub
 :editor/scale-library-open?
 (fn [db _]
   (get-in db [:editor :ui :scale-library-open?] false)))

(rf/reg-sub
 :editor/scale-explorer-filters
 (fn [db _]
   (get-in db [:editor :ui :scale-explorer-filters]
           {:size "" :text "" :rational :any})))

(rf/reg-sub
 :editor/scale-explorer-page
 (fn [db _]
   (get-in db [:editor :ui :scale-explorer-page] 0)))

(rf/reg-sub
 :editor/collection-export-status
 (fn [db _]
   (get-in db [:editor :ui :collection-export-status])))

(rf/reg-sub
 :editor/session-library-open?
 (fn [db _]
   (get-in db [:editor :ui :session-library-open?] false)))

(rf/reg-sub
 :editor/scale-save-dialog
 (fn [db _]
   (get-in db [:editor :ui :scale-save-dialog])))

(rf/reg-sub
 :editor/session-save-dialog
 (fn [db _]
   (get-in db [:editor :ui :session-save-dialog])))

(rf/reg-sub
 :editor/scale-library
 (fn [db _]
   (get-in db [:editor :resources :scale-library] [])))

(rf/reg-sub
 :editor/session-library
 (fn [db _]
   (get-in db [:editor :resources :session-library] [])))

(rf/reg-sub
 :editor/session
 (fn [db _]
   (or (get-in db [:editor :session])
       tabs/initial-session)))

(rf/reg-sub
 :editor/tabs
 (fn [db _]
   (or (get-in db [:editor :tabs])
       tabs/initial-tabs)))

(rf/reg-sub
 :editor/active-tab-id
 (fn [db _]
   (or (get-in db [:editor :active-tab-id])
       tabs/initial-active-tab-id)))

(rf/reg-sub
 :editor/document
 (fn [db _]
   (tabs/active-tab (get-in db [:editor :tabs])
                    (get-in db [:editor :active-tab-id]))))

(rf/reg-sub
 :editor/active-ui
 (fn [db _]
   (ui/active-ui db)))
