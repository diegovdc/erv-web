(ns wilson-tunings.editor.subs
  (:require
   [re-frame.core :as rf]))

(rf/reg-sub
 :editor/share-dialog-open?
 (fn [db _]
   (get-in db [:editor :ui :share-dialog-open?] false)))

(rf/reg-sub
 :editor/share-requests
 (fn [db _]
   (get-in db [:editor :ui :share-requests] {})))
