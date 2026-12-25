(ns wilson-tunings.editor.fx
  (:require
   [re-frame.core :as rf]
   [wilson-tunings.editor.storage :as storage]))

(rf/reg-fx
 :editor/read-libraries
 (fn [_]
   (rf/dispatch
    [:editor/libraries-loaded
     (storage/read-stored-library storage/scale-library-storage-key)
     (storage/read-stored-library storage/session-library-storage-key)])))

(rf/reg-fx
 :editor/persist-scale-library
 (fn [entries]
   (storage/write-stored-library! storage/scale-library-storage-key entries)))

(rf/reg-fx
 :editor/persist-session-library
 (fn [entries]
   (storage/write-stored-library! storage/session-library-storage-key entries)))
