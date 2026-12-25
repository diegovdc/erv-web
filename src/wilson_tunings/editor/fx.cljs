(ns wilson-tunings.editor.fx
  (:require
   [re-frame.core :as rf]
   [reagent.core :as r]
   [wilson-tunings.editor.storage :as storage]
   [wilson-tunings.runtime :as runtime]))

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

(defn- set-runtime-scale!
  [scale-data]
  (if scale-data
    (runtime/set-scale! {:context [scale-data]
                         :active-scale 0})
    (runtime/clear-scale!)))

(rf/reg-fx
 :editor/sync-runtime
 (fn [document]
   (set-runtime-scale! (:scale-data document))))

(rf/reg-fx
 :editor/set-runtime-scale
 set-runtime-scale!)

(rf/reg-fx
 :editor/focus-step
 (fn [id]
   (r/after-render
    (fn []
      (when-let [element (js/document.getElementById
                          (str "editor-step-" id))]
        (.scrollIntoView element #js {:block "center"})
        (when-let [control (.querySelector element "select")]
          (.focus control)))))))

(rf/reg-fx
 :editor/fetch-shared-link
 (fn [_]
   (let [params (js/URLSearchParams. (.-search js/location))
         shortcode (.get params "shortcode")
         name-param (.get params "name")]
     (when (seq shortcode)
       (let [api-params (js/URLSearchParams.)]
         (.append api-params "shortcode" shortcode)
         (-> (js/fetch (str "/api/share?" (.toString api-params)))
             (.then (fn [response]
                      (if (.-ok response)
                        (.json response)
                        (throw (js/Error. "Share link could not be loaded.")))))
             (.then (fn [body]
                      (rf/dispatch
                       [:editor/shared-link-loaded
                        (aget body "kind")
                        (aget body "payload")
                        (or (aget body "name") name-param "")])))
             (.catch (fn [error]
                       (js/console.error
                        "Could not load share link" error)))))))))
