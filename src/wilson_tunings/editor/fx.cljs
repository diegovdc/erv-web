(ns wilson-tunings.editor.fx
  (:require
   [clojure.string :as str]
   [re-frame.core :as rf]
   [reagent.core :as r]
   [wilson-tunings.editor.surge :as surge]
   [wilson-tunings.editor.storage :as storage]
   [wilson-tunings.runtime :as runtime]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.synth :as synth]))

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
  ([scale-data]
   (set-runtime-scale! nil scale-data))
  ([state scale-data]
   (let [changed? (not= (runtime/active-scale-data) scale-data)]
     (if scale-data
       (runtime/set-scale! {:context [scale-data]
                            :active-scale 0})
       (runtime/clear-scale!))
     (when (and changed? (seq (:scale scale-data)))
       (surge/send-scale! state scale-data)))))

(rf/reg-fx
 :editor/sync-runtime
 (fn [document]
   (set-runtime-scale! document (:scale-data document))))

(rf/reg-fx
 :editor/set-runtime-scale
 (fn [payload]
   (if (contains? payload :scale-data)
     (set-runtime-scale! (:state payload) (:scale-data payload))
     (set-runtime-scale! payload))))

(rf/reg-fx
 :editor/apply-synth-settings
 (fn [settings]
   (synth/load-synth-settings! settings)))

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

(defn- share-url
  [title shortcode]
  (let [params (js/URLSearchParams.)]
    (.append params "name" title)
    (.append params "shortcode" shortcode)
    (str (.-origin js/location)
         (.-pathname js/location)
         "?"
         (.toString params))))

(rf/reg-fx
 :editor/copy-to-clipboard
 (fn [text]
   (try
     (when-let [clipboard (when (exists? js/navigator)
                            (.-clipboard js/navigator))]
       (.writeText clipboard text))
     (catch :default _ nil))))

(rf/reg-fx
 :editor/download-file
 (fn [files]
   (doseq [{:keys [filename content content-type]} files]
     (let [blob (js/Blob. #js [content]
                          #js {:type (or content-type "text/plain")})
           url (js/URL.createObjectURL blob)
           link (js/document.createElement "a")]
       (set! (.-href link) url)
       (set! (.-download link) filename)
       (.appendChild js/document.body link)
       (.click link)
       (.removeChild js/document.body link)
       (js/setTimeout (fn [] (js/URL.revokeObjectURL url)) 100)))))

(defn confirm!
  "Synchronous browser confirmation seam. Prefer the :editor/confirm effect;
  picker callbacks that must answer synchronously use this directly."
  [message]
  (js/confirm message))

(rf/reg-fx
 :editor/confirm
 (fn [{:keys [message on-confirm on-cancel]}]
   (if (confirm! message)
     (when on-confirm
       (rf/dispatch on-confirm))
     (when on-cancel
       (rf/dispatch on-cancel)))))

(rf/reg-fx
 :editor/fetch-share
 (fn [{:keys [kind token title payload]}]
   (-> (js/fetch "/api/share"
                 #js {:method "POST"
                      :headers #js {"Content-Type" "application/json"}
                      :body (js/JSON.stringify
                             (clj->js {:kind (name kind)
                                       :name title
                                       :payload payload}))})
       (.then (fn [response]
                (-> (.json response)
                    (.then (fn [body]
                             (if (.-ok response)
                               (let [shortcode (aget body "shortcode")]
                                 (if (str/blank? (str shortcode))
                                   (rf/dispatch
                                    [:editor/share-request-failed
                                     kind
                                     token
                                     (tr :editor.share.error.no-shortcode)])
                                   (rf/dispatch
                                    [:editor/share-request-succeeded
                                     kind
                                     token
                                     (share-url title shortcode)])))
                               (rf/dispatch
                                [:editor/share-request-failed
                                 kind
                                 token
                                 (or (aget body "error")
                                     (tr :editor.share.error.generate))])))))))
       (.catch (fn [_]
                 (rf/dispatch
                  [:editor/share-request-failed
                   kind
                   token
                   (tr :editor.share.error.generate)]))))))
