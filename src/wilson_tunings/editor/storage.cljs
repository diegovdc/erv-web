(ns wilson-tunings.editor.storage
  (:require
   [wilson-tunings.editor.session :as session]))

(def scale-library-storage-key
  "erv-web/editor/scale-library")

(def session-library-storage-key
  "erv-web/editor/session-library")

(defn- local-storage
  []
  (when (exists? js/localStorage)
    js/localStorage))

(defn read-stored-library
  [storage-key]
  (if-let [storage (local-storage)]
    (try
      (let [entries (session/decode-data (.getItem storage storage-key))]
        (if (vector? entries)
          (filterv map? entries)
          []))
      (catch :default _ []))
    []))

(defn write-stored-library!
  [storage-key entries]
  (when-let [storage (local-storage)]
    (try
      (.setItem storage storage-key (session/encode-data entries))
      (catch :default _ nil))))
