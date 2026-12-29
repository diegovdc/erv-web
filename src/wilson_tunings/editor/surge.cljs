(ns wilson-tunings.editor.surge
  "Generate editor SCL/KBM data and send it to the local Surge XT bridge."
  (:require
   [clojure.string :as str]
   [erv.utils.conversions :as conv]
   [wilson-tunings.editor.export :as export]
   [wilson-tunings.editor.presentation :refer [export-description]]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.scale-collection-export :as collection-export]
   [wilson-tunings.surge-bridge :as surge-bridge]))

(defn- scale-name
  [state scale-data]
  (let [meta* (:meta scale-data)
        raw (or (not-empty (str/trim (str (:name state))))
                (not-empty (get meta* :scale-archive/filename))
                (not-empty (get meta* :scale-archive/id))
                "erv-web-scale")
        safe (-> raw
                 (str/replace #"(?i)\.scl$" "")
                 (str/replace #"[^A-Za-z0-9._-]+" "-")
                 (str/replace #"^[.-]+|[.-]+$" ""))]
    (if (str/blank? safe)
      "erv-web-scale"
      (subs safe 0 (min 80 (count safe))))))

(defn- scale-description
  [state scale-data]
  (if state
    (or (export-description state scale-data) "")
    (or (get-in scale-data [:meta :scale-archive/description]) "")))

(defn- send-scale-enabled!
  "Generate and send the given editor scale data."
  [state scale-data]
  (if-not (seq (:scale scale-data))
    (swap! surge-bridge/status assoc
           :state :error
           :message (tr :editor.surge.no-scale))
    (let [degrees (export/kbm-degrees scale-data)
          use-kbm? (some? degrees)
          format (if use-kbm? :scl-kbm :scl)
          warning (export/export-warning scale-data format)
          base-name (scale-name state scale-data)
          options {:name base-name
                   :description (scale-description state scale-data)}]
      (if warning
        (swap! surge-bridge/status assoc
               :state :error
               :message warning)
        (try
          (let [scl-file (if use-kbm?
                           (export/make-supertuning-scl-file
                            scale-data options)
                           (export/make-scl-file scale-data options))
                kbm-file (when use-kbm?
                           (export/make-kbm-file
                            scale-data
                            (assoc options
                                   :degrees degrees
                                   :middle-note 60
                                   :frequency (conv/midi->cps 60))))]
            (surge-bridge/send-scale!
             {:type "load-scale"
              :name base-name
              :scl (:content scl-file)
              :kbm (:content kbm-file)
              :scaleData (collection-export/scale-data-edn scale-data)}))
          (catch :default error
            (swap! surge-bridge/status assoc
                   :state :error
                   :message (tr :editor.surge.error
                                {:message (or (.-message error)
                                              (str error))}))))))))

(defn send-scale!
  "Generate and send the given editor scale data when sending is enabled."
  [state scale-data]
  (when (surge-bridge/sending-enabled?)
    (send-scale-enabled! state scale-data)))
