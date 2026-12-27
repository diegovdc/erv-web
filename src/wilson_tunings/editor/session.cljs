(ns wilson-tunings.editor.session
  (:require
   [clojure.edn :as edn]
   [clojure.walk :as walk]
   [erv.utils.exact :as exact]
   ["lz-string" :as lz]))

(def ^:private exact-key :erv/exact-ratio)

(defn- encode-value
  [value]
  (if (exact/exact? value)
    {exact-key (exact/exact->string value)}
    value))

(defn- decode-value
  [value]
  (if (and (map? value)
           (= 1 (count value))
           (contains? value exact-key))
    (exact/parse-ratio (get value exact-key))
    value))

(defn encode-data
  [data]
  (lz/compressToEncodedURIComponent
   (pr-str (walk/postwalk encode-value data))))

(defn decode-data
  [token]
  (try
    (walk/postwalk
     decode-value
     (edn/read-string
      (lz/decompressFromEncodedURIComponent token)))
    (catch :default _ nil)))

(defn tab-share-payload
  "Wrap a tab snapshot for sharing together with optional synth settings."
  [tab synth-settings]
  (cond-> {:tab tab}
    (map? synth-settings) (assoc :synth-settings synth-settings)))

(defn unpack-tab-share
  "Read a shared tab, accepting the legacy bare-tab payload format."
  [data]
  (if (and (map? data) (map? (:tab data)))
    (cond-> {:tab (:tab data)}
      (map? (:synth-settings data))
      (assoc :synth-settings (:synth-settings data)))
    {:tab data}))
