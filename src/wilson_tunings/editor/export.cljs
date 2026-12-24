(ns wilson-tunings.editor.export
  (:require
   [clojure.string :as str]
   [erv.scale.scl :as scl]
   [erv.utils.exact :as exact]
   [wilson-tunings.editor.transform :as transform]))

(defn has-period-note?
  [scale-data]
  (boolean
   (some (fn [note]
           (== 1 (exact/->native (:bounded-ratio note))))
         (:scale scale-data))))

(defn kbm-degrees
  [scale-data]
  (let [supertuning (transform/supertuning-notes scale-data)
        ratio->degree (into {}
                            (map-indexed
                             (fn [index note]
                               [(exact/->native (:bounded-ratio note))
                                index]))
                            supertuning)
        degrees (mapv (fn [note]
                        (get ratio->degree
                             (exact/->native (:bounded-ratio note))))
                      (:scale scale-data))]
    (when (every? some? degrees)
      degrees)))

(defn ensure-scl-name
  [name]
  (let [name* (-> (or name "")
                  str/trim
                  (str/replace #"[/\\]" "-"))]
    (cond
      (str/blank? name*) "scale.scl"
      (re-find #"(?i)\.scl$" name*) name*
      :else (str name* ".scl"))))

(defn kbm-name
  [name]
  (str/replace (ensure-scl-name name) #"(?i)\.scl$" ".kbm"))

(defn- with-export-meta
  [scale-data name description]
  (-> scale-data
      (assoc-in [:meta :scl/name] (ensure-scl-name name))
      (assoc-in [:meta :scl/description] (or description ""))))

(defn supertuning-scale-data
  [scale-data name description]
  (-> scale-data
      (assoc :scale (transform/supertuning-notes scale-data))
      (with-export-meta name description)))

(defn make-scl-file
  [scale-data {:keys [name description]}]
  (scl/make-scl-file (with-export-meta scale-data name description)))

(defn make-supertuning-scl-file
  [scale-data {:keys [name description]}]
  (scl/make-scl-file (supertuning-scale-data scale-data name description)))

(defn make-kbm-file
  [scale-data {:keys [name description degrees middle-note frequency]}]
  (let [scl-name (ensure-scl-name name)
        kbm-filename (kbm-name scl-name)
        supertuning (supertuning-scale-data scale-data
                                            scl-name
                                            description)
        content (scl/make-kbm
                 {:file-name kbm-filename
                  :scale-data supertuning
                  :degrees degrees
                  :middle-note middle-note
                  :middle-note-freq frequency
                  :comments? true})]
    {:filename kbm-filename
     :content content}))
