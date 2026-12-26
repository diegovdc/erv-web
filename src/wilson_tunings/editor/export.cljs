(ns wilson-tunings.editor.export
  (:require
   [clojure.string :as str]
   [erv.scale.scl :as scl]
   [erv.utils.exact :as exact]
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.editor.transform :as transform]
   [wilson-tunings.i18n :refer [tr]]))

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

(defn- parse-positive-number
  [value]
  (let [number (js/Number (str/trim (str value)))]
    (when (and (not (js/Number.isNaN number))
               (js/Number.isFinite number)
               (pos? number))
      number)))

(defn export-target-scale-data
  [scale-data format]
  (if (= format :scl-kbm)
    (supertuning-scale-data scale-data "" "")
    scale-data))

(defn export-warning
  [scale-data format]
  (cond
    (not (has-period-note? scale-data))
    (tr :editor.export.warning.no-period)

    (and (= format :scl-kbm)
         (not (has-period-note?
               (export-target-scale-data scale-data format))))
    (tr :editor.export.warning.no-supertuning-period)

    :else nil))

(defn original-archive-content
  "Return the untouched archive scale's original SCL content, or nil when the
  current scale has been transformed or the export format needs regeneration."
  [state scale-data format]
  (when (and (= format :scl)
             (empty? (:steps state))
             (zero? (or (get-in scale-data [:meta :scale-archive/rotation]) 0))
             (zero? (or (get-in scale-data [:meta :generator/rotation]) 0)))
    (let [content (get-in scale-data [:meta :scale-archive/content])]
      (when (string? content)
        content))))

(defn parse-kbm-export-options
  [export-data scale-data]
  (let [middle-note (model/parse-whole-number (:kbm-middle-note export-data))
        frequency (parse-positive-number (:kbm-frequency export-data))
        degrees (model/parse-degree-list (:kbm-degrees export-data))
        supertuning-size (count (transform/supertuning-notes scale-data))]
    (cond
      (nil? middle-note) (tr :editor.export.error.midi-note)
      (> middle-note 127) (tr :editor.export.error.midi-note)
      (nil? frequency) (tr :editor.export.error.frequency)
      (nil? degrees) (tr :editor.export.error.mapping-degrees)
      (some #(>= % supertuning-size) degrees)
      (tr :editor.export.error.degree-out-of-range {:size supertuning-size})
      :else {:middle-note middle-note
             :frequency frequency
             :degrees degrees})))
