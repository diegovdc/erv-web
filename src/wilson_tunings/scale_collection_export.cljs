(ns wilson-tunings.scale-collection-export
  "Export the saved scale collection as EDN, JSON, or a zip of .scl/.kbm files.

  Each JSON/EDN scale is shaped like the `erv.types/ScaleData` schema: it has
  `:meta` and `:scale`, plus `:name`, `:description`, and `:rational?`.
  `:rational?` is true when every note's `:bounded-ratio` is an exact ratio.

  EDN preserves exact ratios as EDN ratio literals (for example `3/2`). JSON
  emits numeric `:bounded-ratio` and `:bounding-period` fields and keeps the
  exact source values in `:erv/exact-bounded-ratio` and
  `:erv/exact-bounding-period` alongside them. An optional note `:ratio` gets
  an `:erv/exact-ratio` backup. Native ratios have no exact backup."
  (:require
   [clojure.string :as str]
   [clojure.walk :as walk]
   ["fflate" :refer [strToU8 zipSync]]
   [erv.utils.conversions :as conv]
   [erv.utils.exact :as exact]
   [wilson-tunings.editor.export :as export]))

(def format-key :erv-web/scale-collection)
(def format-version 1)

(def collection-edn-filename "erv-scale-collection.edn")
(def collection-json-filename "erv-scale-collection.json")
(def collection-zip-filename "erv-scale-collection-scl-kbm.zip")

(def kbm-middle-note 60)
(def kbm-frequency (conv/midi->cps kbm-middle-note))

(def ^:private ratio-backup-fields
  [[:bounded-ratio :erv/exact-bounded-ratio]
   [:bounding-period :erv/exact-bounding-period]
   [:ratio :erv/exact-ratio]])

(defn- entry-scale-data
  [entry]
  (get-in entry [:state :scale-data]))

(defn- add-exact-backups
  [note]
  (reduce (fn [note* [field backup-key]]
            (let [value (get note field)]
              (if (and (some? value) (exact/exact? value))
                (assoc note* backup-key (exact/exact->string value))
                note*)))
          note
          ratio-backup-fields))

(defn- scale-rational?
  [scale-data]
  (every? (fn [note]
            (exact/exact? (:bounded-ratio note)))
          (:scale scale-data)))

(defn- entry-export-data
  [entry]
  (when-let [scale-data (entry-scale-data entry)]
    {:name (or (:name entry) "")
     :description (or (:description entry) "")
     :rational? (scale-rational? scale-data)
     :meta (:meta scale-data)
     :scale (mapv add-exact-backups (:scale scale-data))}))

(defn collection-data
  [entries]
  {:format format-key
   :version format-version
   :scales (->> entries
                (keep entry-export-data)
                vec)})

(declare edn-write)

(defn- edn-coll
  [open close values]
  (str open
       (str/join ", " (map edn-write values))
       close))

(defn- edn-write
  [value]
  (cond
    (exact/exact? value)
    (exact/exact->string value)

    (map? value)
    (str "{"
         (str/join ", "
                   (map (fn [[key value*]]
                          (str (edn-write key) " " (edn-write value*)))
                        value))
         "}")

    (vector? value)
    (edn-coll "[" "]" value)

    (set? value)
    (edn-coll "#{" "}" value)

    (sequential? value)
    (edn-coll "(" ")" value)

    :else
    (pr-str value)))

(defn collection-edn
  [entries]
  (str (edn-write (collection-data entries)) "\n"))

(defn scale-data-edn
  "Serialize one editor scale-data map as EDN."
  [scale-data]
  (str (edn-write scale-data) "\n"))

(defn- exact->native-value
  [value]
  (cond
    (exact/exact? value)
    (exact/->native value)

    (map? value)
    (into {}
          (map (fn [[key value*]]
                 [(exact->native-value key)
                  (exact->native-value value*)]))
          value)

    (set? value)
    (mapv exact->native-value value)

    (sequential? value)
    (mapv exact->native-value value)

    :else
    value))

(defn- keyword->json-string
  [value]
  (if (keyword? value)
    (if-let [ns* (namespace value)]
      (str ns* "/" (name value))
      (name value))
    value))

(defn collection-json
  [entries]
  (let [data (->> (collection-data entries)
                  exact->native-value
                  (walk/postwalk keyword->json-string)
                  clj->js)]
    (str (js/JSON.stringify data nil 2) "\n")))

(defn- unique-scl-name
  [used name]
  (let [scl-name (export/ensure-scl-name name)
        stem (if (str/blank? scl-name)
               "scale"
               (str/replace scl-name #"(?i)\.scl$" ""))]
    (loop [suffix 1
           candidate scl-name]
      (if (contains? used candidate)
        (recur (inc suffix)
               (str stem "-" suffix ".scl"))
        candidate))))

(defn- skip-reason
  [scale-data]
  (cond
    (nil? scale-data) "missing scale data"
    (not (export/has-period-note? scale-data)) "missing 1/1"
    (not (export/has-period-note?
          (export/supertuning-scale-data scale-data "" "")))
    "supertuning is missing 1/1"
    (nil? (export/kbm-degrees scale-data)) "missing mapping degrees"
    :else nil))

(defn- scl-kbm-entry-files
  [used entry]
  (let [scale-data (entry-scale-data entry)
        reason (skip-reason scale-data)]
    (if reason
      {:used used
       :files []
       :skipped [{:name (or (:name entry) "")
                  :reason reason}]}
      (let [name (unique-scl-name used (or (:name entry) ""))
            description (or (:description entry) "")
            scl (export/make-supertuning-scl-file
                 scale-data
                 {:name name
                  :description description})
            kbm (export/make-kbm-file
                 scale-data
                 {:name name
                  :description description
                  :degrees (export/kbm-degrees scale-data)
                  :middle-note kbm-middle-note
                  :frequency kbm-frequency})]
        {:used (conj used (export/ensure-scl-name name))
         :files [scl kbm]
         :skipped []}))))

(defn scl-kbm-files
  "Return `{:files [...] :skipped [...]}` for the collection.

  Each exportable scale produces a supertuning `.scl` and a `.kbm` that maps
  the scale's final degrees into that supertuning."
  [entries]
  (let [{:keys [files skipped]}
        (reduce (fn [result entry]
                  (let [{:keys [used files skipped]}
                        (scl-kbm-entry-files (:used result) entry)]
                    (-> result
                        (assoc :used used)
                        (update :files into files)
                        (update :skipped into skipped))))
                {:used #{}
                 :files []
                 :skipped []}
                entries)]
    {:files files
     :skipped skipped}))

(defn files-zip
  [files]
  (let [entries (js/Object.)]
    (doseq [{:keys [filename content]} files]
      (aset entries filename (strToU8 content)))
    (zipSync entries)))

(defn collection-zip
  [entries]
  (let [{:keys [files] :as result} (scl-kbm-files entries)]
    (assoc result
           :bytes (files-zip files))))
