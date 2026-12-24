(ns wilson-tunings.scale-explorer
  (:require
   [clojure.string :as str]
   [erv.utils.exact :as exact]))

(def page-size 10)

(defn entry-scale-data
  [entry]
  (get-in entry [:state :scale-data]))

(defn entry-size
  [entry]
  (count (:scale (entry-scale-data entry))))

(defn entry-rational?
  [entry]
  (let [scale-data (entry-scale-data entry)
        meta* (:meta scale-data)
        notes (:scale scale-data)]
    (cond
      (contains? meta* :scale-archive/rational?)
      (boolean (:scale-archive/rational? meta*))

      (seq notes)
      (every? (fn [note]
                (exact/exact? (:bounded-ratio note)))
              notes)

      :else false)))

(defn matches-filters?
  [entry {:keys [size text rational]}]
  (let [size-text (str/trim (str (or size "")))
        text-query (str/lower-case (str/trim (str (or text ""))))
        name (str/lower-case (str (or (:name entry) "")))
        description (str/lower-case (str (or (:description entry) "")))]
    (and (or (str/blank? size-text)
             (= (str (entry-size entry)) size-text))
         (or (str/blank? text-query)
             (str/includes? name text-query)
             (str/includes? description text-query))
         (or (= rational :any)
             (= rational (entry-rational? entry))))))

(defn filtered-entries
  [entries filters]
  (filterv (fn [entry]
             (matches-filters? entry filters))
           entries))

(defn page-count
  [entries]
  (max 1 (int (js/Math.ceil (/ (count entries) page-size)))))

(defn page-entries
  [entries page]
  (->> entries
       (drop (* page page-size))
       (take page-size)
       vec))
