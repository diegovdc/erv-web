(ns wilson-tunings.harmonic-experience.share
  (:require
   [clojure.string :as str]
   [wilson-tunings.editor.session :as session]
   [wilson-tunings.harmonic-experience.tuning :as tuning]))

(def tuning-param "tuning")
(def payload-version 1)
(def valid-sources #{:archive :library :custom})

(def ^:private archive-meta-keys
  [:scale-archive/id
   :scale-archive/filename
   :scale-archive/description
   :scale-archive/rational?
   :scale-archive/size
   :scale-archive/rotation])

(defn- scale-notes
  [scale-data]
  (mapv #(select-keys % [:bounded-ratio :bounding-period])
        (:scale scale-data)))

(defn- archive-meta
  [state]
  (when (= :archive (:applied-source state))
    (select-keys (:meta (:scale-data state)) archive-meta-keys)))

(defn tuning-payload
  [state]
  (let [source (:applied-source state)]
    (cond-> {:version payload-version
             :scale (scale-notes (:scale-data state))
             :period (tuning/scale-period (:scale-data state))
             :root-midi (:root-midi state)
             :source source
             :name (:tuning-name state)
             :description (:tuning-description state)}
      (= source :library)
      (assoc :library-name (get-in state [:library :selected-name]))

      (= source :archive)
      (assoc :archive-meta (archive-meta state)))))

(defn encode-tuning
  [state]
  (session/encode-data (tuning-payload state)))

(defn- ratio-text
  [ratio]
  (or (tuning/ratio-label ratio) (str ratio)))

(defn- ratios-text
  [scale-data]
  (str/join ", " (map (comp ratio-text :bounded-ratio)
                      (:scale scale-data))))

(defn- period-text
  [scale-data]
  (or (tuning/ratio-label (tuning/scale-period scale-data)) "2"))

(defn- valid-root-midi?
  [value]
  (and (number? value)
       (<= 0 value 127)
       (== value (int value))))

(defn- valid-source?
  [source]
  (contains? valid-sources source))

(defn- restored-scale-data
  [{:keys [scale period source archive-meta]}]
  (let [meta* (cond-> {:period period}
                (and (= source :archive) (map? archive-meta))
                (merge (select-keys archive-meta archive-meta-keys)))]
    (tuning/normalize-scale {:meta meta* :scale scale})))

(defn decode-tuning-token
  [token]
  (when (and (string? token) (seq token))
    (try
      (let [payload (session/decode-data token)
            source (:source payload)]
        (when (and (map? payload)
                   (= payload-version (:version payload))
                   (sequential? (:scale payload))
                   (seq (:scale payload))
                   (valid-root-midi? (:root-midi payload))
                   (valid-source? source))
          (let [scale-data (restored-scale-data payload)]
            (when (and scale-data
                       (pos? (tuning/scale-size scale-data))
                       (tuning/rational-scale? scale-data))
              {:scale-data scale-data
               :source source
               :root-midi (int (:root-midi payload))
               :tuning-name (:name payload)
               :tuning-description (:description payload)
               :library-name (:library-name payload)
               :custom-ratios (ratios-text scale-data)
               :custom-period (period-text scale-data)}))))
      (catch :default _ nil))))

(defn read-tuning-token
  []
  (when (exists? js/window)
    (try
      (let [location (.-location js/window)
            params (js/URLSearchParams. (.-search location))]
        (.get params tuning-param))
      (catch :default _ nil))))

(defn sync-tuning-url!
  [token]
  (when (exists? js/window)
    (try
      (let [location (.-location js/window)
            history (.-history js/window)
            params (js/URLSearchParams. (.-search location))]
        (if (seq token)
          (.set params tuning-param token)
          (.delete params tuning-param))
        (let [query (.toString params)
              target (str (.-pathname location)
                          (when (seq query) (str "?" query))
                          (.-hash location))
              current (str (.-pathname location)
                           (.-search location)
                           (.-hash location))]
          (when (not= target current)
            (.replaceState history (.-state history) "" target))))
      (catch :default _ nil))))
