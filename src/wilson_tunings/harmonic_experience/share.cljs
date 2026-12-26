(ns wilson-tunings.harmonic-experience.share
  (:require
   [clojure.string :as str]
   [wilson-tunings.editor.session :as session]
   [wilson-tunings.harmonic-experience.tuning :as tuning]))

(def tuning-param "tuning")
(def compact-payload-version 2)
(def legacy-payload-version 1)
(def valid-sources #{:archive :library :custom})

(def ^:private archive-meta-keys
  [:scale-archive/id
   :scale-archive/filename
   :scale-archive/description
   :scale-archive/rational?
   :scale-archive/size
   :scale-archive/rotation])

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

(defn- valid-rotation?
  [value]
  (and (number? value)
       (== value (int value))))

(defn- restored-scale-data
  [{:keys [scale period source archive-meta]}]
  (let [meta* (cond-> {:period period}
                (and (= source :archive) (map? archive-meta))
                (merge (select-keys archive-meta archive-meta-keys)))]
    (tuning/normalize-scale {:meta meta* :scale scale})))

(defn tuning-payload
  "Compact representation of the applied tuning for the URL.

  Custom scales are represented by their ratios and period, archive scales
  by their archive ID and rotation, and library scales by their library name."
  [state]
  (let [source (:applied-source state)
        scale-data (:scale-data state)
        root-midi (:root-midi state)]
    (case source
      :archive
      {:v compact-payload-version
       :source :archive
       :id (get-in scale-data [:meta :scale-archive/id])
       :rotation (or (get-in scale-data [:meta :scale-archive/rotation]) 0)
       :root-midi root-midi}

      :library
      {:v compact-payload-version
       :source :library
       :name (or (get-in state [:library :selected-name])
                 (:tuning-name state))
       :root-midi root-midi}

      :custom
      {:v compact-payload-version
       :source :custom
       :ratios (ratios-text scale-data)
       :period (period-text scale-data)
       :root-midi root-midi})))

(defn encode-tuning
  [state]
  (session/encode-data (tuning-payload state)))

(defn- legacy-tuning
  [payload]
  (let [source (:source payload)]
    (when (and (sequential? (:scale payload))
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
           :custom-period (period-text scale-data)})))))

(defn- compact-tuning
  [{:keys [source root-midi] :as payload}]
  (when (and (valid-source? source)
             (valid-root-midi? root-midi))
    (case source
      :custom
      (let [ratios (:ratios payload)
            period (:period payload)]
        (when (and (string? ratios)
                   (seq ratios)
                   (string? period)
                   (seq period))
          (let [{:keys [scale-data error]} (tuning/generate-custom ratios period)]
            (when (and scale-data
                       (not error)
                       (tuning/rational-scale? scale-data))
              {:scale-data scale-data
               :source :custom
               :root-midi (int root-midi)
               :custom-ratios ratios
               :custom-period period}))))

      :archive
      (let [id (:id payload)
            rotation (if (contains? payload :rotation)
                       (:rotation payload)
                       0)]
        (when (and (string? id)
                   (not (str/blank? id))
                   (valid-rotation? rotation))
          {:source :archive
           :root-midi (int root-midi)
           :archive-id id
           :archive-rotation (int rotation)}))

      :library
      (let [name (:name payload)]
        (when (and (string? name) (not (str/blank? name)))
          {:source :library
           :root-midi (int root-midi)
           :library-name name})))))

(defn decode-tuning-token
  [token]
  (when (and (string? token) (seq token))
    (try
      (let [payload (session/decode-data token)]
        (cond
          (not (map? payload)) nil
          (= legacy-payload-version (:version payload)) (legacy-tuning payload)
          (= compact-payload-version (:v payload)) (compact-tuning payload)
          :else nil))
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
