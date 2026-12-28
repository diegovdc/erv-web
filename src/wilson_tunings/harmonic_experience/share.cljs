(ns wilson-tunings.harmonic-experience.share
  (:require
   [clojure.string :as str]
   [wilson-tunings.editor.session :as session]
   [wilson-tunings.harmonic-experience.tuning :as tuning]))

(def tuning-param "tuning")
(def mode-param "mode")
(def archive-param "archive")
(def legacy-payload-version 1)
(def valid-sources #{:archive :library :custom})

(def ^:private archive-meta-keys
  [:scale-archive/id
   :scale-archive/filename
   :scale-archive/source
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

(defn- archive-name
  [source]
  (cond
    (keyword? source) (name source)
    (string? source) source))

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

(defn tuning-params
  "Query params for the applied tuning.

  Archive scales use their filename and rotation. Custom and library scales
  use their ratios; any rotation is already reflected in the ratios."
  [state]
  (let [source (:applied-source state)
        scale-data (:scale-data state)
        filename (get-in scale-data [:meta :scale-archive/filename])
        archive (or (archive-name
                     (get-in scale-data [:meta :scale-archive/source]))
                    "scala-archive")]
    (if (and (= source :archive)
             (string? filename)
             (seq filename))
      {:tuning filename
       :mode (or (get-in scale-data [:meta :scale-archive/rotation]) 0)
       :archive archive}
      {:tuning (ratios-text scale-data)
       :mode 0})))

(defn encode-tuning
  [state]
  (tuning-params state))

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

(defn- parse-mode
  [value]
  (let [text (str value)]
    (when (re-matches #"-?\d+" text)
      (let [mode (js/parseInt text 10)]
        (when-not (js/Number.isNaN mode)
          mode)))))

(defn- decode-simple-tuning
  [tuning-text mode-text archive-text]
  (when (and (string? tuning-text) (seq tuning-text))
    (when-let [mode (parse-mode mode-text)]
      (let [{:keys [scale-data error]} (tuning/generate-custom tuning-text "2")]
        (if (and scale-data
                 (not error)
                 (tuning/rational-scale? scale-data))
          (let [rotated (tuning/rotate-scale mode scale-data)]
            {:scale-data rotated
             :source :custom
             :custom-ratios (ratios-text rotated)
             :custom-period "2"})
          {:source :archive
           :archive (keyword (if (and (string? archive-text)
                                      (seq (str/trim archive-text)))
                               (str/trim archive-text)
                               "scala-archive"))
           :archive-filename tuning-text
           :archive-rotation mode})))))

(defn decode-tuning-token
  [token]
  (when (and (string? token) (seq token))
    (try
      (let [payload (session/decode-data token)]
        (cond
          (not (map? payload)) nil
          (= legacy-payload-version (:version payload)) (legacy-tuning payload)
          :else nil))
      (catch :default _ nil))))

(defn decode-tuning-url
  [{:keys [tuning mode archive]}]
  (when (and (string? tuning) (seq tuning))
    (if (some? mode)
      (decode-simple-tuning tuning mode archive)
      (or (decode-tuning-token tuning)
          (decode-simple-tuning tuning "0" archive)))))

(defn read-tuning-url
  []
  (when (exists? js/window)
    (try
      (let [location (.-location js/window)
            params (js/URLSearchParams. (.-search location))
            tuning (.get params tuning-param)]
        (when (some? tuning)
          {:tuning tuning
           :mode (.get params mode-param)
           :archive (.get params archive-param)}))
      (catch :default _ nil))))

(defn- query-value
  [value]
  (-> (js/encodeURIComponent (str value))
      (str/replace "%2C" ",")
      (str/replace "%2F" "/")))

(defn sync-tuning-url!
  [{:keys [tuning mode archive]}]
  (when (exists? js/window)
    (try
      (let [location (.-location js/window)
            history (.-history js/window)
            params (js/URLSearchParams. (.-search location))
            _ (.delete params tuning-param)
            _ (.delete params mode-param)
            _ (.delete params archive-param)
            other (.toString params)
            parts (cond-> []
                    (and (string? tuning) (seq tuning))
                    (conj (str tuning-param "=" (query-value tuning)))
                    (some? mode)
                    (conj (str mode-param "=" (query-value mode)))
                    (and (string? archive) (seq archive))
                    (conj (str archive-param "=" (query-value archive)))
                    (seq other)
                    (conj other))
            query (str/join "&" parts)
            target (str (.-pathname location)
                        (when (seq query) (str "?" query))
                        (.-hash location))
            current (str (.-pathname location)
                         (.-search location)
                         (.-hash location))]
        (when (not= target current)
          (.replaceState history (.-state history) "" target)))
      (catch :default _ nil))))
