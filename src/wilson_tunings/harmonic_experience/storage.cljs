(ns wilson-tunings.harmonic-experience.storage
  (:require
   [wilson-tunings.editor.session :as session]
   [wilson-tunings.harmonic-experience.tuning :as tuning]))

(def storage-key "erv-web/harmonic-experience/state")
(def state-version 1)
(def save-delay-ms 200)

(def ^:private valid-sources #{:archive :library :custom})
(def ^:private valid-timbres #{:tuning-monitor :sine :sine-octaves})
(def ^:private valid-period-ids #{:half :unison :double})

(defn- local-storage
  []
  (when (exists? js/localStorage)
    js/localStorage))

(defn- map-or-empty
  [value]
  (if (map? value) value {}))

(defn- valid-source?
  [value]
  (contains? valid-sources value))

(defn- valid-root-midi?
  [value]
  (and (number? value)
       (<= 0 value 127)
       (== value (int value))))

(defn- valid-volume?
  [value]
  (and (number? value)
       (<= 0 value 1)))

(defn- valid-pitch?
  [pitch]
  (and (map? pitch)
       (integer? (:id pitch))
       (integer? (:degree pitch))
       (integer? (:period-shift pitch))
       (integer? (:octave-shift pitch))
       (number? (:amp pitch))
       (<= 0 (:amp pitch) 1)))

(defn- valid-pitches?
  [pitches]
  (and (sequential? pitches)
       (every? valid-pitch? pitches)))

(defn- string-or
  [value fallback]
  (if (or (nil? value) (string? value))
    value
    fallback))

(defn- string-or-default
  [value fallback]
  (if (string? value) value fallback))

(defn- restore-custom
  [defaults stored]
  (let [stored (map-or-empty stored)]
    {:ratios (string-or-default (:ratios stored)
                                (get-in defaults [:custom :ratios]))
     :period (string-or-default (:period stored)
                                (get-in defaults [:custom :period]))
     :error nil}))

(defn- restore-library
  [defaults stored]
  (let [stored (map-or-empty stored)
        filters (map-or-empty (:filters stored))]
    {:entries (get-in defaults [:library :entries])
     :filters (merge (get-in defaults [:library :filters])
                     (select-keys filters [:size :text :rational]))
     :selected-name (string-or (:selected-name stored)
                               (get-in defaults [:library :selected-name]))}))

(defn- restore-drone
  [defaults stored]
  (let [stored (map-or-empty stored)
        pitches (:pitches stored)]
    (if (valid-pitches? pitches)
      (let [pitches* (vec pitches)
            max-id (reduce max 0 (map :id pitches*))
            next-id (let [value (:next-id stored)]
                      (if (and (integer? value) (>= value (inc max-id)))
                        value
                        (inc max-id)))]
        {:pitches pitches*
         :next-id next-id
         :running? false})
      (assoc (:drone defaults) :running? false))))

(defn- valid-degrees?
  [degrees]
  (and (coll? degrees)
       (every? integer? degrees)))

(defn- valid-periods?
  [periods]
  (and (coll? periods)
       (every? valid-period-ids periods)))

(defn- restore-trainer
  [defaults stored scale-size]
  (let [stored (map-or-empty stored)
        degrees (:degrees stored)
        periods (:periods stored)]
    {:degrees (if (valid-degrees? degrees)
                (set (filter #(<= 0 % (dec scale-size)) degrees))
                (set (range scale-size)))
     :periods (if (valid-periods? periods)
                (set periods)
                (get-in defaults [:trainer :periods]))
     :timbre (if (contains? valid-timbres (:timbre stored))
               (:timbre stored)
               (get-in defaults [:trainer :timbre]))
     :octave-shift (if (integer? (:octave-shift stored))
                     (:octave-shift stored)
                     (get-in defaults [:trainer :octave-shift]))
     :running? false
     :last-note nil
     :last-interval nil}))

(defn state-snapshot
  [state]
  {:source (:source state)
   :applied-source (:applied-source state)
   :scale-data (:scale-data state)
   :tuning-name (:tuning-name state)
   :tuning-description (:tuning-description state)
   :root-midi (:root-midi state)
   :rotation (or (:rotation state) 0)
   :custom (select-keys (:custom state) [:ratios :period])
   :library {:filters (select-keys (get-in state [:library :filters])
                                    [:size :text :rational])
             :selected-name (get-in state [:library :selected-name])}
   :drone (select-keys (:drone state) [:pitches :next-id])
   :trainer (select-keys (:trainer state)
                         [:degrees :periods :timbre :octave-shift])
   :master-volume (:master-volume state)
   :lattice-fullscreen? (:lattice-fullscreen? state)})

(defn restore-state
  [defaults stored]
  (when (map? stored)
    (let [scale-data (some-> (:scale-data stored) tuning/normalize-scale)]
      (when (and scale-data
                 (pos? (tuning/scale-size scale-data))
                 (tuning/rational-scale? scale-data))
        (let [scale-size (tuning/scale-size scale-data)
              stored (map-or-empty stored)
              source (if (valid-source? (:source stored))
                       (:source stored)
                       (:source defaults))
              applied-source (if (valid-source? (:applied-source stored))
                               (:applied-source stored)
                               (:applied-source defaults))
              root-midi (if (valid-root-midi? (:root-midi stored))
                          (:root-midi stored)
                          (:root-midi defaults))
              rotation (let [stored-rotation (:rotation stored)]
                         (if (and (integer? stored-rotation)
                                  (not (neg? stored-rotation)))
                           (mod stored-rotation scale-size)
                           (or (:rotation defaults) 0)))
              master-volume (if (valid-volume? (:master-volume stored))
                              (:master-volume stored)
                              (:master-volume defaults))
              fullscreen? (if (boolean? (:lattice-fullscreen? stored))
                            (:lattice-fullscreen? stored)
                            (:lattice-fullscreen? defaults))]
          (-> defaults
              (assoc :source source
                     :applied-source applied-source
                     :scale-data scale-data
                     :tuning-name (string-or-default (:tuning-name stored)
                                                     (:tuning-name defaults))
                     :tuning-description
                     (string-or-default (:tuning-description stored)
                                        (:tuning-description defaults))
                     :root-midi (int root-midi)
                     :rotation rotation
                     :custom (restore-custom defaults (:custom stored))
                     :library (restore-library defaults (:library stored))
                     :drone (restore-drone defaults (:drone stored))
                     :trainer (restore-trainer defaults
                                               (:trainer stored)
                                               scale-size)
                     :master-volume master-volume
                     :lattice-fullscreen? fullscreen?)))))))

(defn read-snapshot
  []
  (when-let [storage (local-storage)]
    (try
      (let [decoded (session/decode-data (.getItem storage storage-key))]
        (when (and (map? decoded)
                   (= state-version (:version decoded))
                   (map? (:snapshot decoded)))
          (:snapshot decoded)))
      (catch :default _ nil))))

(defn write-snapshot!
  [snapshot]
  (when-let [storage (local-storage)]
    (try
      (.setItem storage storage-key
                (session/encode-data {:version state-version
                                      :snapshot snapshot}))
      (catch :default _ nil))))
