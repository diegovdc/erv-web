(ns wilson-tunings.synth
  "Tone.js synth engine, settings, presets, and synth UI components."
  (:require
   ["tone" :as Tone]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [goog.crypt.base64 :as base64]
   [reagent.core :as r]))

(def default-effect-settings
  {:pingPong {:delayTime 0.25
              :feedback 0.125
              :wet 0}
   :reverb {:decay 1.5
            :preDelay 0.01
            :wet 0}})

(defonce mono-synth-settings
  (r/atom (merge
           {:volume -6
           :detune 0
           :portamento 0
           :envelope {:attack 0.938
                      :attackCurve "linear"
                      :decay 1.135
                      :decayCurve "linear"
                      :sustain 0.582
                      :release 2.38
                      :releaseCurve "exponential"}
           :oscillator {:type "fmtriangle"
                        :detune 0
                        :frequency 440
                        :partialCount 0
                        :partials []
                        :phase 0
                        :harmonicity 1
                        :modulationIndex 0
                        :modulationType "sawtooth"
                        :count 1
                        :spread 20
                        :width 0.2
                        :modulationFrequency 0.4}
           :filter {:Q 0.8
                    :detune 0
                    :frequency 800
                    :gain 0.4
                    :rolloff -12
                    :type "lowpass"}
           :filterEnvelope {:attack 0
                            :attackCurve "linear"
                            :decay 0
                            :decayCurve "exponential"
                            :sustain 1
                            :release 2
                            :releaseCurve "exponential"
                            :baseFrequency 200
                            :exponent 2
                            :octaves 3}}
           default-effect-settings)))

(swap! mono-synth-settings #(merge default-effect-settings %))

(def oscillator-source-type-params
  {:base #{:type :detune :frequency :phase :partialCount}
   :fm #{:type :detune :frequency :phase :partialCount
         :harmonicity :modulationIndex :modulationType}
   :am #{:type :detune :frequency :phase :partialCount
         :harmonicity :modulationType}
   :fat #{:type :detune :frequency :phase :partialCount :count :spread}
   :pulse #{:type :detune :frequency :phase :width}
   :pwm #{:type :detune :frequency :phase :modulationFrequency}
   :custom #{:type :detune :frequency :phase :partialCount :partials}})

(defn oscillator-source-type
  [oscillator-type]
  (cond
    (not (string? oscillator-type)) :base
    (str/starts-with? oscillator-type "fm") :fm
    (str/starts-with? oscillator-type "am") :am
    (str/starts-with? oscillator-type "fat") :fat
    (= oscillator-type "pulse") :pulse
    (= oscillator-type "pwm") :pwm
    (= oscillator-type "custom") :custom
    :else :base))

(defn oscillator-setting-keys
  [oscillator-type]
  (get oscillator-source-type-params
       (oscillator-source-type oscillator-type)))


(defonce synth (atom nil))
(defonce ping-pong-delay (atom nil))
(defonce reverb (atom nil))

(defonce active-voices (atom {}))
(defonce retired-synths (atom []))
(defonce synth-settings-stale? (atom false))
(defonce last-synth-generation-ms (atom 0))
(defonce pending-reverb-params (atom #{}))
(defonce on-reset! (atom nil))
(def effect-ramp-time 0.05)
;; Slider events never create synths directly. A new synth generation is made
;; only when a note needs it, and at most once per this interval.
(def synth-generation-throttle-ms 150)

(defn set-on-reset!
  "Register a callback for when the synth engine is disposed and recreated."
  [callback]
  (reset! on-reset! callback))

;; Kept from the old MIDI namespace so existing browser presets survive.
(def presets-storage-key "wilson-tunings.midi/presets")

(def preset-tags
  ["pluck" "pad" "lead" "bass" "keys" "organ"
   "bell" "brass" "strings" "drone" "percussive" "fx"])

(def preset-tag-set (set preset-tags))

(defn- local-storage
  []
  (try
    (.-localStorage js/window)
    (catch :default _ nil)))

(defn- read-local-json
  [k fallback]
  (try
    (let [storage (local-storage)
          raw (when storage (.getItem storage k))]
      (if raw
        (js->clj (js/JSON.parse raw) :keywordize-keys true)
        fallback))
    (catch :default _ fallback)))

(defn- write-local-json!
  [k value]
  (try
    (when-let [storage (local-storage)]
      (.setItem storage k (js/JSON.stringify (clj->js value))))
    (catch :default _ nil)))

(defn preset?
  [preset]
  (and (map? preset)
       (string? (:id preset))
       (string? (:name preset))
       (map? (:settings preset))))

(defn normalize-preset
  [preset]
  (let [tags (if (sequential? (:tags preset)) (:tags preset) [])
        formulas (if (sequential? (:formulas preset)) (:formulas preset) [])]
    (assoc preset
           :tags (->> tags
                      (filter string?)
                      (filter preset-tag-set)
                      distinct
                      vec)
           :formulas (->> formulas
                          (filter string?)
                          distinct
                          vec))))

(def uuid-pattern
  #"^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$")

(defn uuid-string?
  [value]
  (and (string? value)
       (boolean (re-matches uuid-pattern value))))

(defn fallback-uuid-string
  []
  (str/replace "xxxxxxxx-xxxx-4xxx-yxxx-xxxxxxxxxxxx"
               #"[xy]"
               (fn [character]
                 (let [n (js/Math.floor (* (js/Math.random) 16))
                       v (if (= character "x")
                           n
                           (bit-or (bit-and n 3) 8))]
                   (.toString v 16)))))

(defn random-uuid-string
  []
  (let [^js crypto (.-crypto js/window)]
    (or (when (and crypto (some? (.-randomUUID crypto)))
          (try
            (.randomUUID crypto)
            (catch :default _ nil)))
        (fallback-uuid-string))))

(defn new-preset-id
  []
  (random-uuid-string))

(defn ensure-preset-ids
  [preset-list]
  (mapv (fn [preset]
          (if (uuid-string? (:id preset))
            preset
            (assoc preset :id (new-preset-id))))
        preset-list))

(defonce presets
  (r/atom
   (let [stored (read-local-json presets-storage-key [])
         raw (if (sequential? stored)
               (->> stored
                    (filter preset?)
                    (mapv normalize-preset))
               [])
         with-ids (ensure-preset-ids raw)]
     (when (not= raw with-ids)
       (write-local-json! presets-storage-key with-ids))
     with-ids)))

(defn save-presets!
  []
  (write-local-json! presets-storage-key @presets))

(defn default-preset-name
  []
  (let [names (set (map :name @presets))]
    (loop [i 1]
      (let [candidate (str "synth " i)]
        (if (contains? names candidate)
          (recur (inc i))
          candidate)))))

(defn save-preset!
  [name tags]
  (let [clean-name (let [name (str/trim (or name ""))]
                     (if (str/blank? name)
                       (default-preset-name)
                       name))
        clean-tags (->> tags
                        (filter string?)
                        (filter preset-tag-set)
                        distinct
                        vec)
        preset {:id (new-preset-id)
                :name clean-name
                :tags clean-tags
                :settings @mono-synth-settings
                :formulas []}]
    (swap! presets conj preset)
    (save-presets!)
    preset))

(defn delete-preset!
  [preset-id]
  (swap! presets
         (fn [current]
           (filterv #(not= preset-id (:id %)) current)))
  (save-presets!))

(defn matching-presets
  []
  (let [current @mono-synth-settings]
    (filterv #(= current (:settings %)) @presets)))

(defn presets-for-formula
  [formula]
  (filterv #(some #{formula} (:formulas %)) @presets))

(defn link-preset-to-formula!
  [preset-id formula]
  (swap! presets
         (fn [current]
           (mapv (fn [preset]
                   (if (= preset-id (:id preset))
                     (update preset :formulas
                             (fn [formulas]
                               (vec (distinct (conj (vec (or formulas []))
                                                    formula)))))
                     preset))
                 current)))
  (save-presets!))

(defn unlink-preset-from-formula!
  [preset-id formula]
  (swap! presets
         (fn [current]
           (mapv (fn [preset]
                   (if (= preset-id (:id preset))
                     (update preset :formulas
                             (fn [formulas]
                               (vec (remove #(= formula %) formulas))))
                     preset))
                 current)))
  (save-presets!))

(defn presets-by-id
  [preset-list]
  (into {} (map (fn [preset] [(:id preset) preset])) preset-list))

(defn presets-export-data
  []
  {:preset/version 1
   :presets (presets-by-id @presets)})

(defn download-text!
  [filename text mime-type]
  (let [blob (js/Blob. #js [text] #js {:type mime-type})
        url (js/URL.createObjectURL blob)
        link (js/document.createElement "a")]
    (set! (.-href link) url)
    (set! (.-download link) filename)
    (.appendChild js/document.body link)
    (.click link)
    (.removeChild js/document.body link)
    (js/setTimeout (fn [] (js/URL.revokeObjectURL url)) 100)))

(defn download-presets!
  []
  (download-text! "meru-presets.edn"
                  (str (pr-str (presets-export-data)) "\n")
                  "application/edn"))

(defn import-presets-from-edn!
  [text]
  (try
    (let [data (edn/read-string text)
          version (:preset/version data)
          presets-data (:presets data)]
      (cond
        (not (map? data))
        {:error "Preset file must contain an EDN map."}

        (not= 1 version)
        {:error "Unsupported preset file version. Expected :preset/version 1."}

        (not (or (map? presets-data) (sequential? presets-data)))
        {:error "Preset file does not contain a :presets collection."}

        :else
        (let [entries (if (map? presets-data)
                        (seq presets-data)
                        (map (fn [preset] [nil preset]) presets-data))
              imported (->> entries
                            (keep
                             (fn [[key preset]]
                               (when (map? preset)
                                 (let [preset-id (or (when (uuid-string? (:id preset))
                                                      (:id preset))
                                                   (when (and (string? key)
                                                              (uuid-string? key))
                                                     key)
                                                   (when (and (keyword? key)
                                                              (uuid-string? (name key)))
                                                     (name key))
                                                   (new-preset-id))]
                                   (when (and (string? (:name preset))
                                              (map? (:settings preset)))
                                     (normalize-preset
                                      (assoc preset :id preset-id)))))))
                            vec)
              imported-by-id (presets-by-id imported)]
          (if (empty? imported-by-id)
            {:error "No valid presets found."}
            (let [imported (vals imported-by-id)
                  old-ids (set (map :id @presets))
                  updated (count (filter #(contains? old-ids (:id %)) imported))
                  added (- (count imported) updated)]
              (swap! presets
                     (fn [current]
                       (reduce (fn [acc preset]
                                 (let [preset-id (:id preset)]
                                   (if (some #(= preset-id (:id %)) acc)
                                     (mapv #(if (= preset-id (:id %)) preset %) acc)
                                     (conj acc preset))))
                               current
                               imported)))
              (save-presets!)
              {:imported (count imported)
               :added added
               :updated updated})))))
    (catch :default error
      {:error (or (.-message error) (str error))})))

(defn read-preset-file!
  [file on-success on-error]
  (try
    (let [reader (js/FileReader.)]
      (set! (.-onload reader)
            (fn [_]
              (on-success (.-result reader))))
      (set! (.-onerror reader)
            (fn [_]
              (on-error "Could not read the selected file.")))
      (.readAsText reader file))
    (catch :default error
      (on-error (or (.-message error) (str error))))))

(defn correct-voice?
  [synth*]
  (try
    (identical? (.-voice synth*) Tone/MonoSynth)
    (catch :default _ false)))

(defn synth-settings
  []
  (let [settings @mono-synth-settings
        oscillator (:oscillator settings)]
    (-> settings
        (dissoc :pingPong :reverb)
        (assoc :oscillator
               (select-keys oscillator
                            (oscillator-setting-keys (:type oscillator)))))))

(defn encoded-synth-settings-for-share
  "The current synth and effect settings, including unsaved changes, as
  base64-encoded EDN."
  []
  (base64/encodeString (pr-str @mono-synth-settings)))

(defn ping-pong-settings
  []
  (:pingPong @mono-synth-settings))

(defn reverb-settings
  []
  (:reverb @mono-synth-settings))

(defn active-note-entry
  [entry]
  (if (map? entry)
    entry
    {:frequency entry :synth @synth}))

(defn synth-active-voices
  [^js synth*]
  (try
    (or (.-activeVoices synth*) 0)
    (catch :default _ 0)))

(defn synth-referenced?
  [synth*]
  (some (fn [[_ entry]]
          (identical? synth* (:synth (active-note-entry entry))))
        @active-voices))

(defn synth-busy?
  [synth*]
  (and synth*
       (or (pos? (synth-active-voices synth*))
           (boolean (synth-referenced? synth*)))))

(defn any-synth-active?
  []
  (boolean
   (some (fn [synth*]
           (and synth* (pos? (synth-active-voices synth*))))
         (cons @synth @retired-synths))))

(defn dispose-node!
  [node]
  (when node
    (try
      (.dispose node)
      (catch :default _ nil))))

(defn ramp-to!
  [^js target value]
  (.rampTo target value effect-ramp-time))

(defn cleanup-retired-synths!
  []
  (let [groups (group-by synth-busy? @retired-synths)]
    (doseq [synth* (get groups false)]
      (dispose-node! synth*))
    (reset! retired-synths (vec (get groups true [])))))

(defn dispose-synth!
  []
  (doseq [synth* (cons @synth @retired-synths)]
    (dispose-node! synth*))
  (dispose-node! @ping-pong-delay)
  (dispose-node! @reverb)
  (reset! synth nil)
  (reset! retired-synths [])
  (reset! ping-pong-delay nil)
  (reset! reverb nil)
  (reset! active-voices {})
  (reset! synth-settings-stale? false)
  (reset! pending-reverb-params #{})
  (reset! last-synth-generation-ms 0)
  (when-let [callback @on-reset!]
    (callback)))

(defn create-effects!
  []
  (let [ping-pong* (Tone/PingPongDelay. (clj->js (ping-pong-settings)))
        reverb* (Tone/Reverb. (clj->js (reverb-settings)))]
    (.connect ping-pong* reverb*)
    (.toDestination reverb*)
    (reset! ping-pong-delay ping-pong*)
    (reset! reverb reverb*)
    (reset! pending-reverb-params #{})))

(defn configure-synth!
  [synth*]
  (.set synth* (clj->js (synth-settings))))

(defn create-synth!
  []
  (let [synth* (Tone/PolySynth. Tone/MonoSynth.)]
    (configure-synth! synth*)
    (.connect synth* @ping-pong-delay)
    (reset! last-synth-generation-ms (js/Date.now))
    (reset! synth-settings-stale? false)
    synth*))

(defn ensure-synth!
  []
  (when (and @synth
             (or (not (correct-voice? @synth))
                 (nil? @ping-pong-delay)
                 (nil? @reverb)))
    (dispose-synth!))
  (when-not @synth
    (when (or (nil? @ping-pong-delay) (nil? @reverb))
      (dispose-node! @ping-pong-delay)
      (dispose-node! @reverb)
      (create-effects!))
    (reset! synth (create-synth!))
    ;; Initial creation is not a settings-change generation.
    (reset! last-synth-generation-ms 0))
  @synth)

(defn synth-for-note!
  []
  (ensure-synth!)
  (let [current @synth]
    (cond
      (not @synth-settings-stale?)
      current

      (not (synth-busy? current))
      (do
        (configure-synth! current)
        (reset! synth-settings-stale? false)
        current)

      (< (- (js/Date.now) @last-synth-generation-ms)
         synth-generation-throttle-ms)
      current

      :else
      (let [new-synth (create-synth!)]
        (reset! synth new-synth)
        (swap! retired-synths conj current)
        new-synth))))

(defn apply-synth-settings!
  "Apply settings to the current synth when idle, otherwise mark it stale so
  the next note gets a new synth generation."
  []
  (if-let [synth* @synth]
    (if (synth-busy? synth*)
      (reset! synth-settings-stale? true)
      (do
        (configure-synth! synth*)
        (reset! synth-settings-stale? false)))
    (reset! synth-settings-stale? false)))

(defn apply-ping-pong-settings!
  []
  (when-let [^js delay* @ping-pong-delay]
    (let [{:keys [delayTime feedback wet]} (ping-pong-settings)]
      (ramp-to! (.-delayTime delay*) delayTime)
      (ramp-to! (.-feedback delay*) feedback)
      (ramp-to! (.-wet delay*) wet))))

(defn apply-ping-pong-param!
  [param-key]
  (when-let [^js delay* @ping-pong-delay]
    (let [{:keys [delayTime feedback wet]} (ping-pong-settings)]
      (case param-key
        :delayTime (ramp-to! (.-delayTime delay*) delayTime)
        :feedback (ramp-to! (.-feedback delay*) feedback)
        :wet (ramp-to! (.-wet delay*) wet)
        (apply-ping-pong-settings!)))))

(defn apply-reverb-settings!
  []
  (when-let [^js reverb* @reverb]
    (let [{:keys [decay preDelay wet]} (reverb-settings)]
      (ramp-to! (.-wet reverb*) wet)
      (if (any-synth-active?)
        (swap! pending-reverb-params #(into % [:decay :preDelay]))
        (do
          (set! (.-decay reverb*) decay)
          (set! (.-preDelay reverb*) preDelay))))))

(defn apply-reverb-param!
  [param-key]
  (when-let [^js reverb* @reverb]
    (let [{:keys [decay preDelay wet]} (reverb-settings)]
      (case param-key
        :wet (ramp-to! (.-wet reverb*) wet)
        :decay (if (any-synth-active?)
                 (swap! pending-reverb-params conj :decay)
                 (set! (.-decay reverb*) decay))
        :preDelay (if (any-synth-active?)
                    (swap! pending-reverb-params conj :preDelay)
                    (set! (.-preDelay reverb*) preDelay))
        (apply-reverb-settings!)))))

(defn apply-pending-reverb-params!
  []
  (when (and @reverb
             (seq @pending-reverb-params)
             (not (any-synth-active?)))
    (let [reverb* @reverb
          {:keys [decay preDelay]} (reverb-settings)
          pending @pending-reverb-params]
      (when (contains? pending :decay)
        (set! (.-decay reverb*) decay))
      (when (contains? pending :preDelay)
        (set! (.-preDelay reverb*) preDelay))
      (reset! pending-reverb-params #{}))))

(defn apply-setting!
  [path]
  (case (first path)
    :pingPong (apply-ping-pong-param! (second path))
    :reverb (apply-reverb-param! (second path))
    (apply-synth-settings!)))

(defn apply-all-settings!
  []
  (apply-synth-settings!)
  (apply-ping-pong-settings!)
  (apply-reverb-settings!))

(defn load-preset!
  [preset-id]
  (when-let [preset (some #(when (= preset-id (:id %)) %) @presets)]
    (reset! mono-synth-settings (:settings preset))
    (apply-all-settings!)
    preset))

(defn- merge-synth-settings
  [base override]
  (merge-with
   (fn [base-value override-value]
     (if (and (map? base-value) (map? override-value))
       (merge-synth-settings base-value override-value)
       override-value))
   base
   override))

(defn load-shared-synth-settings!
  "Load a base64-encoded EDN synth config embedded in a shared link. Missing
  fields fall back to the current settings."
  [text]
  (try
    (let [settings (edn/read-string (base64/decodeString text))]
      (when (map? settings)
        (reset! mono-synth-settings
                (merge-synth-settings @mono-synth-settings settings))
        (apply-all-settings!)
        true))
    (catch :default _ nil)))


(defn note-on!
  [note-number frequency velocity]
  (let [synth* (synth-for-note!)]
    (apply-pending-reverb-params!)
    (when-let [previous (get @active-voices note-number)]
      (let [{previous-frequency :frequency
             previous-synth :synth} (active-note-entry previous)]
        (when (and previous-frequency previous-synth)
          (.triggerRelease previous-synth previous-frequency (Tone/now)))))
    (swap! active-voices assoc note-number
           {:frequency frequency :synth synth*})
    (.triggerAttack synth* frequency (Tone/now) velocity)
    (cleanup-retired-synths!)))

(defn note-off!
  [note-number]
  (when-let [entry (get @active-voices note-number)]
    (let [{:keys [frequency] note-synth :synth} (active-note-entry entry)]
      (swap! active-voices dissoc note-number)
      (when (and note-synth frequency)
        (.triggerRelease note-synth frequency (Tone/now)))))
  (cleanup-retired-synths!)
  (apply-pending-reverb-params!))

(defn start!
  "Start the Tone audio context and prepare the synth for playback."
  []
  (-> (Tone/start)
      (.then (fn []
               (ensure-synth!)
               true))))

(def envelope-curves
  ["linear" "exponential" "sine" "cosine" "bounce" "ripple" "step"])

(def decay-curves
  ["linear" "exponential"])

(def filter-types
  ["lowpass" "highpass" "bandpass" "lowshelf" "highshelf"
   "notch" "allpass" "peaking"])

(def filter-rolloffs
  [-12 -24 -48 -96])

(def oscillator-types
  ["sine" "triangle" "sawtooth" "square"
   "fmsine" "fmtriangle" "fmsawtooth" "fmsquare"
   "amsine" "amtriangle" "amsawtooth" "amsquare"
   "fatsine" "fattriangle" "fatsawtooth" "fatsquare"
   "pulse" "pwm" "custom"])

(def modulation-types
  ["sine" "triangle" "sawtooth" "square"])

(def voice-params
  [{:path [:volume] :label "Volume"
    :type :range :min -60 :max 6 :step 1 :unit " dB"}
   {:path [:detune] :label "Detune"
    :type :range :min -2400 :max 2400 :step 1 :unit " cents"}
   {:path [:portamento] :label "Portamento"
    :type :range :min 0 :max 1 :step 0.001 :unit " s"}])

(def amplitude-envelope-params
  [{:path [:envelope :attack] :label "Attack"
    :type :range :min 0 :max 2 :step 0.001 :unit " s"}
   {:path [:envelope :decay] :label "Decay"
    :type :range :min 0 :max 2 :step 0.001 :unit " s"}
   {:path [:envelope :sustain] :label "Sustain"
    :type :range :min 0 :max 1 :step 0.001 :unit ""}
   {:path [:envelope :release] :label "Release"
    :type :range :min 0 :max 3 :step 0.001 :unit " s"}
   {:path [:envelope :attackCurve] :label "Attack curve"
    :type :select :options envelope-curves :parse :string}
   {:path [:envelope :decayCurve] :label "Decay curve"
    :type :select :options decay-curves :parse :string}
   {:path [:envelope :releaseCurve] :label "Release curve"
    :type :select :options envelope-curves :parse :string}])

(def oscillator-params
  [{:path [:oscillator :type] :label "Type"
    :type :select :options oscillator-types :parse :string}
   {:path [:oscillator :detune] :label "Detune"
    :type :range :min -2400 :max 2400 :step 1 :unit " cents"}
   {:path [:oscillator :frequency] :label "Frequency"
    :type :number :min 20 :max 20000 :step 1 :unit " Hz"}
   {:path [:oscillator :phase] :label "Phase"
    :type :range :min 0 :max 360 :step 1 :unit " deg"}
   {:path [:oscillator :partialCount] :label "Partial count"
    :type :number :min 0 :max 64 :step 1 :unit "" :parse :int}
   {:path [:oscillator :partials] :label "Partials"
    :type :numbers}
   {:path [:oscillator :harmonicity] :label "Harmonicity"
    :type :number :min 0.01 :max 20 :step 0.01 :unit ""}
   {:path [:oscillator :modulationIndex] :label "Modulation index"
    :type :number :min 0 :max 100 :step 0.1 :unit ""}
   {:path [:oscillator :modulationType] :label "Modulation type"
    :type :select :options modulation-types :parse :string}
   {:path [:oscillator :count] :label "Fat count"
    :type :number :min 1 :max 8 :step 1 :unit "" :parse :int}
   {:path [:oscillator :spread] :label "Fat spread"
    :type :number :min 0 :max 1000 :step 1 :unit " cents"}
   {:path [:oscillator :width] :label "Pulse width"
    :type :range :min -1 :max 1 :step 0.01 :unit ""}
   {:path [:oscillator :modulationFrequency] :label "Modulation frequency"
    :type :number :min 0.01 :max 100 :step 0.01 :unit " Hz"}])

(def filter-params
  [{:path [:filter :type] :label "Type"
    :type :select :options filter-types :parse :string}
   {:path [:filter :frequency] :label "Frequency"
    :type :number :min 20 :max 20000 :step 1 :unit " Hz"}
   {:path [:filter :Q] :label "Q"
    :type :number :min 0 :max 50 :step 0.1 :unit ""}
   {:path [:filter :gain] :label "Gain"
    :type :number :min -40 :max 40 :step 0.1 :unit " dB"}
   {:path [:filter :detune] :label "Detune"
    :type :number :min -2400 :max 2400 :step 1 :unit " cents"}
   {:path [:filter :rolloff] :label "Rolloff"
    :type :select :options filter-rolloffs :parse :int}])

(def filter-envelope-params
  [{:path [:filterEnvelope :attack] :label "Attack"
    :type :range :min 0 :max 2 :step 0.001 :unit " s"}
   {:path [:filterEnvelope :decay] :label "Decay"
    :type :range :min 0 :max 2 :step 0.001 :unit " s"}
   {:path [:filterEnvelope :sustain] :label "Sustain"
    :type :range :min 0 :max 1 :step 0.001 :unit ""}
   {:path [:filterEnvelope :release] :label "Release"
    :type :range :min 0 :max 4 :step 0.001 :unit " s"}
   {:path [:filterEnvelope :baseFrequency] :label "Base frequency"
    :type :number :min 20 :max 20000 :step 1 :unit " Hz"}
   {:path [:filterEnvelope :octaves] :label "Octaves"
    :type :number :min 0 :max 10 :step 0.1 :unit ""}
   {:path [:filterEnvelope :exponent] :label "Exponent"
    :type :number :min 0.1 :max 10 :step 0.1 :unit ""}
   {:path [:filterEnvelope :attackCurve] :label "Attack curve"
    :type :select :options envelope-curves :parse :string}
   {:path [:filterEnvelope :decayCurve] :label "Decay curve"
    :type :select :options decay-curves :parse :string}
   {:path [:filterEnvelope :releaseCurve] :label "Release curve"
    :type :select :options envelope-curves :parse :string}])

(def ping-pong-params
  [{:path [:pingPong :delayTime] :label "Delay time"
    :type :range :min 0.01 :max 1 :step 0.01 :unit " s"}
   {:path [:pingPong :feedback] :label "Feedback"
    :type :range :min 0 :max 0.95 :step 0.01 :unit ""}
   {:path [:pingPong :wet] :label "Dry/wet"
    :type :range :min 0 :max 1 :step 0.01 :unit ""}])

(def reverb-params
  [{:path [:reverb :decay] :label "Decay"
    :type :range :min 0.1 :max 10 :step 0.1 :unit " s"}
   {:path [:reverb :preDelay] :label "Pre-delay"
    :type :range :min 0 :max 0.5 :step 0.001 :unit " s"}
   {:path [:reverb :wet] :label "Dry/wet"
    :type :range :min 0 :max 1 :step 0.01 :unit ""}])

(def parameter-sections
  [{:id :voice :title "Voice" :controls voice-params}
   {:id :amplitude-envelope :title "Amplitude envelope"
    :controls amplitude-envelope-params}
   {:id :oscillator :title "Oscillator" :controls oscillator-params}
   {:id :filter :title "Filter" :controls filter-params}
   {:id :filter-envelope :title "Filter envelope"
    :controls filter-envelope-params}
   {:id :ping-pong :title "Ping-pong delay" :controls ping-pong-params}
   {:id :reverb :title "Reverb" :controls reverb-params}])

(defn parse-spec-value
  [spec raw-value]
  (let [parse (or (:parse spec)
                  (case (:type spec)
                    :range :float
                    :number :float
                    :numbers :numbers
                    :select :string
                    :string))]
    (case parse
      :int (let [value (js/parseInt raw-value 10)]
             (when-not (js/Number.isNaN value) value))
      :float (let [value (js/parseFloat raw-value)]
               (when-not (js/Number.isNaN value) value))
      :numbers (->> (str/split raw-value #"[\s,]+")
                    (remove str/blank?)
                    (map js/parseFloat)
                    (remove #(js/Number.isNaN %))
                    vec)
      raw-value)))

(defn set-param!
  [spec raw-value]
  (let [value (parse-spec-value spec raw-value)]
    (when (some? value)
      (swap! mono-synth-settings assoc-in (:path spec) value)
      (apply-setting! (:path spec)))))

(defn param-input
  [{:keys [label type options unit min max step] :as spec}]
  (let [value (get-in @mono-synth-settings (:path spec))
        on-change (fn [event]
                    (set-param! spec (.. event -target -value)))]
    [:label {:style {:display "block"
                     :margin-bottom 6}}
     (str label ": ")
     (case type
       :range [:span
               [:input {:type "range"
                        :min min
                        :max max
                        :step step
                        :value value
                        :on-change on-change :class "ui-range"}]
               [:span {:style {:margin-left 8}}
                (str value unit)]]
       :number [:span
                [:input (cond-> {:class "ui-input w-auto"
                                 :type "number"
                                 :value value
                                 :on-change on-change}
                          min (assoc :min min)
                          max (assoc :max max)
                          step (assoc :step step))]
                [:span {:style {:margin-left 8}}
                 (str unit)]]
       :select [:select {:value value
                         :on-change on-change :class "ui-select w-auto"}
                (for [option options]
                  ^{:key (str option)}
                  [:option {:value option} (str option)])]
       :numbers [:input {:type "text"
                         :value (str/join ", " value)
                         :on-change on-change :class "ui-input w-auto"}])]))

(defn parameter-section
  [{:keys [title controls]}]
  [:div {:style {:margin-bottom 20}}
   [:h3 title]
   (for [control controls]
     ^{:key (pr-str (:path control))}
     [param-input control])])

(defn synth-controls
  []
  (let [oscillator-type (get-in @mono-synth-settings [:oscillator :type])
        visible-oscillator-controls
        (filterv
         (fn [control]
           (contains? (oscillator-setting-keys oscillator-type)
                      (second (:path control))))
         oscillator-params)]
    [:div
     [:p "MonoSynth voice. Oscillator controls are shown according to the selected oscillator type. The filter cutoff is driven by the filter envelope. Signal chain: Synth -> Ping-pong delay -> Reverb."]
     (for [{:keys [id title] :as section} parameter-sections]
       ^{:key title}
       [parameter-section
        (if (= :oscillator id)
          (assoc section :controls visible-oscillator-controls)
          section)])]))


(defn preset-tag-label
  [tag]
  (case tag
    "fx" "FX"
    (str/capitalize tag)))

(defn preset-tag-input
  [{:keys [selected on-change]}]
  [:div {:style {:display "flex"
                 :flex-wrap "wrap"
                 :gap 6
                 :margin "4px 0 8px"}}
   (for [tag preset-tags]
     ^{:key tag}
     [:label {:style {:display "inline-flex"
                      :align-items "center"
                      :gap 4
                      :font-size "var(--text-xs)"}}
      [:input {:type "checkbox"
               :checked (contains? selected tag)
               :on-change (fn [event]
                            (on-change tag (.. event -target -checked))) :class "ui-check"}]
      (preset-tag-label tag)])])

(defn preset-details-form
  [{:keys [default-name]
    :or {default-name ""}}]
  (let [name (r/atom default-name)
        tags (r/atom #{})]
    (fn [{:keys [submit-label on-submit on-cancel]
          :or {submit-label "Save preset"}}]
      (let [trimmed (str/trim @name)]
        [:div {:style {:margin-bottom 10}}
         [:label {:style {:display "block"
                          :margin-bottom 6}}
          "Name: "
          [:input {:type "text"
                   :value @name
                   :placeholder "Preset name"
                   :style {:width "100%"
                           :box-sizing "border-box"}
                   :on-change (fn [event]
                                (reset! name (.. event -target -value))) :class "ui-input w-auto"}]]
         [:div {:style {:font-size "var(--text-xs)"}} "Tags:"]
         [preset-tag-input
          {:selected @tags
           :on-change (fn [tag checked?]
                        (swap! tags (if checked? conj disj) tag))}]
         [:div {:style {:font-size "var(--text-2xs)"
                        :color "var(--color-ink-muted)"
                        :margin-bottom 8}}
          "Tags are fixed for now."]
         [:div {:style {:display "flex"
                        :gap 8}}
          [:button {:type "button"
                    :disabled (str/blank? trimmed)
                    :on-click (fn [_]
                                (when (on-submit {:name trimmed
                                                  :tags (vec (filter @tags
                                                                     preset-tags))})
                                  (reset! name "")
                                  (reset! tags #{}))) :class "ui-button"}
           submit-label]
          (when on-cancel
            [:button {:type "button"
                      :on-click (fn [_] (on-cancel)) :class "ui-button"}
             "Cancel"])]]))))

(defn preset-row
  [{:keys [preset formula allow-delete? allow-unlink?]}]
  (let [tags (:tags preset)]
    [:div {:style {:display "flex"
                   :justify-content "space-between"
                   :align-items "center"
                   :gap 8
                   :padding "6px 0"
                   :border-top "1px solid var(--color-surface-muted)"}}
     [:div
      [:div {:style {:font-weight 600}} (:name preset)]
      (when (seq tags)
        [:div {:style {:display "flex"
                       :flex-wrap "wrap"
                       :gap 4
                       :margin-top 2}}
         (for [tag tags]
           ^{:key tag}
           [:span {:style {:font-size "var(--text-2xs)"
                           :background "var(--color-surface-muted)"
                           :border-radius 3
                           :padding "1px 4px"}}
            (preset-tag-label tag)])])]
     [:div {:style {:display "flex"
                    :gap 4
                    :flex-shrink 0}}
      [:button {:type "button"
                :on-click (fn [event]
                            (.stopPropagation event)
                            (load-preset! (:id preset))) :class "ui-button"}
       "Load"]
      (when (and formula allow-unlink?)
        [:button {:type "button"
                  :on-click (fn [event]
                              (.stopPropagation event)
                              (unlink-preset-from-formula! (:id preset) formula)) :class "ui-button"}
         "Unlink"])
      (when allow-delete?
        [:button {:type "button"
                  :on-click (fn [event]
                              (.stopPropagation event)
                              (when (js/confirm
                                     (str "Delete preset \"" (:name preset)
                                          "\"? This also removes all its formula links."))
                                (delete-preset! (:id preset)))) :class "ui-button"}
         "Delete"])]]))

(defn preset-browser
  []
  (let [all @presets
        formulas (->> all (mapcat :formulas) distinct sort vec)
        unlinked (filterv #(empty? (:formulas %)) all)]
    (if (empty? all)
      [:p {:style {:font-size "var(--text-xs)" :color "var(--color-ink-muted)"}}
       "No presets saved yet."]
      [:div
       (for [formula formulas]
         ^{:key formula}
         [:section {:style {:margin-bottom 14}}
          [:h4 {:style {:margin "0 0 4px"
                        :font-size "var(--text-sm)"
                        :color "var(--color-accent)"}}
           (str "Formula: " formula)]
          (for [preset (filterv #(some #{formula} (:formulas %)) all)]
            ^{:key (:id preset)}
            [preset-row {:preset preset
                         :formula formula
                         :allow-delete? true
                         :allow-unlink? true}])])
       (when (seq unlinked)
         [:section {:style {:margin-bottom 14}}
          [:h4 {:style {:margin "0 0 4px" :font-size "var(--text-sm)"}}
           "Unlinked presets"]
          (for [preset unlinked]
            ^{:key (:id preset)}
            [preset-row {:preset preset
                         :allow-delete? true}])])])))

(defn preset-transfer-controls
  []
  (let [transfer-status (r/atom nil)]
    (fn []
      (let [upload-file
            (fn [event]
              (let [input (.-target event)
                    files (.-files input)
                    file (when (pos? (.-length files))
                           (aget files 0))]
                (set! (.-value input) "")
                (when file
                  (reset! transfer-status
                          {:type :info
                           :message "Reading preset file..."})
                  (read-preset-file!
                   file
                   (fn [text]
                     (let [result (import-presets-from-edn! text)]
                       (reset! transfer-status
                               (if (:error result)
                                 {:type :error
                                  :message (:error result)}
                                 {:type :success
                                  :message
                                  (str "Imported " (:imported result)
                                       " preset"
                                       (when (not= 1 (:imported result)) "s")
                                       (when (or (pos? (:added result))
                                                 (pos? (:updated result)))
                                         (str " (" (:added result) " new, "
                                              (:updated result) " updated)"))
                                       ".")}))))
                   (fn [error]
                     (reset! transfer-status
                             {:type :error :message error}))))))]
        [:div {:style {:margin "10px 0"}}
         [:div {:style {:display "flex"
                        :align-items "center"
                        :gap 8
                        :flex-wrap "wrap"}}
          [:button {:type "button"
                    :on-click (fn [_] (download-presets!)) :class "ui-button"}
           "Download presets"]
          [:label {:style {:display "inline-block"
                           :cursor "pointer"
                           :padding "2px 6px"
                           :border "1px solid var(--color-line-soft)"
                           :border-radius 2
                           :background "var(--color-surface-muted)"
                           :font-size "var(--text-xs)"}}
           "Upload presets"
           [:input {:type "file"
                    :accept ".edn"
                    :style {:display "none"}
                    :on-change upload-file}]]]
         (when @transfer-status
           [:p {:style {:font-size "var(--text-xs)"
                        :color (case (:type @transfer-status)
                                 :error "var(--color-danger)"
                                 :success "var(--color-accent)"
                                 "var(--color-ink-muted)")}}
            (:message @transfer-status)])]))))

(defn preset-management
  []
  [:div
   [:h3 "Save current synth"]
   [preset-details-form
    {:default-name (default-preset-name)
     :submit-label "Save preset"
     :on-submit (fn [{:keys [name tags]}]
                  (save-preset! name tags))}]
   [:p {:style {:font-size "var(--text-xs)" :color "var(--color-ink-muted)"}}
    "Presets are stored as plain data in this browser's local storage. No data leaves the app."]
   [preset-transfer-controls]
   [:h3 "Saved presets"]
   [preset-browser]])
