(ns wilson-tunings.midi
  (:require
   ["tone" :as Tone]
   ["webmidi" :as webmidi]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [erv.cps.core :as cps]
   [goog.crypt.base64 :as base64]
   [erv.visualizers.horogram.v1.horogram :as horogram]
   [erv.scale.core :as scale]
   [erv.utils.exact :as exact]
   [reagent.core :as r]
   [shadow.resource :as resource]
   [wilson-tunings.modal :as modal]))

(defonce status
  (r/atom {:state :idle
           :inputs []
           :error nil}))

(defonce settings-open?
  (r/atom false))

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

(defonce velocity-range
  (r/atom 0.5))

(defonce synth (atom nil))
(defonce ping-pong-delay (atom nil))
(defonce reverb (atom nil))
(defonce attached-inputs (atom []))
(defonce active-notes (atom {}))
(defonce registered-horogram (atom nil))
(defonce applied-note-highlights (atom nil))
(defonce applied-ring-selection (atom nil))
(defonce retired-synths (atom []))
(defonce synth-settings-stale? (atom false))
(defonce last-synth-generation-ms (atom 0))
(defonce pending-reverb-params (atom #{}))
(def effect-ramp-time 0.05)
;; Slider events never create synths directly. A new synth generation is made
;; only when a note needs it, and at most once per this interval.
(def synth-generation-throttle-ms 150)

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

(defn midi-note->frequency
  [note-number]
  (* 440 (Math/pow 2 (/ (- note-number 69) 12))))

(def degree-zero-midi-note 60)

(def base-frequency
  (midi-note->frequency degree-zero-midi-note))

(defn ->native-values
  [value]
  (cond
    (exact/exact? value) (exact/->native value)
    (map? value) (into {}
                       (map (fn [[k v]]
                              [(->native-values k) (->native-values v)]))
                       value)
    (vector? value) (mapv ->native-values value)
    (set? value) (into #{} (map ->native-values) value)
    (seq? value) (map ->native-values value)
    :else value))

(defn prepare-scale
  [scale]
  (->native-values scale))

(def test-scale
  (:scale (cps/make 2 [1 3 5 7])))

(defonce current-scale
  (atom (prepare-scale test-scale)))

(defonce loaded-scale-info
  (r/atom nil))

(def note-highlight-colors
  {[0 140 255] [0 190 190]    ; next cool color after blue
   [255 135 60] [255 80 150]}) ; next warm color after orange

(def selected-ring-border-color [255 220 0])
(def selected-ring-label-outline-color [255 255 255])

(defn visual-context
  []
  (let [{registered-source-id :source-id
         state :state} @registered-horogram
        info @loaded-scale-info
        ring-index (:ring-index info)
        ring-size (:ring-size info)]
    (when (and state
               registered-source-id
               info
               (= registered-source-id (:source-id info))
               (integer? ring-index)
               (integer? ring-size)
               (pos? ring-size)
               (get-in @state [:rings ring-index]))
      {:state state
       :ring-index ring-index
       :ring-size ring-size})))

(defn cell-base-color
  "The color a cell shows when it has no transient note highlight."
  [{:keys [state ring-index]} cell-index]
  (or (get-in @state [:base-cell-colors ring-index cell-index])
      (get-in @state [:rings ring-index :intervals-data cell-index :color])))

(defn cell-highlight-color
  [context cell-index]
  (get note-highlight-colors
       (cell-base-color context cell-index)
       [255 255 255]))

(defn active-highlight-cells
  [{:keys [ring-size]}]
  (->> (keys @active-notes)
       (map #(mod (- % degree-zero-midi-note) ring-size))
       set))

(defn clear-applied-note-highlights!
  []
  (when-let [{:keys [state ring-index cells]} @applied-note-highlights]
    (doseq [cell cells]
      (horogram/set-cell-color state ring-index cell nil)))
  (reset! applied-note-highlights nil))

(defn refresh-note-highlights!
  []
  (let [context (visual-context)
        previous @applied-note-highlights]
    (cond
      (nil? context)
      (clear-applied-note-highlights!)

      (or (nil? previous)
          (not (identical? (:state previous) (:state context)))
          (not= (:ring-index previous) (:ring-index context)))
      (do
        (clear-applied-note-highlights!)
        (let [cells (active-highlight-cells context)]
          (doseq [cell cells]
            (horogram/set-cell-color (:state context) (:ring-index context) cell
                                     (cell-highlight-color context cell)))
          (reset! applied-note-highlights
                  (assoc context :cells cells))))

      :else
      (let [old-cells (:cells previous)
            new-cells (active-highlight-cells context)
            to-clear (remove new-cells old-cells)
            to-set (remove old-cells new-cells)]
        (doseq [cell to-clear]
          (horogram/set-cell-color (:state context) (:ring-index context) cell nil))
        (doseq [cell to-set]
          (horogram/set-cell-color (:state context) (:ring-index context) cell
                                   (cell-highlight-color context cell)))
        (reset! applied-note-highlights
                (assoc context :cells new-cells))))))

(defn clear-applied-ring-selection!
  []
  (when-let [{:keys [state ring-index]} @applied-ring-selection]
    (horogram/set-ring-border-color state ring-index nil)
    (horogram/set-ring-label-outline-color state ring-index nil))
  (reset! applied-ring-selection nil))

(defn ring-selection-styled?
  [{:keys [state ring-index]}]
  (and (= (get-in @state [:ring-border-colors ring-index])
          selected-ring-border-color)
       (= (get-in @state [:ring-label-outline-colors ring-index])
          selected-ring-label-outline-color)))

(defn refresh-selected-ring!
  []
  (let [context (visual-context)
        previous @applied-ring-selection]
    (cond
      (nil? context)
      (clear-applied-ring-selection!)

      (or (nil? previous)
          (not (identical? (:state previous) (:state context)))
          (not= (:ring-index previous) (:ring-index context)))
      (do
        (clear-applied-ring-selection!)
        (horogram/set-ring-border-color (:state context) (:ring-index context)
                                        selected-ring-border-color)
        (horogram/set-ring-label-outline-color (:state context) (:ring-index context)
                                               selected-ring-label-outline-color)
        (reset! applied-ring-selection
                (select-keys context [:state :ring-index])))

      (ring-selection-styled? context)
      nil

      :else
      (do
        (clear-applied-ring-selection!)
        (horogram/set-ring-border-color (:state context) (:ring-index context)
                                        selected-ring-border-color)
        (horogram/set-ring-label-outline-color (:state context) (:ring-index context)
                                               selected-ring-label-outline-color)
        (reset! applied-ring-selection
                (select-keys context [:state :ring-index]))))))

(defn register-horogram!
  [source-id state]
  (clear-applied-note-highlights!)
  (reset! registered-horogram {:source-id source-id
                               :state state})
  (refresh-note-highlights!)
  (refresh-selected-ring!))

(defn unregister-horogram!
  [source-id]
  (when (and @registered-horogram
             (= source-id (:source-id @registered-horogram)))
    (reset! applied-note-highlights nil)
    (reset! applied-ring-selection nil)
    (reset! registered-horogram nil)))

(defn set-scale!
  ([scale]
   (set-scale! scale nil))
  ([scale info]
   (clear-applied-note-highlights!)
   (reset! current-scale (prepare-scale scale))
   (reset! loaded-scale-info info)
   (refresh-note-highlights!)
   (refresh-selected-ring!)))

(defn note->frequency
  [note-number]
  (let [scale* @current-scale]
    (if (seq scale*)
      (scale/deg->freq scale*
                       base-frequency
                       (- note-number degree-zero-midi-note))
      (midi-note->frequency note-number))))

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
        @active-notes))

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
  (reset! active-notes {})
  (reset! synth-settings-stale? false)
  (reset! pending-reverb-params #{})
  (reset! last-synth-generation-ms 0)
  (refresh-note-highlights!))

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

(defn scaled-velocity
  [velocity]
  (let [range* (max 0 (min 1 @velocity-range))
        velocity* (max 0 (min 1 velocity))]
    (+ (- 1 range*) (* range* velocity*))))

(defn note-on!
  [note-number velocity]
  (let [synth* (synth-for-note!)
        frequency (note->frequency note-number)]
    (apply-pending-reverb-params!)
    (when-let [previous (get @active-notes note-number)]
      (let [{previous-frequency :frequency
             previous-synth :synth} (active-note-entry previous)]
        (when (and previous-frequency previous-synth)
          (.triggerRelease previous-synth previous-frequency (Tone/now)))))
    (swap! active-notes assoc note-number
           {:frequency frequency :synth synth*})
    (.triggerAttack synth* frequency (Tone/now) (scaled-velocity velocity))
    (cleanup-retired-synths!)
    (refresh-note-highlights!)))

(defn note-off!
  [note-number]
  (when-let [entry (get @active-notes note-number)]
    (let [{:keys [frequency] note-synth :synth} (active-note-entry entry)]
      (swap! active-notes dissoc note-number)
      (when (and note-synth frequency)
        (.triggerRelease note-synth frequency (Tone/now)))
      (cleanup-retired-synths!)
      (apply-pending-reverb-params!)
      (refresh-note-highlights!))))

(defn handle-note-on
  [event]
  (let [note (.-note event)
        note-number (.-number note)
        velocity (or (.-attack note) 0.8)]
    (if (pos? velocity)
      (note-on! note-number velocity)
      (note-off! note-number))))

(defn handle-note-off
  [event]
  (note-off! (.-number (.-note event))))

(defn detach-inputs!
  []
  (doseq [input @attached-inputs]
    (try
      (.removeListener input "noteon" handle-note-on)
      (.removeListener input "noteoff" handle-note-off)
      (catch :default _ nil)))
  (reset! attached-inputs []))

(defn attach-inputs!
  []
  (detach-inputs!)
  (let [inputs (vec (array-seq (.-inputs webmidi/WebMidi)))]
    (doseq [input inputs]
      (.addListener input "noteon" handle-note-on)
      (.addListener input "noteoff" handle-note-off))
    (reset! attached-inputs inputs)
    (swap! status assoc :inputs (mapv #(.-name %) inputs))))

(defn enable!
  []
  (when-not (= :enabling (:state @status))
    (swap! status assoc :state :enabling :error nil)
    ;; Both need a user gesture, so start them while we still have one.
    (let [tone-ready (Tone/start)
          midi-ready (.enable webmidi/WebMidi)]
      (-> (js/Promise.all #js [tone-ready midi-ready])
          (.then (fn [_]
                   (ensure-synth!)
                   (attach-inputs!)
                   (swap! status assoc :state :enabled)))
          (.catch (fn [error]
                    (js/console.error error)
                    (swap! status assoc
                           :state :error
                           :error (or (.-message error) (str error)))))))))

(defn play-test-note!
  []
  (-> (Tone/start)
      (.then (fn []
               (ensure-synth!)
               (note-on! 60 0.8)
               (js/setTimeout (fn [] (note-off! 60)) 500)))
      (.catch (fn [error]
                (js/console.error error)
                (swap! status assoc
                       :state :error
                       :error (or (.-message error) (str error)))))))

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
                        :on-change on-change}]
               [:span {:style {:margin-left 8}}
                (str value unit)]]
       :number [:span
                [:input (cond-> {:type "number"
                                 :value value
                                 :on-change on-change}
                          min (assoc :min min)
                          max (assoc :max max)
                          step (assoc :step step))]
                [:span {:style {:margin-left 8}}
                 (str unit)]]
       :select [:select {:value value
                         :on-change on-change}
                (for [option options]
                  ^{:key (str option)}
                  [:option {:value option} (str option)])]
       :numbers [:input {:type "text"
                         :value (str/join ", " value)
                         :on-change on-change}])]))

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

(defn midi-connection-control
  []
  (let [{:keys [state inputs error]} @status]
    [:div {:style {:display "flex"
                   :gap 8
                   :align-items "center"
                   :margin-bottom 8
                   :font-size 13}}
     [:span "MIDI:"]
     (case state
       :enabled [:span {:style {:color "#070"}}
                 (if (seq inputs)
                   (str "ready (" (str/join ", " inputs) ")")
                   "ready (no inputs)")]
       :enabling [:span "enabling..."]
       :error [:span {:style {:color "red"}} error]
       [:span "not enabled"])
     (when (not= state :enabling)
       [:button {:type "button"
                 :on-click (fn [_] (enable!))}
        (case state
          :enabled "Refresh MIDI inputs"
          :error "Retry MIDI"
          "Enable MIDI")])]))

(defn velocity-range-control
  []
  (let [range* @velocity-range]
    [:label {:style {:display "block"
                     :margin-bottom 8
                     :font-size 13}}
     "MIDI velocity range: "
     [:input {:type "range"
              :min 0
              :max 1
              :step 0.01
              :value range*
              :on-change (fn [event]
                           (reset! velocity-range
                                   (js/parseFloat (.. event -target -value))))}]
     [:span {:style {:margin-left 8}}
      (str (.toFixed range* 2))]
     [:div {:style {:font-size 11 :color "#666"}}
      "0 = max amplitude always; 1 = full MIDI velocity range"]]))

(defn ordinal
  [n]
  (let [mod-100 (mod n 100)]
    (cond
      (<= 11 mod-100 13) (str n "th")
      :else (case (mod n 10)
              1 (str n "st")
              2 (str n "nd")
              3 (str n "rd")
              (str n "th")))))

(defn loaded-scale-status
  [current-source-id]
  (let [{:keys [source-id ring-index ring-size] :as info} @loaded-scale-info]
    (cond
      (and info
           (= source-id current-source-id)
           (number? ring-index)
           (number? ring-size))
      [:span {:style {:color "#070"}}
       (str "Loaded in MIDI: " (ordinal (inc ring-index))
            " ring from center (" ring-size " notes)")]

      info
      [:span {:style {:color "#666"}}
       "Not loaded in MIDI (another horogram is loaded)."]

      :else
      [:span {:style {:color "#666"}}
       "Not loaded in MIDI."])))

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
                      :font-size 12}}
      [:input {:type "checkbox"
               :checked (contains? selected tag)
               :on-change (fn [event]
                            (on-change tag (.. event -target -checked)))}]
      (preset-tag-label tag)])])

(defn preset-details-form
  [{:keys [default-name submit-label on-submit on-cancel]
    :or {default-name "" submit-label "Save preset"}}]
  (let [name (r/atom default-name)
        tags (r/atom #{})]
    (fn [{:keys [submit-label on-submit on-cancel]}]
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
                                (reset! name (.. event -target -value)))}]]
         [:div {:style {:font-size 12}} "Tags:"]
         [preset-tag-input
          {:selected @tags
           :on-change (fn [tag checked?]
                        (swap! tags (if checked? conj disj) tag))}]
         [:div {:style {:font-size 11
                        :color "#666"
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
                                  (reset! tags #{})))}
           submit-label]
          (when on-cancel
            [:button {:type "button"
                      :on-click (fn [_] (on-cancel))}
             "Cancel"])]]))))

(defn preset-row
  [{:keys [preset formula allow-delete? allow-unlink?]}]
  (let [tags (:tags preset)]
    [:div {:style {:display "flex"
                   :justify-content "space-between"
                   :align-items "center"
                   :gap 8
                   :padding "6px 0"
                   :border-top "1px solid #eee"}}
     [:div
      [:div {:style {:font-weight 600}} (:name preset)]
      (when (seq tags)
        [:div {:style {:display "flex"
                       :flex-wrap "wrap"
                       :gap 4
                       :margin-top 2}}
         (for [tag tags]
           ^{:key tag}
           [:span {:style {:font-size 11
                           :background "#eee"
                           :border-radius 3
                           :padding "1px 4px"}}
            (preset-tag-label tag)])])]
     [:div {:style {:display "flex"
                    :gap 4
                    :flex-shrink 0}}
      [:button {:type "button"
                :on-click (fn [event]
                            (.stopPropagation event)
                            (load-preset! (:id preset)))}
       "Load"]
      (when (and formula allow-unlink?)
        [:button {:type "button"
                  :on-click (fn [event]
                              (.stopPropagation event)
                              (unlink-preset-from-formula! (:id preset) formula))}
         "Unlink"])
      (when allow-delete?
        [:button {:type "button"
                  :on-click (fn [event]
                              (.stopPropagation event)
                              (when (js/confirm
                                     (str "Delete preset \"" (:name preset)
                                          "\"? This also removes all its formula links."))
                                (delete-preset! (:id preset))))}
         "Delete"])]]))

(defn preset-browser
  []
  (let [all @presets
        formulas (->> all (mapcat :formulas) distinct sort vec)
        unlinked (filterv #(empty? (:formulas %)) all)]
    (if (empty? all)
      [:p {:style {:font-size 13 :color "#666"}}
       "No presets saved yet."]
      [:div
       (for [formula formulas]
         ^{:key formula}
         [:section {:style {:margin-bottom 14}}
          [:h4 {:style {:margin "0 0 4px"
                        :font-size 14
                        :color "green"}}
           (str "Formula: " formula)]
          (for [preset (filterv #(some #{formula} (:formulas %)) all)]
            ^{:key (:id preset)}
            [preset-row {:preset preset
                         :formula formula
                         :allow-delete? true
                         :allow-unlink? true}])])
       (when (seq unlinked)
         [:section {:style {:margin-bottom 14}}
          [:h4 {:style {:margin "0 0 4px" :font-size 14}}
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
                    :on-click (fn [_] (download-presets!))}
           "Download presets"]
          [:label {:style {:display "inline-block"
                           :cursor "pointer"
                           :padding "2px 6px"
                           :border "1px solid #b5b5b5"
                           :border-radius 2
                           :background "#f0f0f0"
                           :font-size 13}}
           "Upload presets"
           [:input {:type "file"
                    :accept ".edn"
                    :style {:display "none"}
                    :on-change upload-file}]]]
         (when @transfer-status
           [:p {:style {:font-size 12
                        :color (case (:type @transfer-status)
                                 :error "red"
                                 :success "#070"
                                 "#666")}}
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
   [:p {:style {:font-size 12 :color "#666"}}
    "Presets are stored as plain data in this browser's local storage. No data leaves the app."]
   [preset-transfer-controls]
   [:h3 "Saved presets"]
   [preset-browser]])

(defn settings-panel
  []
  (let [{:keys [state inputs error]} @status]
    [:div
     [:p "Connect a MIDI controller, enable MIDI, then play some notes."]
     [:p
      [:button {:type "button"
                :disabled (= state :enabling)
                :on-click (fn [_] (enable!))}
       (case state
         :enabling "Enabling..."
         :enabled "Refresh MIDI inputs"
         "Enable MIDI")]]
     (when error
       [:p {:style {:color "red"}}
        "Error: " error])
     (when (= state :enabled)
       [:div
        [:p "MIDI is enabled."]
        (if (seq inputs)
          [:div
           [:p "Inputs:"]
           (into [:ul]
                 (for [input-name inputs]
                   [:li {:key input-name} input-name]))]
          [:p "No MIDI inputs detected. Connect a controller and click \"Refresh MIDI inputs\"."])])
     [:div {:style {:margin-top 20}}
      [:h2 "Performance"]
      [velocity-range-control]]
     [:div {:style {:margin-top 20}}
      [:h2 "Synth (MonoSynth)"]
      [synth-controls]]
     [:p
      [:button {:type "button"
                :on-click (fn [_] (play-test-note!))}
       "Test note"]]
     [:div {:style {:margin-top 20}}
      [:h2 "Presets"]
      [preset-management]]]))

(defn piano-icon
  []
  [:img {:src (str "data:image/svg+xml;charset=utf-8,"
                   (js/encodeURIComponent (resource/inline "./midi-piano-icon.svg")))
         :width 56
         :height 42
         :alt ""}])

(defn midi-settings-button
  []
  (let [enabled? (= :enabled (:state @status))
        label (if enabled? "MIDI settings (MIDI enabled)" "MIDI settings")]
    [:button {:type "button"
              :aria-label label
              :title label
              :on-click (fn [_] (reset! settings-open? true))
              :style {:position "fixed"
                      :top 8
                      :right 8
                      :z-index 1000
                      :padding 0
                      :border "none"
                      :background "transparent"
                      :cursor "pointer"
                      :line-height 0}}
     [piano-icon]
     (when enabled?
       [:span {:aria-hidden "true"
               :title "MIDI enabled"
               :style {:position "absolute"
                       :top 3
                       :right 3
                       :width 11
                       :height 11
                       :border-radius "50%"
                       :background-color "lightgreen"
                       :border "1px solid #1e001e"
                       :box-sizing "border-box"
                       :pointer-events "none"}}])]))

(defn midi-settings-modal
  []
  (let [open? @settings-open?]
    [modal/modal
     {:open? open?
      :close-fn (fn [] (reset! settings-open? false))
      :max-width "640px"
      :z-index 1100
      :stop-propagation? true
      :children
      (when open?
        [:div
         [:h2 {:style {:margin-top 0}} "MIDI Settings"]
         [settings-panel]])}]))

(defn test-page
  []
  (let [scale* @current-scale]
    [:div
     [:h1 "MIDI Test"]
     [:p (if (seq scale*)
           (str "Current scale: " (count scale*) " degrees. "
                "MIDI note " degree-zero-midi-note " is degree 0; "
                "base frequency " (Math/round base-frequency) " Hz.")
           "No scale loaded.")]
     [settings-panel]]))
