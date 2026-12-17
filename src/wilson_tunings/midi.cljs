(ns wilson-tunings.midi
  (:require
   ["tone" :as Tone]
   ["webmidi" :as webmidi]
   [clojure.string :as str]
   [erv.cps.core :as cps]
   [erv.horogram.v1.core :as horogram]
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

(defonce mono-synth-settings
  (r/atom {:volume -6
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
                            :octaves 3}}))

(defonce velocity-range
  (r/atom 0.5))

(defonce synth (atom nil))
(defonce attached-inputs (atom []))
(defonce active-notes (atom {}))
(defonce registered-horogram (atom nil))
(defonce applied-note-highlights (atom nil))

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

(defn cell-highlight-color
  [{:keys [state ring-index]} cell-index]
  (get note-highlight-colors
       (get-in @state [:rings ring-index :intervals-data cell-index :color])))

(defn active-highlight-cells
  [{:keys [ring-size] :as context}]
  (->> (keys @active-notes)
       (map #(mod (- % degree-zero-midi-note) ring-size))
       set
       (filter #(cell-highlight-color context %))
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

(defn register-horogram!
  [source-id state]
  (clear-applied-note-highlights!)
  (reset! registered-horogram {:source-id source-id
                               :state state})
  (refresh-note-highlights!))

(defn unregister-horogram!
  [source-id]
  (when (and @registered-horogram
             (= source-id (:source-id @registered-horogram)))
    (reset! applied-note-highlights nil)
    (reset! registered-horogram nil)))

(defn set-scale!
  ([scale]
   (set-scale! scale nil))
  ([scale info]
   (clear-applied-note-highlights!)
   (reset! current-scale (prepare-scale scale))
   (reset! loaded-scale-info info)
   (refresh-note-highlights!)))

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

(defn dispose-synth!
  []
  (when-let [synth* @synth]
    (try
      (.dispose synth*)
      (catch :default _ nil)))
  (reset! synth nil)
  (reset! active-notes {})
  (refresh-note-highlights!))

(defn ensure-synth!
  []
  (when (and @synth (not (correct-voice? @synth)))
    (dispose-synth!))
  (when-not @synth
    (let [synth* (-> (Tone/PolySynth. Tone/MonoSynth.)
                     (.toDestination))]
      (.set synth* (clj->js @mono-synth-settings))
      (reset! synth synth*)))
  @synth)

(defn apply-synth-settings!
  []
  (when (and @synth (correct-voice? @synth))
    (.set @synth (clj->js @mono-synth-settings))))

(defn scaled-velocity
  [velocity]
  (let [range* (max 0 (min 1 @velocity-range))
        velocity* (max 0 (min 1 velocity))]
    (+ (- 1 range*) (* range* velocity*))))

(defn note-on!
  [note-number velocity]
  (let [synth* (ensure-synth!)]
    (let [frequency (note->frequency note-number)]
      (when-let [previous-frequency (get @active-notes note-number)]
        (.triggerRelease synth* previous-frequency (Tone/now)))
      (swap! active-notes assoc note-number frequency)
      (.triggerAttack synth* frequency (Tone/now) (scaled-velocity velocity))
      (refresh-note-highlights!))))

(defn note-off!
  [note-number]
  (when-let [frequency (get @active-notes note-number)]
    (swap! active-notes dissoc note-number)
    (when-let [synth* @synth]
      (.triggerRelease synth* frequency (Tone/now)))
    (refresh-note-highlights!)))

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

(def parameter-sections
  [{:title "Voice" :controls voice-params}
   {:title "Amplitude envelope" :controls amplitude-envelope-params}
   {:title "Oscillator" :controls oscillator-params}
   {:title "Filter" :controls filter-params}
   {:title "Filter envelope" :controls filter-envelope-params}])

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
      (apply-synth-settings!))))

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
  [:div
   [:p "MonoSynth voice. Some oscillator and filter parameters only apply to specific oscillator/filter types; the filter cutoff is driven by the filter envelope."]
   (for [{:keys [title] :as section} parameter-sections]
     ^{:key title}
     [parameter-section section])])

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
       "Test note"]]]))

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
