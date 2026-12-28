(ns wilson-tunings.harmonic-experience.audio
  (:require
   ["tone" :as Tone]))

(defonce master-node (atom nil))
(defonce limiter-node (atom nil))
(defonce master-volume (atom 0.7))

(defonce drone-voices (atom {}))
(defonce trainer-voices (atom {}))
(defonce reference-voices (atom {}))
(defonce retiring-voices (atom []))
(defonce modulation-timer (atom nil))
(defonce trainer-event-counter (atom 0))

(def drone-partials
  [1 2 3 4 5 6 7 8 9 11 13 15])

(def drone-output-level 0.35)

(def trainer-timbres
  {:tuning-monitor
   {:partials [[1 1.0] [2 1.0] [3 1.0] [4 1.0] [5 1.0]]
    :level 0.25
    :lowpass 2500}
   :sine
   {:partials [[1 1.0]]
    :level 0.56}
   :sine-octaves
   {:partials [[1 1.0] [2 0.6] [4 0.4] [8 0.25]]
    :level 0.44}})

(defn- random-between
  [low high]
  (+ low (* (- high low) (js/Math.random))))

(defn- safe-dispose!
  [node]
  (when node
    (try
      (.dispose node)
      (catch :default _ nil))))

(defn- ensure-master!
  []
  (when-not @master-node
    (let [master (Tone/Gain. @master-volume)
          limiter (Tone/Limiter. -1.0)]
      (.toDestination limiter)
      (.connect master limiter)
      (reset! master-node master)
      (reset! limiter-node limiter)))
  @master-node)

(defn ensure-audio!
  "Resume Tone.js and create the tool's shared output bus."
  []
  (-> (Tone/start)
      (.then (fn []
               (ensure-master!)
               true))))

(defn set-master-volume!
  [value]
  (let [value (max 0 (min 1 (double value)))]
    (reset! master-volume value)
    (when-let [master @master-node]
      (.rampTo (.-gain master) value 0.05))))

(defn- remove-active-voice!
  [voice]
  (let [{:keys [kind id]} @voice]
    (case kind
      :drone (swap! drone-voices
                     (fn [voices]
                       (if (identical? (get voices id) voice)
                         (dissoc voices id)
                         voices)))
      :trainer (swap! trainer-voices
                       (fn [voices]
                         (if (identical? (get voices id) voice)
                           (dissoc voices id)
                           voices)))
      :reference (swap! reference-voices
                        (fn [voices]
                          (if (identical? (get voices id) voice)
                            (dissoc voices id)
                            voices)))
      nil)))

(defn- stop-modulation-if-idle!
  []
  (when (and @modulation-timer (empty? @drone-voices))
    (js/clearInterval @modulation-timer)
    (reset! modulation-timer nil)))

(defn- dispose-voice!
  [voice]
  (let [{:keys [timers nodes disposed?]} @voice]
    (when-not disposed?
      (doseq [timer timers]
        (js/clearTimeout timer))
      (remove-active-voice! voice)
      (swap! retiring-voices
             (fn [voices]
               (filterv #(not (identical? % voice)) voices)))
      (swap! voice assoc :disposed? true :timers [])
      (doseq [node nodes]
        (safe-dispose! node))
      (stop-modulation-if-idle!))))

(defn- release-voice!
  [voice]
  (let [{:keys [envelope release released? disposed?]} @voice]
    (when (and (not released?) (not disposed?))
      (swap! voice assoc :released? true)
      (remove-active-voice! voice)
      (swap! retiring-voices conj voice)
      (try
        (.triggerRelease envelope)
        (catch :default _ nil))
      (let [timer (js/setTimeout
                   #(dispose-voice! voice)
                   (* 1000 (+ (or release 2) 0.25)))]
        (swap! voice update :timers conj timer))
      (stop-modulation-if-idle!))))

(defn- dispose-all-voices!
  []
  (let [voices (concat
                (vals @drone-voices)
                (vals @trainer-voices)
                (vals @reference-voices)
                @retiring-voices)]
    (doseq [voice voices]
      (let [{:keys [timers disposed?]} @voice]
        (when-not disposed?
          (doseq [timer timers]
            (js/clearTimeout timer))
          (swap! voice assoc :timers [] :disposed? true)
          (doseq [node (:nodes @voice)]
            (safe-dispose! node)))))
    (reset! drone-voices {})
    (reset! trainer-voices {})
    (reset! reference-voices {})
    (reset! retiring-voices [])
    (when-let [timer @modulation-timer]
      (js/clearInterval timer)
      (reset! modulation-timer nil))))

(defn stop-all!
  "Immediately dispose all of this tool's voices and its output bus."
  []
  (dispose-all-voices!)
  (safe-dispose! @master-node)
  (safe-dispose! @limiter-node)
  (reset! master-node nil)
  (reset! limiter-node nil))

(defn- connect!
  [from to]
  (.connect from to))

(defn- make-partial-bank
  [{:keys [freq partials]}]
  (let [mix (Tone/Gain. 1)
        parts (mapv (fn [[multiplier gain-value]]
                      (let [osc (Tone/Oscillator.
                                 (clj->js {:frequency (* freq multiplier)
                                           :type "sine"}))
                            gain (Tone/Gain. gain-value)]
                        (connect! osc gain)
                        (connect! gain mix)
                        (.start osc)
                        {:multiplier multiplier
                         :gain gain
                         :oscillator osc}))
                    partials)]
    {:mix mix
     :parts parts}))

(defn- update-partial-bank-freq!
  [parts freq]
  (doseq [{:keys [multiplier oscillator]} parts]
    (when oscillator
      (.rampTo (.-frequency oscillator) (* freq multiplier) 0.1))))

(defn- make-drone-voice
  [{:keys [id frequency amp]}]
  (let [master (ensure-master!)
        {:keys [mix parts]}
        (make-partial-bank
         {:freq frequency
          :partials (mapv (fn [multiplier]
                            [multiplier (random-between 0.2 0.6)])
                          drone-partials)})
        panner (Tone/Panner. 0)
        filter (Tone/Filter.
                (clj->js {:frequency (min 800 (* 2 frequency))
                          :type "bandpass"
                          :Q 0.3}))
        dry (Tone/Gain. 1)
        wet (Tone/Gain. 1)
        sum (Tone/Gain. 1)
        level-control (Tone/Gain. (random-between 0.8 1.0))
        envelope (Tone/AmplitudeEnvelope.
                  (clj->js {:attack 5
                            :decay 0.1
                            :sustain 1
                            :release 5
                            :attackCurve "linear"
                            :decayCurve "linear"
                            :releaseCurve "linear"}))
        output (Tone/Gain. (* drone-output-level (or amp 0.5)))
        nodes [mix panner filter dry wet sum level-control envelope output
               (map :oscillator parts) (map :gain parts)]]
    (connect! mix panner)
    (connect! panner dry)
    (connect! panner filter)
    (connect! filter wet)
    (connect! dry sum)
    (connect! wet sum)
    (connect! sum level-control)
    (connect! level-control envelope)
    (connect! envelope output)
    (connect! output master)
    (.triggerAttack envelope)
    (atom {:kind :drone
           :id id
           :freq frequency
           :amp (or amp 0.5)
           :nodes (vec (flatten nodes))
           :envelope envelope
           :output output
           :parts parts
           :level-control level-control
           :panner panner
           :filter filter
           :release 5
           :timers []
           :released? false
           :disposed? false})))

(defn- update-drone-voice!
  [voice {:keys [frequency amp]}]
  (let [{:keys [parts output filter]} @voice]
    (when (not= frequency (:freq @voice))
      (update-partial-bank-freq! parts frequency)
      (when filter
        (.rampTo (.-frequency filter) (min 800 (* 2 frequency)) 0.1)))
    (swap! voice assoc :freq frequency :amp (or amp 0.5))
    (when output
      (.rampTo (.-gain output) (* drone-output-level (or amp 0.5)) 0.1))))

(defn sync-drone!
  "Create, update, or stop drone voices to match the supplied pitches."
  [pitches]
  (let [desired (into {} (map (juxt :id identity) pitches))
        active @drone-voices]
    (doseq [[id voice] active]
      (when-not (contains? desired id)
        (release-voice! voice)))
    (doseq [{:keys [id] :as pitch} pitches]
      (if-let [voice (get @drone-voices id)]
        (update-drone-voice! voice pitch)
        (swap! drone-voices assoc id
               (make-drone-voice pitch))))
    (when (and (seq @drone-voices) (nil? @modulation-timer))
      (reset! modulation-timer
              (js/setInterval
               (fn []
                 (doseq [voice (vals @drone-voices)]
                   (let [{:keys [parts panner level-control filter freq]}
                         @voice]
                     (when (and freq (not (:disposed? @voice)))
                       (doseq [{:keys [gain]} parts]
                         (.rampTo (.-gain gain)
                                  (random-between 0.2 0.6)
                                  0.9))
                       (when panner
                         (.rampTo (.-pan panner)
                                  (random-between -0.5 0.5)
                                  1.5))
                       (when level-control
                         (.rampTo (.-gain level-control)
                                  (random-between 0.8 1.0)
                                  1.1))
                       (when filter
                         (let [low (min 800 (* 2 freq))]
                           (when (< low 800)
                             (.rampTo (.-frequency filter)
                                      (random-between low 800)
                                      1.2))))))))
               1000)))
    (stop-modulation-if-idle!)))

(defn stop-drone!
  []
  (doseq [voice (vals @drone-voices)]
    (release-voice! voice))
  (stop-modulation-if-idle!))

(defn- make-voice-envelope
  [attack release]
  (Tone/AmplitudeEnvelope.
   (clj->js {:attack attack
             :decay 0.1
             :sustain 1
             :release release
             :attackCurve "linear"
             :decayCurve "linear"
             :releaseCurve "linear"})))

(defn- make-trainer-voice
  [{:keys [id frequency timbre attack release amp pan ratio-label]}]
  (let [{:keys [partials level lowpass]} (get trainer-timbres timbre)]
    (when-not partials
      (throw (ex-info "Unknown trainer timbre" {:timbre timbre})))
    (let [master (ensure-master!)
          amp (or amp (random-between 0.4 0.8))
          pan (or pan (random-between -0.7 0.7))
          {:keys [mix parts]}
          (make-partial-bank {:freq frequency
                              :partials partials})
          filtered (when lowpass
                     (Tone/Filter.
                      (clj->js {:frequency lowpass
                                :type "lowpass"})))
          panner (Tone/Panner. pan)
          envelope (make-voice-envelope attack release)
          output (Tone/Gain. (* level amp))
          nodes [mix filtered panner envelope output
                 (map :oscillator parts) (map :gain parts)]]
      (if filtered
        (do
          (connect! mix filtered)
          (connect! filtered panner))
        (connect! mix panner))
      (connect! panner envelope)
      (connect! envelope output)
      (connect! output master)
      (.triggerAttack envelope)
      (let [voice (atom {:kind :trainer
                         :id id
                         :frequency frequency
                         :timbre timbre
                         :ratio-label ratio-label
                         :parts parts
                         :nodes (vec (flatten nodes))
                         :envelope envelope
                         :release release
                         :timers []
                         :released? false
                         :disposed? false})
            release-timer (js/setTimeout
                           #(release-voice! voice)
                           (* 1000 attack))]
        (swap! voice update :timers conj release-timer)
        voice))))

(defn play-trainer-note!
  "Play one attack/release trainer event. Returns the event id."
  [config]
  (let [id (str "trainer-" (swap! trainer-event-counter inc))
        voice (make-trainer-voice (assoc config :id id))]
    (swap! trainer-voices assoc id voice)
    id))

(defn stop-trainer!
  []
  (doseq [voice (vals @trainer-voices)]
    (release-voice! voice)))

(defn stop-trainer-voices-not-in!
  "Stop sounding trainer notes whose ratio is no longer in the scale."
  [ratio-labels]
  (doseq [voice (vals @trainer-voices)
          :let [{:keys [ratio-label]} @voice]
          :when (and ratio-label
                     (not (contains? ratio-labels ratio-label)))]
    (release-voice! voice)))

(defn transpose-trainer-voices!
  "Retune currently sounding trainer notes by a frequency ratio."
  [ratio]
  (doseq [voice (vals @trainer-voices)]
    (let [{:keys [frequency parts]} @voice]
      (when (and (not (:disposed? @voice))
                 frequency
                 (seq parts))
        (let [frequency* (* frequency ratio)]
          (update-partial-bank-freq! parts frequency*)
          (swap! voice assoc :frequency frequency*))))))

(defn- make-reference-voice
  [{:keys [midi-note frequency velocity]}]
  (let [master (ensure-master!)
        amp (max 0.1 (min 0.9 (or velocity 0.8)))
        {:keys [mix parts]}
        (make-partial-bank
         {:freq frequency
          :partials [[1 1.0] [2 0.8] [4 0.6] [5 0.5]]})
        panner (Tone/Panner. 0)
        envelope (Tone/AmplitudeEnvelope.
                  (clj->js {:attack 0.1
                            :decay 0.1
                            :sustain 1
                            :release 2
                            :attackCurve "linear"
                            :decayCurve "linear"
                            :releaseCurve "linear"}))
        output (Tone/Gain. (* 0.1 amp))
        nodes [mix panner envelope output
               (map :oscillator parts) (map :gain parts)]]
    (connect! mix panner)
    (connect! panner envelope)
    (connect! envelope output)
    (connect! output master)
    (.triggerAttack envelope)
    (atom {:kind :reference
           :id midi-note
           :midi-note midi-note
           :frequency frequency
           :nodes (vec (flatten nodes))
           :envelope envelope
           :release 2
           :timers []
           :released? false
           :disposed? false})))

(defn play-reference-note!
  [note-data]
  (when-let [existing (get @reference-voices (:midi-note note-data))]
    (release-voice! existing))
  (let [voice (make-reference-voice note-data)]
    (swap! reference-voices assoc (:midi-note note-data) voice)))

(defn stop-reference-note!
  [midi-note]
  (when-let [voice (get @reference-voices midi-note)]
    (release-voice! voice)))

(defn stop-reference-notes!
  []
  (doseq [voice (vals @reference-voices)]
    (release-voice! voice)))
