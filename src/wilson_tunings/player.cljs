(ns wilson-tunings.player
  "Performance bridge between MIDI input, synth audio, and runtime visualizers."
  (:require
   [erv.cps.core :as cps]
   [erv.scale.core :as scale]
   [reagent.core :as r]
   [shadow.resource :as resource]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.site-icon :as site-icon]
   [wilson-tunings.midi :as midi]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.runtime :as runtime]
   [wilson-tunings.synth :as synth]))

(defonce settings-open?
  (r/atom false))

(defonce velocity-range
  (r/atom 0.5))

(defn midi-note->frequency
  [note-number]
  (* 440 (Math/pow 2 (/ (- note-number 69) 12))))

(def degree-zero-midi-note
  runtime/degree-zero-midi-note)

(def base-frequency
  (midi-note->frequency degree-zero-midi-note))

(def test-scale
  (:scale (cps/make 2 [1 3 5 7])))

(defn scale->scale-data
  [scale]
  {:meta {:period (some-> scale first :bounding-period)}
   :scale scale})

(when (nil? @runtime/scale-context)
  (runtime/set-scale!
   {:context [(scale->scale-data test-scale)]
    :active-scale 0}))

(defn note->frequency
  [note-number]
  (let [scale* @runtime/player-scale]
    (if (seq scale*)
      (scale/deg->freq scale*
                       base-frequency
                       (- note-number degree-zero-midi-note))
      (midi-note->frequency note-number))))

(defn scaled-velocity
  [velocity]
  (let [range* (max 0 (min 1 @velocity-range))
        velocity* (max 0 (min 1 velocity))]
    (+ (- 1 range*) (* range* velocity*))))

(defn note-on!
  [note-number velocity]
  (let [frequency (note->frequency note-number)]
    (synth/note-on! note-number frequency (scaled-velocity velocity))
    (runtime/note-started! note-number velocity)))

(defn note-off!
  [note-number]
  (synth/note-off! note-number)
  (runtime/note-ended! note-number))

(defn install-midi-handlers!
  "Register this namespace's note handlers with the MIDI input layer."
  []
  (midi/set-note-handler! {:note-on note-on!
                           :note-off note-off!}))

(defn enable!
  "Start audio and enable MIDI in the same user gesture."
  []
  (install-midi-handlers!)
  (midi/enable! (synth/start!)))

(defn ensure-audio!
  "Start the shared synth audio context if it is not already running."
  []
  (synth/start!))

(defn install-runtime-hooks!
  "Install the MIDI handler and synth reset callback."
  []
  (install-midi-handlers!)
  (synth/set-on-reset! runtime/clear-active-notes!))

(defn play-test-note!
  []
  (-> (synth/start!)
      (.then (fn []
               (note-on! 60 0.8)
               (js/setTimeout (fn [] (note-off! 60)) 500)))
      (.catch (fn [error]
                (js/console.error error)
                (swap! midi/status assoc
                       :state :error
                       :error (or (.-message error) (str error)))))))

(defn velocity-range-control
  []
  (let [range* @velocity-range]
     [:label {:style {:display "block"
                     :margin-bottom 8
                     :font-size "var(--text-xs)"}}
     (tr :player.velocity.label) " "
     [:input {:type "range"
              :min 0
              :max 1
              :step 0.01
              :value range*
              :on-change (fn [event]
                           (reset! velocity-range
                                   (js/parseFloat (.. event -target -value)))) :class "ui-range"}]
     [:span {:style {:margin-left 8}}
      (str (.toFixed range* 2))]
     [:div {:style {:font-size "var(--text-2xs)" :color "var(--color-ink-muted)"}}
      (tr :player.velocity.help)]]))

(defn settings-panel
  []
  (let [{:keys [state devices error]} @midi/status
        devices (or devices [])
        selected-preset (synth/selected-preset)]
    [:div
     [:p (tr :player.midi.instruction)]
     [:p
      [:button {:type "button"
                :disabled (= state :enabling)
                :on-click (fn [_] (enable!)) :class "ui-button"}
       (case state
         :enabling (tr :player.midi.enabling)
         :enabled (tr :player.midi.refresh)
         (tr :player.midi.enable))]]
     (when error
       [:p {:style {:color "var(--color-danger)"}}
        (tr :player.midi.error {:message error})])
     (when (= state :enabled)
       [:div
        [:p (tr :player.midi.enabled)]
        (if (seq devices)
          [:details {:data-testid "midi-devices-section"}
           [:summary {:class "ui-heading"
                      :style {:cursor "pointer"}}
            (tr :player.midi.devices-count {:count (count devices)})]
           [:div {:style {:display "flex"
                          :flex-direction "column"
                          :gap 4
                          :margin-top 8}}
            (for [{:keys [id name enabled?]} devices]
              ^{:key id}
              [:label {:style {:display "inline-flex"
                               :align-items "center"
                               :gap 6}}
               [:input {:type "checkbox"
                        :checked (boolean enabled?)
                        :on-change (fn [event]
                                     (midi/set-input-enabled!
                                      id (.. event -target -checked)))
                        :class "ui-check"}]
               (or name "MIDI input")])]]
          [:p (tr :player.midi.no-inputs)])])
     [:details {:data-testid "midi-presets-section"
                :style {:margin-top 20}}
      [:summary {:class "ui-heading"
                 :style {:cursor "pointer"}}
       (str (tr :player.presets)
            (when selected-preset
              (str " · " (:name selected-preset))))]
      [:div {:style {:margin-top 10}}
       [synth/preset-management]]]
     [:div {:style {:margin-top 20}}
      [:h2 (tr :player.performance)]
      [velocity-range-control]]
     [:div {:style {:margin-top 20}}
      [:h2 (tr :player.synth)]
      [synth/synth-controls]]
     [:p
      [:button {:type "button"
                :on-click (fn [_] (play-test-note!)) :class "ui-button"}
       (tr :player.test-note)]]]))

(defn piano-icon
  []
  [:img {:src (str "data:image/svg+xml;charset=utf-8,"
                   (js/encodeURIComponent (resource/inline "./midi-piano-icon.svg")))
         :width 56
         :height 42
         :alt ""}])

(defn settings-button
  []
  (let [enabled? (= :enabled (:state @midi/status))
        label (if enabled?
                (tr :player.settings.button.enabled)
                (tr :player.settings.button))]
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
               :title (tr :player.midi.enabled-tooltip)
               :style {:position "absolute"
                       :top 3
                       :right 3
                       :width 11
                       :height 11
                       :border-radius "50%"
                       :background-color "var(--color-accent)"
                       :border "1px solid var(--color-seed-plum)"
                       :box-sizing "border-box"
                       :pointer-events "none"}}])]))

(defn settings-modal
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
         [:h2 {:style {:margin-top 0}} (tr :player.settings.title)]
         [settings-panel]])}]))

(defn test-page
  []
  (let [scale* @runtime/player-scale]
    [:div
     [site-icon/page-heading (tr :player.test-page.title)]
     [:p (if (seq scale*)
           (tr :player.test-page.scale-summary
               {:count (count scale*)
                :note degree-zero-midi-note
                :frequency (Math/round base-frequency)})
           (tr :player.test-page.no-scale))]
     [settings-panel]]))
