(ns wilson-tunings.harmonic-experience.core
  (:require
   [reagent.core :as r]
   [wilson-tunings.harmonic-experience.audio :as audio]
   [wilson-tunings.harmonic-experience.lattice :as lattice-view]
   [wilson-tunings.harmonic-experience.share :as share]
   [wilson-tunings.harmonic-experience.storage :as storage]
   [wilson-tunings.harmonic-experience.tuning :as tuning]
   [wilson-tunings.favorites :as favorites]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.keyboard :as keyboard]
   [wilson-tunings.site-icon :as site-icon]
   [wilson-tunings.midi :as midi]
   [wilson-tunings.quick-select :as quick-select]
   [wilson-tunings.scale-archive :as scale-archive]
   [wilson-tunings.utils :refer [set-body-scrolling!]]))

(def trainer-attack-seconds 6)
(def trainer-release-seconds 6)
(def trainer-durations [5 8 10])
(def trainer-preview-attack-seconds 0.05)
(def trainer-preview-release-seconds 1.2)

(def period-options
  [{:id :half :value 0.5 :label "1/2"}
   {:id :unison :value 1 :label "1"}
   {:id :double :value 2 :label "2"}])

(def timbre-options
  [{:id :tuning-monitor
    :label-key :harmonic-experience.trainer.timbre.monitor}
   {:id :sine
    :label-key :harmonic-experience.trainer.timbre.sine}
   {:id :sine-octaves
    :label-key :harmonic-experience.trainer.timbre.sine-octaves}])

(def source-options
  [{:id :archive
    :label-key :harmonic-experience.tuning.source.archive}
   {:id :library
    :label-key :harmonic-experience.tuning.source.library}
   {:id :custom
    :label-key :harmonic-experience.tuning.source.custom}])

(defn- initial-drone-pitches
  []
  [{:id 1 :degree 0 :period-shift 0 :octave-shift 0 :amp 0.5}])

(defn- initial-state
  []
  (let [scale-data (tuning/default-scale-data)]
    {:source :custom
     :applied-source :custom
     :scale-data scale-data
     :rotation 0
     :tuning-name nil
     :tuning-description nil
     :root-midi tuning/default-root-midi
     :custom {:ratios tuning/default-ratios
              :period tuning/default-period
              :error nil}
     :library {:entries []
               :filters {:size ""
                         :text ""
                         :rational :any}
               :selected-name nil}
     :drone {:pitches (initial-drone-pitches)
             :next-id 2
             :running? false}
     :trainer {:degrees (set (range (tuning/scale-size scale-data)))
               :periods (set (map :id period-options))
               :timbre :tuning-monitor
               :octave-shift 0
               :running? false
               :last-note nil
               :last-interval nil}
     :master-volume 0.7
     :lattice-fullscreen? false
     :tuning-error nil
     :audio-error nil}))

(defonce state (r/atom (initial-state)))

(defonce runtime
  (atom {:trainer-token 0
         :trainer-timer nil
         :drone-token 0}))

(defonce url-restore-token (atom 0))
(defonce persist-timer (atom nil))
(defonce pending-snapshot (atom nil))
(defonce last-saved-snapshot (atom nil))

(defonce held-midi-notes (atom #{}))
(defonce fullscreen-key-handler (atom nil))

(defn- period-option
  [period-id]
  (some #(when (= period-id (:id %)) %) period-options))

(defn- period-label
  [period-id]
  (or (:label (period-option period-id)) (str period-id)))

(defn- trainer-note-frequency
  [state-map degree period-factor]
  (some-> (tuning/trainer-frequency
           (:scale-data state-map)
           (:root-midi state-map)
           degree
           period-factor)
          (tuning/transpose-octaves
           (get-in state-map [:trainer :octave-shift]))))

(defn- audio-error!
  [error]
  (swap! state assoc :audio-error
         (or (some-> error .-message) (str error))))

(defn- open-lattice-fullscreen!
  []
  (swap! state assoc :lattice-fullscreen? true))

(defn- close-lattice-fullscreen!
  []
  (swap! state assoc :lattice-fullscreen? false))

(defn- sync-tuning-url!
  []
  (share/sync-tuning-url! (share/encode-tuning @state)))

(defn- persist-snapshot!
  [snapshot]
  (storage/write-snapshot! snapshot)
  (reset! last-saved-snapshot snapshot))

(defn- flush-persist!
  []
  (when-let [timer @persist-timer]
    (js/clearTimeout timer)
    (reset! persist-timer nil))
  (when-let [snapshot @pending-snapshot]
    (reset! pending-snapshot nil)
    (persist-snapshot! snapshot)))

(defn- schedule-persist!
  [snapshot]
  (if (= snapshot @last-saved-snapshot)
    (reset! pending-snapshot nil)
    (do
      (reset! pending-snapshot snapshot)
      (when (nil? @persist-timer)
        (reset! persist-timer
                (js/setTimeout
                 (fn []
                   (reset! persist-timer nil)
                   (when-let [snapshot @pending-snapshot]
                     (reset! pending-snapshot nil)
                     (persist-snapshot! snapshot)))
                 storage/save-delay-ms))))))

(defn- state-persist-handler
  [_ _ _ new-state]
  (schedule-persist! (storage/state-snapshot new-state)))

(defn- flush-persist-handler
  [_]
  (flush-persist!))

(defn- install-persistence!
  [stored-snapshot]
  (reset! pending-snapshot nil)
  (reset! last-saved-snapshot stored-snapshot)
  (remove-watch state ::persist)
  (add-watch state ::persist state-persist-handler)
  (.addEventListener js/window "pagehide" flush-persist-handler)
  (.addEventListener js/window "beforeunload" flush-persist-handler))

(defn- uninstall-persistence!
  []
  (remove-watch state ::persist)
  (.removeEventListener js/window "pagehide" flush-persist-handler)
  (.removeEventListener js/window "beforeunload" flush-persist-handler)
  (flush-persist!))

(declare drone-specs)

(defn- sync-drone-if-running!
  []
  (when (get-in @state [:drone :running?])
    (try
      (audio/sync-drone! (drone-specs @state))
      (catch :default error
        (audio-error! error)))))

(defn- stop-drone!
  []
  (swap! runtime update :drone-token inc)
  (swap! state assoc-in [:drone :running?] false)
  (audio/stop-drone!))

(defn- stop-trainer!
  []
  (swap! runtime update :trainer-token inc)
  (when-let [timer (:trainer-timer @runtime)]
    (js/clearTimeout timer)
    (swap! runtime assoc :trainer-timer nil))
  (swap! state assoc-in [:trainer :running?] false)
  (audio/stop-trainer!)
  (lattice-view/clear-highlights! "trainer-"))

(defn- stop-everything!
  []
  (swap! runtime update :trainer-token inc)
  (swap! runtime update :drone-token inc)
  (when-let [timer (:trainer-timer @runtime)]
    (js/clearTimeout timer)
    (swap! runtime assoc :trainer-timer nil))
  (swap! state
         (fn [s]
           (-> s
               (assoc-in [:drone :running?] false)
               (assoc-in [:trainer :running?] false))))
  (reset! held-midi-notes #{})
  (audio/stop-all!)
  (lattice-view/clear-highlights!))

(defn- drone-specs
  [state-map]
  (let [scale-data (:scale-data state-map)
        size (tuning/scale-size scale-data)
        root-midi (:root-midi state-map)]
    (->> (get-in state-map [:drone :pitches])
         (keep (fn [{:keys [id degree period-shift octave-shift amp]}]
                 (let [degree* (+ (int degree)
                                  (* (int period-shift) size))
                       frequency (some-> (tuning/degree-frequency
                                          scale-data root-midi degree*)
                                         (tuning/transpose-octaves octave-shift))]
                   (when frequency
                     {:id id
                      :frequency frequency
                      :amp (double (or amp 0.5))}))))
         vec)))

(defn- start-drone!
  []
  (let [token (get (swap! runtime update :drone-token inc) :drone-token)]
    (-> (audio/ensure-audio!)
        (.then
         (fn []
           (when (= token (:drone-token @runtime))
             (let [specs (drone-specs @state)]
               (if (seq specs)
                 (try
                   (audio/sync-drone! specs)
                   (swap! state assoc-in [:drone :running?] true)
                   (swap! state assoc :audio-error nil)
                   (catch :default error
                     (swap! state assoc-in [:drone :running?] false)
                     (audio-error! error)))
                 (swap! state assoc-in [:drone :running?] false))))))
        (.catch
         (fn [error]
           (when (= token (:drone-token @runtime))
             (swap! state assoc-in [:drone :running?] false)
             (audio-error! error)))))))

(defn- trainer-step!
  [token]
  (when (and (= token (:trainer-token @runtime))
             (get-in @state [:trainer :running?]))
    (let [state-map @state
          trainer (:trainer state-map)
          degrees (vec (:degrees trainer))
          periods (vec (:periods trainer))]
      (if (or (empty? degrees) (empty? periods))
        (stop-trainer!)
        (let [scale-data (:scale-data state-map)
              degree (rand-nth degrees)
              period-id (rand-nth periods)
              period (period-option period-id)
              duration (rand-nth trainer-durations)
              ratio (tuning/degree-ratio scale-data degree)
              frequency (trainer-note-frequency state-map degree (:value period))
              previous-ratio (get-in trainer [:last-note :ratio])
              interval (when previous-ratio
                         {:previous previous-ratio
                          :current ratio
                          :ratio (tuning/interval-between previous-ratio ratio)})]
          (when (and ratio frequency)
            (try
              (let [audio-id (audio/play-trainer-note!
                              {:frequency frequency
                               :timbre (:timbre trainer)
                               :attack trainer-attack-seconds
                               :release trainer-release-seconds
                               :ratio-label (tuning/ratio-label ratio)})
                    group-id (str "trainer-" audio-id)]
                (swap! state assoc-in [:trainer :last-note]
                       {:degree degree
                        :ratio ratio
                        :period period-id})
                (swap! state assoc-in [:trainer :last-interval] interval)
                (lattice-view/add-highlight!
                 group-id ratio lattice-view/trainer-highlight-color)
                (js/setTimeout
                 #(lattice-view/remove-highlight! group-id)
                 (* 1000 (+ trainer-attack-seconds
                            trainer-release-seconds
                            0.25)))
                (let [timer (js/setTimeout
                             #(trainer-step! token)
                             (* 1000 duration))]
                  (swap! runtime assoc :trainer-timer timer)))
              (catch :default error
                (audio-error! error)
                (stop-trainer!)))))))))

(defn- start-trainer!
  []
  (let [{:keys [degrees periods]} (get-in @state [:trainer])]
    (when (and (seq degrees) (seq periods))
      (let [token (get (swap! runtime update :trainer-token inc)
                       :trainer-token)]
        (-> (audio/ensure-audio!)
            (.then
             (fn []
               (when (and (= token (:trainer-token @runtime))
                          (seq (get-in @state [:trainer :degrees]))
                          (seq (get-in @state [:trainer :periods])))
                 (swap! state assoc-in [:trainer :running?] true)
                 (swap! state assoc :audio-error nil)
                 (swap! state assoc-in [:trainer :last-note] nil)
                 (swap! state assoc-in [:trainer :last-interval] nil)
                 (trainer-step! token))))
            (.catch
             (fn [error]
               (when (= token (:trainer-token @runtime))
                 (swap! state assoc-in [:trainer :running?] false)
                 (audio-error! error)))))))))

(defn- effective-library-filters
  [state-map]
  (:filters (:library state-map)))

(defn- library-entries
  [state-map]
  (:entries (:library state-map)))

(defn- filtered-library-entries
  [state-map]
  (let [filters (effective-library-filters state-map)
        entries (tuning/library-filter (library-entries state-map)
                                       (assoc filters :rational true))]
    (if (:favorites? filters)
      (filterv (fn [entry]
                 (favorites/library-favorite? (:name entry)))
               entries)
      entries)))

(defn- load-library!
  []
  (swap! state assoc-in [:library :entries] (tuning/library-entries)))

(defn- select-source!
  [source]
  (swap! state assoc :source source)
  (when (= source :library)
    (load-library!)))

(defn- apply-tuning!
  ([scale-data source name description selected-library-name]
   (apply-tuning! scale-data source name description selected-library-name {}))
  ([scale-data source name description selected-library-name
    {:keys [root-midi custom-ratios custom-period sync-url?]
     :or {sync-url? true}}]
   (if-let [scale-data (tuning/normalize-scale scale-data)]
     (if (and (pos? (tuning/scale-size scale-data))
              (tuning/rational-scale? scale-data))
       (do
         (stop-everything!)
         (swap! state
                (fn [s]
                  (cond-> (-> s
                              (assoc :source source
                                     :applied-source source
                                     :scale-data scale-data
                                     :rotation 0
                                     :tuning-name name
                                     :tuning-description description
                                     :tuning-error nil)
                              (assoc-in [:library :selected-name]
                                        selected-library-name)
                              (assoc-in [:drone :pitches]
                                        (initial-drone-pitches))
                              (assoc-in [:drone :next-id] 2)
                              (assoc-in [:drone :running?] false)
                              (assoc-in [:trainer :degrees]
                                        (set (range (tuning/scale-size
                                                     scale-data))))
                              (assoc-in [:trainer :running?] false)
                              (assoc-in [:trainer :last-note] nil)
                              (assoc-in [:trainer :last-interval] nil)
                              (assoc-in [:custom :error] nil))
                    (some? root-midi)
                    (assoc :root-midi (int root-midi))

                    (some? custom-ratios)
                    (assoc-in [:custom :ratios] custom-ratios)

                    (some? custom-period)
                    (assoc-in [:custom :period] custom-period))))
         (when sync-url?
           (sync-tuning-url!))
         true)
       false)
     false)))

(defn- archive-scale-applied!
  [scale-data]
  (if (and scale-data (tuning/rational-scale? scale-data))
    (let [meta* (:meta scale-data)]
      (apply-tuning! scale-data
                     :archive
                     (:scale-archive/filename meta*)
                     (:scale-archive/description meta*)
                     nil))
    (do
      (swap! state assoc :tuning-error
             (tr :harmonic-experience.tuning.rational-only))
      false)))

(defn- library-entry-applied!
  [entry]
  (when-let [scale-data (tuning/library-scale-data entry)]
    (if (tuning/rational-scale? scale-data)
      (apply-tuning! scale-data
                     :library
                     (:name entry)
                     (:description entry)
                     (:name entry))
      (do
        (swap! state assoc :tuning-error
               (tr :harmonic-experience.tuning.rational-only))
        false))))

(defn- update-custom-tuning!
  [scale-data]
  (let [old-state @state
        old-scale (:scale-data old-state)
        next-pitches (tuning/remap-drone-pitches
                      old-scale
                      scale-data
                      (get-in old-state [:drone :pitches]))
        next-degrees (tuning/remap-degrees
                      old-scale
                      scale-data
                      (get-in old-state [:trainer :degrees]))
        drone-running? (get-in old-state [:drone :running?])
        trainer-running? (get-in old-state [:trainer :running?])]
    (swap! state
           (fn [s]
             (-> s
                 (assoc :source :custom
                        :applied-source :custom
                        :scale-data scale-data
                        :rotation 0
                        :tuning-name nil
                        :tuning-description nil
                        :tuning-error nil)
                 (assoc-in [:custom :error] nil)
                 (assoc-in [:library :selected-name] nil)
                 (assoc-in [:drone :pitches] next-pitches)
                 (assoc-in [:trainer :degrees] next-degrees))))
    (when drone-running?
      (if (seq next-pitches)
        (sync-drone-if-running!)
        (stop-drone!)))
    (when (and trainer-running? (empty? next-degrees))
      (stop-trainer!))
    (audio/stop-trainer-voices-not-in! (tuning/scale-ratio-labels scale-data))
    (sync-tuning-url!)))

(defn- apply-custom!
  []
  (let [{:keys [ratios period]} (:custom @state)
        state-map @state
        {:keys [scale-data error]} (tuning/generate-custom ratios period)
        rational? (and scale-data (tuning/rational-scale? scale-data))
        error* (or error
                   (when (and scale-data (not rational?))
                     (tr :harmonic-experience.tuning.custom.rational)))]
    (swap! state assoc-in [:custom :error] error*)
    (when (and scale-data rational? (not error))
      (if (and (= :custom (:applied-source state-map))
               (some? (:scale-data state-map)))
        (update-custom-tuning! scale-data)
        (apply-tuning! scale-data :custom nil nil nil)))))

(defn- set-tuning-rotation!
  [target]
  (let [state-map @state
        source (:applied-source state-map)
        scale-data (:scale-data state-map)
        size (tuning/scale-size scale-data)]
    (when (and scale-data (pos? size) (not= :archive source))
      (let [current (mod (int (or (:rotation state-map) 0)) size)
            target (mod (int (or target 0)) size)]
        (when (not= current target)
          (let [delta (mod (- target current) size)
                rotated (tuning/rotate-scale delta scale-data)]
            (swap! state
                   (fn [s]
                     (cond-> (assoc s
                                    :scale-data rotated
                                    :rotation target)
                       (= :custom source)
                       (assoc-in [:custom :ratios]
                                 (tuning/scale-ratios-text rotated)))))
            (sync-drone-if-running!)
            (sync-tuning-url!)))))))

(defn- set-root-midi!
  [value]
  (when (and (number? value)
             (not (js/Number.isNaN value))
             (<= 0 value 127)
             (not= value (:root-midi @state)))
    (stop-everything!)
    (swap! state assoc :root-midi (int value))
    (swap! state assoc-in [:trainer :last-note] nil)
    (swap! state assoc-in [:trainer :last-interval] nil)))

(defn- add-drone-pitch!
  []
  (swap! state
         (fn [s]
           (let [id (get-in s [:drone :next-id])]
             (-> s
                 (update-in [:drone :pitches] conj
                            {:id id
                             :degree 0
                             :period-shift 0
                             :octave-shift 0
                             :amp 0.5})
                 (assoc-in [:drone :next-id] (inc id))))))
  (sync-drone-if-running!))

(defn- remove-drone-pitch!
  [id]
  (swap! state update-in [:drone :pitches]
         (fn [pitches]
           (filterv #(not= id (:id %)) pitches)))
  (if (empty? (get-in @state [:drone :pitches]))
    (when (get-in @state [:drone :running?])
      (stop-drone!))
    (sync-drone-if-running!)))

(defn- update-drone-pitch!
  [id key value]
  (swap! state update-in [:drone :pitches]
         (fn [pitches]
           (mapv (fn [pitch]
                   (if (= id (:id pitch))
                     (assoc pitch key value)
                     pitch))
                 pitches)))
  (sync-drone-if-running!))

(defn- shift-drone-octave!
  [id delta]
  (swap! state update-in [:drone :pitches]
         (fn [pitches]
           (mapv (fn [pitch]
                   (if (= id (:id pitch))
                     (update pitch :octave-shift
                             (fn [shift]
                               (+ (int (or shift 0)) delta)))
                     pitch))
                 pitches)))
  (sync-drone-if-running!))

(defn- shift-trainer-octave!
  [delta]
  (swap! state update-in [:trainer :octave-shift]
         (fn [shift]
           (+ (int (or shift 0)) delta)))
  (audio/transpose-trainer-voices! (tuning/octave-factor delta)))

(defn- play-trainer-degree!
  [degree]
  (let [state-map @state
        frequency (trainer-note-frequency state-map degree 1)]
    (when frequency
      (-> (audio/ensure-audio!)
          (.then
           (fn []
             (try
               (audio/play-trainer-note!
                {:frequency frequency
                 :timbre (get-in state-map [:trainer :timbre])
                 :attack trainer-preview-attack-seconds
                 :release trainer-preview-release-seconds
                 :ratio-label (some-> (tuning/degree-ratio
                                       (:scale-data state-map)
                                       degree)
                                      tuning/ratio-label)})
               (swap! state assoc :audio-error nil)
               (catch :default error
                 (audio-error! error)))))
          (.catch
           (fn [error]
             (audio-error! error)))))))

(defn- toggle-trainer-degree!
  [degree]
  (swap! state update-in [:trainer :degrees]
         (fn [degrees]
           (if (contains? degrees degree)
             (disj degrees degree)
             (conj degrees degree))))
  (when (and (get-in @state [:trainer :running?])
             (empty? (get-in @state [:trainer :degrees])))
    (stop-trainer!)))

(defn- toggle-trainer-period!
  [period-id]
  (swap! state update-in [:trainer :periods]
         (fn [periods]
           (if (contains? periods period-id)
             (disj periods period-id)
             (conj periods period-id))))
  (when (and (get-in @state [:trainer :running?])
             (empty? (get-in @state [:trainer :periods])))
    (stop-trainer!)))

(defn- set-trainer-timbre!
  [timbre]
  (swap! state assoc-in [:trainer :timbre] timbre))

(defn- midi-highlight-id
  [midi-note]
  (str "midi-" midi-note))

(defn- midi-note-on!
  [midi-note velocity]
  (let [state-map @state
        note-data (tuning/keyboard-note-data
                   (:scale-data state-map)
                   (:root-midi state-map)
                   midi-note)]
    (when note-data
      (swap! held-midi-notes conj midi-note)
      (-> (audio/ensure-audio!)
          (.then
           (fn []
             (when (contains? @held-midi-notes midi-note)
               (audio/play-reference-note!
                {:midi-note midi-note
                 :frequency (:frequency note-data)
                 :velocity velocity})
               (lattice-view/add-highlight!
                (midi-highlight-id midi-note)
                (:ratio note-data)
                lattice-view/keyboard-highlight-color))))
          (.catch
           (fn [error]
             (swap! held-midi-notes disj midi-note)
             (audio-error! error)))))))

(defn- midi-note-off!
  [midi-note]
  (swap! held-midi-notes disj midi-note)
  (audio/stop-reference-note! midi-note)
  (lattice-view/remove-highlight! (midi-highlight-id midi-note)))

(defn- enable-midi!
  []
  (swap! state assoc :audio-error nil)
  (let [audio-ready (-> (audio/ensure-audio!)
                        (.catch
                         (fn [error]
                           (audio-error! error)
                           (throw error))))]
    (midi/enable! audio-ready)))

(defn- tuning-name
  [state-map]
  (if (seq (:tuning-name state-map))
    (:tuning-name state-map)
    (tr :harmonic-experience.tuning.custom-name)))

(defn- degree-label
  [scale-data degree]
  (str degree " · "
       (or (tuning/ratio-label (tuning/degree-ratio scale-data degree))
           "?")))

(defn- library-option
  [entry]
  (let [description (or (:description entry) "")
        rational-label (tr (if (tuning/library-entry-rational? entry)
                             :editor.library.entry.rational
                             :editor.library.entry.non-rational)
                           {:count (tuning/library-entry-size entry)})]
    {:value (str (:name entry))
     :label (str (:name entry))
     :description (if (seq description)
                    (str rational-label " · " description)
                    rational-label)}))

(def lattice-fullscreen-overlay
  (r/create-class
   {:component-did-mount
    (fn []
      (set-body-scrolling! false)
      (let [handler (fn [event]
                      (when (= "Escape" (.-key event))
                        (.preventDefault event)
                        (close-lattice-fullscreen!)))]
        (reset! fullscreen-key-handler handler)
        (js/window.addEventListener "keydown" handler)))
    :component-will-unmount
    (fn []
      (when-let [handler @fullscreen-key-handler]
        (js/window.removeEventListener "keydown" handler)
        (reset! fullscreen-key-handler nil))
      (set-body-scrolling! true))
    :reagent-render
    (fn [props]
      [:div {:data-testid "harmonic-lattice-fullscreen"
             :role "dialog"
             :aria-modal "true"
             :aria-label (tr :harmonic-experience.lattice.title)
             :style {:position "fixed"
                     :top 0
                     :right 0
                     :bottom 0
                     :left 0
                     :z-index 1600
                     :display "flex"
                     :flex-direction "column"
                     :background-color "#000000"
                     :color "#ffffff"}}
       [:div {:style {:display "flex"
                      :align-items "center"
                      :justify-content "space-between"
                      :gap 8
                      :padding "8px 12px"}}
        [:h2 {:style {:margin 0
                      :color "#ffffff"
                      :font-size "var(--text-base)"}}
         (tr :harmonic-experience.lattice.title)]
        [:button {:type "button"
                  :data-testid "harmonic-lattice-exit-fullscreen"
                  :on-click (fn [_] (close-lattice-fullscreen!))
                  :class "ui-button"}
         (tr :harmonic-experience.lattice.exit-fullscreen)]]
       [:div {:style {:flex "1 1 0"
                      :min-height 0
                      :padding "0 8px 8px"}}
        [lattice-view/lattice-view
         {:scale-data (:scale-data props)
          :fullscreen? true}]]])}))

(defn- header
  [state-map]
  [:header {:class "mb-4 mt-12 flex flex-wrap items-start justify-between gap-3 md:mt-0 md:pr-16"}
   [:div
    [site-icon/page-heading
     (tr :harmonic-experience.title)
     {:title-class "ui-title"}]
    [:p {:class "ui-lead mt-1"} (tr :harmonic-experience.lead)]
    [:p {:class "ui-meta mt-1"} (tr :harmonic-experience.attribution)]]
   [:div {:class "flex flex-wrap items-end gap-3"}
    [:label {:class "ui-field"}
     [:span {:class "ui-label"} (tr :harmonic-experience.volume)]
     [:input {:type "range"
              :min 0
              :max 1
              :step 0.01
              :value (:master-volume state-map)
              :aria-label (tr :harmonic-experience.volume)
              :data-testid "harmonic-master-volume"
              :on-change (fn [event]
                           (let [value (js/parseFloat
                                        (.. event -target -value))]
                             (swap! state assoc :master-volume value)
                             (audio/set-master-volume! value)))
              :class "ui-range"}]]
    [:button {:type "button"
              :data-testid "harmonic-stop-all"
              :on-click (fn [_] (stop-everything!)) :class "ui-button"}
     (tr :harmonic-experience.stop-all)]]])

(defn- audio-error-alert
  [state-map]
  (when-let [message (:audio-error state-map)]
    [:p {:role "alert"
         :class "ui-alert ui-alert--danger mb-4"}
     (tr :harmonic-experience.audio.error {:message message})]))

(declare library-source-panel custom-source-panel)

(defn- tuning-source-panel
  [state-map]
  (let [source (:source state-map)]
    [:div {:class "mt-3"}
     [:div {:role "tablist"
            :class "flex flex-wrap gap-1"}
      (for [{:keys [id label-key]} source-options]
        ^{:key id}
        [:button {:type "button"
                  :role "tab"
                  :aria-selected (str (= id source))
                  :data-testid (str "harmonic-source-" (name id))
                  :class (if (= id source)
                           "ui-tab ui-tab--active"
                           "ui-tab")
                  :on-click (fn [_] (select-source! id))}
         (tr label-key)])]
     (case source
       :archive
       [scale-archive/mini-browser
        {:on-commit archive-scale-applied!
         :rational-only? true}]

       :library
       [library-source-panel state-map]

       :custom
       [custom-source-panel state-map])
     [:p {:class "ui-meta mt-2"
          :data-testid "harmonic-rational-only-note"}
      (tr :harmonic-experience.tuning.rational-only)]]))

(defn- custom-source-panel
  [state-map]
  (let [{:keys [ratios period error]} (:custom state-map)]
    [:div {:class "mt-3"}
     [:div {:class "flex flex-wrap items-end gap-3"}
      [:label {:class "ui-field" :style {:flex "1 1 280px"}}
       [:span {:class "ui-label"} (tr :editor.generator.ratios)]
       [:input {:type "text"
                :value ratios
                :aria-label (tr :editor.generator.ratios)
                :data-testid "harmonic-custom-ratios"
                :on-change (fn [event]
                             (swap! state assoc-in [:custom :ratios]
                                    (.. event -target -value)))
                :class "ui-input"}]]
      [:label {:class "ui-field" :style {:flex "0 1 120px"}}
       [:span {:class "ui-label"} (tr :editor.generator.period)]
       [:input {:type "text"
                :value period
                :aria-label (tr :editor.generator.period)
                :data-testid "harmonic-custom-period"
                :on-change (fn [event]
                             (swap! state assoc-in [:custom :period]
                                    (.. event -target -value)))
                :class "ui-input"}]]
      [:button {:type "button"
                :data-testid "harmonic-custom-apply"
                :on-click (fn [_] (apply-custom!)) :class "ui-button"}
       (tr :harmonic-experience.tuning.custom.apply)]]
     [:p {:class "ui-meta mt-2"}
      (tr :editor.generator.ratios-help)]
     (when error
       [:p {:role "alert"
            :class "ui-alert ui-alert--danger mt-2"}
        error])]))

(defn- library-source-panel
  [state-map]
  (let [entries (library-entries state-map)
        filters (effective-library-filters state-map)
        filtered (filtered-library-entries state-map)
        options (mapv library-option filtered)
        selected-name (get-in state-map [:library :selected-name])]
    [:div {:class "mt-3"}
     [:p {:class "ui-meta mb-2"} (tr :harmonic-experience.tuning.library.help)]
     [:div {:class "flex flex-wrap items-end gap-3"}
      [:label {:class "ui-field" :style {:flex "0 1 90px"}}
       [:span {:class "ui-label"} (tr :editor.library.filter.size)]
       [:input {:type "number"
                :min 1
                :value (:size filters)
                :aria-label (tr :editor.library.filter.size)
                :data-testid "harmonic-library-size"
                :on-change (fn [event]
                             (swap! state assoc-in
                                    [:library :filters :size]
                                    (.. event -target -value)))
                :class "ui-input"}]]
      [:label {:class "ui-field" :style {:flex "1 1 200px"}}
       [:span {:class "ui-label"} (tr :editor.library.filter.name)]
       [:input {:type "text"
                :value (:text filters)
                :aria-label (tr :editor.library.filter.name)
                :data-testid "harmonic-library-text"
                :on-change (fn [event]
                             (swap! state assoc-in
                                    [:library :filters :text]
                                    (.. event -target -value)))
                :class "ui-input"}]]
      [:label {:class "flex items-center gap-2"
               :style {:padding-bottom 4}}
       [:input {:type "checkbox"
                :checked (boolean (:favorites? filters))
                :data-testid "harmonic-library-favorites-only"
                :on-change (fn [event]
                             (swap! state assoc-in
                                    [:library :filters :favorites?]
                                    (.. event -target -checked))) :class "ui-check"}]
       [:span {:class "ui-label"} (tr :favorites.only)]]
      [:button {:type "button"
                :data-testid "harmonic-library-refresh"
                :on-click (fn [_] (load-library!)) :class "ui-button"}
       (tr :harmonic-experience.tuning.library.refresh)]]
     (if (empty? entries)
       [:p {:class "ui-meta mt-3"} (tr :editor.library.empty)]
       [:div
        [:p {:class "ui-meta mt-3"
             :data-testid "harmonic-library-count"}
         (tr (if (= 1 (count filtered))
               :editor.library.matches.one
               :editor.library.matches.many)
             {:count (count filtered)})]
        [quick-select/quick-select
         {:id "harmonic-library-select"
          :label (tr :harmonic-experience.tuning.library.choose)
          :value selected-name
          :options options
          :placeholder (tr :harmonic-experience.tuning.library.choose)
          :disabled? (empty? filtered)
          :data-testid "harmonic-library-select"
          :on-change (fn [value]
                       (when-let [entry
                                  (some (fn [entry]
                                          (when (= value (:name entry))
                                            entry))
                                        filtered)]
                         (library-entry-applied! entry)))}]
        (when selected-name
          [:div {:class "mt-2 flex items-center gap-2"}
           [favorites/favorite-toggle-button
            {:favorite? (favorites/library-favorite? selected-name)
             :testid "harmonic-library-favorite"
             :on-toggle (fn []
                          (favorites/toggle-library-favorite!
                           selected-name))}]
           [:span {:class "ui-meta"} selected-name]])
        (when (empty? filtered)
          [:p {:class "ui-meta mt-2"}
           (tr :editor.library.no-filter-matches)])])]))

(defn- tuning-panel
  [state-map]
  (let [scale-data (:scale-data state-map)
        name (tuning-name state-map)]
    [:section {:class "ui-panel mb-4"}
     [:div {:class "flex flex-wrap items-baseline justify-between gap-2"}
      [:h2 {:class "ui-heading"} (tr :harmonic-experience.tuning.title)]
      [:p {:class "ui-meta"
           :data-testid "harmonic-tuning-summary"}
       (tr :harmonic-experience.tuning.current
           {:name name
            :count (tuning/scale-size scale-data)})]]
    (when (seq (:tuning-description state-map))
      [:p {:class "ui-meta mt-1"} (:tuning-description state-map)])
    (when-let [message (:tuning-error state-map)]
      [:p {:role "alert"
           :class "ui-alert ui-alert--danger mt-2"
           :data-testid "harmonic-tuning-error"}
       message])
    [tuning-source-panel state-map]
    (when (not= :archive (:applied-source state-map))
      [:div {:class "mt-3 flex flex-wrap items-end gap-3"}
       [:label {:class "ui-field" :style {:flex "0 1 160px"}}
        [:span {:class "ui-label"}
         (tr :harmonic-experience.tuning.rotation)]
        [:input {:type "number"
                 :min 0
                 :max (max 0 (dec (tuning/scale-size scale-data)))
                 :step 1
                 :value (or (:rotation state-map) 0)
                 :aria-label (tr :harmonic-experience.tuning.rotation)
                 :title (tr :harmonic-experience.tuning.rotation-title)
                 :data-testid "harmonic-tuning-rotation"
                 :on-change (fn [event]
                              (let [value (js/parseInt
                                           (.. event -target -value)
                                           10)]
                                (when-not (js/Number.isNaN value)
                                  (set-tuning-rotation! value))))
                 :class "ui-input w-auto"}]]])
     [:div {:class "mt-3 flex flex-wrap items-end gap-3"}
      [:label {:class "ui-field" :style {:flex "0 1 180px"}}
       [:span {:class "ui-label"}
        (tr :harmonic-experience.tuning.reference)]
       [:input {:type "number"
                :min 0
                :max 127
                :step 1
                :value (:root-midi state-map)
                :aria-label (tr :harmonic-experience.tuning.reference)
                :data-testid "harmonic-reference-note"
                :on-change (fn [event]
                             (set-root-midi!
                              (js/parseInt (.. event -target -value) 10)))
                :class "ui-input"}]]
      [:p {:class "ui-meta"
           :data-testid "harmonic-reference-frequency"}
       (tr :harmonic-experience.tuning.reference-hz
           {:frequency (str (.toFixed
                             (tuning/root-frequency (:root-midi state-map))
                             2))})]]]))

(defn- lattice-panel
  [state-map]
  (let [fullscreen? (:lattice-fullscreen? state-map)]
    [:section {:class "ui-panel"}
     [:div {:class "mb-2 flex flex-wrap items-center justify-between gap-2"}
      [:h2 {:class "ui-heading"} (tr :harmonic-experience.lattice.title)]
      [:button {:type "button"
                :data-testid "harmonic-lattice-fullscreen-button"
                :on-click (fn [_] (open-lattice-fullscreen!))
                :class "ui-button"}
       (tr :harmonic-experience.lattice.fullscreen)]]
     (when-not fullscreen?
       [lattice-view/lattice-view
        {:scale-data (:scale-data state-map)}])]))

(defn- octave-shift-label
  [shift]
  (let [shift (int (or shift 0))]
    (if (pos? shift)
      (str "+" shift)
      (str shift))))

(defn- octave-shift-control
  [{:keys [label shift on-shift down-label up-label
           down-testid up-testid value-testid]}]
  [:div {:class "ui-field" :style {:flex "0 0 auto"}}
   [:span {:class "ui-label"}
    label " "
    [:span {:class "font-medium text-ink"
            :aria-live "polite"
            :data-testid value-testid}
     (octave-shift-label shift)]]
   [:div {:class "flex items-center gap-1"}
    [:button {:type "button"
              :class "ui-button ui-button--sm"
              :aria-label down-label
              :title down-label
              :data-testid down-testid
              :on-click (fn [_] (on-shift -1))}
     "−"]
    [:button {:type "button"
              :class "ui-button ui-button--sm"
              :aria-label up-label
              :title up-label
              :data-testid up-testid
              :on-click (fn [_] (on-shift 1))}
     "+"]]])

(defn- cents-text
  [ratio]
  (when-let [cents (tuning/ratio-cents ratio)]
    (str (.toFixed cents 2))))

(defn- drone-pitch-row
  [pitch scale-data]
  (let [id (:id pitch)
        degree (:degree pitch)
        period-shift (:period-shift pitch)
        octave-shift (:octave-shift pitch)
        amp (:amp pitch)]
    [:div {:class "flex flex-wrap items-end gap-2"
           :data-testid (str "harmonic-drone-pitch-" id)}
     [:label {:class "ui-field" :style {:flex "1 1 150px"}}
      [:span {:class "ui-label"} (tr :harmonic-experience.drone.degree)]
      [:select {:value (str degree)
                :data-testid (str "harmonic-drone-degree-" id)
                :on-change (fn [event]
                             (let [value (js/parseInt
                                          (.. event -target -value)
                                          10)]
                               (when-not (js/Number.isNaN value)
                                 (update-drone-pitch!
                                  id :degree value))))
                :class "ui-select"}
       (for [index (range (tuning/scale-size scale-data))]
         ^{:key index}
         [:option {:value (str index)}
          (degree-label scale-data index)])]]
     [:label {:class "ui-field" :style {:flex "0 1 90px"}}
      [:span {:class "ui-label"}
       (tr :harmonic-experience.drone.period-shift)]
      [:input {:type "number"
               :step 1
               :value period-shift
               :data-testid (str "harmonic-drone-shift-" id)
               :on-change (fn [event]
                            (let [value (js/parseInt
                                         (.. event -target -value)
                                         10)]
                              (when-not (js/Number.isNaN value)
                                (update-drone-pitch!
                                 id :period-shift value))))
               :class "ui-input"}]]
     [octave-shift-control
      {:label (tr :harmonic-experience.drone.octave)
       :shift (or octave-shift 0)
       :on-shift (fn [delta] (shift-drone-octave! id delta))
       :down-label (tr :harmonic-experience.drone.octave-down)
       :up-label (tr :harmonic-experience.drone.octave-up)
       :down-testid (str "harmonic-drone-octave-down-" id)
       :up-testid (str "harmonic-drone-octave-up-" id)
       :value-testid (str "harmonic-drone-octave-shift-" id)}]
     [:label {:class "ui-field" :style {:flex "1 1 150px"}}
      [:span {:class "ui-label"}
       (tr :harmonic-experience.drone.amplitude)]
      [:input {:type "range"
               :min 0
               :max 1
               :step 0.05
               :value amp
               :data-testid (str "harmonic-drone-amp-" id)
               :on-change (fn [event]
                            (let [value (js/parseFloat
                                         (.. event -target -value))]
                              (when-not (js/Number.isNaN value)
                                (update-drone-pitch!
                                 id :amp value))))
               :class "ui-range"}]]
     [:button {:type "button"
               :data-testid (str "harmonic-drone-remove-" id)
               :on-click (fn [_] (remove-drone-pitch! id))
               :class "ui-button"}
      (tr :harmonic-experience.drone.remove)]]))

(defn- drone-panel
  [state-map]
  (let [pitches (get-in state-map [:drone :pitches])
        running? (get-in state-map [:drone :running?])
        scale-data (:scale-data state-map)]
    [:section {:class "ui-panel"}
     [:div {:class "mb-2 flex flex-wrap items-center justify-between gap-2"}
      [:h2 {:class "ui-heading"} (tr :harmonic-experience.drone.title)]
      [:button {:type "button"
                :data-testid "harmonic-drone-toggle"
                :disabled (empty? pitches)
                :on-click (fn [_]
                            (if running?
                              (stop-drone!)
                              (start-drone!)))
                :class "ui-button"}
       (tr (if running?
             :harmonic-experience.drone.stop
             :harmonic-experience.drone.start))]]
     [:p {:class "ui-meta mb-2"}
      (tr :harmonic-experience.drone.help)]
     (if (seq pitches)
       [:div {:class "flex flex-col gap-2"}
        (for [pitch pitches]
          ^{:key (:id pitch)}
          [drone-pitch-row pitch scale-data])]
       [:p {:class "ui-meta"} (tr :harmonic-experience.drone.empty)])
     [:button {:type "button"
               :data-testid "harmonic-drone-add"
               :on-click (fn [_] (add-drone-pitch!))
               :class "ui-button mt-2"}
      (tr :harmonic-experience.drone.add-pitch)]]))

(defn- trainer-panel
  [state-map]
  (let [scale-data (:scale-data state-map)
        trainer (:trainer state-map)
        degrees (:degrees trainer)
        periods (:periods trainer)
        running? (:running? trainer)
        can-start? (and (seq degrees) (seq periods))
        last-note (:last-note trainer)
        last-interval (:last-interval trainer)]
    [:section {:class "ui-panel"}
     [:div {:class "mb-2 flex flex-wrap items-center justify-between gap-2"}
      [:h2 {:class "ui-heading"} (tr :harmonic-experience.trainer.title)]
      [:button {:type "button"
                :data-testid "harmonic-trainer-toggle"
                :disabled (not can-start?)
                :on-click (fn [_]
                            (if running?
                              (stop-trainer!)
                              (start-trainer!)))
                :class "ui-button"}
       (tr (if running?
             :harmonic-experience.trainer.stop
             :harmonic-experience.trainer.start))]]
     [:p {:class "ui-meta mb-2"}
      (tr :harmonic-experience.trainer.help)]
     (when-not can-start?
       [:p {:class "ui-meta mb-2"
            :role "alert"}
        (tr :harmonic-experience.trainer.selection-required)])
     [:div {:class "mb-2"}
      [octave-shift-control
       {:label (tr :harmonic-experience.trainer.octave)
        :shift (or (:octave-shift trainer) 0)
        :on-shift shift-trainer-octave!
        :down-label (tr :harmonic-experience.trainer.octave-down)
        :up-label (tr :harmonic-experience.trainer.octave-up)
        :down-testid "harmonic-trainer-octave-down"
        :up-testid "harmonic-trainer-octave-up"
        :value-testid "harmonic-trainer-octave-shift"}]]
     [:fieldset {:class "m-0 mb-2 border-0 p-0"}
      [:legend {:class "ui-label mb-1"}
       (tr :harmonic-experience.trainer.degrees)]
      [:div {:class "grid max-h-40 grid-cols-2 gap-1 overflow-auto sm:grid-cols-3"}
       (for [index (range (tuning/scale-size scale-data))]
         (let [ratio (or (tuning/ratio-label
                          (tuning/degree-ratio scale-data index))
                         "?")
               play-label (tr :harmonic-experience.trainer.play-degree
                              {:degree index
                               :label ratio})]
           ^{:key index}
           [:div {:class "flex items-center gap-1 text-xs"}
            [:label {:class "flex items-center gap-1"}
             [:input {:type "checkbox"
                      :checked (contains? degrees index)
                      :data-testid (str "harmonic-trainer-degree-" index)
                      :on-change (fn [_] (toggle-trainer-degree! index))
                      :class "ui-check"}]
             (degree-label scale-data index)]
            [:button {:type "button"
                      :class "ui-button ui-button--sm"
                      :aria-label play-label
                      :title play-label
                      :data-testid (str "harmonic-trainer-play-degree-" index)
                      :on-click (fn [_] (play-trainer-degree! index))}
             "▶"]]))]]
     [:fieldset {:class "m-0 mb-2 border-0 p-0"}
      [:legend {:class "ui-label mb-1"}
       (tr :harmonic-experience.trainer.periods)]
      [:div {:class "flex flex-wrap gap-3"}
       (for [{:keys [id label]} period-options]
         ^{:key id}
         [:label {:class "flex items-center gap-1 text-xs"}
          [:input {:type "checkbox"
                   :checked (contains? periods id)
                   :data-testid (str "harmonic-trainer-period-" (name id))
                   :on-change (fn [_] (toggle-trainer-period! id))
                   :class "ui-check"}]
          label])]]
     [:label {:class "ui-field mb-2" :style {:max-width "260px"}}
      [:span {:class "ui-label"}
       (tr :harmonic-experience.trainer.timbre)]
      [:select {:value (name (:timbre trainer))
                :data-testid "harmonic-trainer-timbre"
                :on-change (fn [event]
                             (set-trainer-timbre!
                              (keyword (.. event -target -value))))
                :class "ui-select"}
       (for [{:keys [id label-key]} timbre-options]
         ^{:key id}
         [:option {:value (name id)} (tr label-key)])]]
     (when last-note
       [:div {:class "mt-2"
              :data-testid "harmonic-trainer-readout"}
        [:p {:class "ui-meta m-0"
             :data-testid "harmonic-trainer-last-note"}
         (tr :harmonic-experience.trainer.last-note
             {:label (or (tuning/ratio-label (:ratio last-note)) "?")
              :cents (or (cents-text (:ratio last-note)) "?")
              :degree (:degree last-note)
              :period (period-label (:period last-note))})]
        (when last-interval
          [:p {:class "ui-meta m-0"
               :data-testid "harmonic-trainer-last-interval"}
           (tr :harmonic-experience.trainer.last-interval
               {:previous (or (tuning/ratio-label
                               (:previous last-interval))
                              "?")
                :current (or (tuning/ratio-label
                              (:current last-interval))
                             "?")
                :label (or (tuning/ratio-label
                            (:ratio last-interval))
                           "?")
                :cents (or (cents-text (:ratio last-interval)) "?")})])])]))

(defn- reference-keyboard-panel
  []
  (let [{:keys [state inputs error]} @midi/status]
    [:section {:class "ui-panel hidden md:block"
               :data-testid "harmonic-reference-keyboard"}
     [:h2 {:class "ui-heading mb-2"}
      (tr :harmonic-experience.reference.title)]
     [:p {:class "ui-meta mb-2"}
      (tr :harmonic-experience.reference.help)]
     [:button {:type "button"
               :data-testid "harmonic-midi-enable"
               :disabled (= state :enabling)
               :on-click (fn [_] (enable-midi!)) :class "ui-button"}
      (case state
        :enabling (tr :player.midi.enabling)
        :enabled (tr :player.midi.refresh)
        (tr :player.midi.enable))]
     (when error
       [:p {:class "ui-meta mt-2"
            :role "alert"
            :data-testid "harmonic-midi-error"}
        (tr :player.midi.error {:message error})])
     (when (= state :enabled)
       [:div {:class "mt-2"}
        [:p {:class "ui-meta"} (tr :player.midi.enabled)]
        (if (seq inputs)
          [:div
           [:p {:class "ui-meta"} (tr :player.midi.inputs)]
           [:ul {:class "m-0 pl-4 text-xs"}
            (for [input-name inputs]
              ^{:key input-name}
              [:li input-name])]]
          [:p {:class "ui-meta"} (tr :player.midi.no-inputs)])])]))

(defn- page-content
  []
  (let [state-map @state]
    [:div {:class "ui-page"
           :data-testid "harmonic-experience-page"}
     [:div {:class "mx-auto max-w-6xl"}
      [header state-map]
      [audio-error-alert state-map]
      [tuning-panel state-map]
      [:div {:class "grid gap-4 lg:grid-cols-2"}
       [lattice-panel state-map]
       [:div {:class "flex flex-col gap-4"}
        [drone-panel state-map]
        [trainer-panel state-map]
        [reference-keyboard-panel]]]]
      (when (:lattice-fullscreen? state-map)
        [lattice-fullscreen-overlay
         {:scale-data (:scale-data state-map)}])]))

(defn- matching-library-name
  [restored]
  (when (= :library (:source restored))
    (let [name (:library-name restored)
          restored-scale (:scale (:scale-data restored))]
      (when name
        (some (fn [entry]
                (when (and (= name (:name entry))
                           (tuning/library-entry-rational? entry)
                           (= restored-scale
                              (:scale (tuning/library-scale-data entry))))
                  name))
              (get-in @state [:library :entries]))))))

(defn- restore-scale-data-tuning!
  [restored]
  (let [source (:source restored)
        library-name (when (= source :library)
                       (matching-library-name restored))
        opts (cond-> {:root-midi (:root-midi restored)
                      :sync-url? false}
               (= source :custom)
               (assoc :custom-ratios (:custom-ratios restored)
                      :custom-period (:custom-period restored)))]
    (when (apply-tuning! (:scale-data restored)
                         source
                         (:tuning-name restored)
                         (:tuning-description restored)
                         library-name
                         opts)
      (when (= source :archive)
        (scale-archive/sync-mini-selection! (:scale-data @state)))
      true)))

(defn- url-restore-invalid!
  []
  (swap! state assoc :tuning-error
         (tr :harmonic-experience.tuning.url-invalid))
  (sync-tuning-url!))

(defn- restore-archive-promise!
  [promise restored restore-token original-url]
  (-> promise
      (.then
       (fn [scale-data]
         (when (and (= restore-token @url-restore-token)
                    (= original-url (share/read-tuning-url)))
           (if (and scale-data
                    (tuning/rational-scale? scale-data))
             (if (apply-tuning! scale-data
                                :archive
                                (get-in scale-data
                                        [:meta :scale-archive/filename])
                                (get-in scale-data
                                        [:meta :scale-archive/description])
                                nil
                                 {:root-midi (:root-midi restored)
                                  :sync-url? false})
               (do
                 (scale-archive/sync-mini-selection! (:scale-data @state))
                 (sync-tuning-url!))
               (url-restore-invalid!))
             (url-restore-invalid!)))))
      (.catch
       (fn [_]
         (when (and (= restore-token @url-restore-token)
                    (= original-url (share/read-tuning-url)))
           (url-restore-invalid!))))))

(defn- restore-archive-by-filename!
  [restored restore-token original-url]
  (restore-archive-promise!
   (scale-archive/restore-scale-by-filename!
    (:archive-filename restored)
    (:archive-rotation restored)
    (:archive restored))
   restored restore-token original-url))

(defn- restore-tuning-from-url!
  [restored restore-token original-url]
  (let [source (:source restored)]
    (cond
      (and (= source :archive) (nil? (:scale-data restored)))
      (do
        (restore-archive-by-filename! restored restore-token original-url)
        :pending)

      :else
      (restore-scale-data-tuning! restored))))

(defn- mount!
  []
  (stop-everything!)
  (let [stored-snapshot (storage/read-snapshot)
        restored-local (when stored-snapshot
                         (storage/restore-state (initial-state)
                                                stored-snapshot))
        current (or restored-local (initial-state))]
    (reset! state
            (-> current
                (assoc :audio-error nil :tuning-error nil)
                (assoc-in [:custom :error] nil)
                (assoc-in [:drone :running?] false)
                (assoc-in [:trainer :running?] false)
                (assoc-in [:trainer :last-note] nil)
                (assoc-in [:trainer :last-interval] nil)))
    (load-library!)
    (let [selected-name (get-in @state [:library :selected-name])]
      (when (and selected-name
                 (not-any? #(= selected-name (:name %))
                           (get-in @state [:library :entries])))
        (swap! state assoc-in [:library :selected-name] nil)))
    (when (= :archive (:applied-source @state))
      (scale-archive/sync-mini-selection! (:scale-data @state)))
    (install-persistence! (when restored-local stored-snapshot))
    (let [restore-token (swap! url-restore-token inc)
          tuning-url (share/read-tuning-url)
          restored-url (when tuning-url
                         (share/decode-tuning-url tuning-url))
          result (cond
                   (nil? tuning-url) :none
                   (nil? restored-url)
                   (do
                     (swap! state assoc :tuning-error
                            (tr :harmonic-experience.tuning.url-invalid))
                     :invalid)
                   :else
                   (restore-tuning-from-url! restored-url
                                             restore-token
                                             tuning-url))]
      (when (not= :pending result)
        (sync-tuning-url!)))
    (schedule-persist! (storage/state-snapshot @state)))
  (audio/set-master-volume! (:master-volume @state))
  (midi/set-note-handler-override!
   {:note-on midi-note-on!
    :note-off midi-note-off!})
  (keyboard/install!
   {:on-note-on midi/trigger-note-on!
    :on-note-off midi/trigger-note-off!}))

(defn- unmount!
  []
  (uninstall-persistence!)
  (swap! url-restore-token inc)
  (keyboard/uninstall!)
  (midi/clear-note-handler-override!)
  (stop-everything!)
  (swap! state assoc :audio-error nil))

(def page-component
  (r/create-class
   {:component-did-mount
    (fn [_] (mount!))
    :component-will-unmount
    (fn [_] (unmount!))
    :reagent-render
    (fn [_] [page-content])}))

(defn main
  []
  [page-component])
