(ns wilson-tunings.midi
  "Web MIDI connection and note-event fan-out."
  (:require
   ["webmidi" :as webmidi]
   [reagent.core :as r]))

(defonce status
  (r/atom {:state :idle
           :inputs []
           :devices []
           :error nil}))

(defonce ^:private attached-listeners (atom []))
(defonce ^:private disabled-input-ids (atom #{}))
(defonce ^:private note-handler (atom nil))
(defonce ^:private note-handler-override (atom nil))

(defn set-note-handler!
  "Set the callbacks used for incoming MIDI notes.

  `handler` is a map with optional `:note-on` and `:note-off` functions.
  `:note-on` receives a MIDI note number and velocity; `:note-off` receives
  the MIDI note number."
  [handler]
  (reset! note-handler handler))

(defn set-note-handler-override!
  "Temporarily route MIDI notes to a page-specific handler.

  The player keeps its normal handler installed underneath. The override is
  ignored when nil, and must be cleared by the page that installed it."
  [handler]
  (reset! note-handler-override handler))

(defn clear-note-handler-override!
  []
  (reset! note-handler-override nil))

(defn- call-note-handler!
  [callback-key & args]
  (when-let [callback (get (or @note-handler-override @note-handler)
                           callback-key)]
    (apply callback args)))

(defn trigger-note-on!
  "Route a note-on through the active MIDI handler."
  [note-number velocity]
  (call-note-handler! :note-on note-number velocity))

(defn trigger-note-off!
  "Route a note-off through the active MIDI handler."
  [note-number]
  (call-note-handler! :note-off note-number))

(defn handle-note-on
  [event]
  (let [note (.-note event)
        note-number (.-number note)
        velocity (or (.-attack note) 0.8)]
    (if (pos? velocity)
      (call-note-handler! :note-on note-number velocity)
      (call-note-handler! :note-off note-number))))

(defn handle-note-off
  [event]
  (call-note-handler! :note-off (.-number (.-note event))))

(defn- input-id
  [input]
  (.-id input))

(defn- input-enabled?
  [input-id]
  (not (contains? @disabled-input-ids input-id)))

(defn- detach-inputs!
  []
  (doseq [{:keys [input note-on note-off]} @attached-listeners]
    (try
      (.removeListener input "noteon" note-on)
      (.removeListener input "noteoff" note-off)
      (catch :default _ nil)))
  (reset! attached-listeners []))

(defn- attach-inputs!
  []
  (detach-inputs!)
  (let [inputs (vec (array-seq (.-inputs webmidi/WebMidi)))
        listeners
        (mapv (fn [input]
                (let [id (input-id input)
                      note-on (fn [event]
                                (when (input-enabled? id)
                                  (handle-note-on event)))
                      note-off handle-note-off]
                  (.addListener input "noteon" note-on)
                  (.addListener input "noteoff" note-off)
                  {:input input
                   :note-on note-on
                   :note-off note-off}))
              inputs)]
    (reset! attached-listeners listeners)
    (swap! status assoc
           :inputs (mapv #(.-name %) inputs)
           :devices (mapv (fn [input]
                            {:id (input-id input)
                             :name (.-name input)
                             :enabled? (input-enabled? (input-id input))})
                          inputs))))

(defn set-input-enabled!
  [input-id enabled?]
  (swap! disabled-input-ids
         (if enabled? disj conj)
         input-id)
  (swap! status
         (fn [current]
           (update current :devices
                   (fn [devices]
                     (mapv (fn [device]
                             (if (= input-id (:id device))
                               (assoc device :enabled? enabled?)
                               device))
                           devices))))))

(defn enable!
  "Enable Web MIDI and attach note listeners.

  The optional `audio-ready` promise lets the caller start audio in the same
  user gesture; MIDI is only marked enabled once both promises resolve."
  ([] (enable! nil))
  ([audio-ready]
   (when-not (= :enabling (:state @status))
     (swap! status assoc :state :enabling :error nil)
     (let [audio-ready (or audio-ready (js/Promise.resolve))
           midi-ready (.enable webmidi/WebMidi)]
       (-> (js/Promise.all #js [audio-ready midi-ready])
           (.then (fn [_]
                    (attach-inputs!)
                    (swap! status assoc :state :enabled)))
           (.catch (fn [error]
                     (js/console.error error)
                     (swap! status assoc
                            :state :error
                            :error (or (.-message error) (str error))))))))))
