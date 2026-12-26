(ns wilson-tunings.midi
  "Web MIDI connection and note-event fan-out."
  (:require
   ["webmidi" :as webmidi]
   [reagent.core :as r]))

(defonce status
  (r/atom {:state :idle
           :inputs []
           :error nil}))

(defonce ^:private attached-inputs (atom []))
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

(defn- detach-inputs!
  []
  (doseq [input @attached-inputs]
    (try
      (.removeListener input "noteon" handle-note-on)
      (.removeListener input "noteoff" handle-note-off)
      (catch :default _ nil)))
  (reset! attached-inputs []))

(defn- attach-inputs!
  []
  (detach-inputs!)
  (let [inputs (vec (array-seq (.-inputs webmidi/WebMidi)))]
    (doseq [input inputs]
      (.addListener input "noteon" handle-note-on)
      (.addListener input "noteoff" handle-note-off))
    (reset! attached-inputs inputs)
    (swap! status assoc :inputs (mapv #(.-name %) inputs))))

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
