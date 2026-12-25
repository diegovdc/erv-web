(ns wilson-tunings.runtime
  "Live runtime state connecting MIDI/audio, the active scale, and visualizers.

  `scale-context` stores scale-data exactly as supplied:

    {:context [scale-data ...]
     :active-scale <0-based index>}

  `player-scale` is the native version of the active scale-data's scale,
  prepared for the MIDI/player layer. Visualizers may use the preserved
  scale-data and do their own conversions.

  Visualizer adapters are maps with an `:id` and optional callbacks:

    :on-scale-change  (fn [scale-context])
    :on-notes-added   (fn [note-payloads])
    :on-notes-removed (fn [note-payloads])
    :on-notes-cleared (fn [])

  Note payloads are maps of `:note`, `:velocity`, `:degree`, and `:ratio`.
  `:ratio` comes from the preserved scale-data. Callbacks run synchronously;
  scale changes notify `:on-scale-change` and then `:on-notes-cleared`.
  Active visual notes are dropped rather than re-added, so held notes do not
  carry stale highlights into the new scale."
  (:require
   [erv.utils.exact :as exact]))

(defonce scale-context (atom nil))
(defonce player-scale (atom nil))
(defonce active-notes (atom {}))
(defonce visualizers (atom {}))

(def degree-zero-midi-note
  60)

(defn- ->native-values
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

(defn- prepare-scale
  [scale]
  (->native-values scale))

(defn active-scale-data
  []
  (let [context @scale-context]
    (when context
      (get (:context context) (:active-scale context)))))

(defn- valid-scale-data?
  [scale-data]
  (and (map? scale-data)
       (sequential? (:scale scale-data))
       (seq (:scale scale-data))
       (every? (fn [degree]
                 (and (map? degree)
                      (contains? degree :bounded-ratio)))
               (:scale scale-data))))

(defn- normalize-scale-context
  [context]
  (when-not (map? context)
    (throw (ex-info "Scale context must be a map" {:context context})))
  (let [contexts (:context context)
        active-index (or (:active-scale context) 0)]
    (when-not (vector? contexts)
      (throw (ex-info "Scale context :context must be a vector"
                      {:context context})))
    (when (empty? contexts)
      (throw (ex-info "Scale context :context must not be empty"
                      {:context context})))
    (when-not (integer? active-index)
      (throw (ex-info "Scale context :active-scale must be an integer"
                      {:context context})))
    (when (or (neg? active-index)
              (>= active-index (count contexts)))
      (throw (ex-info "Scale context :active-scale is out of range"
                      {:context context})))
    (when-not (valid-scale-data? (nth contexts active-index))
      (throw (ex-info "Active scale-data is invalid"
                      {:context context})))
    (assoc context :active-scale active-index)))

(defn- note-payload
  [scale-data note velocity]
  (let [scale (:scale scale-data)
        degree (- note degree-zero-midi-note)
        bounded-index (mod degree (count scale))]
    {:note note
     :velocity velocity
     :degree degree
     :ratio (:bounded-ratio (nth scale bounded-index))}))

(defn active-note-payloads
  "Return the active note payloads, sorted by MIDI note number."
  []
  (->> @active-notes
       vals
       (sort-by :note)
       vec))

(defn- notify-visualizer!
  [adapter callback-key & args]
  (when-let [callback (get adapter callback-key)]
    (try
      (apply callback args)
      (catch :default error
        (js/console.error "Visualizer callback failed"
                          (:id adapter) callback-key error)))))

(defn- notify-all!
  [callback-key & args]
  (doseq [adapter (vals @visualizers)]
    (apply notify-visualizer! adapter callback-key args)))

(defn set-scale!
  [context]
  (let [context (normalize-scale-context context)
        scale-data (nth (:context context) (:active-scale context))
        native-scale (prepare-scale (:scale scale-data))]
    (reset! scale-context context)
    (reset! player-scale native-scale)
    (reset! active-notes {})
    (notify-all! :on-scale-change context)
    (notify-all! :on-notes-cleared)
    context))

(defn clear-scale!
  []
  (reset! scale-context nil)
  (reset! player-scale nil)
  (reset! active-notes {})
  (notify-all! :on-scale-change nil)
  (notify-all! :on-notes-cleared)
  nil)

(defn register-visualizer!
  [adapter]
  (when-not (and (map? adapter)
                 (some? (:id adapter)))
    (throw (ex-info "Visualizer adapter must be a map with an :id"
                    {:adapter adapter})))
  (swap! visualizers assoc (:id adapter) adapter)
  (when-let [context @scale-context]
    (notify-visualizer! adapter :on-scale-change context)
    (when (seq @active-notes)
      (notify-visualizer! adapter :on-notes-added (active-note-payloads))))
  adapter)

(defn unregister-visualizer!
  [id]
  (swap! visualizers dissoc id)
  nil)

(defn note-started!
  [note velocity]
  (when-let [scale-data (active-scale-data)]
    (let [payload (note-payload scale-data note velocity)
          previous (get @active-notes note)]
      (when previous
        (swap! active-notes dissoc note)
        (notify-all! :on-notes-removed [previous]))
      (swap! active-notes assoc note payload)
      (notify-all! :on-notes-added [payload])
      payload)))

(defn note-ended!
  [note]
  (when-let [payload (get @active-notes note)]
    (swap! active-notes dissoc note)
    (notify-all! :on-notes-removed [payload])
    payload))

(defn clear-active-notes!
  []
  (let [notes (active-note-payloads)]
    (reset! active-notes {})
    (when (seq notes)
      (notify-all! :on-notes-cleared))
    notes))
