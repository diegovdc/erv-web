(ns wilson-tunings.keyboard
  "Qwerty keyboard note input for the editor and Harmonic Experience.

  The four key rows are played as a straight, monotonically increasing
  sequence of MIDI note numbers. The range is centered on `:center-midi`
  (MIDI 60 by default). The layout is code-level configuration for now."
  (:require
   [clojure.string :as str]))

(def key-levels
  ["zxcvbnm,./"
   "asdfghjkl;'"
   "qwertyuiop[]"
   "1234567890-="])

(def default-config
  {:center-midi 60
   :key-step 1
   :velocity-min 70
   :velocity-max 110})

(defonce config (atom default-config))

(def ^:private key-index-map
  (into {}
        (map-indexed (fn [index key] [(str key) index]))
        (mapcat (fn [level] (map str level)) key-levels)))

(def ^:private total-keys
  (count key-index-map))

(def ^:private non-text-input-types
  #{"button" "reset" "submit" "checkbox" "radio" "range"
    "file" "color" "image" "hidden"})

(def ^:private code->key
  (merge
   (into {}
         (map (fn [letter]
                (let [letter (str letter)]
                  [(str "Key" (str/upper-case letter)) letter])))
         "abcdefghijklmnopqrstuvwxyz")
   (into {}
         (map-indexed (fn [index digit]
                        (let [digit (str digit)]
                          [(str "Digit" (if (= digit "0")
                                          0
                                          (inc index)))
                           digit])))
         "1234567890")
   {"Comma" ","
    "Period" "."
    "Slash" "/"
    "Semicolon" ";"
    "Quote" "'"
    "BracketLeft" "["
    "BracketRight" "]"
    "Minus" "-"
    "Equal" "="}))

(defn event-key
  "Return the qwerty key token for a keyboard event, when mapped."
  [event]
  (or (get code->key (.-code event))
      (let [fallback (some-> (.-key event) str/lower-case)]
        (when (and fallback
                   (= 1 (count fallback))
                   (contains? key-index-map fallback))
          fallback))))

(defn- midi-range-base
  [total key-step center-midi]
  (let [width (* (dec total) key-step)
        centered (- center-midi (quot width 2))
        max-base (- 127 width)]
    (if (neg? max-base)
      0
      (max 0 (min centered max-base)))))

(defn key->midi-note
  "Map a qwerty key token to a MIDI note number.

  The sequence increases monotonically in key-level order. The whole range is
  centered on `:center-midi` and kept in the MIDI 0-127 range."
  ([key]
   (key->midi-note key @config))
  ([key {:keys [center-midi key-step]
         :or {center-midi 60 key-step 1}}]
   (when-let [index (get key-index-map (str key))]
     (let [key-step (max 1 (int key-step))
           center-midi (int center-midi)
           base (midi-range-base total-keys key-step center-midi)]
       (-> (+ base (* index key-step))
           (max 0)
           (min 127))))))

(defn random-velocity
  "Return an integer MIDI velocity in the inclusive range [low, high]."
  [low high]
  (let [low (int (min low high))
        high (int (max low high))]
    (+ low (js/Math.floor (* (inc (- high low)) (js/Math.random))))))

(defn velocity->unit
  "Convert a raw MIDI velocity to the 0-1 range used by note handlers."
  [velocity]
  (/ (max 0 (min 127 (int velocity))) 127.0))

(defn- next-velocity
  []
  (let [{:keys [velocity-min velocity-max]} @config]
    (velocity->unit (random-velocity velocity-min velocity-max))))

(defn- tag-name
  [target]
  (some-> (.-tagName target) str/lower-case))

(defn- get-attribute
  [target name]
  (when (and target (fn? (.-getAttribute target)))
    (.getAttribute target name)))

(defn text-entry-target?
  "True when the target is a control that accepts text entry."
  [target]
  (when target
    (let [tag (tag-name target)
          role (some-> (get-attribute target "role") str/lower-case)
          editable-ancestor?
          (when (fn? (.-closest target))
            (when-let [editable (.closest target "[contenteditable]")]
              (not= "false"
                    (some-> (.getAttribute editable "contenteditable")
                            str/lower-case))))]
      (or (= tag "textarea")
          (and (= tag "input")
               (not (contains? non-text-input-types
                               (some-> (.-type target) str/lower-case))))
          (true? (.-isContentEditable target))
          (boolean editable-ancestor?)
          (contains? #{"textbox" "searchbox"} role)))))

(defn- event-id
  [event]
  (or (some-> (.-code event) not-empty)
      (event-key event)))

(defn- text-entry-focused?
  [event]
  (or (text-entry-target? (.-target event))
      (text-entry-target? (.-activeElement js/document))))

(defonce active-listener (atom nil))

(defn uninstall!
  "Remove the active keyboard listener and release any keyboard notes."
  []
  (when-let [{:keys [cleanup]} @active-listener]
    (cleanup)
    (reset! active-listener nil)))

(defn install!
  "Install keyboard note listeners.

  Options:
  - `:on-note-on`    (fn [midi-note velocity-0-to-1])
  - `:on-note-off`   (fn [midi-note])
  - `:start-audio!`  optional (fn [] Promise); awaited before the first note.

  Only one listener is active at a time."
  ([]
   (install! {}))
  ([{:keys [on-note-on on-note-off start-audio!]}]
   (uninstall!)
   (when (and (exists? js/window) (exists? js/document))
     (let [pressed (atom {})
           closed? (atom false)
           audio-ready? (atom false)
           start-promise (atom nil)
           entry-counter (atom 0)
           release-all!
           (fn []
             (let [entries (vals @pressed)]
               (reset! pressed {})
               (doseq [{:keys [note started?]} entries]
                 (when (and started? on-note-off)
                   (on-note-off note)))))
           begin!
           (fn [key-id entry-id note velocity]
             (let [entry (get @pressed key-id)]
               (when (and (not @closed?)
                          (= entry-id (:id entry))
                          (not (:started? entry)))
                 (swap! pressed assoc-in [key-id :started?] true)
                 (when on-note-on
                   (try
                     (on-note-on note velocity)
                     (catch :default error
                       (js/console.error
                        "Could not play keyboard note"
                        error)
                       (swap! pressed dissoc key-id)))))))
           handle-keydown
           (fn [event]
             (when-not @closed?
               (when-let [key-token (event-key event)]
                 (when (and (not (.-repeat event))
                            (not (.-isComposing event))
                            (not (.-ctrlKey event))
                            (not (.-metaKey event))
                            (not (.-altKey event))
                            (not (.-defaultPrevented event))
                            (not (text-entry-focused? event)))
                   (.preventDefault event)
                   (let [key-id (event-id event)
                         note (key->midi-note key-token)
                         velocity (next-velocity)]
                     (when (and key-id
                                note
                                (not (contains? @pressed key-id)))
                       (let [entry-id (swap! entry-counter inc)
                             entry {:id entry-id
                                    :note note
                                    :velocity velocity
                                    :started? false}]
                         (swap! pressed assoc key-id entry)
                         (cond
                           (or (nil? start-audio!) @audio-ready?)
                           (begin! key-id entry-id note velocity)

                           :else
                           (let [promise
                                 (try
                                   (or @start-promise
                                       (reset! start-promise
                                               (js/Promise.resolve
                                                (start-audio!))))
                                   (catch :default error
                                     (js/console.error
                                      "Could not start audio for keyboard input"
                                      error)
                                     (swap! pressed dissoc key-id)
                                     nil))]
                             (when promise
                               (-> promise
                                   (.then
                                    (fn [_]
                                      (reset! audio-ready? true)
                                      (begin! key-id entry-id note velocity)))
                                   (.catch
                                    (fn [error]
                                      (reset! start-promise nil)
                                      (js/console.error
                                       "Could not start audio for keyboard input"
                                       error)
                                       (swap! pressed dissoc key-id))))))))))))))
           handle-keyup
           (fn [event]
             (let [key-id (event-id event)]
               (when key-id
                 (when-let [entry (get @pressed key-id)]
                   (swap! pressed dissoc key-id)
                   (when (and (:started? entry) on-note-off)
                     (on-note-off (:note entry)))))))
           handle-focus-in
           (fn [event]
             (when (text-entry-target? (.-target event))
               (release-all!)))
           handle-blur
           (fn [_] (release-all!))
           handle-visibility
           (fn [_]
             (when (.-hidden js/document)
               (release-all!)))
           cleanup
           (fn []
             (reset! closed? true)
             (js/window.removeEventListener "keydown" handle-keydown)
             (js/window.removeEventListener "keyup" handle-keyup)
             (js/window.removeEventListener "focusin" handle-focus-in)
             (js/window.removeEventListener "blur" handle-blur)
             (js/document.removeEventListener "visibilitychange"
                                              handle-visibility)
             (release-all!))]
       (js/window.addEventListener "keydown" handle-keydown)
       (js/window.addEventListener "keyup" handle-keyup)
       (js/window.addEventListener "focusin" handle-focus-in)
       (js/window.addEventListener "blur" handle-blur)
       (js/document.addEventListener "visibilitychange" handle-visibility)
       (reset! active-listener {:cleanup cleanup})
       cleanup))))
