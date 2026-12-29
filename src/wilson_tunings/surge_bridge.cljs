(ns wilson-tunings.surge-bridge
  "POC WebSocket client for the local Surge XT scale-loading bridge."
  (:require
   [clojure.string :as str]
   [reagent.core :as r]
   [wilson-tunings.i18n :refer [tr]]))

(def settings-storage-key "erv-web/surge-bridge/settings")

(def default-settings
  {:bridge-url "ws://127.0.0.1:47832"
   :surge-host "127.0.0.1"
   :surge-port "53280"
   :scale-recipients []
   :sending-enabled? false})

(defn- local-storage
  []
  (when (exists? js/localStorage)
    js/localStorage))

(defn- normalize-recipients
  [recipients]
  (if (sequential? recipients)
    (->> recipients
         (filter map?)
         (mapv (fn [{:keys [host port]}]
                 {:host (str (or host ""))
                  :port (str (or port ""))})))
    []))

(defn- read-settings
  []
  (if-let [storage (local-storage)]
    (try
      (let [stored (some-> (.getItem storage settings-storage-key)
                           js/JSON.parse
                           (js->clj :keywordize-keys true))]
        (merge default-settings
               (select-keys stored [:bridge-url :surge-host :surge-port])
               {:scale-recipients
                (normalize-recipients (:scale-recipients stored))
                :sending-enabled? (true? (:sending-enabled? stored))}))
      (catch :default _ default-settings))
    default-settings))

(defonce settings (r/atom (read-settings)))

(defn sending-enabled?
  []
  (true? (:sending-enabled? @settings)))

(defn- write-settings!
  []
  (when-let [storage (local-storage)]
    (try
      (.setItem storage settings-storage-key
                (js/JSON.stringify (clj->js @settings)))
      (catch :default _ nil))))

(defn set-setting!
  [k value]
  (swap! settings assoc k value)
  (write-settings!))

(defn add-scale-recipient!
  []
  (swap! settings update :scale-recipients
         (fnil conj [])
         {:host "127.0.0.1"
          :port "9000"})
  (write-settings!))

(defn remove-scale-recipient!
  [index]
  (swap! settings update :scale-recipients
         (fn [recipients]
           (vec
            (keep-indexed (fn [i recipient]
                            (when (not= i index)
                              recipient))
                          (or recipients [])))))
  (write-settings!))

(defn set-scale-recipient!
  [index k value]
  (swap! settings update-in [:scale-recipients index k] (constantly value))
  (write-settings!))

(defonce status
  (r/atom {:state :idle
           :message nil}))

(defonce ^:private socket (atom nil))

(defn- set-status!
  [state message]
  (swap! status assoc :state state :message message))

(defn- current-target
  []
  (let [{:keys [bridge-url surge-host surge-port]} @settings
        port (js/parseInt (str surge-port) 10)]
    (when (and (string? bridge-url)
               (re-find #"^wss?://" (str/trim bridge-url))
               (string? surge-host)
               (not (str/blank? surge-host))
               (not (js/Number.isNaN port))
               (<= 1 port 65535))
      {:bridge-url (str/trim bridge-url)
       :surge-host (str/trim surge-host)
       :surge-port port})))

(defn- target-recipient
  [{:keys [host port]}]
  (let [host (str/trim (str host))
        port (js/parseInt (str port) 10)]
    (when (and (not (str/blank? host))
               (not (js/Number.isNaN port))
               (<= 1 port 65535))
      {:host host
       :port port})))

(defn- current-recipients
  []
  (let [recipients (or (:scale-recipients @settings) [])
        targets (mapv target-recipient recipients)]
    (when (every? some? targets)
      targets)))

(defn- connection-error
  [target]
  (tr :editor.surge.connection-error
      {:url (or (:bridge-url target) "")}))

(defn- finish!
  [ws state message]
  (when (identical? ws @socket)
    (reset! socket nil))
  (set-status! state message)
  (try
    (.close ws)
    (catch :default _ nil)))

(defn- handle-message
  [ws event]
  (try
    (let [data (js->clj (js/JSON.parse (.-data event))
                        :keywordize-keys true)]
      (if (:ok data)
        (finish! ws :sent (tr :editor.surge.success))
        (finish! ws :error
                 (tr :editor.surge.error
                     {:message (or (:error data) "unknown error")}))))
    (catch :default error
      (finish! ws :error
               (tr :editor.surge.error
                   {:message (or (.-message error) (str error))})))))

(defn- close-current!
  []
  (when-let [current @socket]
    (reset! socket nil)
    (try
      (.close current)
      (catch :default _ nil))))

(defn set-sending-enabled!
  [enabled?]
  (set-setting! :sending-enabled? (boolean enabled?))
  (close-current!)
  (set-status! :idle nil))

(defn reset-settings!
  []
  (reset! settings default-settings)
  (write-settings!)
  (close-current!)
  (set-status! :idle nil))

(defn- send-scale-enabled!
  [payload]
  (let [target (current-target)
        recipients (current-recipients)]
    (close-current!)
    (cond
      (or (nil? target) (nil? recipients))
      (set-status! :error (tr :editor.surge.invalid-settings))

      (not (exists? js/WebSocket))
      (set-status! :error (connection-error target))

      :else
      (do
        (set-status! :connecting nil)
        (let [ws (js/WebSocket. (:bridge-url target))]
          (reset! socket ws)
          (set! (.-onopen ws)
                (fn []
                  (when (identical? ws @socket)
                    (set-status! :sending nil)
                    (try
                      (.send ws
                             (js/JSON.stringify
                              (clj->js (assoc payload
                                              :oscHost (:surge-host target)
                                              :oscPort (:surge-port target)
                                              :scaleRecipients recipients))))
                      (catch :default error
                        (finish! ws :error
                                 (tr :editor.surge.error
                                     {:message (or (.-message error) (str error))})))))))
          (set! (.-onmessage ws)
                (fn [event] (handle-message ws event)))
          (set! (.-onerror ws)
                (fn [_]
                  (when (identical? ws @socket)
                    (reset! socket nil)
                    (set-status! :error (connection-error target)))))
          (set! (.-onclose ws)
                (fn [_]
                  (when (identical? ws @socket)
                    (reset! socket nil)
                    (set-status! :error (connection-error target))))))))))

(defn send-scale!
  "Send generated SCL/KBM and EDN scale data to the local bridge when enabled."
  [payload]
  (when (sending-enabled?)
    (send-scale-enabled! payload)))
