(ns wilson-tunings.i18n
  (:require
   [clojure.string :as str]
   [reagent.core :as r]
   [wilson-tunings.i18n-data :as data]))

(def supported-locales #{:en :es})
(def storage-key "erv-web/i18n/locale")

(defonce current-locale (r/atom :en))
(defonce warned-ids (atom #{}))

(defn normalize-locale
  [value]
  (let [text (cond
               (keyword? value) (name value)
               (some? value) (str value)
               :else nil)]
    (when (seq text)
      (let [base (-> text
                     str/lower-case
                     (str/split #"[-_]")
                     first
                     keyword)]
        (when (contains? supported-locales base)
          base)))))

(defn interpolate
  [template params]
  (let [params (or params {})]
    (str/replace template #"\{([A-Za-z0-9][A-Za-z0-9_.-]*)\}"
                 (fn [[match name]]
                   (let [keyword-key (keyword name)
                         present-key (cond
                                       (contains? params keyword-key)
                                       keyword-key

                                       (contains? params name)
                                       name

                                       :else nil)]
                     (if present-key
                       (str (get params present-key))
                       match))))))

(defn- warn-missing!
  [locale id]
  (when ^boolean goog.DEBUG
    (when-not (contains? @warned-ids id)
      (swap! warned-ids conj id)
      (js/console.warn
       (str "i18n: missing " (name locale) " translation for " id)))))

(defn tr
  ([id] (tr id {}))
  ([id params]
   (let [locale @current-locale
         localized (get-in data/strings [locale id])
         english (get-in data/strings [:en id])]
     (when (nil? localized)
       (warn-missing! locale id))
     (interpolate (or localized english (name id))
                  (or params {})))))

(defn- read-stored-locale
  []
  (when (exists? js/window)
    (try
      (let [storage (.-localStorage js/window)
            value (when storage (.getItem storage storage-key))]
        (when (contains? #{"en" "es"} value)
          (keyword value)))
      (catch :default _ nil))))

(defn- write-stored-locale!
  [locale]
  (when (exists? js/window)
    (try
      (.setItem (.-localStorage js/window) storage-key (name locale))
      (catch :default _ nil))))

(defn- query-locale
  []
  (when (exists? js/window)
    (try
      (let [params (js/URLSearchParams. (.-search js/location))]
        (normalize-locale (.get params "lang")))
      (catch :default _ nil))))

(defn- browser-locale
  []
  (when (exists? js/navigator)
    (let [navigator js/navigator
          languages (.-languages navigator)
          candidates (if (and languages (pos? (.-length languages)))
                       (array-seq languages)
                       (when (seq (.-language navigator))
                         [(.-language navigator)]))]
      (some normalize-locale candidates))))

(defn- remove-query-locale!
  []
  (when (exists? js/window)
    (try
      (let [params (js/URLSearchParams. (.-search js/location))]
        (.delete params "lang")
        (let [query (str params)]
          (.replaceState js/history
                         (.-state js/history)
                         ""
                         (str (.-pathname js/location)
                              (when (seq query) (str "?" query))
                              (.-hash js/location)))))
      (catch :default _ nil))))

(defn apply-document-locale!
  []
  (when (exists? js/document)
    (let [root (.-documentElement js/document)]
      (when root
        (set! (.-lang root) (name @current-locale))))
    (set! (.-title js/document) (tr :app.title))))

(defn set-locale!
  ([locale] (set-locale! locale true))
  ([locale persist?]
   (when-let [locale* (normalize-locale locale)]
     (reset! current-locale locale*)
     (when persist?
       (write-stored-locale! locale*))
     (apply-document-locale!)
     locale*)))

(defn init!
  []
  (let [explicit (query-locale)]
    (if explicit
      (do
        (set-locale! explicit true)
        (remove-query-locale!))
      (set-locale! (or (read-stored-locale)
                       (browser-locale)
                       :en)
                   false))))
