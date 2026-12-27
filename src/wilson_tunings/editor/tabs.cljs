(ns wilson-tunings.editor.tabs
  "Pure helpers for the stable tab collection."
  (:require [wilson-tunings.editor.model :as model]))

(def initial-tab-id
  1)

(def initial-tabs
  [(assoc model/initial-tab-state :id initial-tab-id)])

(def initial-active-tab-id
  initial-tab-id)

(def initial-session
  {:session-name ""
   :session-description ""
   :initialized? false})

(defn tab-by-id
  [tabs id]
  (some (fn [tab]
          (when (= id (:id tab)) tab))
        tabs))

(defn active-tab
  [tabs active-id]
  (or (tab-by-id tabs active-id)
      (first tabs)
      model/initial-tab-state))

(defn set-active-document
  [tabs active-id document]
  (mapv (fn [tab]
          (if (= active-id (:id tab))
            (assoc document :id active-id)
            tab))
        tabs))

(defn- db-active-id
  [db]
  (or (get-in db [:editor :active-tab-id])
      initial-active-tab-id))

(defn document
  [db]
  (active-tab (get-in db [:editor :tabs]) (db-active-id db)))

(defn put-document
  [db document]
  (assoc-in db [:editor :tabs]
            (set-active-document
             (or (get-in db [:editor :tabs]) initial-tabs)
             (db-active-id db)
             document)))

(defn assoc-document-in
  [db path value]
  (put-document db (assoc-in (document db) path value)))

(defn update-document
  [db f & args]
  (put-document db (apply f (document db) args)))

(defn update-document-in
  [db path f & args]
  (put-document db (apply update-in (document db) path f args)))

(defn next-tab-id
  [tabs]
  (inc (apply max 0 (keep :id tabs))))

(defn switch-tab
  [tabs active-id target-id]
  (when-let [target (tab-by-id tabs target-id)]
    (when (not= active-id target-id)
      {:active-tab-id target-id
       :document target})))

(defn add-tab
  [tabs]
  (let [id (next-tab-id tabs)
        tab (assoc (model/snapshot-tab-state model/initial-tab-state)
                   :id id)]
    {:tabs (conj (vec tabs) tab)
     :active-tab-id id
     :document tab}))

(defn delete-current-tab
  [tabs active-id]
  (let [tabs (vec tabs)
        index (first (keep-indexed
                      (fn [index tab]
                        (when (= active-id (:id tab)) index))
                      tabs))]
    (when (and (some? index) (> (count tabs) 1))
      (let [remaining (vec (concat (subvec tabs 0 index)
                                   (subvec tabs (inc index))))
            new-index (min index (dec (count remaining)))
            target (nth remaining new-index)]
        {:tabs remaining
         :active-tab-id (:id target)
         :document target}))))

(defn load-scale-state
  [tabs active-id state]
  (when (tab-by-id tabs active-id)
    (let [document (assoc (model/snapshot-tab-state state)
                          :id active-id)]
      {:tabs (set-active-document tabs active-id document)
       :active-tab-id active-id
       :document document})))

(defn load-session-data
  [session-metadata session-data]
  (let [raw-tabs (if (and (map? session-data)
                          (sequential? (:tabs session-data)))
                   (:tabs session-data)
                   [])
        raw-tabs (vec (map model/normalize-tab-state raw-tabs))
        raw-tabs (if (seq raw-tabs)
                   raw-tabs
                   [model/initial-tab-state])
        tabs (vec (map-indexed
                   (fn [index tab]
                     (assoc tab :id (inc index)))
                   raw-tabs))
        raw-active (:active-tab session-data)
        active-index (if (and (integer? raw-active)
                              (<= 0 raw-active)
                              (< raw-active (count tabs)))
                       raw-active
                       0)
        active (nth tabs active-index)
        session (assoc session-metadata
                       :session-name (or (:name session-data) "")
                       :session-description
                       (or (:description session-data) ""))]
    (cond-> {:session session
             :tabs tabs
             :active-tab-id (:id active)
             :document active}
      (map? (:synth-settings session-data))
      (assoc :synth-settings (:synth-settings session-data)))))

(defn session-data
  ([session-metadata tabs active-id]
   (session-data session-metadata tabs active-id nil))
  ([session-metadata tabs active-id synth-settings]
   (let [tabs (vec tabs)
         active-index (or (first (keep-indexed
                                  (fn [index tab]
                                    (when (= active-id (:id tab)) index))
                                  tabs))
                          0)]
     (cond-> {:name (or (:session-name session-metadata) "")
              :description (or (:session-description session-metadata) "")
              :tabs (mapv model/snapshot-tab-state tabs)
              :active-tab active-index}
       (map? synth-settings) (assoc :synth-settings synth-settings)))))

(defn save-scale-entry
  [tabs active-id library name description]
  (let [document (-> (active-tab tabs active-id)
                     (assoc :name name
                            :description description))
        entry {:name name
               :description description
               :state (model/snapshot-tab-state document)}
        entries (model/upsert-entry library entry)]
    {:tabs (set-active-document tabs active-id document)
     :document document
     :library entries
     :entry entry}))

(defn save-session-entry
  ([session-metadata tabs active-id library name description]
   (save-session-entry session-metadata tabs active-id library name description nil))
  ([session-metadata tabs active-id library name description synth-settings]
   (let [session-data (-> (session-data session-metadata tabs active-id
                                       synth-settings)
                          (assoc :name name
                                 :description description))
         entries (model/upsert-entry library session-data)
         session (assoc session-metadata
                        :session-name name
                        :session-description description)]
     {:session session
      :library entries
      :session-data session-data})))
