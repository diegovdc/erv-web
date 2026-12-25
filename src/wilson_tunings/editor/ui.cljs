(ns wilson-tunings.editor.ui
  "Per-tab transient UI state."
  (:require
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.editor.tabs :as tabs]))

(def initial-tab-ui
  model/initial-tab-ui)

(defn active-tab-id
  [db]
  (or (get-in db [:editor :active-tab-id])
      tabs/initial-active-tab-id))

(defn ui-for-tab
  [ui tab-id]
  (merge model/initial-tab-ui
         (get-in ui [:tabs tab-id])))

(defn active-ui
  [db]
  (ui-for-tab (get-in db [:editor :ui])
              (active-tab-id db)))

(defn initial-tabs-ui
  [tab-list]
  (into {}
        (map (fn [tab]
               [(:id tab) model/initial-tab-ui]))
        tab-list))

(defn put-active-ui
  [db tab-ui]
  (assoc-in db [:editor :ui :tabs (active-tab-id db)] tab-ui))

(defn set-tab-ui
  [db tab-id tab-ui]
  (assoc-in db [:editor :ui :tabs tab-id] tab-ui))

(defn remove-tab-ui
  [db tab-id]
  (update-in db [:editor :ui :tabs] dissoc tab-id))

(defn assoc-active-ui-in
  [db path value]
  (let [tab-id (active-tab-id db)
        tab-ui (assoc-in (ui-for-tab (get-in db [:editor :ui]) tab-id)
                         path
                         value)]
    (assoc-in db
              [:editor :ui :tabs tab-id]
              tab-ui)))

(defn update-active-ui
  [db f & args]
  (put-active-ui db (apply f (active-ui db) args)))

(defn update-active-ui-in
  [db path f & args]
  (let [tab-id (active-tab-id db)
        tab-ui (ui-for-tab (get-in db [:editor :ui]) tab-id)]
    (assoc-in db
              [:editor :ui :tabs tab-id]
              (apply update-in tab-ui path f args))))

(defn set-generator-preview
  [db generator-key]
  (assoc-active-ui-in db [:generator-preview] generator-key))

(defn clear-generator-preview
  [db]
  (set-generator-preview db nil))

(defn clear-generator-preview-for
  [db tab-id]
  (if (contains? (get-in db [:editor :ui :tabs]) tab-id)
    (assoc-in db [:editor :ui :tabs tab-id :generator-preview] nil)
    db))
