(ns wilson-tunings.editor.model
  "Pure editor state transitions and tab/session helpers.

  This namespace deliberately has no access to the Reagent atoms or browser
  side effects. The editor core applies these transitions and performs effects."
  (:require
   [clojure.string :as str]
   [wilson-tunings.editor.transform :as transform]))

(def generator-preview-keys
  [:cps :edo :ratio-mos :custom-ratios :tritriadic :cross-set :diamond])

(def initial-tab-state
  {:name ""
   :description ""
   :generator-type :edo
   :open-item :generator
   :generator-modal-open? false
   :meru-favorites-open? false
   :scale-archive-open? false
   :add-step-modal-open? false
   :export-modal-open? false
   :export nil
   :visualizer :pitch-wheel
   :visualizer/source-tuning? false
   :lattice/coords-mode :auto
   :lattice/custom-edges #{}
   :lattice/hide-virtual-node-labels? false
   :scale-panel-open? true
   :edo {:divisions "12"
         :period "1200"
         :result nil
         :error nil
         :preview? false}
   :ratio-mos {:generator "3/2"
               :period "2"
               :results []
               :selected-index nil
               :error nil
               :preview? false}
   :cps {:factors "1,3,5,7"
         :set-size "2"
         :period 2
         :result nil
         :error nil
         :preview? false}
   :custom-ratios {:ratios "1, 3, 5/4"
                   :period "2"
                   :result nil
                   :error nil
                   :preview? false}
   :tritriadic {:triad-ratios "1, 7/6, 3/2"
                :period "2"
                :result nil
                :error nil
                :preview? false}
   :cross-set {:sets ["1, 3, 9"
                      "1, 5, 25"
                      "1, 7, 49"]
               :period "2"
               :result nil
               :error nil
               :preview? false}
   :diamond {:factors "1, 3, 5, 7, 9"
             :period "2"
             :result nil
             :error nil
             :preview? false}
   :selected nil
   :generator-scale-data nil
   :scale-data nil
   :steps []
   :next-step-id 1})

(defn normalize-tab-state
  [state]
  (let [state (if (map? state) state {})]
    (merge initial-tab-state
           state
           {:name (or (:name state) "")
            :description (or (:description state) "")})))

(defn snapshot-tab-state
  [state]
  (reduce
   (fn [state* generator-key]
     (assoc-in state* [generator-key :preview?] false))
   (-> (normalize-tab-state state)
       (assoc :generator-modal-open? false
              :meru-favorites-open? false
              :add-step-modal-open? false
              :export-modal-open? false))
   generator-preview-keys))

(defn clear-generator-preview-flags
  [state*]
  (reduce (fn [state** key]
            (assoc-in state** [key :preview?] false))
          state*
          generator-preview-keys))

(defn generator-preview?
  [state]
  (boolean (some (fn [key]
                   (get-in state [key :preview?]))
                 generator-preview-keys)))

(defn set-generator-preview
  [state generator-key]
  (assoc-in (clear-generator-preview-flags state)
            [generator-key :preview?]
            true))

(defn normalize-scale-data
  [scale-data]
  (let [period (or (get-in scale-data [:meta :period])
                   (get-in scale-data [:meta :edo/period]))]
    (cond-> scale-data
      period (assoc-in [:meta :period] period)
      (nil? (get-in scale-data [:meta :supertuning]))
      (assoc-in [:meta :supertuning] (vec (:scale scale-data)))
      (nil? (get-in scale-data [:meta :supertuning/added-ratios]))
      (assoc-in [:meta :supertuning/added-ratios] []))))

(defn tabs-with-current
  [session current]
  (let [{:keys [tabs active-tab]} session
        tabs (vec (if (sequential? tabs) tabs []))]
    (if (and (integer? active-tab)
             (<= 0 active-tab)
             (< active-tab (count tabs)))
      (assoc tabs active-tab (snapshot-tab-state current))
      (conj tabs (snapshot-tab-state current)))))

(defn current-session-data
  [session current]
  (let [{:keys [active-tab session-name session-description]} session
        tabs (tabs-with-current session current)
        active (if (and (integer? active-tab)
                        (<= 0 active-tab)
                        (< active-tab (count tabs)))
                 active-tab
                 0)]
    {:name (or session-name "")
     :description (or session-description "")
     :tabs tabs
     :active-tab active}))

(defn switch-tab
  [session current index]
  (let [{:keys [tabs active-tab]} session
        tabs (vec (if (sequential? tabs) tabs []))]
    (when (and (not= index active-tab)
               (integer? index)
               (<= 0 index)
               (< index (count tabs)))
      (let [tabs* (assoc tabs
                         active-tab
                         (snapshot-tab-state current))]
        {:session (assoc session
                         :tabs tabs*
                         :active-tab index)
         :current (normalize-tab-state (nth tabs* index))}))))

(defn add-tab
  [session current]
  (let [tabs (tabs-with-current session current)
        new-index (count tabs)
        fresh-tab (snapshot-tab-state initial-tab-state)
        tabs* (conj tabs fresh-tab)]
    {:session (assoc session
                     :tabs tabs*
                     :active-tab new-index)
     :current fresh-tab}))

(defn delete-current-tab
  [session]
  (let [{:keys [tabs active-tab]} session
        tabs (vec (if (sequential? tabs) tabs []))]
    (when (and (> (count tabs) 1)
               (integer? active-tab)
               (<= 0 active-tab)
               (< active-tab (count tabs)))
      (let [remaining (vec (concat (subvec tabs 0 active-tab)
                                   (subvec tabs (inc active-tab))))
            new-index (min active-tab (dec (count remaining)))]
        {:session (assoc session
                         :tabs remaining
                         :active-tab new-index)
         :current (normalize-tab-state (nth remaining new-index))}))))

(defn load-scale-state
  [session current state]
  (let [state* (snapshot-tab-state state)
        active-tab (:active-tab session)
        tabs (tabs-with-current session current)
        tabs* (if (and (integer? active-tab)
                       (<= 0 active-tab)
                       (< active-tab (count tabs)))
                (assoc tabs active-tab state*)
                (conj tabs state*))]
    {:session (assoc session :tabs tabs*)
     :current state*}))

(defn load-session-data
  [session session-data]
  (let [raw-tabs (if (and (map? session-data)
                          (sequential? (:tabs session-data)))
                   (:tabs session-data)
                   [])
        tabs (vec (map normalize-tab-state raw-tabs))
        tabs (if (seq tabs) tabs [initial-tab-state])
        raw-active (:active-tab session-data)
        active (if (and (integer? raw-active)
                        (<= 0 raw-active)
                        (< raw-active (count tabs)))
                 raw-active
                 0)]
    {:session (assoc session
                     :tabs tabs
                     :active-tab active
                     :session-name (or (:name session-data) "")
                     :session-description (or (:description session-data) ""))
     :current (nth tabs active)}))

(defn entry-by-name
  [entries name]
  (some (fn [entry]
          (when (= name (:name entry))
            entry))
        entries))

(defn upsert-entry
  [entries entry]
  (let [entries (vec entries)
        index (first (keep-indexed
                      (fn [index existing]
                        (when (= (:name existing) (:name entry))
                          index))
                      entries))]
    (if (some? index)
      (assoc entries index entry)
      (conj entries entry))))

(defn remove-entry
  [entries name]
  (filterv #(not= name (:name %)) entries))

(defn save-scale-entry
  [state session library name description]
  (let [state* (assoc state
                      :name name
                      :description description)
        entry {:name name
               :description description
               :state (snapshot-tab-state state*)}
        entries (upsert-entry library entry)
        active (:active-tab session)
        tabs (vec (:tabs session))
        session* (if (and (integer? active)
                          (<= 0 active)
                          (< active (count tabs)))
                   (assoc-in session [:tabs active]
                             (snapshot-tab-state state*))
                   session)]
    {:state state*
     :session session*
     :library entries
     :entry entry}))

(defn save-session-entry
  [state session library name description]
  (let [session-data (-> (current-session-data session state)
                         (assoc :name name
                                :description description))
        entries (upsert-entry library session-data)
        session* (assoc session
                        :session-name name
                        :session-description description)]
    {:session session*
     :library entries
     :session-data session-data}))

(defn share-name
  [state session kind]
  (case kind
    :scale (str/trim (or (:name state) ""))
    :session (str/trim
              (or (when-not (str/blank? (:session-name session))
                    (:session-name session))
                  (:name state)
                  ""))
    ""))

(defn share-request-started
  [requests kind token]
  (assoc requests kind {:token token :loading? true}))

(defn share-request-succeeded
  [requests kind token url]
  (if (= token (get-in requests [kind :token]))
    (assoc requests kind {:token token :url url})
    requests))

(defn share-request-failed
  [requests kind token message]
  (if (or (nil? token)
          (= token (get-in requests [kind :token])))
    (assoc requests kind {:token token :error message})
    requests))

(defn step-type
  [step]
  (or (:type step) :mos))

(defn normalize-reference-from-result
  [result input-scale]
  (if (= :custom (:normalize-mode result))
    (:normalize-ratio result)
    (let [index (:normalize-degree result)
          notes (:scale input-scale)]
      (when (and (some? index)
                 (<= 0 index)
                 (< index (count notes)))
        (:bounded-ratio (nth notes index))))))

(defn reapply-result
  [step input-scale]
  (let [result (:result step)
        type (step-type step)]
    (case type
      :mos
      (let [transformed (transform/apply-mos
                         input-scale
                         {:pattern (:mos-pattern result)
                          :rotation (:rotation result)
                          :degrees-rotation (:degrees-rotation result)})]
        (assoc step :result
               (assoc result
                      :mos-degrees (:degrees transformed)
                      :scale-data (:scale-data transformed))))

      :add-notes
      (assoc-in step [:result :scale-data]
                (:scale-data (transform/add-notes input-scale (:ratios result))))

      :select-degrees
      (assoc-in step [:result :scale-data]
                (:scale-data (transform/select-degrees input-scale
                                                       (:degree-indices result))))

      :remove-degrees
      (assoc-in step [:result :scale-data]
                (:scale-data (transform/remove-degrees input-scale
                                                        (:degree-indices result))))

      :invert-scale
      (assoc-in step [:result :scale-data]
                (:scale-data (transform/invert-scale input-scale)))

      :normalize-scale
      (let [reference (normalize-reference-from-result result input-scale)
            transformed (transform/normalize-scale input-scale reference)]
        (assoc step :result
               (assoc result
                      :normalize-ratio reference
                      :scale-data (:scale-data transformed))))

      step)))

(defn recompute-applied-chain
  [steps input-scale-data]
  (let [[applied remaining] (split-with :result steps)
        [recomputed final-scale]
        (reduce
         (fn [[updated-steps current-scale] step]
           (let [updated-step (reapply-result step current-scale)]
             [(conj updated-steps updated-step)
              (get-in updated-step [:result :scale-data])]))
         [[] input-scale-data]
         applied)]
    {:steps (into recomputed remaining)
     :scale-data final-scale}))

(defn chain-current-scale-data
  [steps fallback]
  (or (last (keep (fn [step]
                    (some-> step :result :scale-data))
                  steps))
      fallback))

(defn generator-application
  [state scale-data selected]
  (let [scale-data (normalize-scale-data scale-data)
        steps (:steps state)
        old-scale-data (:generator-scale-data state)
        old-size (count (:scale old-scale-data))
        new-size (count (:scale scale-data))
        size-changed? (not= old-size new-size)
        generator-changed? (not= scale-data old-scale-data)
        clear-steps? (boolean (and (seq steps) size-changed?))
        recompute-steps? (boolean (and (seq steps)
                                       (not size-changed?)
                                       generator-changed?))
        recomputed (when recompute-steps?
                     (recompute-applied-chain steps scale-data))
        sync-runtime? (or (empty? steps) clear-steps? recompute-steps?)
        runtime-scale-data (when sync-runtime?
                             (if recompute-steps?
                               (:scale-data recomputed)
                               scale-data))
        next-state (cond-> (-> state
                               (assoc :selected selected
                                      :generator-scale-data scale-data
                                      :generator-type (:type selected)
                                      :generator-modal-open? false
                                      :meru-favorites-open? false
                                      :scale-archive-open? false)
                               clear-generator-preview-flags)
                     (or (empty? steps) clear-steps?)
                     (assoc :scale-data scale-data)
                     clear-steps?
                     (assoc :steps []
                            :open-item :generator)
                     recompute-steps?
                     (assoc :steps (:steps recomputed)
                            :scale-data (:scale-data recomputed)))]
    {:next-state next-state
     :clear-steps? clear-steps?
     :sync-runtime? sync-runtime?
     :runtime-scale-data runtime-scale-data}))
