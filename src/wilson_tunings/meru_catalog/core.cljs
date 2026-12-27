(ns wilson-tunings.meru-catalog.core
  (:require
   [clojure.edn :as edn]
   [clojure.string :as str]
   [erv.visualizers.horogram.v1.horogram :as horogram]
   [erv.meru.recurrent-series :as meru-recurrent-series]
   [erv.mos.zig-zag :as zig-zag]
   [erv.scale.scl :as scl]
   [erv.utils.conversions :as conv]
   [erv.utils.core :refer [period-reduce round2]]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :refer [ratios->scale]]
   [com.gfredericks.exact :as e]
   [quil.core :as q :include-macros true]
   [re-frame.core :as rf]
   [reagent.core :as r]
   [wilson-tunings.meru-catalog.formula-creation :as formula-creation]
   [wilson-tunings.meru-catalog.icon :refer [heart-icon horogram-icon]]
   [wilson-tunings.meru-catalog.search :as search]
   [wilson-tunings.synth :as synth]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.runtime :as runtime]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.site-icon :as site-icon]
   [wilson-tunings.themes :as themes]
   [wilson-tunings.utils :refer [format]]))

(defonce ready? (r/atom false))
(defonce meru-data (r/atom nil))
(defonce filter-data
  (r/atom {:search-mode :filters
           :generator-units :cents}))
(defonce search-message (r/atom nil))
(defonce generated-formulas (r/atom []))
(defonce display-data (r/atom nil))
(defonce display-data-page (r/atom 0))
(def display-data-page-size 8)
(defonce selected-horogram (r/atom nil))
(defonce loaded-scale-info (r/atom nil))
(defonce registered-horogram (atom nil))
(defonce applied-note-highlights (atom nil))
(defonce applied-ring-selection (atom nil))
(def horogram-size 600)
(def horogram-id ::meru-horogram)
(def horogram-visualizer-id ::horogram)
(def horogram-host-id "meru-horogram-canvas")
(def max-horogram-rings 50)
(def horogram-notice-threshold 30)
(def convergence-search-limit 3000)
(def generator-decimal-places 3)

(def favorites-storage-key "wilson-tunings.meru-catalog/favorites")
(def comments-storage-key "wilson-tunings.meru-catalog/comments")
(def seed-favorites-storage-key
  "wilson-tunings.meru-catalog/seed-favorites")
(def generated-formulas-storage-key
  "wilson-tunings.meru-catalog/generated-formulas")
(def heart-color "var(--color-selection)")
(defonce favorites-download-format (r/atom "edn"))

(defn- local-storage
  []
  (try
    (.-localStorage js/window)
    (catch :default _ nil)))

(defn- read-local-json
  [k fallback]
  (try
    (let [storage (local-storage)
          raw (when storage (.getItem storage k))]
      (if raw
        (js->clj (js/JSON.parse raw))
        fallback))
    (catch :default _ fallback)))

(defn- read-local-json-keywordized
  [k fallback]
  (try
    (let [storage (local-storage)
          raw (when storage (.getItem storage k))]
      (if raw
        (js->clj (js/JSON.parse raw) :keywordize-keys true)
        fallback))
    (catch :default _ fallback)))

(defn- write-local-json!
  [k value]
  (try
    (when-let [storage (local-storage)]
      (.setItem storage k (js/JSON.stringify (clj->js value))))
    (catch :default _ nil)))

(defn- read-local-edn
  [k fallback]
  (try
    (let [storage (local-storage)
          raw (when storage (.getItem storage k))]
      (if raw
        (edn/read-string raw)
        fallback))
    (catch :default _ fallback)))

(defn- write-local-edn!
  [k value]
  (try
    (when-let [storage (local-storage)]
      (.setItem storage k (pr-str value)))
    (catch :default _ nil)))

(defn- read-generated-formulas
  []
  (let [stored (read-local-edn generated-formulas-storage-key [])]
    (if (sequential? stored) stored [])))

(defn- write-generated-formulas!
  []
  (write-local-edn! generated-formulas-storage-key @generated-formulas))

(defonce favorites
  (r/atom (let [stored (read-local-json favorites-storage-key [])]
            (if (sequential? stored)
              (set (filter string? stored))
              #{}))))

(defonce comments
  (r/atom (let [stored (read-local-json comments-storage-key {})]
            (if (map? stored)
              (into {} (filter (fn [[_ value]] (string? value))) stored)
              {}))))

(defn favorite?
  [formula]
  (contains? @favorites formula))

(defn toggle-favorite!
  [formula]
  (swap! favorites
         (if (contains? @favorites formula) disj conj)
         formula)
  (write-local-json! favorites-storage-key (vec @favorites)))

(defn set-comment!
  [formula text]
  (swap! comments
         (fn [comment-map]
           (if (empty? text)
             (dissoc comment-map formula)
             (assoc comment-map formula text))))
  (write-local-json! comments-storage-key @comments))

;; The table filters some small sizes; horograms should still start from the
;; beginning, so generate the full ring sequence from the generator.
(defn gen->scales
  [gen* period sizes]
  (let [sizes (vec (sort sizes))
        max-size (apply max 0 sizes)
        one (exact/->exact 1)
        reduced (->> (reductions e/* (repeat gen*))
                     (take (dec max-size))
                     (mapv #(period-reduce period %)))]
    (->> sizes
         (map (fn [size]
                (sort (conj (take (dec size) reduced) one))))
         (mapv #(ratios->scale period %)))))

(defn scale->native
  [scale]
  (mapv (fn [degree]
          (-> degree
              (update :ratio exact/->native)
              (update :bounded-ratio exact/->native)
              (update :bounding-period exact/->native)))
        scale))

(defn scale-duplicate-count
  [scale]
  (let [size (count scale)]
    (if (pos? size)
      (- size (count (distinct (map :bounded-ratio scale))))
      0)))

(defn scale-has-duplicates?
  [scale]
  (pos? (scale-duplicate-count scale)))

(defn generator-context
  [g]
  (let [g* (round2 generator-decimal-places g)]
    {:generator (period-reduce 2 (exact/rationalize g*))
     :period (exact/->exact 2)}))

(defn series->horogram-data
  [{:keys [g]}]
  (let [{:keys [generator period]} (generator-context g)]
    (if (= 1 generator)
      {:scales [] :total-rings 0}
      (let [sizes (->> (zig-zag/mos-sizes generator
                                          :max-zig-zags 100
                                          :max-len 100
                                          :period 2)
                       dedupe
                       sort
                       vec)
            total-rings (count sizes)
            scales (mapv scale->native
                         (gen->scales generator period
                                      (take max-horogram-rings sizes)))]
        {:scales scales
         :total-rings total-rings}))))

(defonce converged-horogram-cache (r/atom {}))

(defn converged-cache-key
  [g]
  [:native g])

(defn cached-converged-horogram-data
  [g]
  (let [cache-key (converged-cache-key g)]
    (if-let [cached (get @converged-horogram-cache cache-key)]
      cached
      (let [data (series->horogram-data {:g g})]
        (swap! converged-horogram-cache assoc cache-key data)
        data))))

(defn coefs-max-lag
  [coefs]
  (when (seq coefs)
    (apply max (keys coefs))))

(defn default-recurrent-seed
  [coefs]
  (vec (repeat (or (coefs-max-lag coefs) 0) 1)))

(defn random-recurrent-seed
  [coefs]
  (mapv (fn [_]
          (inc (js/Math.floor (* 30 (js/Math.random)))))
        (range (or (coefs-max-lag coefs) 0))))

(defn seed->text
  [seed]
  (str/join ", " seed))

(defn parse-seed-text
  [text]
  (let [cleaned (-> (or text "")
                    (str/trim)
                    (str/replace #"^\[" "")
                    (str/replace #"\]$" ""))
        parts (->> (str/split cleaned #"[\s,]+")
                   (remove str/blank?))]
    (cond
      (empty? parts)
      {:error (tr :meru-catalog.error.seed-empty)}

      (some #(not (re-matches #"-?\d+" %)) parts)
      {:error (tr :meru-catalog.error.seed-integers)}

      :else
      {:seed (mapv #(js/parseInt % 10) parts)})))

(defn parse-start-index
  [text]
  (let [text (str/trim (or text ""))]
    (if (re-matches #"\d+" text)
      (let [index (js/parseInt text 10)]
        (if (js/Number.isSafeInteger index)
          {:index index}
          {:error (tr :meru-catalog.error.index-too-large)}))
      {:error (tr :meru-catalog.error.index-invalid)})))

(defn seed-favorite-entry?
  [entry]
  (and (map? entry)
       (string? (:formula entry))
       (sequential? (:seed entry))
       (every? integer? (:seed entry))
       (integer? (:index entry))
       (not (neg? (:index entry)))))

(defn normalize-seed-favorite
  [entry]
  (update entry :seed vec))

(defonce seed-favorites
  (r/atom
   (let [stored (read-local-json-keywordized
                 seed-favorites-storage-key [])]
     (if (sequential? stored)
       (->> stored
            (filter seed-favorite-entry?)
            (mapv normalize-seed-favorite))
       []))))

(defn save-seed-favorites!
  []
  (write-local-json! seed-favorites-storage-key @seed-favorites))

(defn seed-favorite?
  [formula seed index]
  (boolean
   (some (fn [entry]
           (and (= formula (:formula entry))
                (= (vec seed) (:seed entry))
                (= index (:index entry))))
         @seed-favorites)))

(defn seed-favorites-for-formula
  [formula]
  (->> @seed-favorites
       (filter #(= formula (:formula %)))
       (sort-by (juxt :index #(seed->text (:seed %))))
       vec))

(defn toggle-seed-favorite!
  [formula seed index]
  (let [seed (vec seed)
        adding? (not (seed-favorite? formula seed index))]
    (swap! seed-favorites
           (fn [entries]
             (if (some (fn [entry]
                         (and (= formula (:formula entry))
                              (= seed (:seed entry))
                              (= index (:index entry))))
                       entries)
               (filterv (fn [entry]
                          (not (and (= formula (:formula entry))
                                    (= seed (:seed entry))
                                    (= index (:index entry)))))
                        entries)
               (conj entries {:formula formula
                              :seed seed
                              :index index}))))
    (when (and adding? (not (favorite? formula)))
      (toggle-favorite! formula))
    (save-seed-favorites!)))

(defn analysis-ring-sizes
  [series]
  (->> (:mos/analysis series)
       (map :size)
       (filter #(and (integer? %) (pos? %)))
       distinct
       sort
       vec))

(defn analysis-ring-patterns
  [series]
  (into {}
        (keep (fn [{:keys [size Ls-pattern]}]
                (when (and (integer? size)
                           (pos? size)
                           (string? Ls-pattern))
                  [size Ls-pattern])))
        (:mos/analysis series)))

;; gen-recurrent-series returns JS BigInts; ratios->scale needs exact-compatible
;; values, so the series is converted before the ring prefixes are built.
(defonce cached-gen-recurrent-series
  (memoize meru-recurrent-series/gen-recurrent-series))

(defonce cached-convergence-index
  (memoize
   (fn [coefs seed]
     (try
       (let [raw (cached-gen-recurrent-series
                  {:params coefs
                   :seed seed
                   :max-len (+ convergence-search-limit 10)})
             exact-series (map #(e/string->integer (str %)) raw)
             index (meru-recurrent-series/converges-at
                    exact-series
                    :ignore-first (count seed))]
         (cond
           (nil? index)
           {:status :error
            :message (tr :meru-catalog.error.convergence)}

           (> index convergence-search-limit)
           {:status :beyond-limit
            :limit convergence-search-limit}

           :else
           {:status :ready :index index}))
       (catch :default error
         {:status :error
          :message (or (.-message error)
                       (tr :meru-catalog.error.convergence))})))))

(defn generate-recurrent-horogram-data
  [series seed index]
  (let [coefs (:coefs series)
        max-lag (coefs-max-lag coefs)
        sizes (analysis-ring-sizes series)
        shown-sizes (vec (take max-horogram-rings sizes))]
    (cond
      (nil? max-lag)
      {:error (tr :meru-catalog.error.no-coefficients)}

      (< (count seed) max-lag)
      {:error (tr :meru-catalog.error.seed-too-short {:count max-lag})}

      (empty? shown-sizes)
      {:error (tr :meru-catalog.error.no-ring-sizes)}

      :else
      (let [largest-ring-size (apply max shown-sizes)
            needed (+ index largest-ring-size)]
        (try
          (let [raw (cached-gen-recurrent-series
                     {:params coefs
                      :seed seed
                      :max-len needed})
                exact-series (mapv #(e/string->integer (str %))
                                   (take needed raw))]
            (if (some #(not (e/pos? %)) exact-series)
              {:error (tr :meru-catalog.error.series-positive)}
              (let [taken (vec (drop index exact-series))
                    first-term (first taken)
                    normalized-taken (mapv #(e// % first-term) taken)]
                {:scales (mapv (fn [size]
                                 (scale->native
                                  (ratios->scale (take size normalized-taken))))
                               shown-sizes)
                 :total-rings (count sizes)
                 :largest-ring-size largest-ring-size
                 :ls-patterns (let [patterns (analysis-ring-patterns series)]
                                (mapv #(get patterns %) shown-sizes))
                 :recurrent-series {:seed (vec seed)
                                    :index index
                                    :series-numbers
                                    (mapv e/integer->string taken)}})))
          (catch :default error
            {:error (or (.-message error)
                        (tr :meru-catalog.error.generate-series))}))))))

(defonce horogram-visualizer-theme (atom :spectrum))

(defn horogram-theme-colors
  []
  (themes/visualizer-colors @horogram-visualizer-theme))

(defn selected-ring-border-color
  []
  (:selected-ring (horogram-theme-colors)))

(def selected-ring-label-outline-color [255 255 255])

;; The selected ring lives in the loaded scale-data's metadata so the MIDI
;; layer only has to care about scale data. Visualizers use the ring metadata
;; to decide what to highlight and style.
(defn active-scale-info
  []
  (let [meta (:meta (runtime/active-scale-data))]
    (when (and (contains? meta :source-id)
               (integer? (:ring-index meta))
               (integer? (:ring-size meta)))
      (select-keys meta [:source-id :ring-index :ring-size]))))

(defn sync-loaded-scale-info!
  []
  (let [info (active-scale-info)]
    (when (not= info @loaded-scale-info)
      (reset! loaded-scale-info info))))

(add-watch runtime/scale-context ::loaded-scale-info
           (fn [_ _ _ _]
             (sync-loaded-scale-info!)))
(sync-loaded-scale-info!)

(defn visual-context
  []
  (let [{registered-source-id :source-id
         state :state} @registered-horogram
        info @loaded-scale-info
        ring-index (:ring-index info)
        ring-size (:ring-size info)]
    (when (and state
               registered-source-id
               info
               (= registered-source-id (:source-id info))
               (integer? ring-index)
               (integer? ring-size)
               (pos? ring-size)
               (get-in @state [:rings ring-index]))
      {:state state
       :ring-index ring-index
       :ring-size ring-size})))

(defn active-highlight-cell-colors
  [{:keys [ring-size]}]
  (reduce (fn [cells {:keys [degree]}]
            (assoc cells
                   (mod degree ring-size)
                   (themes/highlight-color @horogram-visualizer-theme degree)))
          {}
          (runtime/active-note-payloads)))

(defn clear-applied-note-highlights!
  []
  (when-let [{:keys [state ring-index cells]} @applied-note-highlights]
    (doseq [cell (keys cells)]
      (horogram/set-cell-color state ring-index cell nil)))
  (reset! applied-note-highlights nil))

(defn refresh-note-highlights!
  []
  (let [context (visual-context)
        previous @applied-note-highlights
        wanted (when context (active-highlight-cell-colors context))]
    (cond
      (nil? context)
      (clear-applied-note-highlights!)

      (or (nil? previous)
          (not (identical? (:state previous) (:state context)))
          (not= (:ring-index previous) (:ring-index context)))
      (do
        (clear-applied-note-highlights!)
        (doseq [[cell color] wanted]
          (horogram/set-cell-color (:state context) (:ring-index context)
                                   cell color))
        (reset! applied-note-highlights
                (assoc context :cells wanted)))

      :else
      (let [old-cells (:cells previous)]
        (doseq [cell (remove #(contains? wanted %) (keys old-cells))]
          (horogram/set-cell-color (:state context) (:ring-index context) cell nil))
        (doseq [[cell color] wanted
                :when (not= (get old-cells cell) color)]
          (horogram/set-cell-color (:state context) (:ring-index context)
                                   cell color))
        (reset! applied-note-highlights
                (assoc context :cells wanted))))))

(defn clear-applied-ring-selection!
  []
  (when-let [{:keys [state ring-index]} @applied-ring-selection]
    (horogram/set-ring-border-color state ring-index nil)
    (horogram/set-ring-label-outline-color state ring-index nil))
  (reset! applied-ring-selection nil))

(defn ring-selection-styled?
  [{:keys [state ring-index]}]
  (and (= (get-in @state [:ring-border-colors ring-index])
          (selected-ring-border-color))
       (= (get-in @state [:ring-label-outline-colors ring-index])
          selected-ring-label-outline-color)))

(defn refresh-selected-ring!
  []
  (let [context (visual-context)
        previous @applied-ring-selection]
    (cond
      (nil? context)
      (clear-applied-ring-selection!)

      (or (nil? previous)
          (not (identical? (:state previous) (:state context)))
          (not= (:ring-index previous) (:ring-index context)))
      (do
        (clear-applied-ring-selection!)
        (horogram/set-ring-border-color (:state context) (:ring-index context)
                                        (selected-ring-border-color))
        (horogram/set-ring-label-outline-color (:state context) (:ring-index context)
                                               selected-ring-label-outline-color)
        (reset! applied-ring-selection
                (select-keys context [:state :ring-index])))

      (ring-selection-styled? context)
      nil

      :else
      (do
        (clear-applied-ring-selection!)
        (horogram/set-ring-border-color (:state context) (:ring-index context)
                                        (selected-ring-border-color))
        (horogram/set-ring-label-outline-color (:state context) (:ring-index context)
                                               selected-ring-label-outline-color)
        (reset! applied-ring-selection
                (select-keys context [:state :ring-index]))))))

(defn refresh-horogram-highlights!
  []
  (refresh-note-highlights!)
  (refresh-selected-ring!))

(def horogram-adapter
  {:id horogram-visualizer-id
   :on-scale-change (fn [_]
                      (sync-loaded-scale-info!)
                      (refresh-horogram-highlights!))
   :on-notes-added (fn [_]
                     (refresh-note-highlights!))
   :on-notes-removed (fn [_]
                       (refresh-note-highlights!))
   :on-notes-cleared (fn []
                       (refresh-note-highlights!))})

(defn register-horogram!
  [source-id state]
  (clear-applied-note-highlights!)
  (reset! registered-horogram {:source-id source-id
                               :state state})
  (sync-loaded-scale-info!)
  (refresh-horogram-highlights!)
  (runtime/register-visualizer! horogram-adapter))

(defn unregister-horogram!
  [source-id]
  (when (and @registered-horogram
             (= source-id (:source-id @registered-horogram)))
    (runtime/unregister-visualizer! horogram-visualizer-id)
    (clear-applied-note-highlights!)
    (clear-applied-ring-selection!)
    (reset! registered-horogram nil)))

(defn ring-scale-data
  [scale source-id ring-index]
  {:meta {:period (some-> scale first :bounding-period)
          :source-id source-id
          :ring-index ring-index
          :ring-size (count scale)}
   :scale scale})

(defn load-scale-for-ring!
  [source-id scale ring-index]
  (when (seq scale)
    (runtime/set-scale!
     {:context [(ring-scale-data scale source-id ring-index)]
      :active-scale 0})))

(defn ordinal
  [n]
  (let [mod-100 (mod n 100)]
    (cond
      (<= 11 mod-100 13) (str n "th")
      :else (case (mod n 10)
              1 (str n "st")
              2 (str n "nd")
              3 (str n "rd")
              (str n "th")))))

(defn loaded-scale-status
  [current-source-id]
  (let [{:keys [source-id ring-index ring-size] :as info} @loaded-scale-info]
    (cond
      (and info
           (= source-id current-source-id)
           (number? ring-index)
           (number? ring-size))
      [:span {:style {:color "var(--color-accent)"}}
       (tr :meru-catalog.loaded.in-midi
           {:ordinal (ordinal (inc ring-index))
            :ring (inc ring-index)
            :count ring-size})]

      info
      [:span {:style {:color "var(--color-ink-muted)"}}
       (tr :meru-catalog.loaded.other)]

      :else
      [:span {:style {:color "var(--color-ink-muted)"}}
       (tr :meru-catalog.loaded.none)])))

(defn horogram-source-id
  [series]
  [(:coefs series) (:g series)])

(defn find-series-by-source-id
  [source-id]
  (some (fn [series]
          (when (= source-id (horogram-source-id series))
            series))
        @meru-data))

(defn matching-ring-index
  [scales info]
  (let [ring-index (:ring-index info)
        ring-size (:ring-size info)]
    (or (when (and (integer? ring-index)
                   (some? (get scales ring-index)))
          ring-index)
        (when (some? ring-size)
          (some (fn [[i scale]]
                  (when (= ring-size (count scale)) i))
                (map-indexed vector scales))))))

(defn sync-loaded-ring!
  [series]
  (when (and series (seq (:scales series)))
    (let [info (active-scale-info)
          source-id (horogram-source-id series)]
      (when (and info (= source-id (:source-id info)))
        (when-let [ring-index (matching-ring-index (:scales series) info)]
          (let [scale (get (:scales series) ring-index)]
            (load-scale-for-ring! source-id scale ring-index)))))))

(defn open-horogram! [series]
  (let [clean-series (dissoc series
                             :scales :total-rings :ls-patterns
                             :recurrent-series :largest-ring-size)
        cached (get @converged-horogram-cache
                    (converged-cache-key (:g series)))]
    (if cached
      (let [next-series (merge clean-series cached
                               {:generating? false :color-mode :ls-pattern})]
        (reset! selected-horogram next-series)
        (sync-loaded-ring! next-series))
      (do
        (reset! selected-horogram
                (assoc clean-series
                       :generating? true
                       :color-mode :ls-pattern))
        (js/requestAnimationFrame
         (fn []
           (js/setTimeout
            (fn []
              (let [data (cached-converged-horogram-data (:g series))
                    updated (swap! selected-horogram
                                   (fn [current]
                                     (if (and current
                                              (= (:coefs current)
                                                 (:coefs series)))
                                       (merge current data {:generating? false})
                                       current)))]
                (when (and updated
                           (= (:coefs updated) (:coefs series)))
                  (sync-loaded-ring! updated))))
            0)))))))

(defn open-seeded-horogram!
  [series seed index]
  (let [clean-series (dissoc series
                             :scales :total-rings :ls-patterns
                             :recurrent-series :largest-ring-size)]
    (reset! selected-horogram
            (assoc clean-series
                   :generating? true
                   :color-mode :ls-pattern
                   :recurrent-series {:seed (vec seed)
                                      :index index}))
    (js/requestAnimationFrame
     (fn []
       (js/setTimeout
        (fn []
          (let [result (generate-recurrent-horogram-data series seed index)]
            (if (:error result)
              (open-horogram! series)
              (let [updated (swap! selected-horogram
                                   (fn [current]
                                     (if (and current
                                              (= (:coefs current)
                                                 (:coefs series)))
                                       (merge current result {:generating? false})
                                       current)))]
                (when (and updated
                           (= (:coefs updated) (:coefs series)))
                  (sync-loaded-ring! updated))))))
        0)))))

(defn revert-to-converged-horogram!
  []
  (when-let [series @selected-horogram]
    (let [clean-series (dissoc series
                               :scales :total-rings :ls-patterns
                               :recurrent-series :largest-ring-size)
          cached (get @converged-horogram-cache
                    (converged-cache-key (:g series)))]
      (if cached
        (let [next-series (merge clean-series cached {:generating? false})]
          (reset! selected-horogram next-series)
          (sync-loaded-ring! next-series))
        (do
          (reset! selected-horogram
                  (assoc clean-series :generating? true))
          (js/setTimeout
           (fn []
             (let [data (cached-converged-horogram-data (:g series))
                   updated (swap! selected-horogram
                                  (fn [current]
                                    (if (and current
                                             (= (:coefs current)
                                                (:coefs series)))
                                      (merge current data {:generating? false})
                                      current)))]
               (when (and updated
                          (= (:coefs updated) (:coefs series)))
                 (sync-loaded-ring! updated))))
           0))))))

(declare open-from-url-query! url-sync?)

(defn load-data! []
  (-> (js/fetch "/meru-convergences-1_mos-analysis.edn")
      (.then #(.text %))
      (.then (fn [%]
               (let [merged (search/merge-generated-formulas
                             (vec (:data (edn/read-string %)))
                             (read-generated-formulas))]
                 (reset! generated-formulas (:generated merged))
                 (reset! meru-data (:data merged))
                 (reset! display-data (:data merged))
                 (reset! ready? true)
                (when @url-sync?
                   (js/setTimeout open-from-url-query! 0)))))))

(defn ensure-data!
  [on-ready]
  (if @ready?
    (when on-ready (on-ready))
    (-> (load-data!)
        (.then (fn [_]
                 (when on-ready (on-ready)))))))
(comment

  (->> @meru-data
       (map :coefs)
       frequencies
       vals
       frequencies))
(defn coefs->formula
  [coefs]
  (search/coefs->formula coefs))

(defn find-series-by-formula
  [formula]
  (some (fn [series]
          (when (= formula (coefs->formula (:coefs series)))
            series))
        @meru-data))

(defn loaded-scale-quick-open
  []
  (let [{:keys [source-id ring-index]} @loaded-scale-info
        series (when source-id
                 (find-series-by-source-id source-id))]
    (when series
      [:div {:data-testid "meru-loaded-scale-reopen"
             :style {:display "flex"
                     :align-items "center"
                     :gap 8
                     :flex-wrap "wrap"
                     :margin "0 0 10px"
                     :padding "6px 8px"
                     :font-size "var(--text-xs)"
                     :border "1px solid var(--color-line-soft)"
                     :background-color
                     "color-mix(in srgb, var(--color-theme-selection) 10%, white)"}}
       [:span
        (tr :meru-catalog.loaded.reopen-label
            {:formula (coefs->formula (:coefs series))
             :ring (inc ring-index)})]
       [:button {:type "button"
                 :data-testid "meru-loaded-scale-open"
                 :on-click (fn [_] (open-horogram! series)) :class "ui-button"}
        (tr :meru-catalog.loaded.reopen-button)]])))

(defn open-from-url-query!
  []
  (let [params (js/URLSearchParams. (.-search js/location))
        formula (.get params "formula")
        seed-text (.get params "seed")
        index-text (.get params "index")
        synth-text (.get params "synth")]
    (when (seq synth-text)
      (synth/load-shared-synth-settings! synth-text))
    (when (seq formula)
      (when-let [series (find-series-by-formula formula)]
        (let [seed-result (when (seq seed-text)
                            (parse-seed-text seed-text))
              index-result (if (seq index-text)
                             (parse-start-index index-text)
                             {:index 0})
              max-lag (coefs-max-lag (:coefs series))
              seed-valid? (and seed-result
                               (not (:error seed-result))
                               max-lag
                               (>= (count (:seed seed-result)) max-lag))
              index-valid? (and index-result
                                (not (:error index-result)))]
          (if (and seed-valid? index-valid?)
            (open-seeded-horogram! series
                                   (:seed seed-result)
                                   (:index index-result))
            (open-horogram! series)))))))

(defn formula-share-url
  "Build a share URL for the series. With :include-synth? true, the current
  synth/effect settings are embedded as base64-encoded EDN; with false, any
  existing synth parameter is removed. Calls without options preserve an
  existing synth parameter."
  ([series]
   (formula-share-url series {}))
  ([series {:keys [include-synth?] :as options}]
   (let [params (js/URLSearchParams. (.-search js/location))
         coefs (:coefs series)
         seed (get-in series [:recurrent-series :seed])
         index (get-in series [:recurrent-series :index])]
     (.delete params "lang")
     (if coefs
       (do
         (.set params "formula" (coefs->formula coefs))
         (if (seq seed)
           (do
             (.set params "seed" (seed->text seed))
             (.set params "index" (str (or index 0))))
           (do
             (.delete params "seed")
             (.delete params "index"))))
       (do
         (.delete params "formula")
         (.delete params "seed")
         (.delete params "index")))
     (when (contains? options :include-synth?)
       (if include-synth?
         (.set params "synth"
               (synth/encoded-synth-settings-for-share))
         (.delete params "synth")))
     (let [query (.toString params)]
       (str (.-origin js/location)
            (.-pathname js/location)
            (when (seq query) (str "?" query))
            (.-hash js/location))))))

(defn sync-url-to-series!
  [series]
  (let [target (formula-share-url series)]
    (when (not= target (.-href js/location))
      (.replaceState js/history (.-state js/history) "" target))))

(defonce url-sync? (r/atom false))

(defn set-url-sync!
  "Enable or disable updating the browser URL when a horogram is shown.
  This app's Meru catalog route enables it; other hosts can leave it off."
  [enabled?]
  (reset! url-sync? (boolean enabled?)))

(add-watch selected-horogram ::sync-url
  (fn [_ _ _ series]
    (when @url-sync?
      (sync-url-to-series! series))))

(defn share-formula-button
  [series]
  (let [status (r/atom nil)
        share-open? (r/atom false)
        include-synth? (r/atom false)]
    (fn [series]
      (let [label (case @status
                    "copied" (tr :meru-catalog.share.copied)
                    (tr :meru-catalog.share.button))
            copy-url! (fn [include-synth?]
                        (let [url (formula-share-url series
                                                     {:include-synth? include-synth?})
                              clipboard (when (exists? js/navigator)
                                          (.-clipboard js/navigator))
                              fallback (fn []
                                         (reset! share-open? false)
                                         (reset! status nil)
                                         (js/prompt (tr :meru-catalog.share.copy-prompt) url))]
                          (if clipboard
                            (-> (.writeText clipboard url)
                                (.then (fn [_]
                                         (reset! share-open? false)
                                         (reset! status "copied")
                                         (js/setTimeout
                                          (fn [] (reset! status nil))
                                          2000)))
                                (.catch (fn [_] (fallback))))
                            (fallback))))]
        [:span {:style {:display "inline-flex"
                        :align-items "center"}}
         [:button {:type "button"
                   :aria-label (tr :meru-catalog.share.aria)
                   :title (tr :meru-catalog.share.title-attr)
                   :style {:font-size "var(--text-xs)"}
                   :on-click (fn [event]
                               (.stopPropagation event)
                               (reset! status nil)
                               (reset! include-synth? false)
                               (reset! share-open? true)) :class "ui-button"}
          label]
         [modal/modal
          {:open? @share-open?
           :close-fn (fn [] (reset! share-open? false))
           :max-width "460px"
           :z-index 1200
           :stop-propagation? true
           :children
           (when @share-open?
             [:div
              [:h3 {:style {:margin-top 0}} (tr :meru-catalog.share.title)]
              [:p (tr :meru-catalog.share.include-question)]
              [:label {:style {:display "flex"
                               :align-items "center"
                               :gap 8
                               :margin-bottom 8}}
               [:input {:type "checkbox"
                        :checked @include-synth?
                        :on-change (fn [event]
                                     (reset! include-synth?
                                             (.. event -target -checked))) :class "ui-check"}]
               (tr :meru-catalog.share.include-label)]
              [:p {:style {:margin "0 0 12px"
                           :font-size "var(--text-xs)"
                           :color "var(--color-ink-muted)"}}
               (tr :meru-catalog.share.include-help)]
              [:div {:style {:display "flex"
                             :justify-content "flex-end"
                             :gap 8}}
               [:button {:type "button"
                         :on-click (fn [event]
                                     (.stopPropagation event)
                                     (copy-url! @include-synth?)) :class "ui-button"}
                (tr :meru-catalog.share.copy-link)]
               [:button {:type "button"
                         :on-click (fn [event]
                                     (.stopPropagation event)
                                     (reset! share-open? false)) :class "ui-button"}
                (tr :meru-catalog.share.cancel)]]])}]]))))

(defn favorite-toggle-button
  [formula]
  (let [is-favorite? (favorite? formula)]
    [:button {:type "button"
              :aria-label (if is-favorite?
                            (tr :meru-catalog.favorite.remove)
                            (tr :meru-catalog.favorite.add))
              :title (if is-favorite?
                       (tr :meru-catalog.favorite.remove)
                       (tr :meru-catalog.favorite.add))
              :on-click (fn [event]
                          (.stopPropagation event)
                          (toggle-favorite! formula))
              :style {:background "none"
                      :border "none"
                      :padding 0
                      :cursor "pointer"
                      :display "inline-flex"
                      :align-items "center"
                      :line-height 0} :class "ui-button"}
     [heart-icon {:size 20
                  :filled? is-favorite?
                  :color heart-color}]]))

(defn formula-favorite-heart
  [formula]
  (when (favorite? formula)
    [:span {:aria-hidden "true"
            :style {:display "inline-flex"
                    :align-items "center"}}
     [heart-icon {:size 14
                  :filled? true
                  :color heart-color}]]))

(defn formula-comments
  [formula]
  (let [text (get @comments formula "")]
    [:div {:style {:margin-top 16
                   :border-top "1px solid var(--color-line-soft)"
                   :padding-top 12}}
     [:h4 {:style {:margin "0 0 6px"}} (tr :meru-catalog.comments.title)]
     [:textarea {:value text
                 :rows 3
                 :placeholder (tr :meru-catalog.comments.placeholder)
                 :aria-label (tr :meru-catalog.comments.aria)
                 :style {:width "100%"
                         :box-sizing "border-box"
                         :font-family "inherit"
                         :font-size "var(--text-xs)"}
                 :on-change (fn [event]
                              (set-comment!
                               formula
                               (.. event -target -value))) :class "ui-textarea w-auto"}]
     [:div {:style {:margin-top 6
                    :font-size "var(--text-xs)"
                    :color "var(--color-ink-muted)"}}
      (tr :meru-catalog.comments.storage-note)]]))

(defn formula-synth-links
  [formula]
  (let [saving? (r/atom false)]
    (fn [formula]
      (let [is-favorite? (favorite? formula)
            linked (synth/presets-for-formula formula)
            matches (remove :system? (synth/matching-presets))
            unlinked-matches (remove (fn [preset]
                                       (some #{formula} (:formulas preset)))
                                     matches)]
        (when (or is-favorite? (seq linked))
          [:div {:style {:margin "0 0 12px"
                         :padding-bottom 12
                         :border-bottom "1px solid var(--color-line-soft)"}}
           [:h4 {:style {:margin "0 0 4px" :font-size "var(--text-sm)"}}
            (tr :meru-catalog.synth.title)]
           (if (seq linked)
             [:div
              (for [preset linked]
                ^{:key (:id preset)}
                [synth/preset-row {:preset preset
                                  :formula formula
                                  :allow-delete? true
                                  :allow-unlink? true}])]
             [:p {:style {:margin "0 0 6px"
                          :font-size "var(--text-xs)"
                          :color "var(--color-ink-muted)"}}
              (tr :meru-catalog.synth.none)])
           (if is-favorite?
             (cond
               (seq unlinked-matches)
               [:div
                [:div {:style {:margin "0 0 4px" :font-size "var(--text-xs)"}}
                 (tr :meru-catalog.synth.link-current)]
                (for [preset unlinked-matches]
                  ^{:key (:id preset)}
                  [:button {:type "button"
                            :style {:margin-right 4}
                            :on-click (fn [event]
                                        (.stopPropagation event)
                                        (synth/link-preset-to-formula!
                                         (:id preset) formula)) :class "ui-button"}
                   (tr :meru-catalog.synth.link-preset {:name (:name preset)})])]

               (seq matches)
               [:p {:style {:margin "0 0 6px"
                            :font-size "var(--text-xs)"
                            :color "var(--color-ink-muted)"}}
                (tr :meru-catalog.synth.current-linked)]

               :else
               [:div
                (when-not @saving?
                  [:button {:type "button"
                            :on-click (fn [event]
                                        (.stopPropagation event)
                                        (reset! saving? true)) :class "ui-button"}
                   (tr :meru-catalog.synth.save-and-link)])
                (when @saving?
                  [synth/preset-details-form
                   {:default-name (synth/default-preset-name)
                    :submit-label (tr :meru-catalog.synth.save-link-submit)
                    :on-submit (fn [{:keys [name tags]}]
                                 (let [preset (synth/save-preset! name tags)]
                                   (if (:error preset)
                                     preset
                                     (do
                                       (synth/link-preset-to-formula!
                                        (:id preset) formula)
                                       (reset! saving? false)
                                       preset))))
                    :on-cancel (fn []
                                 (reset! saving? false))}])])
             [:p {:style {:margin "0 0 6px"
                          :font-size "var(--text-xs)"
                          :color "var(--color-ink-muted)"}}
              (tr :meru-catalog.synth.favorite-help)])])))))

(defn data-view [data]
  (let [fd @filter-data
        loaded-source-id (some-> @loaded-scale-info :source-id)]
    (map
     (fn [{:keys [coefs g mos/analysis] :as series}]
       [:div {:key (str coefs)
              :style {:background-color (when (= loaded-source-id [coefs g])
                                          "color-mix(in srgb, var(--color-theme-selection) 14%, white)")}}
        [:div {:style {:display "flex"
                       :align-items "center"
                       :gap 6
                       :color "var(--color-accent)"}}
         (coefs->formula coefs)
         [formula-favorite-heart (coefs->formula coefs)]]
        [:div {:style {:display "flex"
                       :gap 16
                       :border-top "1px solid var(--color-line)"}}
         [:div {:style {:display "flex"
                        :align-items "center"
                        :gap 8
                        :flex-shrink 0}}
          [:button {:type "button"
                    :title (tr :meru-catalog.show-horogram)
                    :aria-label (tr :meru-catalog.show-horogram)
                    :style {:background "none"
                            :border "none"
                            :padding 0
                            :cursor "pointer"
                            :display "inline-flex"
                            :align-items "center"}
                    :on-click (fn [_] (open-horogram! series)) :class "ui-button"}
           [horogram-icon]]
          [:span {:class "ui-link"
                  :style {:cursor "pointer"}
                  :title (tr :meru-catalog.click-show-horogram)
                  :on-click (fn [_] (open-horogram! series))}
           (str (round2 4 g) "...") [:br]
           (str (round2 2 (conv/ratio->cents g)) "c")]]
         (->> analysis
              (remove #(and (:size fd) (:only-this-size? fd)
                            (not= (:size %) (:size fd))))
              (map
               (fn [{:keys [Ls Ls-diff size]}]
                 [:span
                  {:key Ls
                   :style {:flex-shrink 0
                           :color (when (= size (fd :size)) "var(--color-danger)")
                           :text-decoration (when (= size (fd :size)) "underline")
                           :background-color (when (< Ls-diff 15) "color-mix(in srgb, var(--color-theme-control) 14%, white)")}}
                  [:span {:style {:text-wrap "nowrap"}}
                  [:span {:style {:background-color
                                  "color-mix(in srgb, var(--color-theme-control) 18%, transparent)"}} size]
                   " " Ls]
                  [:br]
                  [:small "L:s "] Ls-diff "c  "])))]])
     data)))

(def ratio->cents* (memoize conv/ratio->cents))

(defn add-generated-formula!
  [formula]
  (swap! meru-data (fn [data] (conj (vec data) formula)))
  (swap! generated-formulas conj formula)
  (write-generated-formulas!))

(defn update-search-results!
  [results message]
  (let [favorites-only? (:favorites-only? @filter-data)
        results (if favorites-only?
                  (let [favorite-formulas @favorites]
                    (filter (fn [series]
                              (contains? favorite-formulas
                                         (coefs->formula (:coefs series))))
                            results))
                  results)]
    (reset! display-data (vec (reverse (sort-by :g results))))
    (reset! display-data-page 0)
    (reset! search-message message)))

(defn search-by-formula!
  []
  (let [parsed (search/parse-formula-fields @filter-data)
        formula-text (when-let [coefs (:coefs parsed)]
                       (search/coefs->formula coefs))]
    (cond
      (:error parsed)
      (update-search-results! [] (:error parsed))

      (:full? parsed)
      ;; TODO: Create formulas from partial A/B/x/y searches in the future.
      (if-let [existing (search/find-exact-formula @meru-data (:coefs parsed))]
        (update-search-results! [existing] nil)
        (let [created (:formula (formula-creation/create-formula-entry (:coefs parsed)))]
          (if created
            (do
              (add-generated-formula! created)
              (update-search-results! [created] nil))
            (update-search-results!
             []
             (tr :meru-catalog.error.no-convergence {:formula formula-text})))))

      :else
      (let [results (search/search-formula @meru-data parsed)]
        (update-search-results!
         results
         (when (empty? results) (tr :meru-catalog.search.no-results)))))))

(defn search-by-filters!
  []
  (let [generator (search/parse-generator-filter @filter-data)]
    (if (:error generator)
      (update-search-results! [] (:error generator))
      (let [results (search/filter-results
                     @meru-data
                     {:generator generator
                      :Ls-pattern (:Ls-pattern @filter-data)
                      :size (:size @filter-data)})]
        (update-search-results!
         results
         (when (empty? results) (tr :meru-catalog.search.no-results)))))))

(defn search-all-with-filters!
  []
  (let [fd @filter-data
        generator (when-not (str/blank?
                             (some-> (:generator-center fd) str str/trim))
                    (search/parse-generator-filter fd))]
    (if (and generator (:error generator))
      (update-search-results! [] (:error generator))
      (let [results (search/filter-results
                     @meru-data
                     {:generator (when (and generator
                                            (not (:error generator)))
                                   generator)
                      :Ls-pattern (:Ls-pattern fd)
                      :size (:size fd)})]
        (update-search-results!
         results
         (when (empty? results) (tr :meru-catalog.search.no-results)))))))

(defn search-by-favorites!
  []
  (let [results (search/favorite-results @meru-data @favorites)]
    (update-search-results!
     results
     (when (empty? results)
       (if (empty? @favorites)
         (tr :meru-catalog.search.no-favorites-yet)
         (tr :meru-catalog.search.no-favorites-found))))))

(defn- favorite-series-data
  []
  (let [favorite-formulas @favorites]
    (filter (fn [series]
              (contains? favorite-formulas
                         (coefs->formula (:coefs series))))
            @meru-data)))

(defn search-favorites-with-filters!
  []
  (let [fd @filter-data
        generator (when-not (str/blank?
                             (some-> (:generator-center fd) str str/trim))
                    (search/parse-generator-filter fd))]
    (if (and generator (:error generator))
      (update-search-results! [] (:error generator))
      (let [results (search/filter-results
                     (favorite-series-data)
                     {:generator (when (and generator
                                            (not (:error generator)))
                                   generator)
                      :Ls-pattern (:Ls-pattern fd)
                      :size (:size fd)})]
        (update-search-results!
         results
         (when (empty? results)
           (tr :meru-catalog.search.no-favorites-match)))))))

(defn run-search!
  []
  (case (or (:search-mode @filter-data) :filters)
    :formula (search-by-formula!)
    :favorites (search-by-favorites!)
    (search-by-filters!)))

(defn filters
  ([] (filters {}))
  ([{:keys [hide-search-mode? on-search]}]
  (let [fd @filter-data
        mode (if hide-search-mode?
               :filters
               (or (:search-mode fd) :filters))
        search-fn (or on-search run-search!)
        formula-mode? (= :formula mode)
        filters-mode? (= :filters mode)
        units (or (:generator-units fd) :cents)
        ratio-units? (= units :ratio)
        generator-placeholder (if ratio-units? (tr :meru-catalog.filters.generator-center-ratio-placeholder) (tr :meru-catalog.filters.generator-center-cents-placeholder))
        range-placeholder (if ratio-units? (tr :meru-catalog.filters.generator-range-ratio-placeholder) (tr :meru-catalog.filters.generator-range-cents-placeholder))
        default-range (search/default-generator-range units)
        range-value (or (:generator-range fd) default-range)
        input-style {:width 100}
        number-style {:width 100
                      :font-family "monospace"}
        formula-input-style {:width 52}
        set-filter! (fn [key value]
                      (swap! filter-data assoc key value)
                      (reset! search-message nil))]
    [:div
     (when (:favorites-only? fd)
       [:p {:style {:margin "0 0 8px"
                    :font-size "var(--text-xs)"
                    :color "var(--color-ink-muted)"}}
        (tr :meru-catalog.filters.favorites-only)])
     (when-not hide-search-mode?
       [:div {:style {:display "flex"
                    :gap 12
                    :margin-bottom 8}}
      [:label {:style {:text-wrap "nowrap"}}
       [:input {:type "radio"
                :name "meru-search-mode"
                :checked filters-mode?
                :on-change (fn [_]
                             (swap! filter-data assoc :search-mode :filters)
                             (reset! search-message nil)) :class "ui-check"}]
       (str " " (tr :meru-catalog.filters.mode.filters))]
      [:label {:style {:text-wrap "nowrap"}}
       [:input {:type "radio"
                :name "meru-search-mode"
                :checked (= :favorites mode)
                :on-change (fn [_]
                             (swap! filter-data assoc :search-mode :favorites)
                             (reset! search-message nil)) :class "ui-check"}]
       (str " " (tr :meru-catalog.favorites.title))]
      [:label {:style {:text-wrap "nowrap"}}
       [:input {:type "radio"
                :name "meru-search-mode"
                :checked formula-mode?
                :on-change (fn [_]
                             (swap! filter-data assoc :search-mode :formula)
                             (reset! search-message nil)) :class "ui-check"}]
       (str " " (tr :meru-catalog.filters.mode.formula))]])

     (when-not hide-search-mode?
       [:div {:style {:display "flex"
                    :align-items "center"
                    :gap 6
                    :flex-wrap "wrap"
                    :margin-bottom 8
                    :opacity (if formula-mode? 1 0.55)}}
      [:span "Hn = "]
      [:label "A "
       [:input {:style formula-input-style
                :type "number"
                :step 1
                :aria-label (tr :meru-catalog.formula.a-aria)
                :value (or (:formula-a fd) "")
                :disabled (not formula-mode?)
                :on-change (fn [e]
                             (set-filter! :formula-a
                                          (some-> e .-target .-value))) :class "ui-input w-auto"}]]
      [:span "Hn-"]
      [:label "x "
       [:input {:style formula-input-style
                :type "number"
                :step 1
                :min 1
                :aria-label (tr :meru-catalog.formula.x-aria)
                :value (or (:formula-x fd) "")
                :disabled (not formula-mode?)
                :on-change (fn [e]
                             (set-filter! :formula-x
                                          (some-> e .-target .-value))) :class "ui-input w-auto"}]]
      [:span "+"]
      [:label "B "
       [:input {:style formula-input-style
                :type "number"
                :step 1
                :aria-label (tr :meru-catalog.formula.b-aria)
                :value (or (:formula-b fd) "")
                :disabled (not formula-mode?)
                :on-change (fn [e]
                             (set-filter! :formula-b
                                          (some-> e .-target .-value))) :class "ui-input w-auto"}]]
      [:span "Hn-"]
      [:label "y "
       [:input {:style formula-input-style
                :type "number"
                :step 1
                :min 1
                :aria-label (tr :meru-catalog.formula.y-aria)
                :value (or (:formula-y fd) "")
                :disabled (not formula-mode?)
                :on-change (fn [e]
                             (set-filter! :formula-y
                                          (some-> e .-target .-value))) :class "ui-input w-auto"}]]
      [:span {:style {:font-size "var(--text-xs)"
                      :color "var(--color-ink-muted)"}}
       (tr :meru-catalog.formula.optional)]])

     [:div {:style {:display "flex"
                    :align-items "center"
                    :gap 6
                    :flex-wrap "wrap"
                    :margin-bottom 8
                    :opacity (if filters-mode? 1 0.55)}}
      [:span (tr :meru-catalog.filters.generator-label)]
      [:input {:style number-style
               :type (if ratio-units? "text" "number")
               :step (when-not ratio-units? "any")
               :inputMode (if ratio-units? "text" "decimal")
               :placeholder generator-placeholder
               :aria-label (tr :meru-catalog.filters.generator-center-aria)
               :value (or (:generator-center fd) "")
               :disabled (not filters-mode?)
               :on-change (fn [e]
                            (set-filter! :generator-center
                                         (some-> e .-target .-value))) :class "ui-input w-auto"}]
      [:span "±"]
      [:input {:style number-style
               :type (if ratio-units? "text" "number")
               :step (when-not ratio-units? "any")
               :inputMode (if ratio-units? "text" "decimal")
               :placeholder range-placeholder
               :aria-label (tr :meru-catalog.filters.generator-range-aria)
               :value range-value
               :disabled (not filters-mode?)
               :on-change (fn [e]
                            (set-filter! :generator-range
                                         (some-> e .-target .-value))) :class "ui-input w-auto"}]
      [:select {:aria-label (tr :meru-catalog.filters.generator-units-aria)
                :value (name units)
                :disabled (not filters-mode?)
                :on-change (fn [e]
                             (set-filter! :generator-units
                                          (keyword (some-> e .-target .-value)))) :class "ui-select w-auto"}
       [:option {:value "cents"} (tr :meru-catalog.filters.units.cents)]
       [:option {:value "ratio"} (tr :meru-catalog.filters.units.ratio)]]
      (when-let [preview (search/generator-preview fd)]
        [:span {:style {:font-size "var(--text-xs)"
                        :color "var(--color-ink-muted)"
                        :font-family "monospace"}
                :aria-live "polite"}
         preview])]

     [:div {:style {:display "flex"
                    :align-items "flex-start"
                    :gap 6
                    :flex-wrap "wrap"
                    :opacity (if filters-mode? 1 0.55)}}
      [:input {:style input-style
               :type "text"
               :placeholder (tr :meru-catalog.filters.ls-pattern)
               :aria-label (tr :meru-catalog.filters.ls-pattern)
               :value (:Ls-pattern fd)
               :disabled (not filters-mode?)
               :on-change (fn [e]
                            (let [val (some-> e .-target .-value)]
                              (set-filter! :Ls-pattern
                                           (if-not (empty? val) val nil)))) :class "ui-input w-auto"}]

      [:span {:style {:display "inline-flex"
                      :flex-direction "column"}}
       [:input {:style input-style
                :type "text"
                :placeholder (tr :meru-catalog.filters.size)
                :aria-label (tr :meru-catalog.filters.size)
                :value (:size fd)
                :disabled (not filters-mode?)
                :on-change (fn [e]
                             (let [val (some-> e .-target .-value)]
                               (set-filter! :size
                                            (if-not (empty? val)
                                              (js/Number val)
                                              nil)))) :class "ui-input w-auto"}]
       [:label {:style {:width 100
                        :text-wrap "nowrap"}}
        [:input {:type "checkbox"
                 :checked (:only-this-size? fd)
                 :disabled (not filters-mode?)
                 :on-change (fn [e]
                              (set-filter! :only-this-size?
                                           (some-> e .-target .-checked))) :class "ui-check"}]
        (tr :meru-catalog.filters.only-size)]]]

     [:button {:type "button"
               :on-click (fn [_] (search-fn)) :class "ui-button"}
      (tr :meru-catalog.filters.search)]])))

(defn favorite-entries
  []
  (let [series-by-formula (into {}
                                (map (fn [series]
                                       [(coefs->formula (:coefs series)) series]))
                                @meru-data)
        entries (map (fn [formula]
                       (let [series (get series-by-formula formula)
                             generator (:g series)]
                         {:formula formula
                          :generator generator
                          :generator_cents (when (some? generator)
                                             (round2 3 (ratio->cents* generator)))
                          :comments (get @comments formula "")
                          :saved-seeds
                          (mapv (fn [{:keys [seed index]}]
                                  {:seed seed :index index})
                                (seed-favorites-for-formula formula))}))
                     @favorites)
        groups (group-by #(some? (:generator %)) entries)]
    (vec (concat (sort-by :generator (get groups true []))
                 (sort-by :formula (get groups false []))))))

(defn csv-field
  [value]
  (let [text (if (nil? value) "" (str value))]
    (if (or (str/includes? text ",")
            (str/includes? text "\"")
            (str/includes? text "\n")
            (str/includes? text "\r"))
      (str "\"" (str/replace text "\"" "\"\"") "\"")
      text)))

(defn favorites->csv
  [entries]
  (let [max-seeds (if (seq entries)
                    (apply max (map (comp count :saved-seeds) entries))
                    0)
        seed-headers (mapcat (fn [i] [(str "seed_" i) (str "index_" i)])
                             (range 1 (inc max-seeds)))
        headers (concat ["formula" "generator" "generator_cents" "comments"]
                        seed-headers)
        rows (map (fn [{:keys [formula generator generator_cents comments
                               saved-seeds]}]
                    (let [seed-columns
                          (mapcat (fn [i]
                                    (let [{:keys [seed index]}
                                          (nth saved-seeds (dec i) nil)]
                                      [(csv-field (when seed (seed->text seed)))
                                       (csv-field index)]))
                                  (range 1 (inc max-seeds)))]
                      (str/join ","
                                (concat [(csv-field formula)
                                         (csv-field generator)
                                         (csv-field generator_cents)
                                         (csv-field comments)]
                                        seed-columns))))
                  entries)]
    (str (str/join "\n" (cons (str/join "," headers) rows)) "\n")))

(defn download-text!
  [filename text mime-type]
  (let [blob (js/Blob. #js [text] #js {:type mime-type})
        url (js/URL.createObjectURL blob)
        link (js/document.createElement "a")]
    (set! (.-href link) url)
    (set! (.-download link) filename)
    (.appendChild js/document.body link)
    (.click link)
    (.removeChild js/document.body link)
    (js/setTimeout (fn [] (js/URL.revokeObjectURL url)) 100)))

(defn favorite-edn-export
  []
  (let [favorites (mapv
                   (fn [entry]
                     (let [linked (->> (synth/presets-for-formula (:formula entry))
                                       (sort-by :name))]
                       (assoc entry :presets (mapv :id linked))))
                   (favorite-entries))
        linked (->> favorites
                    (mapcat (fn [favorite]
                              (synth/presets-for-formula (:formula favorite))))
                    (reduce (fn [acc preset]
                              (assoc acc (:id preset) preset))
                            {})
                    vals
                    (sort-by :name)
                    vec)]
    {:preset/version 1
     :presets (synth/presets-by-id linked)
     :favorites favorites}))

(defn download-favorites!
  [format]
  (let [entries (favorite-entries)]
    (cond
      (= format "json")
      (download-text! "meru-favorites.json"
                      (js/JSON.stringify (clj->js entries) nil 2)
                      "application/json")

      (= format "csv")
      (download-text! "meru-favorites.csv"
                      (favorites->csv entries)
                      "text/csv")

      :else
      (download-text! "meru-favorites.edn"
                      (str (pr-str (favorite-edn-export)) "\n")
                      "application/edn"))))

(defn favorites-download
  []
  (let [format @favorites-download-format
        favorite-count (count @favorites)]
    [:div {:style {:margin-top 32
                   :padding-top 16
                   :border-top "1px solid var(--color-line-soft)"}}
     [:h3 {:style {:margin "0 0 8px"}} (tr :meru-catalog.favorites.title)]
     [:p {:style {:margin "0 0 8px"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      (tr (if (= 1 favorite-count)
            :meru-catalog.favorites.saved.one
            :meru-catalog.favorites.saved.many)
          {:count favorite-count})]
     [:div {:style {:display "flex"
                    :align-items "center"
                    :gap 8}}
      [:label {:style {:font-size "var(--text-xs)"}}
       (str (tr :meru-catalog.favorites.format) " ")
       [:select {:value format
                 :aria-label (tr :meru-catalog.favorites.format-aria)
                 :on-change (fn [event]
                              (reset! favorites-download-format
                                      (.. event -target -value))) :class "ui-select w-auto"}
        [:option {:value "edn"} "EDN"]
        [:option {:value "json"} "JSON"]
        [:option {:value "csv"} "CSV"]]]
      [:button {:type "button"
                :on-click (fn [_] (download-favorites! format)) :class "ui-button"}
       (tr :meru-catalog.favorites.download)]]
     [:p {:style {:margin "8px 0 0"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      (tr :meru-catalog.favorites.export-help)]]))

(defn paged-data-view
  []
  (let [max-pages (Math/ceil
                    (/ (count @display-data)
                       display-data-page-size))]
    [:div
     (when (seq @display-data)
       [:div
        [:div {:style {:padding-top 16}}]
        [:div [:button
               {:on-click (fn [_]
                            (swap! display-data-page
                                   (comp #(max % 0) dec))) :class "ui-button"}
               "<"]
         [:span (min (inc @display-data-page) max-pages) "/" max-pages]
         [:button
          {:on-click (fn [_]
                       (swap! display-data-page
                              (comp #(min % max-pages)
                                    inc))) :class "ui-button"}
          ">"]]
        [:div {:style {:padding-top 16}}]])
     (data-view (->> @display-data
                     (drop (* @display-data-page
                              display-data-page-size))
                     (take display-data-page-size)))]))

(defn main-loaded []
  [:div
   (filters)
   (when @search-message
     [:p {:style {:margin "0 0 8px"
                  :font-size "var(--text-xs)"
                  :color "var(--color-warning)"}}
      @search-message])
   [paged-data-view]
   [favorites-download]])

(defn draw-horogram-canvas!
  [this]
  (let [{:keys [scales source-id color-mode ls-patterns size visualizer-theme]
         :or {size horogram-size}} (r/props this)]
    (when (seq scales)
      (reset! horogram-visualizer-theme (or visualizer-theme :spectrum))
      (let [colors (themes/visualizer-colors visualizer-theme)
            info @loaded-scale-info
            selected-ring-index (when (and info
                                           (= source-id (:source-id info))
                                           (integer? (:ring-index info)))
                                  (:ring-index info))
            selected? (and (integer? selected-ring-index)
                           (some? (get scales selected-ring-index)))
            base-colors (when (and (not= :fun color-mode)
                                   (seq ls-patterns)
                                   (every? string? ls-patterns))
                          ;; Keep the library's default L/s palette so seeding
                          ;; does not switch the horogram to theme note colors.
                          (horogram/ls-patterns->base-colors
                           {:Ls-patterns ls-patterns}))
            ring-border-colors (when selected?
                                 {selected-ring-index
                                  (:selected-ring colors)})
            label-outline-colors (when selected?
                                   {selected-ring-index
                                    selected-ring-label-outline-color})
            state (horogram/draw-horogram
                   {:id horogram-id
                    :host horogram-host-id
                    :scale-data (mapv (fn [scale]
                                        {:meta {:period (some-> scale
                                                                first
                                                                :bounding-period)}
                                         :scale scale})
                                      scales)
                    :title (tr :meru-catalog.horogram.title)
                    :width size
                    :height size
                    :frame-rate 24
                    :base-cell-colors base-colors
                    :ring-border-colors ring-border-colors
                    :ring-label-outline-colors label-outline-colors
                    :on-click (fn [{:keys [scale-data index]}]
                                ;; The callback's :note data is now
                                ;; {:color :index}; scale loading only needs
                                ;; the ring index and scale data.
                                ;; With :scales, the horogram gives the
                                ;; scale itself as :scale-data. With a
                                ;; scale-data map, unwrap :scale.
                                (when-let [scale* (or (:scale scale-data)
                                                     scale-data)]
                                  (load-scale-for-ring! source-id
                                                        scale*
                                                        index)))})
            applet (q/get-sketch-by-id horogram-host-id)]
        (register-horogram! source-id state)
        ;; Keep the loop enabled for updates, but draw promptly first.
        (when applet
          (q/with-sketch applet (q/redraw)))))))

(def horogram-canvas
  (r/create-class
   {:component-did-mount
    draw-horogram-canvas!
    :component-did-update
    (fn [this old-argv _old-state _snapshot]
      (let [{old-scales :scales
             old-source-id :source-id
             old-color-mode :color-mode
             old-ls-patterns :ls-patterns
             old-visualizer-theme :visualizer-theme} (first old-argv)
            {new-scales :scales
             new-source-id :source-id
             new-color-mode :color-mode
             new-ls-patterns :ls-patterns
             new-size :size
             new-visualizer-theme :visualizer-theme} (r/props this)
            old-size (or (:size (first old-argv)) horogram-size)
            new-size (or new-size horogram-size)]
        (when (or (not= old-source-id new-source-id)
                  (not (identical? old-scales new-scales))
                  (not= old-color-mode new-color-mode)
                  (not (identical? old-ls-patterns new-ls-patterns))
                  (not= old-size new-size)
                  (not= old-visualizer-theme new-visualizer-theme))
          (draw-horogram-canvas! this))))
    :component-will-unmount
    (fn [this]
      (unregister-horogram! (:source-id (r/props this)))
      (horogram/close-horogram! horogram-id))
    :reagent-render
    (fn [props]
      (let [size (or (:size props) horogram-size)]
      [:div {:id horogram-host-id
             :style {:position "relative"
                     :z-index 1
                     :width size
                     :height size}}]))}))

(defn horogram-loader []
  [:div {:style {:position "absolute"
                 :top 0
                 :left 0
                 :width "100%"
                 :height "100%"
                 :display "flex"
                 :flex-direction "column"
                 :align-items "center"
                 :justify-content "center"
                 :pointer-events "none"
                 :z-index 0}}
   [:style "@keyframes meru-horogram-spin { to { transform: rotate(360deg); } }"]
   [:div {:style {:width 32
                  :height 32
                  :border "4px solid var(--color-line-soft)"
                  :border-top-color "var(--color-theme-control)"
                  :border-radius "50%"
                  :animation "meru-horogram-spin 1s linear infinite"}}]
   [:p {:style {:margin-top 12
                :color "var(--color-ink-muted)"}}
    (tr :meru-catalog.horogram.loading)]])

(defn horogram-area
  [{:keys [scales source-id color-mode ls-patterns size]
    :or {size horogram-size}}]
  (let [visualizer-theme @(rf/subscribe [:theme/visualizer])]
    [:div {:style {:position "relative"
                   :width size
                   :height size}}
     [horogram-loader]
     (when (seq scales)
       [horogram-canvas {:key (str source-id "-" size)
                         :scales scales
                         :source-id source-id
                         :color-mode color-mode
                         :ls-patterns ls-patterns
                         :size size
                         :visualizer-theme visualizer-theme}])]))

(defn convergence-note
  [{:keys [status index limit message]}]
  (case status
    :computing (tr :meru-catalog.convergence.computing)
    :ready (let [start (max 0 (- index 10))]
             (if (< start index)
               (tr :meru-catalog.convergence.ready-range
                   {:index index :start start})
               (tr :meru-catalog.convergence.ready
                   {:index index})))
    :beyond-limit (tr :meru-catalog.convergence.beyond-limit
                      {:limit limit})
    :error (tr :meru-catalog.convergence.error {:message message})
    nil))

(defn recurrent-series-controls
  [{:keys [series show-extra-controls?]
    :or {show-extra-controls? true}}]
  (let [initial-coefs (:coefs series)
        initial-max-lag (coefs-max-lag initial-coefs)
        formula (when initial-coefs (coefs->formula initial-coefs))
        initial-seed (get-in series [:recurrent-series :seed])
        seed-input (r/atom (if initial-seed
                             (seed->text initial-seed)
                             (seed->text (default-recurrent-seed initial-coefs))))
        index-input (r/atom (str (or (get-in series [:recurrent-series :index])
                                     0)))
        error (r/atom nil)
        generating? (r/atom false)
        convergence (r/atom nil)
        convergence-request (r/atom 0)
        convergence-timeout (r/atom nil)
        compute-convergence!
        (fn [seed-text]
          (when-let [timeout @convergence-timeout]
            (js/clearTimeout timeout))
          (reset! convergence-timeout nil)
          (let [{:keys [seed] :as parsed} (parse-seed-text seed-text)
                request-id (swap! convergence-request inc)]
            (if (or (:error parsed)
                    (nil? initial-max-lag)
                    (< (count seed) initial-max-lag))
              (reset! convergence nil)
              (do
                (reset! convergence {:status :computing})
                (js/setTimeout
                 (fn []
                   (when (= request-id @convergence-request)
                     (reset! convergence
                             (cached-convergence-index initial-coefs seed))))
                 0)))))
        schedule-convergence!
        (fn [seed-text]
          (swap! convergence-request inc)
          (when-let [timeout @convergence-timeout]
            (js/clearTimeout timeout))
          (reset! convergence nil)
          (reset! convergence-timeout
                  (js/setTimeout
                   (fn [] (compute-convergence! seed-text))
                   500)))]
    (js/setTimeout
     (fn [] (schedule-convergence! @seed-input))
     0)
    (fn [{:keys [series]}]
      (let [coefs (:coefs series)
            max-lag (coefs-max-lag coefs)
            busy? (or @generating? (:generating? series))
            current-seed-result (parse-seed-text @seed-input)
            current-index-result (parse-start-index @index-input)
            current-seed (:seed current-seed-result)
            current-index (:index current-index-result)
            current-valid? (and formula
                                (not (:error current-seed-result))
                                (not (:error current-index-result))
                                max-lag
                                (>= (count current-seed) max-lag))
            current-favorite? (and current-valid?
                                   (seed-favorite? formula
                                                   current-seed
                                                   current-index))
            saved-configs (when formula
                            (seed-favorites-for-formula formula))
            favorite-label (if current-valid?
                             (if current-favorite?
                               (tr :meru-catalog.recurrent-series.remove-seed-favorite)
                               (tr :meru-catalog.recurrent-series.save-seed))
                             (tr :meru-catalog.recurrent-series.invalid-seed))
            generate!
            (fn [_]
              (when-not busy?
                (let [{:keys [seed] :as seed-result} (parse-seed-text @seed-input)
                      {:keys [index] :as index-result} (parse-start-index @index-input)]
                  (cond
                    (:error seed-result)
                    (reset! error (:error seed-result))

                    (:error index-result)
                    (reset! error (:error index-result))

                    (nil? max-lag)
                    (reset! error (tr :meru-catalog.error.no-coefficients))

                    (< (count seed) max-lag)
                    (reset! error
                            (tr :meru-catalog.error.seed-too-short {:count max-lag}))

                    :else
                    (do
                      (reset! error nil)
                      (reset! generating? true)
                      (js/setTimeout
                       (fn []
                         (let [result (generate-recurrent-horogram-data
                                       series seed index)]
                           (reset! generating? false)
                           (if (:error result)
                             (reset! error (:error result))
                             (let [updated
                                   (swap! selected-horogram
                                          (fn [current]
                                            (if (and current
                                                     (= (:coefs current)
                                                        (:coefs series)))
                                              (merge current result {:generating? false})
                                              current)))]
                               (when (and updated
                                          (= (:coefs updated) (:coefs series)))
                                 (sync-loaded-ring! updated))))))
                       0))))))]
        [:div {:style {:margin "0 0 12px"
                       :padding-bottom 12
                       :border-bottom "1px solid var(--color-line-soft)"}}
         [:h4 {:style {:margin "0 0 4px" :font-size "var(--text-sm)"}}
          (tr :meru-catalog.recurrent-series.title)]
         [:p {:style {:margin "0 0 6px"
                      :font-size "var(--text-xs)"
                      :color "var(--color-ink-muted)"}}
          (tr :meru-catalog.recurrent-series.help {:count (or max-lag 0)})]
         [:div {:style {:display "flex"
                        :align-items "center"
                        :gap 6
                        :margin-bottom 6}}
          [:label {:style {:font-size "var(--text-xs)"}} (tr :meru-catalog.recurrent-series.seed-label)]
          [:input {:type "text"
                   :aria-label (tr :meru-catalog.recurrent-series.seed-label)
                   :value @seed-input
                   :readOnly busy?
                   :placeholder "1, 1, 1"
                   :style {:flex 1
                           :min-width 0}
                   :on-change (fn [event]
                                (let [text (.. event -target -value)]
                                  (reset! seed-input text)
                                  (schedule-convergence! text)))
                   :on-blur (fn [_]
                              (compute-convergence! @seed-input))
                   :on-key-down (fn [event]
                                  (when (= "Enter" (.-key event))
                                    (.preventDefault event)
                                    (generate! event))) :class "ui-input w-auto"}]
          [:button {:type "button"
                    :disabled busy?
                    :on-click (fn [_]
                                (let [text (seed->text
                                            (default-recurrent-seed coefs))]
                                  (reset! seed-input text)
                                  (reset! error nil)
                                  (compute-convergence! text))) :class "ui-button"}
           (tr :meru-catalog.recurrent-series.all-ones)]
          [:button {:type "button"
                    :disabled busy?
                    :on-click (fn [_]
                                (let [text (seed->text (random-recurrent-seed coefs))]
                                  (reset! seed-input text)
                                  (reset! error nil)
                                  (compute-convergence! text))) :class "ui-button"}
           (tr :meru-catalog.recurrent-series.random)]]
         [:div {:style {:display "flex"
                        :align-items "center"
                        :gap 6}}
          [:label {:style {:font-size "var(--text-xs)"}} (tr :meru-catalog.recurrent-series.start-index)]
          [:input {:type "number"
                   :aria-label (tr :meru-catalog.recurrent-series.start-index)
                   :min 0
                   :step 1
                   :value @index-input
                   :readOnly busy?
                   :style {:width 80}
                   :on-change (fn [event]
                                (reset! index-input (.. event -target -value)))
                   :on-key-down (fn [event]
                                  (when (= "Enter" (.-key event))
                                    (.preventDefault event)
                                    (generate! event))) :class "ui-input w-auto"}]
          [:button {:type "button"
                    :disabled busy?
                    :on-click generate! :class "ui-button"}
           (if @generating? (tr :meru-catalog.recurrent-series.generating) (tr :meru-catalog.recurrent-series.generate))]
          [:button {:type "button"
                    :aria-label favorite-label
                    :title favorite-label
                    :disabled (or busy? (not current-valid?))
                    :on-click (fn [event]
                                (.stopPropagation event)
                                (when current-valid?
                                  (toggle-seed-favorite! formula
                                                         current-seed
                                                         current-index)))
                    :style {:background "none"
                            :border "none"
                            :padding 0
                            :cursor (if (and current-valid? (not busy?))
                                      "pointer"
                                      "default")
                            :display "inline-flex"
                            :align-items "center"
                            :line-height 0
                            :opacity (if current-valid? 1 0.35)} :class "ui-button"}
           [heart-icon {:size 20
                        :filled? current-favorite?
                        :color heart-color}]]]
         (when (and show-extra-controls?
                    (some scale-has-duplicates? (:scales series)))
           [:p {:style {:margin "4px 0 0"
                        :font-size "var(--text-2xs)"
                        :color "var(--color-ink-muted)"}}
            (tr :meru-catalog.recurrent-series.duplicates-warning)])
         (when @convergence
           [:p {:style {:margin "4px 0 0"
                        :font-size "var(--text-2xs)"
                        :color "var(--color-ink-muted)"}}
            (convergence-note @convergence)])
         (when @error
           [:p {:style {:margin "6px 0 0"
                        :font-size "var(--text-xs)"
                        :color "var(--color-danger)"}}
            @error])
         (when show-extra-controls?
           [:div {:style {:margin-top 10
                          :padding-top 8
                          :border-top "1px solid var(--color-surface-muted)"
                          :display "flex"
                          :align-items "center"
                          :gap 12
                          :flex-wrap "wrap"}}
            [:label {:style {:font-size "var(--text-xs)"
                             :display "inline-flex"
                             :align-items "center"
                             :gap 4}}
             [:input {:type "checkbox"
                      :checked (= :fun (:color-mode series))
                      :on-change (fn [event]
                                   (swap! selected-horogram assoc
                                          :color-mode
                                          (if (.. event -target -checked)
                                            :fun
                                            :ls-pattern))) :class "ui-check"}]
             (tr :meru-catalog.recurrent-series.fun-colors)]
            [:span {:style {:font-size "var(--text-2xs)" :color "var(--color-ink-muted)"}}
             (tr :meru-catalog.recurrent-series.default-colors)]])
         (when (:recurrent-series series)
           [:div {:style {:margin-top 6}}
            [:button {:type "button"
                      :disabled busy?
                      :on-click (fn [_]
                                  (revert-to-converged-horogram!)) :class "ui-button"}
             (tr :meru-catalog.recurrent-series.use-converged)]])
         (when (seq saved-configs)
           [:div {:style {:margin-top 8
                          :padding-top 8
                          :border-top "1px solid var(--color-surface-muted)"}}
            [:h5 {:style {:margin "0 0 4px" :font-size "var(--text-xs)"}}
             (tr :meru-catalog.recurrent-series.saved-seeds)]
            (for [{:keys [seed index]} saved-configs]
              ^{:key (str (seed->text seed) "@" index)}
              [:div {:style {:display "flex"
                             :align-items "center"
                             :gap 6
                             :margin-bottom 4}}
               [:span {:style {:flex 1
                               :min-width 0
                               :font-size "var(--text-xs)"
                               :line-height 1.3
                               :word-break "break-word"}}
                (tr :meru-catalog.recurrent-series.saved-seed
                    {:seed (seed->text seed)
                     :index index})]
               [:button {:type "button"
                         :disabled busy?
                         :on-click (fn [event]
                                     (.stopPropagation event)
                                     (let [text (seed->text seed)]
                                       (reset! seed-input text)
                                       (reset! index-input (str index))
                                       (reset! error nil)
                                       (compute-convergence! text)
                                       (generate! event))) :class "ui-button"}
                (tr :meru-catalog.recurrent-series.recall)]
               [:button {:type "button"
                         :on-click (fn [event]
                                     (.stopPropagation event)
                                     (toggle-seed-favorite! formula seed index)) :class "ui-button"}
                (tr :meru-catalog.recurrent-series.remove)]])])
]))))

(defn scl-formula-part
  [formula]
  (-> formula
      (str/replace #"\s+" "")
      (str/replace #"[^A-Za-z0-9._+=\-]" "_")))

(defn scl-seed-hash
  [seed index]
  (let [text (str (seed->text seed) "|" index)
        hash (reduce (fn [h ch]
                       (js/Math.imul (bit-xor h (.charCodeAt ch 0))
                                     16777619))
                     2166136261
                     text)
        unsigned (unsigned-bit-shift-right hash 0)
        hex (.toString unsigned 16)
        padded (str (subs "00000000" (count hex)) hex)]
    (subs padded 0 4)))

(defn scl-export-name
  [{:keys [coefs recurrent-series]} ring-size]
  (let [mode (if recurrent-series "seed" "gen")
        hash (when recurrent-series
               (scl-seed-hash (:seed recurrent-series)
                              (:index recurrent-series)))]
    (str "meru_" (scl-formula-part (coefs->formula coefs))
         "_" ring-size "t_"
         mode
         (when hash (str "_" hash))
         ".scl")))

(defn scl-export-description
  [series ring-index ring-size]
  (let [{:keys [coefs g recurrent-series]} series
        formula (coefs->formula coefs)
        source (if recurrent-series
                 (str "seed [" (seed->text (:seed recurrent-series))
                      "] starting at index " (:index recurrent-series))
                 "converged generator (gen)")
        ring-total (count (:scales series))
        series-numbers (take ring-size
                             (get-in series
                                     [:recurrent-series :series-numbers]))]
    (str "Meru recurrent-series scale for " formula ". "
         "Source: " source ". "
         "Generator g = " (round2 4 g)
         " (" (round2 3 (conv/ratio->cents g)) " cents). "
         "Selected ring " (inc ring-index) " of " ring-total
         " from center (" ring-size " notes)."
         (when (seq series-numbers)
           (str " Series numbers used: "
                (str/join ", " series-numbers)
                " (normalized by the first term, "
                (first series-numbers)
                ", when building the scale).")))))

(defn selected-scl-scale
  [series]
  (let [info @loaded-scale-info
        source-id [(:coefs series) (:g series)]
        ring-index (:ring-index info)]
    (when (and info
               (= source-id (:source-id info))
               (integer? ring-index))
      (when-let [scale (get (:scales series) ring-index)]
        {:series series
         :scale scale
         :ring-index ring-index
         :ring-size (count scale)}))))

(defn download-selected-scl!
  [{:keys [series scale ring-index ring-size]}]
  (let [{:keys [filename content]}
        (scl/make-scl-file
         {:meta {:scl/name (scl-export-name series ring-size)
                 :scl/description (scl-export-description series
                                                          ring-index
                                                          ring-size)}
          :scale scale})]
    (download-text! filename content "text/plain")))

(defn scl-download-control
  [{:keys [series]}]
  (let [{:keys [scale] :as selected} (selected-scl-scale series)]
    [:div {:style {:margin "8px 0"}}
     [:button {:type "button"
               :disabled (nil? scale)
               :title (if scale
                        (tr :meru-catalog.scl.download-title)
                        (tr :meru-catalog.scl.select-first))
               :on-click (fn [_]
                           (when selected
                             (download-selected-scl! selected))) :class "ui-button"}
      (tr :meru-catalog.scl.download)]
     (when-not scale
       [:span {:style {:margin-left 8
                       :font-size "var(--text-xs)"
                       :color "var(--color-ink-muted)"}}
        (tr :meru-catalog.scl.select-ring)])]))

(defn selected-ring-duplicate-warning
  [series]
  (let [selected (selected-scl-scale series)]
    (when (and selected
               (scale-has-duplicates? (:scale selected)))
      [:p {:style {:margin "0 0 8px"
                   :font-size "var(--text-xs)"
                   :font-weight "bold"
                   :color "var(--color-warning)"}}
       (tr :meru-catalog.ring.duplicate-warning)])))

(defn horogram-formula-title
  [{:keys [series show-favorite? show-share?]}]
  (let [formula (when-let [coefs (:coefs series)]
                  (coefs->formula coefs))]
    [:div {:style {:display "flex"
                   :align-items "center"
                   :gap 8}}
     [:h3 {:style {:margin 0}} formula]
     (when show-favorite?
       [favorite-toggle-button formula])
     (when show-share?
       [share-formula-button series])]))

(defn horogram-generator-summary
  [{:keys [g total-rings]}]
  [:span {:style {:font-size "var(--text-sm)"}}
   (format "g = %s...  %s c%s"
           (round2 4 g)
           (round2 2 (conv/ratio->cents g))
           (if total-rings
             (format "  %d MOS" total-rings)
             ""))])

(defn horogram-detail
  [{:keys [series]}]
  (let [{:keys [coefs g scales total-rings generating?
                color-mode ls-patterns]} series
        source-id [coefs g]
        formula (when coefs (coefs->formula coefs))]
    [:div
     [:div {:style {:display "flex"
                    :justify-content "space-between"
                    :align-items "center"
                    :gap 16
                    :margin-bottom 8
                    :padding-right 24}}
      [horogram-formula-title {:series series
                               :show-favorite? true
                               :show-share? true}]
      [horogram-generator-summary series]]
     [:div {:style {:margin "0 0 8px"
                    :font-size "var(--text-xs)"}}
      [loaded-scale-status source-id]]
     ^{:key formula} [formula-synth-links formula]
     [:p {:style {:margin "0 0 8px"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      (tr :meru-catalog.horogram.help)]
     (when (and total-rings (> total-rings horogram-notice-threshold))
       [:p {:style {:margin "0 0 8px"
                    :font-size "var(--text-xs)"
                    :color "var(--color-ink-muted)"}}
        (if (> total-rings max-horogram-rings)
          (tr :meru-catalog.horogram.ring-count-showing
              {:shown max-horogram-rings
               :total total-rings})
          (tr :meru-catalog.horogram.ring-count
              {:total total-rings}))])
     [selected-ring-duplicate-warning series]
     (if (or generating? (seq scales))
       [horogram-area {:scales scales
                       :source-id source-id
                       :color-mode color-mode
                       :ls-patterns ls-patterns}]
       [:p (tr :meru-catalog.horogram.no-mos-scales)])
     [selected-ring-duplicate-warning series]
     [scl-download-control {:series series}]
     ^{:key (str source-id)} [recurrent-series-controls
                              {:series series}]
     [formula-comments formula]]))

(defn horogram-modal
  []
  (let [series @selected-horogram]
    (modal/modal
     {:open? (boolean series)
      :close-fn (fn [] (reset! selected-horogram nil))
      :max-width "640px"
      :children
      (when series
        [horogram-detail {:series series}])})))

(defn main []
  (r/create-class
   {:component-did-mount (fn [] (load-data!))
    :reagent-render
    (fn []
      [:div
       [site-icon/page-heading (tr :meru-catalog.title)]
       [:p (tr :meru-catalog.subtitle)]
       [loaded-scale-quick-open]
       (if-not @ready?
         [:p (tr :meru-catalog.loading)]
         (main-loaded))
       [horogram-modal]])}))
