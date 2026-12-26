(ns wilson-tunings.scale-archive
  (:require
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.walk :as walk]
   [erv.utils.exact :as exact]
   [erv.utils.scale :as scale-utils]
   [reagent.core :as r]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.quick-select :as quick-select]
   [wilson-tunings.runtime :as runtime]
   [wilson-tunings.scale-preview :as scale-preview]
   [wilson-tunings.i18n :refer [tr]]))

(def page-size 10)

(def archive-databases
  [{:id :scala-archive
    :label "Scala Archive"
    :directory-url "/archives/scala-archive-directory.edn"
    :scales-base-url "/archives/scala-archive/"}])

(def current-database (first archive-databases))

(def default-filters
  {:size ""
   :description ""
   :filename ""
   :rational :any})

(defonce archive-directory (r/atom nil))
(defonce directory-loading? (r/atom false))
(defonce directory-error (r/atom nil))
(defonce filters (r/atom default-filters))
(defonce page (r/atom 0))
(defonce scale-cache (r/atom {}))
(defonce scale-promises (r/atom {}))
(defonce scale-errors (r/atom {}))
(defonce selected-filename (r/atom nil))

(defonce mini-size (r/atom ""))
(defonce mini-rational (r/atom :any))
(defonce mini-selected-filename (r/atom nil))
(defonce mini-rotation (r/atom 0))
(defonce mini-rotation-input (r/atom "0"))
(defonce mini-request-token (r/atom 0))

(defn valid-entry?
  [{:keys [filename]}]
  (and (string? filename)
       (not (str/blank? filename))))

(defn- lower-trim
  [value]
  (str/lower-case (str/trim (str (or value "")))))

(defn- parsed-size
  [value]
  (let [text (str/trim (str (or value "")))]
    (when (seq text)
      (let [number (js/Number text)]
        (when (and (not (js/Number.isNaN number))
                   (js/Number.isFinite number))
          number)))))

(defn matches-filters?
  [entry {:keys [size description filename rational]}]
  (let [size-text (str/trim (str (or size "")))
        size-number (parsed-size size-text)
        description-query (lower-trim description)
        filename-query (lower-trim filename)]
    (and
     (or (str/blank? size-text)
         (and (some? size-number)
              (= size-number (:size entry))))
     (or (str/blank? description-query)
         (str/includes? (lower-trim (:description entry)) description-query))
     (or (str/blank? filename-query)
         (str/includes? (lower-trim (:filename entry)) filename-query))
     (or (= rational :any)
         (= rational (boolean (:rational? entry)))))))

(defn filter-entries
  [entries filters*]
  (vec (filter #(matches-filters? % filters*) entries)))

(defn page-count
  [entries]
  (max 1 (int (js/Math.ceil (/ (max 0 (count entries)) page-size)))))

(defn page-index
  [entries requested-page]
  (min (dec (page-count entries))
       (max 0 requested-page)))

(defn page-slice
  [entries index]
  (vec (take page-size (drop (* (max 0 index) page-size) entries))))

(def ^:private exact-number-pattern
  (js/RegExp.
   (.-source #"(^|[^\w.:/-])(-?\d+(?:/-?\d+)?)(?![\w./-])")
   "g"))

(def ^:private exact-value-pattern
  #"-?\d+(?:/-?\d+)?")

(defn- quote-exact-numbers
  "Quote integer and ratio tokens before EDN reading. ClojureScript's reader
  coerces ratio literals to JS numbers, so we preserve them as strings and
  parse them with Erv's exact-ratio helper afterwards."
  [text]
  (.replace text exact-number-pattern "$1\"$2\""))

(defn- exact-value?
  [value]
  (and (string? value)
       (boolean (re-matches exact-value-pattern value))))

(defn- restore-exact-values
  [value]
  (walk/postwalk
   (fn [item]
     (if (exact-value? item)
       (exact/parse-ratio item)
       item))
   value))

(defn- normalize-native-period-ratios
  [scale]
  (if (some (fn [note]
              (let [period (:bounding-period note)]
                (and (some? period)
                     (not (exact/exact? period)))))
            scale)
    (mapv (fn [note]
            (-> note
                (update :bounded-ratio exact/->native)
                (update :bounding-period exact/->native)))
          scale)
    scale))

(defn parse-scale-data
  "Parse an archive .scl.edn file. Exact intervals stay exact when the period is
  exact; a native period normalizes note ratios to native values."
  [text]
  (let [parsed (-> text quote-exact-numbers edn/read-string)
        scale (normalize-native-period-ratios
               (restore-exact-values parsed))]
    (mapv identity scale)))

(defn archive-scale-data
  [entry scale]
  {:meta {:period (:bounding-period (first scale))
          :scale-archive/source (:scale entry)
          :scale-archive/filename (:filename entry)
          :scale-archive/description (:description entry)
          :scale-archive/rational? (:rational? entry)
          :scale-archive/size (:size entry)
          :scale-archive/rotation 0}
   :scale scale})

(defn- scale-url
  [entry]
  (str (:scales-base-url current-database)
       (js/encodeURIComponent (str (:filename entry) ".edn"))))

(defn- ensure-scale!
  [entry]
  (let [filename (:filename entry)]
    (if-let [scale (get @scale-cache filename)]
      (js/Promise.resolve scale)
      (if-let [pending (get @scale-promises filename)]
        pending
        (let [promise (-> (js/fetch (scale-url entry))
                          (.then (fn [response]
                                   (if (.-ok response)
                                     (.text response)
                                     (throw (js/Error.
                                             (tr :scale-archive.error.filename {:filename filename}))))))
                          (.then (fn [text]
                                   (let [scale (parse-scale-data text)]
                                     (swap! scale-cache assoc filename scale)
                                     (swap! scale-errors dissoc filename)
                                     scale)))
                          (.catch (fn [error]
                                    (swap! scale-errors assoc filename
                                           (or (.-message error)
                                               (tr :scale-archive.error.scale)))
                                    nil))
                          (.then (fn [scale]
                                   (swap! scale-promises dissoc filename)
                                   scale)))]
          (swap! scale-promises assoc filename promise)
          promise)))))

(defn- filtered-entries
  []
  (filter-entries (or @archive-directory []) @filters))

(defn- load-page-scales!
  []
  (let [entries (filtered-entries)
        entries* (page-slice entries (page-index entries @page))]
    (doseq [entry entries*]
      (ensure-scale! entry))))

(defn- ensure-directory!
  []
  (when @archive-directory
    (load-page-scales!))
  (when (and (nil? @archive-directory)
             (not @directory-loading?))
    (reset! directory-error nil)
    (reset! directory-loading? true)
    (-> (js/fetch (:directory-url current-database))
        (.then (fn [response]
                 (if (.-ok response)
                   (.text response)
                   (throw (js/Error.
                           (tr :scale-archive.error.directory))))))
        (.then (fn [text]
                 (let [entries (->> (edn/read-string text)
                                    (filter valid-entry?)
                                    vec)]
                   (reset! archive-directory entries)
                   (reset! directory-loading? false)
                   (load-page-scales!))))
        (.catch (fn [error]
                  (reset! directory-loading? false)
                  (reset! directory-error
                          (or (.-message error)
                              (tr :scale-archive.error.directory))))))))

(defn- mini-filter-entries
  []
  (let [size-text (str/trim (str (or @mini-size "")))]
    (if (str/blank? size-text)
      []
      (->> (filter-entries
            (or @archive-directory [])
            {:size size-text
             :description ""
             :filename ""
             :rational @mini-rational})
           (sort-by (fn [entry]
                      (str/lower-case (str (:filename entry)))))
           vec))))

(defn- clear-mini-selection!
  []
  (reset! mini-selected-filename nil)
  (reset! mini-rotation 0)
  (reset! mini-rotation-input "0")
  (swap! mini-request-token inc))

(defn- set-mini-size!
  [value]
  (reset! mini-size value)
  (clear-mini-selection!))

(defn- set-mini-rational!
  [value]
  (reset! mini-rational value)
  (clear-mini-selection!))

(defn- mini-selected-entry
  []
  (some (fn [entry]
          (when (= (:filename entry) @mini-selected-filename)
            entry))
        @archive-directory))

(defn- commit-mini-entry!
  [entry on-commit]
  (let [filename (:filename entry)
        token (swap! mini-request-token inc)]
    (reset! mini-selected-filename filename)
    (reset! mini-rotation 0)
    (reset! mini-rotation-input "0")
    (-> (ensure-scale! entry)
        (.then (fn [scale]
                 (when (and scale
                            (= token @mini-request-token)
                            (= filename @mini-selected-filename))
                   (let [applied? (on-commit
                                   (archive-scale-data entry scale))]
                     (when (false? applied?)
                       (clear-mini-selection!)))))))))

(defn- apply-mini-rotation!
  [rotation on-commit]
  (when-let [entry (mini-selected-entry)]
    (when-let [base-scale (get @scale-cache (:filename entry))]
      (let [note-count (count base-scale)]
        (when (pos? note-count)
          (let [rotation (mod rotation note-count)
                previous-rotation @mini-rotation
                rotated (scale-utils/rotate-scale rotation base-scale)
                scale-data (-> (archive-scale-data entry rotated)
                               (assoc-in [:meta :scale-archive/rotation]
                                         rotation))]
            (swap! mini-request-token inc)
            (reset! mini-rotation rotation)
            (reset! mini-rotation-input (str rotation))
            (when (false? (on-commit scale-data))
              (reset! mini-rotation previous-rotation)
              (reset! mini-rotation-input (str previous-rotation)))))))))

(defn- rotate-mini-scale!
  [delta on-commit]
  (apply-mini-rotation! (+ @mini-rotation delta) on-commit))

(defn- set-mini-rotation-input!
  [value on-commit]
  (reset! mini-rotation-input value)
  (let [text (str/trim (str value))]
    (when (re-matches #"-?\d+" text)
      (let [rotation (js/parseInt text 10)]
        (when (and (not (js/Number.isNaN rotation))
                   (not= rotation @mini-rotation))
          (apply-mini-rotation! rotation on-commit))))))

(defn sync-mini-selection!
  "Mirror a scale chosen elsewhere into the mini archive browser."
  [scale-data]
  (let [meta* (:meta scale-data)
        filename (:scale-archive/filename meta*)]
    (when filename
      (swap! mini-request-token inc)
      (reset! mini-size
              (str (or (:scale-archive/size meta*)
                       (count (:scale scale-data)))))
      (reset! mini-rational :any)
      (reset! mini-selected-filename filename)
      (reset! mini-rotation
              (or (:scale-archive/rotation meta*) 0))
      (reset! mini-rotation-input (str @mini-rotation)))))

(defn- select-entry!
  [entry]
  (reset! selected-filename (:filename entry))
  (-> (ensure-scale! entry)
      (.then (fn [scale]
               (when scale
                 (runtime/set-scale!
                  {:context [(archive-scale-data entry scale)]
                   :active-scale 0}))))))

(defn- set-filter!
  [key value]
  (swap! filters assoc key value)
  (reset! page 0)
  (load-page-scales!))

(defn- reset-filters!
  []
  (reset! filters default-filters)
  (reset! page 0)
  (load-page-scales!))

(defn- set-page!
  [requested-page]
  (let [entries (filtered-entries)]
    (reset! page (page-index entries requested-page))
    (load-page-scales!)))

(defn- ratio-label
  [ratio]
  (if (exact/exact? ratio)
    (exact/exact->string ratio)
    (.toFixed (exact/->native ratio) 6)))

(defn- scale-label
  [scale]
  (str/join ", " (map (comp ratio-label :bounded-ratio) scale)))

(defn- scale-cell
  [entry]
  (let [filename (:filename entry)
        scale (get @scale-cache filename)
        error (get @scale-errors filename)]
    [:div {:style {:font-family "monospace"
                   :font-size "var(--text-2xs)"
                   :line-height 1.4
                   :max-height 150
                   :overflow "auto"
                   :word-break "break-word"}}
     (cond
       scale (scale-label scale)
       error [:span {:style {:color "var(--color-danger)"}}
              (tr :scale-archive.error.scale)
              " "
              [:button {:type "button"
                        :on-click (fn [event]
                                    (.stopPropagation event)
                                    (ensure-scale! entry)) :class "ui-button"}
               (tr :scale-archive.retry)]]
       :else [:span {:style {:color "var(--color-ink-muted)"}} (tr :scale-archive.loading-scale)])]))

(defn- filter-controls
  []
  (let [{:keys [size description filename rational]} @filters]
    [:div {:style {:display "flex"
                   :gap 8
                   :flex-wrap "wrap"
                   :align-items "flex-end"
                   :margin "8px 0 12px"}}
     [:label {:style {:display "flex"
                      :flex-direction "column"
                      :gap 2
                      :font-size "var(--text-xs)"}}
      [:span (tr :scale-archive.filter.size)]
      [:input {:type "number"
               :min 1
               :placeholder (tr :scale-archive.filter.any)
               :value size
               :data-testid "scale-archive-filter-size"
               :style {:width 90}
               :on-change (fn [event]
                            (set-filter! :size (.. event -target -value))) :class "ui-input w-auto"}]]
     [:label {:style {:display "flex"
                      :flex-direction "column"
                      :gap 2
                      :font-size "var(--text-xs)"
                      :flex "1 1 180px"}}
      [:span (tr :scale-archive.filter.description)]
      [:input {:type "text"
               :placeholder (tr :scale-archive.filter.search-descriptions)
               :value description
               :data-testid "scale-archive-filter-description"
               :on-change (fn [event]
                            (set-filter! :description
                                         (.. event -target -value))) :class "ui-input w-auto"}]]
     [:label {:style {:display "flex"
                      :flex-direction "column"
                      :gap 2
                      :font-size "var(--text-xs)"
                      :flex "1 1 180px"}}
      [:span (tr :scale-archive.filter.filename)]
      [:input {:type "text"
               :placeholder (tr :scale-archive.filter.search-filenames)
               :value filename
               :data-testid "scale-archive-filter-filename"
               :on-change (fn [event]
                            (set-filter! :filename
                                         (.. event -target -value))) :class "ui-input w-auto"}]]
     [:label {:style {:display "flex"
                      :flex-direction "column"
                      :gap 2
                      :font-size "var(--text-xs)"}}
      [:span (tr :scale-archive.filter.rational)]
      [:select {:value (case rational
                         :any "any"
                         true "true"
                         false "false")
                :data-testid "scale-archive-filter-rational"
                :on-change (fn [event]
                             (set-filter! :rational
                                          (case (.. event -target -value)
                                            "true" true
                                            "false" false
                                            :any))) :class "ui-select w-auto"}
       [:option {:value "any"} (tr :scale-archive.filter.any)]
       [:option {:value "true"} (tr :scale-archive.filter.rational-value)]
       [:option {:value "false"} (tr :scale-archive.filter.non-rational)]]]
     [:button {:type "button"
               :data-testid "scale-archive-clear-filters"
               :on-click reset-filters! :class "ui-button"}
      (tr :scale-archive.filter.clear)]]))

(defn- pagination
  [current total]
  [:div {:style {:display "flex"
                 :gap 8
                 :align-items "center"
                 :flex-wrap "wrap"
                 :font-size "var(--text-xs)"
                 :margin "8px 0"}}
   [:button {:type "button"
             :aria-label (tr :scale-archive.pagination.previous-aria)
             :disabled (zero? current)
             :on-click (fn [_] (set-page! (dec current))) :class "ui-button"}
    (tr :scale-archive.pagination.previous)]
   [:span (tr :scale-archive.pagination.page
               {:page (inc current) :total total})]
   [:button {:type "button"
             :aria-label (tr :scale-archive.pagination.next-aria)
             :disabled (>= (inc current) total)
             :on-click (fn [_] (set-page! (inc current))) :class "ui-button"}
    (tr :scale-archive.pagination.next)]])

(defn- result-row
  [entry]
  [:tr {:key (:filename entry)
        :data-testid "scale-archive-row"
        :style {:cursor "pointer"}
        :on-click (fn [_] (select-entry! entry))}
   [:td {:style {:vertical-align "top"
                 :padding "6px 8px 6px 0"}}
    (:description entry)]
   [:td {:style {:vertical-align "top"
                 :padding "6px 8px"}}
    [:div (:filename entry)]
    [:div {:style {:font-size "var(--text-2xs)"
                   :color "var(--color-ink-muted)"
                   :margin-top 2}}
     (tr (if (:rational? entry)
           :scale-archive.entry.rational
           :scale-archive.entry.non-rational)
         {:count (:size entry)})]]
   [:td {:style {:vertical-align "top"
                 :padding "6px 8px"}}
    [scale-cell entry]]
   [:td {:style {:vertical-align "top"
                 :padding "6px 0"}}
    [:button {:type "button"
              :aria-label (tr :scale-archive.preview-aria
                               {:filename (:filename entry)})
              :data-testid "scale-archive-open"
              :on-click (fn [event]
                          (.stopPropagation event)
                          (select-entry! entry)) :class "ui-button"}
     (tr :scale-archive.preview)]]])

(defn- results-view
  []
  (let [entries (filtered-entries)
        total (count entries)
        pages (page-count entries)
        current (page-index entries @page)
        rows (page-slice entries current)]
    [:div {:style {:margin-top 8}}
     [:div {:style {:display "flex"
                    :justify-content "space-between"
                    :align-items "flex-start"
                    :gap 8
                    :flex-wrap "wrap"}}
      [:div {:data-testid "scale-archive-count"
             :style {:font-size "var(--text-xs)"
                     :color "var(--color-ink-muted)"}}
       (tr (if (= total 1)
             :scale-archive.count.one
             :scale-archive.count.many)
           {:count total})]
      [pagination current pages]]
     (if (empty? entries)
       [:p (tr :scale-archive.no-match)]
       [:table {:style {:width "100%"
                        :border-collapse "collapse"
                        :font-size "var(--text-xs)"}}
        [:thead
         [:tr
          [:th {:style {:text-align "left"}} (tr :scale-archive.filter.description)]
          [:th {:style {:text-align "left"}} (tr :scale-archive.filter.filename)]
          [:th {:style {:text-align "left"}} (tr :scale-archive.table.scale)]
          [:th]]]
        [:tbody
         (for [entry rows]
           ^{:key (:filename entry)}
           [result-row entry])]])]))

(defn- selected-entry
  []
  (when-let [filename @selected-filename]
    (some (fn [entry]
            (when (= filename (:filename entry))
              entry))
          @archive-directory)))

(defn- detail-view
  [{:keys [on-choose on-test-note]} entry]
  (let [filename (:filename entry)
        scale (get @scale-cache filename)
        error (get @scale-errors filename)
        loading? (contains? @scale-promises filename)]
    [:div {:data-testid "scale-archive-detail"}
     [:button {:type "button"
               :data-testid "scale-archive-back"
               :on-click (fn [_] (reset! selected-filename nil)) :class "ui-button"}
      (tr :scale-archive.back)]
     [:h3 {:style {:margin-bottom 4}} (:description entry)]
     [:div {:style {:font-size "var(--text-xs)"
                    :color "var(--color-ink-muted)"
                    :margin-bottom 8}}
      (tr (if (:rational? entry)
            :scale-archive.detail-meta.rational
            :scale-archive.detail-meta.non-rational)
          {:filename (:filename entry)
           :count (:size entry)})]
     (cond
       error
       [:div
        [:p {:style {:color "var(--color-danger)"}} error]
        [:button {:type "button"
                  :on-click (fn [_] (select-entry! entry)) :class "ui-button"}
         (tr :scale-archive.retry)]]

       scale
       [:div
        [:div {:data-testid "scale-archive-preview"
               :style {:max-height 460
                       :overflow "auto"
                       :margin-bottom 8}}
         [scale-preview/scale-table {:scale scale}]]
        [:p {:style {:margin "4px 0 8px"
                     :font-size "var(--text-xs)"
                     :color "var(--color-ink-muted)"}}
         (tr :scale-archive.loaded-message
             {:test-note (tr :scale-archive.test-note)})]
        [:div {:style {:display "flex"
                       :gap 8
                       :flex-wrap "wrap"}}
         [:button {:type "button"
                   :disabled loading?
                   :on-click (fn [_] (on-test-note)) :class "ui-button"}
          (tr :scale-archive.test-note)]
         [:button {:type "button"
                   :data-testid "scale-archive-use"
                   :on-click (fn [_]
                               (on-choose (archive-scale-data entry scale))) :class "ui-button"}
          (tr :scale-archive.use-scale)]]]

       :else
       [:p (tr :scale-archive.loading-scale)])]))

(defn- picker-content
  [props]
  (let [error @directory-error
        directory @archive-directory
        entry (selected-entry)]
    [:div {:data-testid "scale-archive-picker"}
     [:h2 {:style {:margin-top 0}} (tr :scale-archive.title)]
     [:p {:style {:margin "0 0 8px"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      (tr :scale-archive.source {:source (:label current-database)})]
     (cond
       error
       [:div
        [:p {:style {:color "var(--color-danger)"}} error]
        [:button {:type "button"
                  :on-click (fn [_] (ensure-directory!)) :class "ui-button"}
         (tr :scale-archive.retry)]]

       (nil? directory)
       [:p (tr :scale-archive.loading-archive)]

       entry
       [detail-view props entry]

       :else
       [:div
        [filter-controls]
        [results-view]])]))

(defn- picker-modal
  [props]
  [modal/modal
   {:open? true
    :close-fn (:on-close props)
    :max-width "1000px"
    :z-index 1000
    :children [picker-content props]}])

(defn- start-picker!
  []
  (reset! filters default-filters)
  (reset! page 0)
  (reset! selected-filename nil)
  (ensure-directory!))

(defonce picker-component
  (r/create-class
   {:component-did-mount
    (fn []
      (start-picker!))
    :component-will-unmount
    (fn []
      (reset! selected-filename nil))
    :reagent-render
    (fn [props]
      [picker-modal props])}))

(defn picker
  [props]
  [picker-component props])

(defn- mini-browser-view
  [on-commit]
  (let [entries (mini-filter-entries)
        options (mapv (fn [entry]
                        {:value (:filename entry)
                         :label (:filename entry)
                         :description (:description entry)})
                      entries)
        size-text (str/trim (str (or @mini-size "")))
        selected (mini-selected-entry)
        base-scale (when-let [filename @mini-selected-filename]
                     (get @scale-cache filename))
        directory-ready? (some? @archive-directory)
        placeholder (cond
                      @directory-error (tr :scale-archive.archive-unavailable)
                      (not directory-ready?) (tr :scale-archive.loading-mini-archive)
                      (str/blank? size-text) (tr :scale-archive.enter-size)
                      (empty? entries) (tr :scale-archive.no-matching-scales)
                      :else (tr :scale-archive.choose-scale))]
    [:div {:data-testid "scale-archive-mini"
           :style {:margin-top 8
                   :padding-top 8
                   :border-top "1px solid var(--color-line-soft)"}}
     [:p {:style {:margin "0 0 6px"
                  :font-size "var(--text-2xs)"
                  :color "var(--color-ink-muted)"}}
      (tr :scale-archive.mini-help)]
     [:div {:style {:display "flex"
                    :gap 8
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :margin-bottom 6}}
      [:label {:style {:display "flex"
                       :flex-direction "column"
                       :gap 2
                       :font-size "var(--text-xs)"
                       :flex "1 1 80px"}}
       [:span (tr :scale-archive.filter.size)]
       [:input {:type "number"
                :min 1
                :placeholder (tr :scale-archive.mini.size-placeholder)
                :value @mini-size
                :data-testid "scale-archive-mini-size"
                :style {:width "100%"
                        :box-sizing "border-box"}
                :on-change (fn [event]
                             (set-mini-size! (.. event -target -value))) :class "ui-input w-auto"}]]
      [:label {:style {:display "flex"
                       :flex-direction "column"
                       :gap 2
                       :font-size "var(--text-xs)"
                       :flex "1 1 100px"}}
       [:span (tr :scale-archive.filter.rational)]
       [:select {:value (case @mini-rational
                          :any "any"
                          true "true"
                          false "false")
                 :data-testid "scale-archive-mini-rational"
                 :style {:width "100%"}
                 :on-change (fn [event]
                              (set-mini-rational!
                               (case (.. event -target -value)
                                 "true" true
                                 "false" false
                                 :any))) :class "ui-select w-auto"}
        [:option {:value "any"} (tr :scale-archive.filter.any)]
        [:option {:value "true"} (tr :scale-archive.filter.rational-value)]
        [:option {:value "false"} (tr :scale-archive.filter.non-rational)]]]]
     [quick-select/quick-select
      {:id "editor-scale-archive-mini-select"
       :label (tr :scale-archive.table.scale)
       :value @mini-selected-filename
       :options options
       :placeholder placeholder
       :disabled? (or (not directory-ready?)
                      (str/blank? size-text)
                      (empty? entries))
       :data-testid "scale-archive-mini-select"
       :on-change (fn [value]
                    (when value
                      (when-let [entry (some (fn [entry]
                                               (when (= value
                                                        (:filename entry))
                                                 entry))
                                            entries)]
                        (commit-mini-entry! entry on-commit))))
       :on-left (fn [_] (rotate-mini-scale! -1 on-commit))
       :on-right (fn [_] (rotate-mini-scale! 1 on-commit))}]
     (when-let [error (get @scale-errors @mini-selected-filename)]
       [:p {:style {:margin "4px 0 0"
                    :font-size "var(--text-2xs)"
                    :color "var(--color-danger)"}}
        error])
     (when selected
       [:label {:style {:display "flex"
                        :flex-direction "column"
                        :gap 2
                        :font-size "var(--text-xs)"
                        :margin-top 8}}
        [:span (tr :scale-archive.mini.rotation)]
        [:input {:type "number"
                 :min 0
                 :step 1
                 :value @mini-rotation-input
                 :data-testid "scale-archive-mini-rotation"
                 :disabled (nil? base-scale)
                 :style {:width "100%"
                         :box-sizing "border-box"}
                 :on-change (fn [event]
                              (set-mini-rotation-input!
                               (.. event -target -value)
                               on-commit)) :class "ui-input w-auto"}]])]))

(defn- mini-browser-component
  []
  (r/create-class
   {:component-did-mount
    (fn [_]
      (ensure-directory!)
      (when-let [entry (mini-selected-entry)]
        (ensure-scale! entry)))
    :reagent-render
    (fn [props]
      [mini-browser-view (:on-commit props)])}))

(defonce mini-browser-instance
  (mini-browser-component))

(defn mini-browser
  [props]
  [mini-browser-instance props])
