(ns wilson-tunings.editor.actions
  "Command functions that dispatch editor events or bridge imperative picker callbacks."
  (:require
   [clojure.string :as str]
   [erv.utils.conversions :as conv]
   [erv.utils.scale :as scale-utils]
   [re-frame.core :as rf]
   [wilson-tunings.editor.export :as export]
   [wilson-tunings.editor.fx :as fx]
   [wilson-tunings.editor.generators :as generators]
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.editor.presentation
    :refer
    [generator-rotation cps-selected-summary scale-archive-summary export-description]]
   [wilson-tunings.editor.subs]
   [wilson-tunings.meru-catalog.core :as meru]
   [wilson-tunings.scale-archive :as scale-archive]
   [wilson-tunings.scale-collection-export :as collection-export]
   [wilson-tunings.surge-bridge :as surge-bridge]
   [wilson-tunings.utils :refer [format]]))

(def ^:private editor-state (rf/subscribe [:editor/document]))

(defn switch-tab!
  [id]
  (rf/dispatch [:editor/switch-tab id]))


(defn add-tab!
  []
  (rf/dispatch [:editor/add-tab]))


(defn delete-current-tab!
  []
  (rf/dispatch [:editor/delete-tab]))


(defn load-scale-state!
  [state]
  (rf/dispatch [:editor/load-scale-state state]))


(defn load-session-data!
  [session-data]
  (rf/dispatch [:editor/load-session-data session-data]))


(defn save-scale-entry!
  [name description]
  (rf/dispatch [:editor/save-scale-entry name description]))


(defn save-session-entry!
  [name description]
  (rf/dispatch [:editor/save-session-entry name description]))


(defn delete-scale-entry!
  [entry]
  (rf/dispatch [:editor/delete-scale-entry entry]))


(defn delete-session-entry!
  [entry]
  (rf/dispatch [:editor/delete-session-entry entry]))


(defn load-scale-entry!
  [entry]
  (when (map? (:state entry))
    (load-scale-state! (:state entry))
    (rf/dispatch [:editor/close-scale-explorer])
    (rf/dispatch [:editor/close-scale-save-dialog])
    true))


(defn load-session-entry!
  [entry]
  (load-session-data! entry)
  (rf/dispatch [:editor/close-session-library])
  (rf/dispatch [:editor/close-session-save-dialog])
  true)


(defn stop-generator-preview!
  []
  (rf/dispatch [:editor/stop-generator-preview]))


(defn preview-scale!
  [generator-key scale-data]
  (rf/dispatch [:editor/preview-scale generator-key scale-data]))


(defn open-generator!
  []
  (rf/dispatch [:editor/open-generator]))


(defn open-meru-favorites!
  []
  (rf/dispatch [:editor/open-meru-favorites]))


(defn close-meru-favorites!
  []
  (rf/dispatch [:editor/close-meru-favorites]))


(defn open-scale-archive!
  []
  (stop-generator-preview!)
  (rf/dispatch [:editor/open-scale-archive]))


(defn close-scale-archive!
  []
  (rf/dispatch [:editor/close-scale-archive]))


(defn open-generator-picker!
  []
  (case (:generator-type @editor-state)
    :meru (open-meru-favorites!)
    :scale-archive (open-scale-archive!)
    (open-generator!)))


(defn set-edo-divisions!
  [value]
  (stop-generator-preview!)
  (rf/dispatch [:editor/set-edo-divisions value]))


(defn set-edo-period!
  [value]
  (stop-generator-preview!)
  (rf/dispatch [:editor/set-edo-period value]))


(defn set-ratio-mos-input!
  [key value]
  (stop-generator-preview!)
  (rf/dispatch [:editor/set-ratio-mos-input key value]))


(defn set-ratio-mos-selection!
  [index]
  (stop-generator-preview!)
  (rf/dispatch [:editor/set-ratio-mos-selection index]))


(defn set-extra-generator-input!
  [generator-key field value]
  (stop-generator-preview!)
  (rf/dispatch
   [:editor/set-extra-generator-input generator-key field value]))


(defn set-cross-set-ratio!
  [index value]
  (stop-generator-preview!)
  (rf/dispatch [:editor/set-cross-set-ratio index value]))


(defn add-cross-set!
  []
  (stop-generator-preview!)
  (rf/dispatch [:editor/add-cross-set]))


(defn remove-cross-set!
  [index]
  (stop-generator-preview!)
  (rf/dispatch [:editor/remove-cross-set index]))


(defn toggle-open-item!
  [item]
  (rf/dispatch [:editor/toggle-open-item item]))


(defn open-add-step-modal!
  []
  (when (model/add-step-enabled? @editor-state)
    (rf/dispatch [:editor/open-add-step-modal])))


(defn close-add-step-modal!
  []
  (rf/dispatch [:editor/close-add-step-modal]))


(defn add-step!
  [type]
  (rf/dispatch [:editor/add-step type]))

(defn toggle-step!
  [id]
  (rf/dispatch [:editor/toggle-step id]))


(defn set-step-notes!
  [id notes]
  (rf/dispatch [:editor/set-step-fields id {:notes notes}]))


(defn set-step-degrees!
  [id degrees]
  (rf/dispatch [:editor/set-step-fields id {:degrees degrees}]))


(defn set-step-normalize-mode!
  [id mode]
  (rf/dispatch [:editor/set-step-fields id {:normalize-mode mode}]))


(defn set-step-normalize-degree!
  [id index]
  (rf/dispatch
   [:editor/set-step-fields
    id
    {:normalize-mode :degree
     :normalize-degree index}]))


(defn set-step-normalize-custom!
  [id value]
  (rf/dispatch
   [:editor/set-step-fields
    id
    {:normalize-mode :custom
     :normalize-custom value}]))


(defn set-step-generator!
  [id generator]
  (rf/dispatch [:editor/set-step-generator id generator]))


(defn set-step-pattern!
  [id pattern-index]
  (rf/dispatch [:editor/set-step-pattern id pattern-index]))


(defn set-step-workflow!
  [id workflow]
  (rf/dispatch [:editor/set-step-workflow id workflow]))


(defn set-step-submos-type!
  [id submos-type]
  (rf/dispatch
   [:editor/set-step-fields
    id
    {:submos-type submos-type
     :submos-index nil}]))


(defn set-step-submos-index!
  [id submos-index]
  (rf/dispatch
   [:editor/set-step-fields id {:submos-index submos-index}]))


(defn set-step-marwa-sequence-index!
  [id sequence-index]
  (rf/dispatch
   [:editor/set-step-marwa-sequence-index id sequence-index]))


(defn set-step-marwa-permutation-index!
  [id permutation-index]
  (rf/dispatch
   [:editor/set-step-fields
    id
    {:marwa-permutation-index permutation-index}]))


(defn set-step-remove-unisons!
  [id remove-unisons?]
  (rf/dispatch
   [:editor/set-step-remove-unisons id remove-unisons?]))


(defn set-step-rotation!
  [id rotation]
  (rf/dispatch [:editor/set-step-fields id {:rotation rotation}]))


(defn set-step-degrees-rotation!
  [id rotation]
  (rf/dispatch
   [:editor/set-step-fields id {:degrees-rotation rotation}]))


(defn apply-generator-scale!
  ([scale-data selected]
   (apply-generator-scale! scale-data selected false))
  ([scale-data selected sync-confirm?]
   (if sync-confirm?
     (let [plan (model/generator-application-plan
                 @editor-state scale-data selected)]
       (if (and (:needs-confirm? plan)
                (not (fx/confirm! (:message plan))))
         false
         (do
           (rf/dispatch
            [:editor/apply-generator-scale
             scale-data selected (boolean (:needs-confirm? plan))])
           true)))
     (do
       (rf/dispatch [:editor/apply-generator-scale scale-data selected])
       true))))


(defn set-generator-rotation!
  [rotation]
  (let [state @editor-state
        scale-data (:generator-scale-data state)
        scale (:scale scale-data)
        selected (:selected state)
        note-count (count scale)]
    (when (and selected (pos? note-count))
      (let [current (generator-rotation scale-data)
            target (mod rotation note-count)]
        (when (not= target current)
          (let [delta (mod (- target current) note-count)
                rotated (scale-utils/rotate-scale delta scale)
                scale* (-> scale-data
                           (assoc :scale rotated)
                           (assoc-in [:meta :generator/rotation] target)
                           (assoc-in [:meta :scale-archive/rotation] target)
                           model/normalize-scale-data)]
            (apply-generator-scale! scale* selected)))))))


(defn use-cps-scale!
  [scale-data]
  (apply-generator-scale!
   scale-data
   {:type :cps
    :summary (cps-selected-summary scale-data)}))


(defn use-edo-scale!
  [scale-data]
  (apply-generator-scale!
   scale-data
   {:type :edo
    :summary (tr :editor.summary.edo
                 {:divisions (get-in scale-data [:meta :edo/divisions])
                  :period (get-in scale-data [:meta :edo/period-cents])
                  :count (count (:scale scale-data))})}))


(defn use-ratio-mos-scale!
  [scale-data]
  (let [{:keys [generator period]} (:ratio-mos @editor-state)]
     (apply-generator-scale!
     scale-data
     {:type :ratio-mos
      :summary (tr :editor.summary.ratio-mos
                   {:generator (str/trim (str generator))
                    :period (str/trim (str period))
                    :label (generators/ratio-mos-label scale-data)})})))


(defn use-custom-ratios-scale!
  [scale-data]
  (let [{:keys [ratios period]} (:custom-ratios @editor-state)]
    (apply-generator-scale!
     scale-data
     {:type :custom-ratios
      :summary (tr :editor.summary.custom-ratios
                   {:ratios (str/trim (str ratios))
                    :period (str/trim (str period))
                    :count (count (:scale scale-data))})})))


(defn use-tritriadic-scale!
  [scale-data]
  (let [{:keys [triad-ratios period]} (:tritriadic @editor-state)]
    (apply-generator-scale!
     scale-data
     {:type :tritriadic
      :summary (tr :editor.summary.tritriadic
                   {:ratios (str/trim (str triad-ratios))
                    :period (str/trim (str period))
                    :count (count (:scale scale-data))})})))


(defn use-cross-set-scale!
  [scale-data]
  (let [{:keys [sets period]} (:cross-set @editor-state)]
    (apply-generator-scale!
     scale-data
     {:type :cross-set
      :summary (tr :editor.summary.cross-set
                   {:sets (count sets)
                    :period (str/trim (str period))
                    :count (count (:scale scale-data))})})))


(defn use-diamond-scale!
  [scale-data]
  (let [{:keys [factors period]} (:diamond @editor-state)]
    (apply-generator-scale!
     scale-data
     {:type :diamond
      :summary (tr :editor.summary.diamond
                   {:factors (str/trim (str factors))
                    :period (str/trim (str period))
                    :count (count (:scale scale-data))})})))


(defn use-meru-ring!
  [{:keys [series scale ring-index ring-size]}]
  (let [{:keys [coefs g]} series
        formula (meru/coefs->formula coefs)
        seed (get-in series [:recurrent-series :seed])
        seed-index (get-in series [:recurrent-series :index])
        scale-data (meru/ring-scale-data scale [coefs g] ring-index)
        summary (if seed
                  (tr :editor.summary.meru-seed
                      {:formula formula
                       :ring (inc ring-index)
                       :seed (meru/seed->text seed)
                       :seed-index seed-index
                       :count ring-size})
                  (tr :editor.summary.meru
                      {:formula formula
                       :ring (inc ring-index)
                       :count ring-size}))]
    (apply-generator-scale!
     scale-data
     {:type :meru
      :formula formula
      :ring-index ring-index
      :ring-size ring-size
      :summary summary})))


(defn apply-scale-archive-scale!
  [scale-data]
  (apply-generator-scale!
   scale-data
   {:type :scale-archive
    :filename (get-in scale-data [:meta :scale-archive/filename])
    :summary (scale-archive-summary scale-data)}
   true))


(defn use-scale-archive-scale!
  [scale-data]
  (let [applied? (apply-scale-archive-scale! scale-data)]
    (when applied?
      (scale-archive/sync-mini-selection! scale-data))
    applied?))


(defn commit-scale-archive-scale!
  [scale-data]
  (apply-scale-archive-scale! scale-data))


(defn set-cps-input!
  [key value]
  (stop-generator-preview!)
  (rf/dispatch [:editor/set-cps-input key value]))


(defn close-generator-modal!
  []
  (stop-generator-preview!)
  (rf/dispatch [:editor/close-generator-modal]))


(defn open-export-modal!
  []
  (let [state @editor-state
        scale-data (:scale-data state)
        archive-name (get-in scale-data [:meta :scale-archive/filename])
        degrees (export/kbm-degrees scale-data)]
    (when (seq (:scale scale-data))
      (rf/dispatch
       [:editor/open-export-modal
        {:format :scl
         :name (if (str/blank? archive-name)
                 "scale.scl"
                 archive-name)
         :description (export-description state scale-data)
         :kbm-middle-note "60"
         :kbm-frequency (format "%.6f" (conv/midi->cps 60))
         :kbm-degrees (if degrees
                        (str/join ", " degrees)
                        "")
         :warning nil
         :error nil}]))))


(defn close-export-modal!
  []
  (rf/dispatch [:editor/close-export-modal]))


(defn set-export-field!
  [key value]
  (rf/dispatch [:editor/set-export-field key value]))


(defn export-scale!
  []
  (let [state @editor-state
        tab-ui @(rf/subscribe [:editor/active-ui])
        export-data (:export tab-ui)
        scale-data (:scale-data state)
        format (:format export-data)
        name (export/ensure-scl-name (:name export-data))
        original-content (export/original-archive-content
                          state scale-data format)]
    (if (some? original-content)
      (do
        (rf/dispatch
         [:editor/download-files
          [{:filename name
            :content original-content
            :content-type "text/plain"}]])
        (rf/dispatch [:editor/close-export-modal]))
      (let [warning (export/export-warning scale-data format)]
        (if warning
          (rf/dispatch [:editor/set-export-warning warning])
          (let [kbm-options (when (= format :scl-kbm)
                              (export/parse-kbm-export-options
                               export-data scale-data))]
            (if (string? kbm-options)
              (rf/dispatch [:editor/set-export-error kbm-options])
              (try
                (let [description (str/trim (or (:description export-data) ""))
                      options {:name name
                               :description description}
                      files (case format
                              :scl
                              [(export/make-scl-file scale-data options)]

                              :scl-kbm
                              [(export/make-supertuning-scl-file
                                scale-data options)
                               (export/make-kbm-file
                                scale-data
                                (assoc options
                                       :degrees (:degrees kbm-options)
                                       :middle-note (:middle-note kbm-options)
                                       :frequency (:frequency kbm-options)))])]
                  (rf/dispatch
                   [:editor/download-files
                    (mapv (fn [file]
                            (assoc file :content-type "text/plain"))
                          files)])
                  (rf/dispatch [:editor/close-export-modal]))
                (catch :default error
                  (rf/dispatch
                   [:editor/set-export-error
                    (tr :editor.export.failed
                        {:error (or (.-message error) error)})]))))))))))

(defn- surge-scale-name
  [state scale-data]
  (let [meta* (:meta scale-data)
        raw (or (not-empty (str/trim (str (:name state))))
                (not-empty (get meta* :scale-archive/filename))
                (not-empty (get meta* :scale-archive/id))
                "erv-web-scale")
        safe (-> raw
                 (str/replace #"(?i)\.scl$" "")
                 (str/replace #"[^A-Za-z0-9._-]+" "-")
                 (str/replace #"^[.-]+|[.-]+$" ""))]
    (if (str/blank? safe)
      "erv-web-scale"
      (subs safe 0 (min 80 (count safe))))))

(defn send-scale-to-surge!
  []
  (let [state @editor-state
        scale-data (:scale-data state)]
    (if-not (seq (:scale scale-data))
      (swap! surge-bridge/status assoc
             :state :error
             :message (tr :editor.surge.no-scale))
      (let [degrees (export/kbm-degrees scale-data)
            use-kbm? (some? degrees)
            format (if use-kbm? :scl-kbm :scl)
            warning (export/export-warning scale-data format)
            base-name (surge-scale-name state scale-data)
            options {:name base-name
                     :description (or (export-description state scale-data) "")}]
        (if warning
          (swap! surge-bridge/status assoc
                 :state :error
                 :message warning)
          (try
            (let [scl-file (if use-kbm?
                             (export/make-supertuning-scl-file
                              scale-data options)
                             (export/make-scl-file scale-data options))
                  kbm-file (when use-kbm?
                             (export/make-kbm-file
                              scale-data
                              (assoc options
                                     :degrees degrees
                                     :middle-note 60
                                     :frequency (conv/midi->cps 60))))]
              (surge-bridge/send-scale!
               {:type "load-scale"
                :name base-name
                :scl (:content scl-file)
                :kbm (:content kbm-file)}))
            (catch :default error
              (swap! surge-bridge/status assoc
                     :state :error
                     :message (tr :editor.surge.error
                                  {:message (or (.-message error)
                                                (str error))})))))))))


(defn export-collection-edn!
  [entries]
  (let [data (collection-export/collection-data entries)
        count (count (:scales data))]
    (rf/dispatch
     [:editor/download-files
      [{:filename collection-export/collection-edn-filename
        :content (collection-export/collection-edn entries)
        :content-type "application/edn;charset=utf-8"}]])
    (rf/dispatch
     [:editor/set-collection-export-status
      (if (zero? count)
        (tr :editor.library.export.status.empty)
        (tr (if (= 1 count)
              :editor.library.export.status.edn.one
              :editor.library.export.status.edn.many)
            {:count count}))])))


(defn export-collection-json!
  [entries]
  (let [data (collection-export/collection-data entries)
        count (count (:scales data))]
    (rf/dispatch
     [:editor/download-files
      [{:filename collection-export/collection-json-filename
        :content (collection-export/collection-json entries)
        :content-type "application/json;charset=utf-8"}]])
    (rf/dispatch
     [:editor/set-collection-export-status
      (if (zero? count)
        (tr :editor.library.export.status.empty)
        (tr (if (= 1 count)
              :editor.library.export.status.json.one
              :editor.library.export.status.json.many)
            {:count count}))])))


(defn export-collection-zip!
  [entries]
  (let [{:keys [files skipped bytes]}
        (collection-export/collection-zip entries)]
    (if (empty? files)
      (rf/dispatch
       [:editor/set-collection-export-status
        (tr :editor.library.export.status.zip-none)])
      (do
        (rf/dispatch
         [:editor/download-files
          [{:filename collection-export/collection-zip-filename
            :content bytes
            :content-type "application/zip"}]])
        (let [exported (quot (count files) 2)
              skipped-count (count skipped)
              status-key (cond
                           (zero? skipped-count)
                           (if (= 1 exported)
                             :editor.library.export.status.zip.one
                             :editor.library.export.status.zip.many)
                           (= 1 exported)
                           (if (= 1 skipped-count)
                             :editor.library.export.status.zip.one-skipped-one
                             :editor.library.export.status.zip.one-skipped-many)
                           :else
                           (if (= 1 skipped-count)
                             :editor.library.export.status.zip.many-skipped-one
                             :editor.library.export.status.zip.many-skipped-many))]
          (rf/dispatch
           [:editor/set-collection-export-status
            (tr status-key {:count exported :skipped skipped-count})]))))))


(defn add-normalize-step!
  []
  (rf/dispatch [:editor/add-normalize-step]))


(defn open-scale-save-dialog!
  []
  (rf/dispatch
   [:editor/open-scale-save-dialog
    (or (:description @editor-state) "")]))


(defn submit-scale-save-dialog!
  [dialog library]
  (let [{:keys [description confirm?]} dialog
        name (or (:name @editor-state) "")]
    (cond
      (str/blank? name)
      (rf/dispatch
       [:editor/fail-scale-save (tr :editor.error.scale-name-required)])

      (and (not confirm?)
           (model/entry-by-name library name))
      (rf/dispatch [:editor/confirm-scale-save])

      :else
      (do
        (save-scale-entry! name (or description ""))
        (rf/dispatch [:editor/close-scale-save-dialog])))))


(defn open-session-save-dialog!
  [session]
  (rf/dispatch
   [:editor/open-session-save-dialog
    (or (:session-name session) "")
    (or (:session-description session) "")]))


(defn submit-session-save-dialog!
  [dialog library]
  (let [{:keys [name description confirm?]} dialog]
    (cond
      (str/blank? name)
      (rf/dispatch
       [:editor/fail-session-save (tr :editor.error.session-name-required)])

      (and (not confirm?)
           (model/entry-by-name library name))
      (rf/dispatch [:editor/confirm-session-save])

      :else
      (do
        (save-session-entry! name (or description ""))
        (rf/dispatch [:editor/close-session-save-dialog])))))


(defn toggle-custom-edge!
  [interval checked?]
  (rf/dispatch [:editor/toggle-custom-edge interval checked?]))
