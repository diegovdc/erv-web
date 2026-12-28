(ns wilson-tunings.editor.events
  (:require
   [clojure.string :as str]
   [re-frame.core :as rf]
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.editor.session :as session]
   [wilson-tunings.editor.tabs :as tabs]
   [wilson-tunings.editor.ui :as ui]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.scale-archive :as scale-archive]
   [wilson-tunings.synth :as synth]))

(defn- current-document
  [db]
  (tabs/document db))

(defn- sync-archive-selection!
  [document]
  (when (and (= :scale-archive (:generator-type document))
             (some? (:generator-scale-data document)))
    (scale-archive/sync-mini-selection! (:generator-scale-data document))))

(rf/reg-event-db
 :editor/open-generator
 (fn [db _]
   (ui/assoc-active-ui-in db [:generator-modal-open?] true)))

(rf/reg-event-db
 :editor/open-meru-favorites
 (fn [db _]
   (-> db
       (ui/assoc-active-ui-in [:generator-modal-open?] false)
       (ui/assoc-active-ui-in [:meru-favorites-open?] true))))

(rf/reg-event-fx
 :editor/close-meru-favorites
 (fn [{:keys [db]} _]
   {:db (ui/assoc-active-ui-in db [:meru-favorites-open?] false)
    :fx [[:editor/sync-runtime (current-document db)]]}))

(rf/reg-event-db
 :editor/open-scale-archive
 (fn [db _]
   (-> db
       (ui/assoc-active-ui-in [:generator-modal-open?] false)
       (ui/assoc-active-ui-in [:meru-favorites-open?] false)
       (ui/assoc-active-ui-in [:scale-archive-open?] true))))

(rf/reg-event-fx
 :editor/close-scale-archive
 (fn [{:keys [db]} _]
   {:db (ui/assoc-active-ui-in db [:scale-archive-open?] false)
    :fx [[:editor/sync-runtime (current-document db)]]}))

(rf/reg-event-db
 :editor/toggle-open-item
 (fn [db [_ item]]
   (ui/update-active-ui-in db [:open-item]
                           (fn [current]
                             (when-not (= current item) item)))))

(rf/reg-event-db
 :editor/open-add-step-modal
 (fn [db _]
   (ui/assoc-active-ui-in db [:add-step-modal-open?] true)))

(rf/reg-event-db
 :editor/close-add-step-modal
 (fn [db _]
   (ui/assoc-active-ui-in db [:add-step-modal-open?] false)))

(rf/reg-event-db
 :editor/close-generator-modal
 (fn [db _]
   (ui/assoc-active-ui-in db [:generator-modal-open?] false)))

(rf/reg-event-db
 :editor/open-export-modal
 (fn [db [_ export]]
   (-> db
       (ui/assoc-active-ui-in [:export-modal-open?] true)
       (ui/assoc-active-ui-in [:export] export))))

(rf/reg-event-db
 :editor/close-export-modal
 (fn [db _]
   (ui/assoc-active-ui-in db [:export-modal-open?] false)))

(rf/reg-event-db
 :editor/set-export-field
 (fn [db [_ key value]]
   (-> db
       (ui/assoc-active-ui-in [:export key] value)
       (ui/assoc-active-ui-in [:export :error] nil))))

(rf/reg-event-db
 :editor/set-export-format
 (fn [db [_ format]]
   (-> db
       (ui/assoc-active-ui-in [:export :format] format)
       (ui/assoc-active-ui-in [:export :warning] nil)
       (ui/assoc-active-ui-in [:export :error] nil))))

(rf/reg-event-db
 :editor/set-export-warning
 (fn [db [_ warning]]
   (-> db
       (ui/assoc-active-ui-in [:export :warning] warning)
       (ui/assoc-active-ui-in [:export :error] nil))))

(rf/reg-event-db
 :editor/set-export-error
 (fn [db [_ error]]
   (ui/assoc-active-ui-in db [:export :error] error)))

(rf/reg-event-fx
 :editor/add-normalize-step
 (fn [{:keys [db]} _]
   (let [document (current-document db)]
     (if (model/add-step-enabled? document)
       (let [id (:next-step-id document)
             document* (model/add-step document :normalize-scale)]
         {:db (-> (tabs/put-document db document*)
                  (ui/assoc-active-ui-in [:open-item] id)
                  (ui/assoc-active-ui-in [:add-step-modal-open?] false)
                  (ui/assoc-active-ui-in [:export-modal-open?] false))
          :fx [[:editor/focus-step id]]})
       {:db (ui/assoc-active-ui-in
             db
             [:export :error]
             (tr :editor.error.add-normalization-after-step))}))))

(rf/reg-event-db
 :editor/set-name
 (fn [db [_ name]]
   (tabs/assoc-document-in db [:name] name)))

(rf/reg-event-db
 :editor/set-generator-type
 (fn [db [_ generator-type]]
   (tabs/assoc-document-in db [:generator-type] generator-type)))

(rf/reg-event-db
 :editor/toggle-scale-panel
 (fn [db _]
   (ui/update-active-ui-in db [:scale-panel-open?] not)))

(rf/reg-event-db
 :editor/set-visualizer
 (fn [db [_ visualizer]]
   (tabs/assoc-document-in db [:visualizer] visualizer)))

(rf/reg-event-db
 :editor/set-coords-mode
 (fn [db [_ mode]]
   (tabs/assoc-document-in db [:lattice/coords-mode] mode)))

(rf/reg-event-db
 :editor/set-source-tuning
 (fn [db [_ enabled?]]
   (tabs/assoc-document-in db [:visualizer/source-tuning?] enabled?)))

(rf/reg-event-db
 :editor/set-hide-virtual-node-labels
 (fn [db [_ hidden?]]
   (tabs/assoc-document-in db [:lattice/hide-virtual-node-labels?]
             hidden?)))

(rf/reg-event-db
 :editor/toggle-custom-edge
 (fn [db [_ interval checked?]]
   (tabs/update-document-in db [:lattice/custom-edges]
              (fn [edges]
                (let [edges (or edges #{})]
                  (if checked?
                    (conj edges interval)
                    (disj edges interval)))))))

(rf/reg-event-db
 :editor/close-overlays
 (fn [db _]
   (-> (ui/update-active-ui
        db
        assoc
        :generator-modal-open? false
        :meru-favorites-open? false
        :scale-archive-open? false
        :add-step-modal-open? false
        :export-modal-open? false)
       ui/clear-generator-preview)))

(rf/reg-event-fx
 :editor/stop-generator-preview
 (fn [{:keys [db]} _]
   (let [tab-ui (ui/active-ui db)]
     (if (:generator-preview tab-ui)
       {:db (ui/clear-generator-preview db)
        :fx [[:editor/sync-runtime (current-document db)]]}
       {:db db}))))

(rf/reg-event-fx
 :editor/preview-scale
 (fn [{:keys [db]} [_ generator-key scale-data]]
   {:db (ui/set-generator-preview db generator-key)
    :fx [[:editor/set-runtime-scale
          {:scale-data scale-data
           :state (current-document db)}]]}))

(defn- preview-active?
  [db]
  (some? (:generator-preview (ui/active-ui db))))

(defn- generator-result-event
  [db generator-key outcome]
  (let [db* (-> db
                (tabs/assoc-document-in [generator-key :result]
                                        (:result outcome))
                (tabs/assoc-document-in [generator-key :error]
                                        (:error outcome))
                ui/clear-generator-preview)]
    {:db db*
     :fx (if (preview-active? db)
           [[:editor/sync-runtime (current-document db*)]]
           [])}))

(rf/reg-event-fx
 :editor/generate-edo
 (fn [{:keys [db]} _]
   (generator-result-event db :edo
                           (model/generate-edo (current-document db)))))

(rf/reg-event-fx
 :editor/generate-ratio-mos
 (fn [{:keys [db]} _]
   (let [{:keys [results selected-index error]}
         (model/generate-ratio-mos (current-document db))
         db* (-> db
                 (tabs/assoc-document-in [:ratio-mos :results] results)
                 (tabs/assoc-document-in [:ratio-mos :selected-index]
                                         selected-index)
                 (tabs/assoc-document-in [:ratio-mos :error] error)
                 ui/clear-generator-preview)]
     {:db db*
      :fx (if (preview-active? db)
            [[:editor/sync-runtime (current-document db*)]]
            [])})))

(rf/reg-event-fx
 :editor/generate-custom-ratios
 (fn [{:keys [db]} _]
   (generator-result-event
    db :custom-ratios
    (model/generate-custom-ratios (current-document db)))))

(rf/reg-event-fx
 :editor/generate-tritriadic
 (fn [{:keys [db]} _]
   (generator-result-event
    db :tritriadic
    (model/generate-tritriadic (current-document db)))))

(rf/reg-event-fx
 :editor/generate-cross-set
 (fn [{:keys [db]} _]
   (generator-result-event
    db :cross-set
    (model/generate-cross-set (current-document db)))))

(rf/reg-event-fx
 :editor/generate-diamond
 (fn [{:keys [db]} _]
   (generator-result-event
    db :diamond
    (model/generate-diamond (current-document db)))))

(rf/reg-event-fx
 :editor/generate-cps
 (fn [{:keys [db]} _]
   (generator-result-event
    db :cps
    (model/generate-cps (current-document db)))))

(rf/reg-event-db
 :editor/set-edo-divisions
 (fn [db [_ value]]
   (let [document (current-document db)]
     (-> (tabs/put-document db
                            (-> document
                                (assoc-in [:edo :divisions] value)
                                (assoc-in [:edo :result] nil)
                                (assoc-in [:edo :error] nil)))
         ui/clear-generator-preview))))

(rf/reg-event-db
 :editor/set-edo-period
 (fn [db [_ value]]
   (let [document (current-document db)]
     (-> (tabs/put-document db
                            (-> document
                                (assoc-in [:edo :period] value)
                                (assoc-in [:edo :result] nil)
                                (assoc-in [:edo :error] nil)))
         ui/clear-generator-preview))))

(rf/reg-event-db
 :editor/set-ratio-mos-input
 (fn [db [_ key value]]
   (let [document (current-document db)]
     (-> (tabs/put-document db
                            (-> document
                                (assoc-in [:ratio-mos key] value)
                                (assoc-in [:ratio-mos :results] [])
                                (assoc-in [:ratio-mos :selected-index] nil)
                                (assoc-in [:ratio-mos :error] nil)))
         ui/clear-generator-preview))))

(rf/reg-event-db
 :editor/set-ratio-mos-selection
 (fn [db [_ index]]
   (let [document (current-document db)]
     (-> (tabs/put-document db
                            (-> document
                                (assoc-in [:ratio-mos :selected-index] index)
                                (assoc-in [:ratio-mos :error] nil)))
         ui/clear-generator-preview))))

(rf/reg-event-db
 :editor/set-extra-generator-input
 (fn [db [_ generator-key field value]]
   (let [document (current-document db)]
     (-> (tabs/put-document db
                            (-> document
                                (assoc-in [generator-key field] value)
                                (assoc-in [generator-key :result] nil)
                                (assoc-in [generator-key :error] nil)))
         ui/clear-generator-preview))))

(rf/reg-event-db
 :editor/set-cps-input
 (fn [db [_ key value]]
   (let [document (current-document db)]
     (-> (tabs/put-document db
                            (-> document
                                (assoc-in [:cps key] value)
                                (assoc-in [:cps :result] nil)
                                (assoc-in [:cps :error] nil)))
         ui/clear-generator-preview))))

(rf/reg-event-db
 :editor/set-cross-set-ratio
 (fn [db [_ index value]]
   (let [document (current-document db)]
     (-> (tabs/put-document
          db
          (-> document
              (update-in [:cross-set :sets]
                         (fn [sets]
                           (assoc (vec sets) index value)))
              (assoc-in [:cross-set :result] nil)
              (assoc-in [:cross-set :error] nil)))
         ui/clear-generator-preview))))

(rf/reg-event-fx
 :editor/apply-generator-scale
 (fn [{:keys [db]} [_ scale-data selected confirmed?]]
   (let [plan (model/generator-application-plan
               (current-document db)
               scale-data
               selected
               confirmed?)]
     (if (:needs-confirm? plan)
       {:fx [[:editor/confirm
              {:message (:message plan)
               :on-confirm [:editor/apply-generator-scale
                            scale-data selected true]}]]}
       (let [db* (-> db
                     (tabs/put-document (:next-state plan))
                     (ui/update-active-ui
                      assoc
                      :generator-modal-open? false
                      :meru-favorites-open? false
                      :scale-archive-open? false)
                     ui/clear-generator-preview)
             db* (if (:clear-steps? plan)
                   (ui/assoc-active-ui-in db* [:open-item] :generator)
                   db*)]
         {:db db*
          :fx (if (:sync-runtime? plan)
                [[:editor/set-runtime-scale
                  {:scale-data (:runtime-scale-data plan)
                   :state (current-document db*)}]]
                [])})))))

(rf/reg-event-db
 :editor/add-cross-set
 (fn [db _]
   (let [document (current-document db)]
     (-> (tabs/put-document db
                            (-> document
                                (update-in [:cross-set :sets] #(conj % ""))
                                (assoc-in [:cross-set :result] nil)
                                (assoc-in [:cross-set :error] nil)))
         ui/clear-generator-preview))))

(rf/reg-event-db
 :editor/remove-cross-set
 (fn [db [_ index]]
   (let [document (current-document db)]
     (-> (tabs/put-document
          db
          (-> document
              (update-in [:cross-set :sets]
                         (fn [sets]
                           (vec (concat (take index sets)
                                        (drop (inc index) sets)))))
              (assoc-in [:cross-set :result] nil)
              (assoc-in [:cross-set :error] nil)))
         ui/clear-generator-preview))))

(rf/reg-event-db
 :editor/set-step-fields
 (fn [db [_ id fields]]
   (let [document (current-document db)]
     (tabs/put-document db
               (model/update-step-by-id
                document
                id
                (fn [step]
                  (merge step fields {:error nil})))))))

(rf/reg-event-db
 :editor/add-step
 (fn [db [_ type]]
   (let [document (current-document db)]
     (if (model/add-step-enabled? document)
       (let [id (:next-step-id document)]
         (-> (tabs/put-document db (model/add-step document type))
             (ui/assoc-active-ui-in [:open-item] id)
             (ui/assoc-active-ui-in [:add-step-modal-open?] false)))
       db))))

(rf/reg-event-db
 :editor/set-step-generator
 (fn [db [_ id generator]]
   (let [document (current-document db)]
     (tabs/put-document db
               (model/set-step-generator document id generator)))))

(rf/reg-event-db
 :editor/set-step-pattern
 (fn [db [_ id pattern-index]]
   (let [document (current-document db)]
     (tabs/put-document db
               (model/update-step-by-id
                document
                id
                (fn [step]
                  (model/compute-workflow-data
                   (assoc step
                          :pattern-index pattern-index
                          :error nil))))))))

(rf/reg-event-db
 :editor/set-step-workflow
 (fn [db [_ id workflow]]
   (let [document (current-document db)]
     (tabs/put-document db
               (model/update-step-by-id
                document
                id
                (fn [step]
                  (model/compute-workflow-data
                   (assoc step
                          :workflow workflow
                          :error nil))))))))

(rf/reg-event-db
 :editor/set-step-marwa-sequence-index
 (fn [db [_ id sequence-index]]
   (let [document (current-document db)]
     (tabs/put-document db
               (model/update-step-by-id
                document
                id
                (fn [step]
                  (-> step
                      (assoc :marwa-sequence-index sequence-index
                             :error nil)
                      model/refresh-marwa-permutations)))))))

(rf/reg-event-db
 :editor/set-step-remove-unisons
 (fn [db [_ id remove-unisons?]]
   (let [document (current-document db)]
     (tabs/put-document db
               (model/update-step-by-id
                document
                id
                (fn [step]
                  (-> (assoc step
                             :remove-unisons? remove-unisons?
                             :error nil)
                      model/refresh-marwa-permutations)))))))

(rf/reg-event-fx
 :editor/apply-step
 (fn [{:keys [db]} [_ id confirmed?]]
   (let [document (current-document db)
         plan (model/apply-step-plan document id confirmed?)]
     (cond
       (:error plan)
       {:db (if (:step-exists? plan)
              (tabs/put-document
               db
               (model/update-step-by-id
                document
                id
                (fn [step]
                  (assoc step :error (:error plan)))))
              db)}

       (:needs-confirm? plan)
       {:fx [[:editor/confirm
              {:message (:message plan)
               :on-confirm [:editor/apply-step id true]}]]}

       :else
       {:db (tabs/put-document db (:next-state plan))
        :fx (if (:sync-runtime? plan)
              [[:editor/sync-runtime (:next-state plan)]]
              [])}))))

(rf/reg-event-fx
 :editor/toggle-step
 (fn [{:keys [db]} [_ id]]
   (let [document (current-document db)
         plan (model/toggle-step-plan document id)]
     (cond
       (:error plan)
       {:db (if (:step-exists? plan)
              (tabs/put-document
               db
               (model/update-step-by-id
                document
                id
                (fn [step]
                  (assoc step :error (:error plan)))))
              db)}

       :else
       {:db (tabs/put-document db (:next-state plan))
        :fx (if (:sync-runtime? plan)
              [[:editor/set-runtime-scale
                {:scale-data (:runtime-scale-data plan)
                 :state (:next-state plan)}]]
              [])}))))

(rf/reg-event-fx
 :editor/remove-step
 (fn [{:keys [db]} [_ id confirmed?]]
   (let [document (current-document db)
         open-item (:open-item (ui/active-ui db))
         plan (model/remove-step-plan document id open-item confirmed?)]
     (cond
       (nil? plan)
       {:db db}

       (:needs-confirm? plan)
       {:fx [[:editor/confirm
              {:message (:message plan)
               :on-confirm [:editor/remove-step id true]}]]}

       :else
       (let [db* (-> db
                     (tabs/put-document (:next-state plan))
                     (ui/assoc-active-ui-in [:open-item]
                                            (:open-item plan)))]
         {:db db*
          :fx (if (:sync-runtime? plan)
                [[:editor/set-runtime-scale
                  {:scale-data (:runtime-scale-data plan)
                   :state (:next-state plan)}]]
                [])})))))

(rf/reg-event-db
 :editor/open-share-dialog
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :share-dialog-open?] true)
       (assoc-in [:editor :ui :share-requests] {}))))

(rf/reg-event-db
 :editor/close-share-dialog
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :share-dialog-open?] false)
       (assoc-in [:editor :ui :share-requests] {}))))

(rf/reg-event-db
 :editor/share-request-succeeded
 (fn [db [_ kind token url]]
   (update-in db
              [:editor :ui :share-requests]
              model/share-request-succeeded
              kind
              token
              url)))

(rf/reg-event-db
 :editor/share-request-failed
 (fn [db [_ kind token message]]
   (update-in db
              [:editor :ui :share-requests]
              model/share-request-failed
              kind
              token
              message)))

(def default-scale-explorer-filters
  {:size "" :text "" :rational :any :favorites? false})

(rf/reg-event-db
 :editor/open-scale-explorer
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :scale-library-open?] true)
       (assoc-in [:editor :ui :scale-explorer-filters]
                 default-scale-explorer-filters)
       (assoc-in [:editor :ui :scale-explorer-page] 0)
       (assoc-in [:editor :ui :collection-export-status] nil))))

(rf/reg-event-db
 :editor/close-scale-explorer
 (fn [db _]
   (assoc-in db [:editor :ui :scale-library-open?] false)))

(rf/reg-event-db
 :editor/set-scale-explorer-filter
 (fn [db [_ key value]]
   (let [filters (or (get-in db [:editor :ui :scale-explorer-filters])
                     default-scale-explorer-filters)]
     (-> db
         (assoc-in [:editor :ui :scale-explorer-filters]
                   (assoc filters key value))
         (assoc-in [:editor :ui :scale-explorer-page] 0)))))

(rf/reg-event-db
 :editor/set-scale-explorer-page
 (fn [db [_ page]]
   (assoc-in db [:editor :ui :scale-explorer-page] page)))

(rf/reg-event-db
 :editor/open-session-library
 (fn [db _]
   (assoc-in db [:editor :ui :session-library-open?] true)))

(rf/reg-event-db
 :editor/close-session-library
 (fn [db _]
   (assoc-in db [:editor :ui :session-library-open?] false)))

(rf/reg-event-db
 :editor/set-collection-export-status
 (fn [db [_ status]]
   (assoc-in db [:editor :ui :collection-export-status] status)))

(rf/reg-event-db
 :editor/open-scale-save-dialog
 (fn [db [_ description]]
   (assoc-in db [:editor :ui :scale-save-dialog]
             {:description (or description "")
              :error nil
              :confirm? false})))

(rf/reg-event-db
 :editor/close-scale-save-dialog
 (fn [db _]
   (assoc-in db [:editor :ui :scale-save-dialog] nil)))

(rf/reg-event-db
 :editor/set-scale-save-description
 (fn [db [_ description]]
   (assoc-in db [:editor :ui :scale-save-dialog :description] description)))

(rf/reg-event-db
 :editor/fail-scale-save
 (fn [db [_ message]]
   (-> db
       (assoc-in [:editor :ui :scale-save-dialog :error] message)
       (assoc-in [:editor :ui :scale-save-dialog :confirm?] false))))

(rf/reg-event-db
 :editor/confirm-scale-save
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :scale-save-dialog :confirm?] true)
       (assoc-in [:editor :ui :scale-save-dialog :error] nil))))

(rf/reg-event-db
 :editor/open-session-save-dialog
 (fn [db [_ name description]]
   (assoc-in db [:editor :ui :session-save-dialog]
             {:name (or name "")
              :description (or description "")
              :error nil
              :confirm? false})))

(rf/reg-event-db
 :editor/close-session-save-dialog
 (fn [db _]
   (assoc-in db [:editor :ui :session-save-dialog] nil)))

(rf/reg-event-db
 :editor/set-session-save-name
 (fn [db [_ name]]
   (assoc-in db [:editor :ui :session-save-dialog :name] name)))

(rf/reg-event-db
 :editor/set-session-save-description
 (fn [db [_ description]]
   (assoc-in db [:editor :ui :session-save-dialog :description] description)))

(rf/reg-event-db
 :editor/fail-session-save
 (fn [db [_ message]]
   (-> db
       (assoc-in [:editor :ui :session-save-dialog :error] message)
       (assoc-in [:editor :ui :session-save-dialog :confirm?] false))))

(rf/reg-event-db
 :editor/confirm-session-save
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :session-save-dialog :confirm?] true)
       (assoc-in [:editor :ui :session-save-dialog :error] nil))))

(rf/reg-event-fx
 :editor/load-libraries
 (fn [_ _]
   {:fx [[:editor/read-libraries]]}))

(rf/reg-event-db
 :editor/libraries-loaded
 (fn [db [_ scale-library session-library]]
   (-> db
       (assoc-in [:editor :resources :scale-library] scale-library)
       (assoc-in [:editor :resources :session-library] session-library))))

(rf/reg-event-fx
 :editor/replace-scale-library
 (fn [{:keys [db]} [_ entries]]
   {:db (assoc-in db [:editor :resources :scale-library] entries)
    :fx [[:editor/persist-scale-library entries]]}))

(rf/reg-event-fx
 :editor/replace-session-library
 (fn [{:keys [db]} [_ entries]]
   {:db (assoc-in db [:editor :resources :session-library] entries)
    :fx [[:editor/persist-session-library entries]]}))

(rf/reg-event-fx
 :editor/delete-scale-entry
 (fn [{:keys [db]} [_ entry]]
   (let [entries (model/remove-entry
                  (or (get-in db [:editor :resources :scale-library]) [])
                  (:name entry))]
     {:db (assoc-in db [:editor :resources :scale-library] entries)
      :fx [[:editor/persist-scale-library entries]]})))

(rf/reg-event-fx
 :editor/delete-session-entry
 (fn [{:keys [db]} [_ entry]]
   (let [entries (model/remove-entry
                  (or (get-in db [:editor :resources :session-library]) [])
                  (:name entry))]
     {:db (assoc-in db [:editor :resources :session-library] entries)
      :fx [[:editor/persist-session-library entries]]})))

(defn- current-session
  [db]
  (or (get-in db [:editor :session])
      tabs/initial-session))

(defn- current-tabs
  [db]
  (or (get-in db [:editor :tabs])
      tabs/initial-tabs))

(defn- current-active-tab-id
  [db]
  (get-in db [:editor :active-tab-id]))

(rf/reg-event-fx
 :editor/switch-tab
 (fn [{:keys [db]} [_ id]]
   (let [current-id (current-active-tab-id db)
         result (tabs/switch-tab (current-tabs db)
                                 (current-active-tab-id db)
                                 id)]
     (if result
       (do
         (sync-archive-selection! (:document result))
         {:db (-> db
                  (assoc-in [:editor :active-tab-id] (:active-tab-id result))
                  (ui/clear-generator-preview-for current-id)
                  (ui/clear-generator-preview-for (:active-tab-id result)))
          :fx [[:editor/sync-runtime (:document result)]]})
       {:db db}))))

(rf/reg-event-fx
 :editor/add-tab
 (fn [{:keys [db]} _]
   (let [current-id (current-active-tab-id db)
         result (tabs/add-tab (current-tabs db))]
     {:db (-> db
              (assoc-in [:editor :tabs] (:tabs result))
              (assoc-in [:editor :active-tab-id] (:active-tab-id result))
              (ui/set-tab-ui (:active-tab-id result) ui/initial-tab-ui)
              (ui/clear-generator-preview-for current-id))
      :fx [[:editor/sync-runtime (:document result)]]})))

(rf/reg-event-fx
 :editor/delete-tab
 (fn [{:keys [db]} _]
   (if-let [result (tabs/delete-current-tab (current-tabs db)
                                            (current-active-tab-id db))]
     {:db (-> db
              (assoc-in [:editor :tabs] (:tabs result))
              (assoc-in [:editor :active-tab-id] (:active-tab-id result))
              (ui/remove-tab-ui (current-active-tab-id db))
              (ui/clear-generator-preview-for (:active-tab-id result)))
      :fx [[:editor/sync-runtime (:document result)]]}
     {:db db})))

(rf/reg-event-fx
 :editor/load-scale-state
 (fn [{:keys [db]} [_ state]]
   (if-let [result (tabs/load-scale-state (current-tabs db)
                                          (current-active-tab-id db)
                                          state)]
     (do
       (sync-archive-selection! (:document result))
       {:db (-> db
                (assoc-in [:editor :tabs] (:tabs result))
                ui/clear-generator-preview)
        :fx [[:editor/sync-runtime (:document result)]]})
     {:db db})))

(rf/reg-event-fx
 :editor/load-session-data
 (fn [{:keys [db]} [_ session-data]]
   (let [loaded (tabs/load-session-data (current-session db) session-data)
         synth-settings (:synth-settings loaded)
         fx (cond-> [[:editor/sync-runtime (:document loaded)]]
              (map? synth-settings)
              (conj [:editor/apply-synth-settings synth-settings]))]
     (sync-archive-selection! (:document loaded))
     {:db (-> db
              (assoc-in [:editor :session] (:session loaded))
              (assoc-in [:editor :tabs] (:tabs loaded))
              (assoc-in [:editor :active-tab-id] (:active-tab-id loaded))
              (assoc-in [:editor :ui :tabs]
                        (ui/initial-tabs-ui (:tabs loaded))))
      :fx fx})))

(rf/reg-event-fx
 :editor/replace-with-shared-tab
 (fn [{:keys [db]} [_ state]]
   (let [loaded (tabs/load-session-data
                 (current-session db)
                 {:name ""
                  :description ""
                  :tabs [state]
                  :active-tab 0})]
     (sync-archive-selection! (:document loaded))
     {:db (-> db
              (assoc-in [:editor :session] (:session loaded))
              (assoc-in [:editor :tabs] (:tabs loaded))
              (assoc-in [:editor :active-tab-id] (:active-tab-id loaded))
              (assoc-in [:editor :ui :tabs]
                        (ui/initial-tabs-ui (:tabs loaded))))
      :fx [[:editor/sync-runtime (:document loaded)]]})))

(rf/reg-event-fx
 :editor/save-scale-entry
 (fn [{:keys [db]} [_ name description]]
   (let [active-id (current-active-tab-id db)
         tab-list (tabs/set-active-document
                   (current-tabs db) active-id (current-document db))
         result (tabs/save-scale-entry
                 tab-list
                 active-id
                 (get-in db [:editor :resources :scale-library] [])
                 name
                 description)]
     {:db (-> db
              (assoc-in [:editor :tabs] (:tabs result))
              (assoc-in [:editor :resources :scale-library] (:library result)))
      :fx [[:editor/persist-scale-library (:library result)]]})))

(rf/reg-event-fx
 :editor/save-session-entry
 (fn [{:keys [db]} [_ name description]]
   (let [active-id (current-active-tab-id db)
         tab-list (tabs/set-active-document
                   (current-tabs db) active-id (current-document db))
         result (tabs/save-session-entry
                 (current-session db)
                 tab-list
                 active-id
                 (get-in db [:editor :resources :session-library] [])
                 name
                 description
                 (synth/current-synth-settings))]
     {:db (-> db
              (assoc-in [:editor :session] (:session result))
              (assoc-in [:editor :resources :session-library] (:library result)))
      :fx [[:editor/persist-session-library (:library result)]]})))

(rf/reg-event-fx
 :editor/load-shared-link
 (fn [{:keys [db]} _]
   (let [session (current-session db)]
     (if (:initialized? session)
       {:db db}
       {:db (assoc-in db [:editor :session :initialized?] true)
        :fx [[:editor/fetch-shared-link]]}))))

(rf/reg-event-fx
 :editor/shared-link-loaded
 (fn [{:keys [db]} [_ kind payload name]]
   (let [data (when (string? payload)
                (session/decode-data payload))]
     (if (map? data)
       (case kind
         "scale"
         (let [{:keys [tab synth-settings]} (session/unpack-tab-share data)
               tab-data (if (str/blank? (:name tab))
                          (assoc tab :name (or name ""))
                          tab)]
           {:fx (cond-> [[:dispatch [:editor/replace-with-shared-tab tab-data]]]
                  (map? synth-settings)
                  (conj [:editor/apply-synth-settings synth-settings]))})

         "session"
         {:fx [[:dispatch [:editor/load-session-data data]]]}

         {:db db})
       {:db db}))))

(rf/reg-event-fx
 :editor/copy-text
 (fn [_ [_ text]]
   {:fx [[:editor/copy-to-clipboard text]]}))

(rf/reg-event-fx
 :editor/download-files
 (fn [_ [_ files]]
   {:fx [[:editor/download-file files]]}))

(rf/reg-event-fx
 :editor/sync-current-runtime
 (fn [{:keys [db]} _]
   {:fx [[:editor/sync-runtime (current-document db)]]}))

(rf/reg-event-fx
 :editor/generate-share-link
 (fn [{:keys [db]} [_ kind]]
   (let [document (current-document db)
         session (current-session db)
         share-title (model/share-name document session kind)]
     (if (str/blank? share-title)
       {:db (update-in db
                       [:editor :ui :share-requests]
                       model/share-request-failed
                       kind
                       nil
                       (if (= kind :scale)
                         (tr :editor.error.scale-name-share)
                         (tr :editor.error.session-or-scale-name-share)))}
       (let [payload (case kind
                       :scale (session/encode-data
                               (session/tab-share-payload
                                (model/snapshot-tab-state document)
                                (synth/current-synth-settings)))
                       :session (session/encode-data
                                 (tabs/session-data
                                  session
                                  (current-tabs db)
                                  (current-active-tab-id db)
                                  (synth/current-synth-settings))))
             token (str (random-uuid))]
         {:db (update-in db
                         [:editor :ui :share-requests]
                         model/share-request-started
                         kind
                         token)
          :fx [[:editor/fetch-share {:kind kind
                                     :token token
                                     :title share-title
                                     :payload payload}]]})))))
