(ns wilson-tunings.editor.model-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.editor.transform :as transform]))

(defn- approx=
  [a b]
  (< (js/Math.abs (- a b)) 1e-12))

(defn- scale-data
  [ratios*]
  {:meta {:period 2}
   :scale (ratios/ratios->scale 2 ratios*)})

(defn- bounded-ratios
  [scale-data]
  (mapv (comp exact/->native :bounded-ratio)
        (:scale scale-data)))

(defn- tab-state
  [name]
  (assoc (model/snapshot-tab-state model/initial-tab-state)
         :name name))

(defn- session
  [tabs active-tab]
  {:tabs tabs
   :active-tab active-tab
   :session-name "Test session"
   :session-description "Test description"
   :initialized? true})

(deftest normalize-and-snapshot-tab-state-test
  (testing "normalization fills missing names and defaults"
    (let [normalized (model/normalize-tab-state {:name nil :description nil})]
      (is (= "" (:name normalized)))
      (is (= "" (:description normalized)))
      (is (= :pitch-wheel (:visualizer normalized)))
      (is (false? (:visualizer/source-tuning? normalized)))))

  (testing "snapshots clear modal and preview state but keep document state"
    (let [state (assoc (tab-state "Snapshot")
                       :generator-modal-open? true
                       :meru-favorites-open? true
                       :add-step-modal-open? true
                       :export-modal-open? true
                       :steps [{:id 1}])
          state (-> state
                    (assoc-in [:edo :preview?] true)
                    (assoc-in [:custom-ratios :preview?] true))
          snapshot (model/snapshot-tab-state state)]
      (is (= "Snapshot" (:name snapshot)))
      (is (false? (:generator-modal-open? snapshot)))
      (is (false? (:meru-favorites-open? snapshot)))
      (is (false? (:add-step-modal-open? snapshot)))
      (is (false? (:export-modal-open? snapshot)))
      (is (false? (get-in snapshot [:edo :preview?])))
      (is (false? (get-in snapshot [:custom-ratios :preview?])))
      (is (= "12" (get-in snapshot [:edo :divisions])))
      (is (= [{:id 1}] (:steps snapshot))))))

(deftest tabs-with-current-and-session-data-test
  (let [one (tab-state "one")
        two (tab-state "two")
        current (assoc-in two [:edo :preview?] true)
        current-session (session [one two] 1)
        tabs (model/tabs-with-current current-session current)]
    (is (= 2 (count tabs)))
    (is (= "one" (:name (nth tabs 0))))
    (is (= "two" (:name (nth tabs 1))))
    (is (false? (get-in (nth tabs 1) [:edo :preview?]))))

  (testing "an invalid active index appends the current tab"
    (let [one (tab-state "one")
          current (tab-state "current")
          tabs (model/tabs-with-current (session [one] 5) current)]
      (is (= 2 (count tabs)))
      (is (= one (nth tabs 0)))
      (is (= "current" (:name (nth tabs 1))))))

  (testing "session data carries the edited active tab"
    (let [one (tab-state "one")
          two (tab-state "two")
          current (assoc one :name "one edited")
          data (model/current-session-data (session [one two] 0) current)]
      (is (= "Test session" (:name data)))
      (is (= "Test description" (:description data)))
      (is (= 0 (:active-tab data)))
      (is (= "one edited" (get-in data [:tabs 0 :name])))
      (is (= two (get-in data [:tabs 1]))))))

(deftest tab-transitions-test
  (let [one (tab-state "one")
        two (tab-state "two")
        current-session (session [one two] 0)
        current (assoc one :name "one edited")]

    (testing "switching saves the edited active tab and loads the target"
      (let [result (model/switch-tab current-session current 1)]
        (is (= 1 (get-in result [:session :active-tab])))
        (is (= "one edited" (get-in result [:session :tabs 0 :name])))
        (is (= "two" (get-in result [:current :name])))
        (is (nil? (model/switch-tab current-session current 0)))))

    (testing "adding a tab appends a fresh tab and activates it"
      (let [result (model/add-tab current-session current)]
        (is (= 3 (count (get-in result [:session :tabs]))))
        (is (= 2 (get-in result [:session :active-tab])))
        (is (= "one edited" (get-in result [:session :tabs 0 :name])))
        (is (= (model/snapshot-tab-state model/initial-tab-state)
               (:current result)))))

    (testing "deleting the active tab keeps a valid neighbor active"
      (let [result (model/delete-current-tab (session [one two] 1))]
        (is (= [one] (get-in result [:session :tabs])))
        (is (= 0 (get-in result [:session :active-tab])))
        (is (= "one" (:name (:current result))))
        (is (nil? (model/delete-current-tab (session [one] 0))))))

    (testing "loading a scale replaces the active tab"
      (let [loaded (assoc one
                          :name "loaded"
                          :generator-modal-open? true)
            result (model/load-scale-state current-session current loaded)]
        (is (= "loaded" (:name (:current result))))
        (is (false? (:generator-modal-open? (:current result))))
        (is (= "loaded" (get-in result [:session :tabs 0 :name])))
        (is (= two (get-in result [:session :tabs 1])))))

    (testing "loading sessions normalizes tabs and preserves session state"
      (let [result (model/load-session-data
                    current-session
                    {:name "Loaded session"
                     :description "Loaded description"
                     :tabs [{:name "A"} {:name "B"}]
                     :active-tab 1})]
        (is (= "Loaded session"
               (get-in result [:session :session-name])))
        (is (= "Loaded description"
               (get-in result [:session :session-description])))
        (is (= 1 (get-in result [:session :active-tab])))
        (is (= 2 (count (get-in result [:session :tabs]))))
        (is (= "B" (:name (:current result))))
        (is (true? (get-in result [:session :initialized?])))))

    (testing "empty session data falls back to a normalized initial tab"
      (let [result (model/load-session-data
                    current-session
                    {:tabs [] :active-tab 9})]
        (is (= 0 (get-in result [:session :active-tab])))
        (is (= 1 (count (get-in result [:session :tabs]))))
        (is (= model/initial-tab-state (:current result)))
        (is (= "" (get-in result [:session :session-name])))))))

(deftest step-chain-recompute-test
  (let [input (scale-data [1 1.25 1.5])
        selected (:scale-data (transform/select-degrees input [0 1 2]))
        added (:scale-data (transform/add-notes selected [1.75]))
        select-step {:id 1
                     :type :select-degrees
                     :result {:type :select-degrees
                              :degree-indices [0 1 2]
                              :scale-data selected}}
        add-step {:id 2
                  :type :add-notes
                  :result {:type :add-notes
                           :ratios [1.75]
                           :scale-data added}}
        pending {:id 3 :type :invert-scale}
        steps [select-step add-step]]

    (testing "the latest applied step supplies the current scale"
      (is (= added (model/chain-current-scale-data steps :fallback)))
      (is (= :fallback
             (model/chain-current-scale-data [pending] :fallback))))

    (testing "applied steps recompute against a new generator scale"
      (let [new-input (scale-data [1 1.125 1.25 1.5])
            result (model/recompute-applied-chain steps new-input)
            final-ratios (bounded-ratios (:scale-data result))]
        (is (= 2 (count (:steps result))))
        (is (= (get-in (last (:steps result)) [:result :scale-data])
               (:scale-data result)))
        (is (every? true?
                    (map approx=
                         final-ratios
                         [1 1.125 1.25 1.75])))))

    (testing "steps without results remain untouched"
      (let [result (model/recompute-applied-chain
                    (conj steps pending)
                    (scale-data [1 1.125 1.25 1.5]))]
        (is (= pending (last (:steps result))))))

    (testing "selected-degree normalization resolves its reference from the chain input"
      (let [normalized (:scale-data
                        (transform/normalize-scale selected 1.25))
            normalize-step {:id 3
                            :type :normalize-scale
                            :normalize-mode :selected
                            :normalize-degree 1
                            :result {:type :normalize-scale
                                     :normalize-mode :selected
                                     :normalize-degree 1
                                     :scale-data normalized}}
            result (model/recompute-applied-chain
                    [select-step normalize-step]
                    input)]
        (is (every? true?
                    (map approx=
                         (bounded-ratios (:scale-data result))
                         (bounded-ratios normalized))))))))

(deftest generator-preview-state-test
  (let [state (assoc (tab-state "Generator") :scale-data :committed)
        preview (model/set-generator-preview state :edo)
        switched (model/set-generator-preview preview :custom-ratios)]
    (is (false? (model/generator-preview? state)))
    (is (true? (model/generator-preview? preview)))
    (is (= :committed (:scale-data preview)))
    (is (true? (get-in preview [:edo :preview?])))
    (is (false? (get-in switched [:edo :preview?])))
    (is (true? (get-in switched [:custom-ratios :preview?])))
    (is (false? (model/generator-preview?
                 (model/clear-generator-preview-flags switched))))))

(deftest generator-application-test
  (let [old-generator (model/normalize-scale-data (scale-data [1 1.25 1.5]))
        old-selected (:scale-data
                      (transform/select-degrees old-generator [0 1 2]))
        step {:id 1
              :type :select-degrees
              :result {:type :select-degrees
                       :degree-indices [0 1 2]
                       :scale-data old-selected}}
        state (-> (tab-state "Generator")
                  (assoc :generator-scale-data old-generator
                         :scale-data old-selected
                         :steps [step]
                         :selected {:type :old :summary "old"})
                  (assoc-in [:edo :preview?] true))
        new-generator (model/normalize-scale-data
                       (scale-data [1 1.125 1.25]))
        new-selected (:scale-data
                      (transform/select-degrees new-generator [0 1 2]))
        selected {:type :custom-ratios :summary "new"}]

    (testing "a same-size generator recomputes the step chain"
      (let [result (model/generator-application
                    state new-generator selected)
            next-state (:next-state result)]
        (is (false? (:clear-steps? result)))
        (is (true? (:sync-runtime? result)))
        (is (= selected (:selected next-state)))
        (is (= :custom-ratios (:generator-type next-state)))
        (is (false? (get-in next-state [:edo :preview?])))
        (is (= new-generator (:generator-scale-data next-state)))
        (is (= new-selected (:runtime-scale-data result)))
        (is (= new-selected (:scale-data next-state)))
        (is (= new-selected
               (get-in next-state [:steps 0 :result :scale-data])))))

    (testing "an unchanged generator leaves steps and scale data alone"
      (let [result (model/generator-application
                    state old-generator selected)
            next-state (:next-state result)]
        (is (false? (:clear-steps? result)))
        (is (false? (:sync-runtime? result)))
        (is (nil? (:runtime-scale-data result)))
        (is (= (:steps state) (:steps next-state)))
        (is (= (:scale-data state) (:scale-data next-state)))))

    (testing "a size-changing generator clears the chain and asks for confirmation"
      (let [bigger-generator (model/normalize-scale-data
                              (scale-data [1 1.125 1.25 1.5]))
            result (model/generator-application
                    state bigger-generator selected)
            next-state (:next-state result)]
        (is (true? (:clear-steps? result)))
        (is (true? (:sync-runtime? result)))
        (is (= [] (:steps next-state)))
        (is (= :generator (:open-item next-state)))
        (is (= bigger-generator (:scale-data next-state)))
        (is (= bigger-generator (:runtime-scale-data result)))))

    (testing "a generator with no steps syncs the new scale directly"
      (let [state (assoc state
                         :steps []
                         :scale-data nil)
            result (model/generator-application
                    state new-generator selected)]
        (is (false? (:clear-steps? result)))
        (is (true? (:sync-runtime? result)))
        (is (= new-generator (:scale-data (:next-state result))))
        (is (= new-generator (:runtime-scale-data result)))))))

(deftest library-entry-test
  (let [a {:name "A" :value 1}
        b {:name "B" :value 2}]
    (is (= a (model/entry-by-name [a b] "A")))
    (is (nil? (model/entry-by-name [a b] "a")))
    (is (= [a b {:name "C" :value 3}]
           (model/upsert-entry [a b] {:name "C" :value 3})))
    (is (= [a {:name "B" :value 3}]
           (model/upsert-entry [a b] {:name "B" :value 3})))
    (is (= [a] (model/remove-entry [a b] "B")))
    (is (= [a b] (model/remove-entry [a b] "C")))))

(deftest save-scale-entry-test
  (let [one (tab-state "one")
        two (tab-state "two")
        current-session (session [one two] 0)
        current (assoc one :name "draft")
        library [{:name "Other" :value 1}
                 {:name "Saved" :description "old" :state {}}]
        result (model/save-scale-entry
                current current-session library "Saved" "Description")
        saved-state (:state result)
        saved-tab (get-in result [:session :tabs 0])]
    (is (= "Saved" (:name saved-state)))
    (is (= "Description" (:description saved-state)))
    (is (= "Saved" (get-in result [:entry :name])))
    (is (= "Description" (get-in result [:entry :description])))
    (is (= (model/snapshot-tab-state saved-state)
           (get-in result [:entry :state])))
    (is (= 2 (count (:library result))))
    (is (= "Other" (get-in result [:library 0 :name])))
    (is (= "Saved" (get-in result [:library 1 :name])))
    (is (= (model/snapshot-tab-state saved-state) saved-tab))
    (is (= two (get-in result [:session :tabs 1])))))

(deftest save-session-entry-test
  (let [one (tab-state "one")
        two (tab-state "two")
        current-session (session [one two] 1)
        current (assoc two :name "two edited")
        expected-session-data (-> (model/current-session-data
                                   current-session current)
                                  (assoc :name "Saved session"
                                         :description "Session description"))
        library [{:name "Other" :value 1}
                 {:name "Saved session" :tabs []}]
        result (model/save-session-entry
                current current-session library
                "Saved session" "Session description")]
    (is (= expected-session-data (:session-data result)))
    (is (= "two edited"
           (get-in result [:session-data :tabs 1 :name])))
    (is (= 2 (count (:library result))))
    (is (= "Other" (get-in result [:library 0 :name])))
    (is (= expected-session-data (get-in result [:library 1])))
    (is (= "Saved session"
           (get-in result [:session :session-name])))
    (is (= "Session description"
           (get-in result [:session :session-description])))
    (is (= #{:name :description :tabs :active-tab}
           (set (keys (:session-data result)))))))

(deftest share-name-test
  (is (= "Scale" (model/share-name
                  {:name " Scale "}
                  {:session-name "Session"}
                  :scale)))
  (is (= "Session" (model/share-name
                    {:name "Scale"}
                    {:session-name " Session "}
                    :session)))
  (is (= "Scale" (model/share-name
                  {:name "Scale"}
                  {:session-name ""}
                  :session)))
  (is (= "" (model/share-name
             {:name nil}
             {:session-name ""}
             :session))))

(deftest share-request-state-test
  (let [started (model/share-request-started {} :scale "token-1")]
    (is (= {:scale {:token "token-1" :loading? true}} started))

    (testing "only the current request token can complete a request"
      (let [stale (model/share-request-succeeded
                   started :scale "token-0" "stale-url")
            current (model/share-request-succeeded
                     started :scale "token-1" "current-url")]
        (is (= started stale))
        (is (= "current-url" (get-in current [:scale :url])))
        (is (= "token-1" (get-in current [:scale :token])))))

    (testing "only the current request token can fail a request"
      (let [stale (model/share-request-failed
                   started :scale "token-0" "stale error")
            current (model/share-request-failed
                     started :scale "token-1" "request failed")]
        (is (= started stale))
        (is (= "request failed" (get-in current [:scale :error])))
        (is (= "token-1" (get-in current [:scale :token])))))

    (testing "a new request replaces the previous loading state"
      (let [restarted (model/share-request-started
                       (model/share-request-succeeded
                        started :scale "token-1" "old-url")
                       :scale
                       "token-2")]
        (is (= {:token "token-2" :loading? true}
               (get-in restarted [:scale])))))

    (testing "validation failures clear the token and show an error"
      (let [failed (model/share-request-failed
                    started :scale nil "Enter a name.")]
        (is (nil? (get-in failed [:scale :token])))
        (is (= "Enter a name." (get-in failed [:scale :error])))))))

(deftest parse-degree-list-test
  (is (= [0 2 4] (model/parse-degree-list "0, 2 4")))
  (is (= [0] (model/parse-degree-list "0 0")))
  (is (nil? (model/parse-degree-list "0, x")))
  (is (nil? (model/parse-degree-list "  "))))

(deftest step-transform-test
  (let [input (scale-data [1 1.25 1.5])]
    (testing "select degrees validates and returns the selected scale"
      (let [{:keys [result error]}
            (model/step-transform
             {:type :select-degrees :degrees "0, 2"}
             input)]
        (is (nil? error))
        (is (= :select-degrees (:type result)))
        (is (= [0 2] (:degree-indices result)))
        (is (every? true?
                    (map approx= (bounded-ratios (:scale-data result))
                         [1 1.5]))))
      (is (string? (:error
                    (model/step-transform
                     {:type :select-degrees :degrees "x"} input))))
      (is (= "Degree numbers must be less than 3."
             (:error (model/step-transform
                      {:type :select-degrees :degrees "3"} input)))))

    (testing "add notes parses and adds the requested ratio"
      (let [{:keys [result error]}
            (model/step-transform
             {:type :add-notes :notes "7/4"}
             input)]
        (is (nil? error))
        (is (= :add-notes (:type result)))
        (is (every? true?
                    (map approx=
                         (bounded-ratios (:scale-data result))
                         [1 1.25 1.5 1.75])))))

    (testing "normalization resolves the selected note"
      (let [{:keys [result error]}
            (model/step-transform
             {:type :normalize-scale
              :normalize-mode :selected
              :normalize-degree 1}
             input)]
        (is (nil? error))
        (is (= :normalize-scale (:type result)))
        (is (every? true?
                    (map approx=
                         (bounded-ratios (:scale-data result))
                         [1 1.2 1.6]))))
      (is (string? (:error
                    (model/step-transform
                     {:type :normalize-scale
                      :normalize-mode :selected}
                     input)))))

    (testing "invert and unknown step types behave as before"
      (is (= :invert-scale
             (:type (:result (model/step-transform
                              {:type :invert-scale}
                              input)))))
      (is (= "Unknown transformation type."
             (:error (model/step-transform
                      {:type :unknown}
                      input)))))))

(deftest update-step-by-id-test
  (testing "updates only the matching step"
    (let [state {:steps [{:id 1 :notes "a"}
                         {:id 2 :notes "b"}]}]
      (is (= [{:id 1 :notes "x"}
              {:id 2 :notes "b"}]
             (:steps (model/update-step-by-id
                      state 1 #(assoc % :notes "x")))))
      (is (= state
             (model/update-step-by-id state 99 identity))))))

(deftest add-step-test
  (testing "appends a step and advances the next step id"
    (let [state (assoc model/initial-tab-state
                       :generator-scale-data (scale-data [1 1.2 1.5])
                       :steps []
                       :open-item :generator
                       :next-step-id 1)
          state* (model/add-step state :add-notes)]
      (is (= 2 (:next-step-id state*)))
      (is (= :add-notes (:type (first (:steps state*)))))
      (is (= 1 (:open-item state*)))
      (is (false? (:add-step-modal-open? state*)))))
  (testing "does nothing until the current step is applied"
    (let [state (assoc model/initial-tab-state
                       :generator-scale-data nil
                       :steps []
                       :next-step-id 1)]
      (is (= state (model/add-step state :add-notes))))))

(deftest set-step-generator-test
  (testing "rebuilds patterns and clears the selected pattern"
    (let [state (assoc model/initial-tab-state
                       :generator-scale-data (scale-data [1 1.25 1.5 1.75])
                       :steps [(assoc (model/new-step :mos 1)
                                      :generator nil
                                      :patterns [])]
                       :next-step-id 2)
          step (first (:steps (model/set-step-generator state 1 2)))]
      (is (= 2 (:generator step)))
      (is (seq (:patterns step)))
      (is (nil? (:pattern-index step)))
      (is (nil? (:error step))))))
