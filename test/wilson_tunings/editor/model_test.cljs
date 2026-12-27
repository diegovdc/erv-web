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

(defn- applied-chain
  [input specs]
  (reduce
   (fn [state spec]
     (let [id (:next-step-id state)
           step (merge (model/new-step (:type spec) id)
                       (dissoc spec :type))
           state (assoc state
                        :steps (conj (:steps state) step)
                        :next-step-id (inc id))
           plan (model/apply-step-plan state id)]
       (or (:next-state plan)
           (throw (ex-info "Could not apply test step" {:plan plan})))))
   (assoc model/initial-tab-state
          :generator-scale-data input
          :scale-data input
          :steps []
          :next-step-id 1)
   specs))

(deftest normalize-and-snapshot-tab-state-test
  (testing "normalization fills missing names and defaults"
    (let [normalized (model/normalize-tab-state {:name nil :description nil})]
      (is (= "" (:name normalized)))
      (is (= "" (:description normalized)))
      (is (= :pitch-wheel (:visualizer normalized)))
      (is (false? (:visualizer/source-tuning? normalized)))))

  (testing "snapshots strip transient UI and legacy preview state"
    (let [state (assoc (tab-state "Snapshot")
                       :generator-modal-open? true
                       :open-item 2
                       :export {:format :scl}
                       :steps [{:id 1}])
          state (-> state
                    (assoc-in [:edo :preview?] true)
                    (assoc-in [:custom-ratios :preview?] true))
          snapshot (model/snapshot-tab-state state)]
      (is (= "Snapshot" (:name snapshot)))
      (is (not (contains? snapshot :generator-modal-open?)))
      (is (not (contains? snapshot :open-item)))
      (is (not (contains? snapshot :export)))
      (is (not (contains? (:edo snapshot) :preview?)))
      (is (not (contains? (:custom-ratios snapshot) :preview?)))
      (is (= "12" (get-in snapshot [:edo :divisions])))
      (is (= [{:id 1}] (:steps snapshot))))))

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

(deftest toggle-step-plan-test
  (let [input (scale-data [1 1.25 1.5])
        state (applied-chain
               input
               [{:type :add-notes :notes "1.75"}
                {:type :remove-degrees :degrees "0"}
                {:type :invert-scale}
                {:type :add-notes :notes "5/3"}])
        ids (mapv :id (:steps state))]
    (testing "disabling an upstream step disables sensitive downstream steps"
      (let [result (:next-state (model/toggle-step-plan state (first ids)))
            expected (-> input
                         (transform/invert-scale)
                         :scale-data
                         (transform/add-notes [(/ 5 3)])
                         :scale-data)]
        (is (false? (get-in result [:steps 0 :enabled?])))
        (is (nil? (get-in result [:steps 0 :result])))
        (is (false? (get-in result [:steps 1 :enabled?])))
        (is (nil? (get-in result [:steps 1 :result])))
        (is (true? (get-in result [:steps 2 :enabled?])))
        (is (true? (get-in result [:steps 3 :enabled?])))
        (is (= (bounded-ratios expected)
               (bounded-ratios (:scale-data result))))
        (is (= (get-in result [:steps 3 :result :scale-data])
               (:scale-data result)))))
    (testing "re-enabling the upstream step does not re-enable the dependent one"
      (let [disabled (:next-state (model/toggle-step-plan state (first ids)))
            result (:next-state (model/toggle-step-plan disabled (first ids)))
            expected (-> input
                         (transform/add-notes [1.75])
                         :scale-data
                         (transform/invert-scale)
                         :scale-data
                         (transform/add-notes [(/ 5 3)])
                         :scale-data)]
        (is (true? (get-in result [:steps 0 :enabled?])))
        (is (false? (get-in result [:steps 1 :enabled?])))
        (is (true? (get-in result [:steps 2 :enabled?])))
        (is (true? (get-in result [:steps 3 :enabled?])))
        (is (= (bounded-ratios expected)
               (bounded-ratios (:scale-data result))))))
    (testing "re-enabling the dependent step restores the original chain"
      (let [disabled (:next-state (model/toggle-step-plan state (first ids)))
            upstream (:next-state (model/toggle-step-plan disabled (first ids)))
            restored (:next-state (model/toggle-step-plan upstream (nth ids 1)))]
        (is (true? (get-in restored [:steps 1 :enabled?])))
        (is (= (bounded-ratios (:scale-data state))
               (bounded-ratios (:scale-data restored))))))))

(deftest step-scale-dependency-test
  (is (true? (model/step-scale-dependent? (model/new-step :mos 1))))
  (is (true? (model/step-scale-dependent? (model/new-step :select-degrees 1))))
  (is (true? (model/step-scale-dependent? (model/new-step :remove-degrees 1))))
  (is (true? (model/step-scale-dependent?
              (assoc (model/new-step :normalize-scale 1)
                     :normalize-mode :degree))))
  (is (false? (model/step-scale-dependent? (model/new-step :add-notes 1))))
  (is (false? (model/step-scale-dependent? (model/new-step :invert-scale 1))))
  (is (false? (model/step-scale-dependent?
               (assoc (model/new-step :normalize-scale 1)
                      :normalize-mode :custom)))))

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
                         :selected {:type :old :summary "old"}))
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
        (is (not (contains? (:edo next-state) :preview?)))
        (is (= new-generator (:generator-scale-data next-state)))
        (is (= new-selected (:runtime-scale-data result)))
        (is (= new-selected (:scale-data next-state)))
        (is (= new-selected
               (get-in next-state [:steps 0 :result :scale-data])))
        (is (false? (:needs-confirm?
                     (model/generator-application-plan
                      state new-generator selected))))))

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
        (is (not (contains? next-state :open-item)))
        (is (= bigger-generator (:scale-data next-state)))
        (is (= bigger-generator (:runtime-scale-data result)))
        (let [pending (model/generator-application-plan
                       state bigger-generator selected)
              confirmed (model/generator-application-plan
                         state bigger-generator selected true)]
          (is (true? (:needs-confirm? pending)))
          (is (string? (:message pending)))
          (is (false? (:needs-confirm? confirmed)))
          (is (= [] (:steps (:next-state confirmed)))))))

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
                       :next-step-id 1)
          state* (model/add-step state :add-notes)]
      (is (= 2 (:next-step-id state*)))
      (is (= :add-notes (:type (first (:steps state*)))))
      (is (not (contains? state* :open-item)))
      (is (not (contains? state* :add-step-modal-open?)))))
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

(deftest generator-generation-test
  (testing "default generator inputs produce valid scale data"
    (doseq [[label outcome]
            [["custom ratios" (model/generate-custom-ratios
                               model/initial-tab-state)]
             ["tritriadic" (model/generate-tritriadic
                            model/initial-tab-state)]
             ["cross-set" (model/generate-cross-set
                           model/initial-tab-state)]
             ["diamond" (model/generate-diamond
                         model/initial-tab-state)]
             ["cps" (model/generate-cps model/initial-tab-state)]]]
      (is (nil? (:error outcome)) label)
      (is (some? (:result outcome)) label)))
  (testing "EDO and ratio MOS expose their result shapes"
    (let [edo-result (model/generate-edo model/initial-tab-state)
          mos-result (model/generate-ratio-mos model/initial-tab-state)]
      (is (nil? (:error edo-result)))
      (is (= 12 (count (:scale (:result edo-result)))))
      (is (nil? (:error mos-result)))
      (is (seq (:results mos-result)))
      (is (= 0 (:selected-index mos-result)))))
  (testing "invalid inputs return validation errors"
    (let [{:keys [result error]}
          (model/generate-edo
           (assoc-in model/initial-tab-state
                     [:edo :divisions]
                     "1"))]
      (is (nil? result))
      (is (string? error)))))

(deftest apply-step-plan-test
  (let [input (scale-data [1 1.25 1.5])
        add-step (assoc (model/new-step :add-notes 1)
                        :notes "1.75")
        invert-step (model/new-step :invert-scale 2)
        state (assoc model/initial-tab-state
                     :generator-scale-data input
                     :scale-data input
                     :steps [add-step invert-step])
        pending (model/apply-step-plan state 1)]
    (testing "a size-changing step with downstream steps requires confirmation"
      (is (true? (:needs-confirm? pending)))
      (is (string? (:message pending))))
    (testing "confirming applies the step and removes downstream steps"
      (let [confirmed (model/apply-step-plan state 1 true)
            next-state (:next-state confirmed)
            result-step (first (:steps next-state))]
        (is (false? (:needs-confirm? confirmed)))
        (is (= 1 (count (:steps next-state))))
        (is (= :add-notes (:type result-step)))
        (is (= (:scale-data next-state)
               (get-in result-step [:result :scale-data])))
        (is (true? (:sync-runtime? confirmed)))))
    (testing "the final step applies without confirmation"
      (let [plan (model/apply-step-plan (assoc state :steps [add-step]) 1)]
        (is (false? (:needs-confirm? plan)))
        (is (= 4 (count (:scale (:scale-data (:next-state plan))))))))
    (testing "missing steps report an error"
      (let [plan (model/apply-step-plan state 99)]
        (is (= "Transformation step not found." (:error plan)))
        (is (false? (:step-exists? plan)))))))

(deftest remove-step-plan-test
  (let [input (scale-data [1 1.25 1.5])
        state (assoc model/initial-tab-state
                     :generator-scale-data input
                     :scale-data input
                     :steps [(model/new-step :add-notes 1)
                             (model/new-step :invert-scale 2)])]
    (testing "removing a step with downstream steps requires confirmation"
      (let [plan (model/remove-step-plan state 1 1)]
        (is (true? (:needs-confirm? plan)))
        (let [confirmed (model/remove-step-plan state 1 1 true)]
          (is (false? (:needs-confirm? confirmed)))
          (is (= [] (:steps (:next-state confirmed))))
          (is (= :generator (:open-item confirmed)))
          (is (= input (:scale-data (:next-state confirmed))))
          (is (true? (:sync-runtime? confirmed))))))
    (testing "the final step removes without confirmation"
      (let [plan (model/remove-step-plan state 2 2)]
        (is (false? (:needs-confirm? plan)))
        (is (= [1] (mapv :id (:steps (:next-state plan)))))
        (is (= 1 (:open-item plan)))))
    (testing "missing steps return nil"
      (is (nil? (model/remove-step-plan state 99 1))))))
