(ns wilson-tunings.runtime-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.utils.exact :as exact]
   [re-frame.core :as rf]
   [wilson-tunings.runtime :as runtime]))

(defn exact-ratio
  [text]
  (exact/parse-ratio text))

(def scale-a
  {:meta {:period 2}
   :scale [{:bounded-ratio (exact-ratio "1/1")
            :bounding-period (exact-ratio "2/1")}
           {:bounded-ratio (exact-ratio "3/2")
            :bounding-period (exact-ratio "2/1")}
           {:bounded-ratio (exact-ratio "2/1")
            :bounding-period (exact-ratio "2/1")}]})

(def scale-b
  {:meta {:period 2}
   :scale [{:bounded-ratio (exact-ratio "1/1")
            :bounding-period (exact-ratio "2/1")}
           {:bounded-ratio (exact-ratio "5/4")
            :bounding-period (exact-ratio "2/1")}
           {:bounded-ratio (exact-ratio "3/2")
            :bounding-period (exact-ratio "2/1")}
           {:bounded-ratio (exact-ratio "2/1")
            :bounding-period (exact-ratio "2/1")}]})

(def context-a
  {:context [scale-a]
   :active-scale 0})

(def context-b
  {:context [scale-b]
   :active-scale 0})

(defn reset-runtime!
  []
  (reset! runtime/scale-context nil)
  (reset! runtime/player-scale nil)
  (reset! runtime/active-notes {})
  (reset! runtime/visualizers {}))

(defn recording-adapter
  [id events]
  {:id id
   :on-scale-change (fn [context]
                      (swap! events conj [:scale context]))
   :on-notes-added (fn [notes]
                     (swap! events conj [:added notes]))
   :on-notes-removed (fn [notes]
                       (swap! events conj [:removed notes]))
   :on-notes-cleared (fn []
                       (swap! events conj [:cleared]))})

(defn throws?
  [f]
  (try
    (f)
    false
    (catch :default _
      true)))

(deftest set-scale!-test
  (reset-runtime!)
  (testing "Preserves raw scale-data and prepares a native player scale"
    (let [result (runtime/set-scale! context-a)]
      (is (= context-a result))
      (is (= context-a @runtime/scale-context))
      (is (exact/exact? (get-in @runtime/scale-context
                                [:context 0 :scale 1 :bounded-ratio])))
      (is (not-any? exact/exact?
                    (mapcat vals @runtime/player-scale)))
      (is (== 1.5 (get-in @runtime/player-scale [1 :bounded-ratio])))))
  (testing "Uses :active-scale to choose the played scale"
    (runtime/set-scale! {:context [scale-a scale-b]
                         :active-scale 1})
    (is (= scale-b (runtime/active-scale-data)))
    (is (= 4 (count @runtime/player-scale)))
    (is (== 1.25 (get-in @runtime/player-scale [1 :bounded-ratio]))))
  (testing "Defaults :active-scale to zero"
    (runtime/set-scale! {:context [scale-a]})
    (is (= 0 (:active-scale @runtime/scale-context)))))

(deftest scale-metadata-is-preserved-test
  (reset-runtime!)
  (let [metadata {:period (exact-ratio "2/1")
                  :source-id [:series 1]
                  :ring-index 0
                  :ring-size 3}
        scale-data {:meta metadata
                    :scale (:scale scale-a)}]
    (runtime/set-scale!
     {:context [scale-data]
      :active-scale 0})
    (is (= metadata (:meta (runtime/active-scale-data))))))

(deftest invalid-scale-context-test
  (reset-runtime!)
  (runtime/set-scale! context-a)
  (let [bad-contexts [nil
                      {}
                      {:context []}
                      {:context scale-a}
                      {:context [scale-a] :active-scale 1}
                      {:context [scale-a] :active-scale -1}
                      {:context [scale-a] :active-scale 1.5}
                      {:context [scale-a] :active-scale "0"}
                      {:context [{}]}
                      {:context [{:scale [{}]}]}]]
    (doseq [bad-context bad-contexts]
      (is (throws? #(runtime/set-scale! bad-context)))
      (is (= context-a @runtime/scale-context)))
    (is (== 1.5 (get-in @runtime/player-scale [1 :bounded-ratio])))))

(deftest note-mapping-test
  (reset-runtime!)
  (testing "Notes are ignored when there is no scale"
    (is (nil? (runtime/note-started! 60 0.8)))
    (is (empty? @runtime/active-notes)))
  (runtime/set-scale! context-a)
  (testing "Degree and exact bounded ratio are derived from the active scale"
    (let [payload (runtime/note-started! 61 0.8)]
      (is (= 61 (:note payload)))
      (is (= 0.8 (:velocity payload)))
      (is (= 1 (:degree payload)))
      (is (exact/exact? (:ratio payload)))
      (is (== 1.5 (exact/->native (:ratio payload))))
      (is (= payload (get @runtime/active-notes 61)))))
  (testing "Degree wraps around the scale and negative degrees work"
    (let [wrapped (runtime/note-started! 63 0.5)
          negative (runtime/note-started! 58 0.5)]
      (is (= 3 (:degree wrapped)))
      (is (== 1 (exact/->native (:ratio wrapped))))
      (is (= -2 (:degree negative)))
      (is (== 1.5 (exact/->native (:ratio negative))))))
  (testing "Note-off removes the active note and returns its current payload"
    (let [payload (get @runtime/active-notes 61)]
      (is (= payload (runtime/note-ended! 61)))
      (is (nil? (get @runtime/active-notes 61)))
      (is (nil? (runtime/note-ended! 61))))))

(deftest visualizer-registration-test
  (reset-runtime!)
  (let [events (atom [])
        adapter (recording-adapter :test events)]
    (runtime/register-visualizer! adapter)
    (is (empty? @events))
    (runtime/set-scale! context-a)
    (is (= [[:scale context-a] [:cleared]] @events))
    (reset! events [])
    (runtime/note-started! 61 0.8)
    (is (= 1 (count @events)))
    (is (= :added (first (first @events))))
    (is (= [61] (mapv :note (second (first @events)))))
    (is (= 0.8 (first (mapv :velocity (second (first @events))))))
    (runtime/unregister-visualizer! :test)
    (reset! events [])
    (runtime/note-ended! 61)
    (runtime/note-started! 60 0.7)
    (is (empty? @events))))

(deftest active-note-payloads-test
  (reset-runtime!)
  (runtime/set-scale! context-a)
  (runtime/note-started! 63 0.4)
  (runtime/note-started! 61 0.8)
  (let [payloads (runtime/active-note-payloads)]
    (is (= [61 63] (mapv :note payloads)))
    (is (= [1 3] (mapv :degree payloads)))
    (is (= [0.8 0.4] (mapv :velocity payloads))))
  (runtime/clear-active-notes!)
  (is (empty? (runtime/active-note-payloads))))

(deftest note-path-isolated-from-reframe-test
  (reset-runtime!)
  (runtime/set-scale! context-a)
  (let [events (atom [])
        dispatches (atom [])
        adapter (recording-adapter :note-path events)]
    (runtime/register-visualizer! adapter)
    (reset! events [])
    (with-redefs [rf/dispatch (fn [& args]
                                (swap! dispatches conj args))
                  rf/dispatch-sync (fn [& args]
                                     (swap! dispatches conj args))]
      (runtime/note-started! 61 0.8)
      (runtime/note-ended! 61)
      (runtime/note-started! 60 0.7)
      (runtime/clear-active-notes!))
    (is (empty? @dispatches))
    (is (= [:added :removed :added :cleared]
           (mapv first @events)))
    (is (empty? @runtime/active-notes))))

(deftest registration-seeds-active-notes-test
  (reset-runtime!)
  (runtime/set-scale! context-a)
  (runtime/note-started! 61 0.8)
  (runtime/note-started! 60 0.7)
  (let [events (atom [])
        adapter (recording-adapter :late events)]
    (runtime/register-visualizer! adapter)
    (is (= [:scale :added] (mapv first @events)))
    (is (= [60 61] (mapv :note (second (second @events)))))))

(deftest retrigger-and-clear-test
  (reset-runtime!)
  (runtime/set-scale! context-a)
  (let [events (atom [])
        adapter (recording-adapter :test events)
        first-payload (runtime/note-started! 61 0.8)]
    (runtime/register-visualizer! adapter)
    (reset! events [])
    (let [second-payload (runtime/note-started! 61 0.5)]
      (is (= [[:removed [first-payload]]
              [:added [second-payload]]]
             @events))
      (is (= 0.5 (:velocity second-payload))))
    (reset! events [])
    (is (= 1 (count (runtime/clear-active-notes!))))
    (is (= [[:cleared]] @events))
    (is (empty? @runtime/active-notes))
    (reset! events [])
    (is (nil? (runtime/note-ended! 61)))
    (is (empty? @events))))

(deftest scale-change-clears-active-notes-test
  (reset-runtime!)
  (runtime/set-scale! context-a)
  (let [events (atom [])
        adapter (recording-adapter :test events)]
    (runtime/register-visualizer! adapter)
    (runtime/note-started! 61 0.8)
    (reset! events [])
    (runtime/set-scale! context-b)
    (is (= [:scale :cleared] (mapv first @events)))
    (is (= context-b (second (first @events))))
    (is (empty? @runtime/active-notes))
    (reset! events [])
    (is (nil? (runtime/note-ended! 61)))
    (is (empty? @events))
    (let [payload (runtime/note-started! 61 0.8)]
      (is (= 1 (:degree payload)))
      (is (== 1.25 (exact/->native (:ratio payload))))
      (is (= [[:added [payload]]] @events)))))
