(ns wilson-tunings.keyboard-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [wilson-tunings.keyboard :as keyboard]))

(def all-keys
  (mapv str (mapcat seq keyboard/key-levels)))

(def default-mapping-config
  {:center-midi 60
   :key-step 1})

(deftest straight-keyboard-mapping-is-monotonic-test
  (let [notes (mapv #(keyboard/key->midi-note % default-mapping-config)
                    all-keys)]
    (is (= 45 (count notes)))
    (is (every? some? notes))
    (is (apply < notes))
    (is (= 38 (first notes)))
    (is (= 60 (nth notes 22)))
    (is (= 82 (last notes)))))

(deftest keyboard-mapping-uses-configurable-center-test
  (let [notes (mapv #(keyboard/key->midi-note
                      % {:center-midi 48 :key-step 1})
                    all-keys)]
    (is (= 26 (first notes)))
    (is (= 48 (nth notes 22)))
    (is (= 70 (last notes)))))

(deftest event-key-uses-physical-key-codes-test
  (is (= "z" (keyboard/event-key (js-obj "code" "KeyZ"))))
  (is (= "1" (keyboard/event-key (js-obj "code" "Digit1"))))
  (is (= "'" (keyboard/event-key (js-obj "code" "Quote"))))
  (is (= "]" (keyboard/event-key (js-obj "code" "BracketRight"))))
  (is (= "=" (keyboard/event-key (js-obj "code" "Equal"))))
  (testing "falls back to the key value when there is no code"
    (is (= "w" (keyboard/event-key (js-obj "key" "W")))))
  (is (nil? (keyboard/event-key (js-obj "code" "Space" "key" " ")))))

(deftest text-entry-targets-are-detected-test
  (testing "text-entry controls"
    (is (keyboard/text-entry-target?
         (js-obj "tagName" "INPUT" "type" "text")))
    (is (keyboard/text-entry-target?
         (js-obj "tagName" "INPUT" "type" "number")))
    (is (keyboard/text-entry-target?
         (js-obj "tagName" "TEXTAREA")))
    (is (keyboard/text-entry-target?
         (js-obj "tagName" "DIV" "isContentEditable" true)))
    (is (keyboard/text-entry-target?
         (js-obj "tagName" "DIV"
                 "getAttribute" (fn [name]
                                  (when (= name "role") "textbox"))))))
  (testing "other controls still allow keyboard notes"
    (is (not (keyboard/text-entry-target?
              (js-obj "tagName" "INPUT" "type" "range"))))
    (is (not (keyboard/text-entry-target?
              (js-obj "tagName" "SELECT"))))
    (is (not (keyboard/text-entry-target?
              (js-obj "tagName" "BUTTON"))))
    (is (not (keyboard/text-entry-target?
              (js-obj "tagName" "DIV"
                      "getAttribute" (fn [name]
                                       (when (= name "role") "combobox"))))))
    (is (not (keyboard/text-entry-target? nil)))))

(deftest random-velocity-stays-within-bounds-test
  (doseq [_ (range 200)]
    (let [velocity (keyboard/random-velocity 70 110)]
      (is (integer? velocity))
      (is (<= 70 velocity 110))))
  (is (= 5 (keyboard/random-velocity 5 5)))
  (doseq [_ (range 20)]
    (let [velocity (keyboard/random-velocity 110 70)]
      (is (<= 70 velocity 110)))))
