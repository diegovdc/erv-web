(ns wilson-tunings.utils
  (:require [goog.string :as gstr]
            [goog.string.format]
            [erv.utils.exact :as exact]
            [reitit.frontend.easy :as rfe]))

(defn format
  "Clojure-style format string for ClojureScript.

  Delegates to `goog.string/format`, which supports the common printf
  specifiers used by `clojure.core/format` in this app."
  [fmt & args]
  (apply gstr/format fmt args))

(defn ratio-display
  [ratio]
  (if (exact/exact? ratio)
    (exact/exact->string ratio)
    (format "%.6f" ratio)))

(defn href
  "Return relative url for given route. Url can be used in HTML links."
  ([k]
   (href k nil nil))
  ([k params]
   (href k params nil))
  ([k params query]
   (rfe/href k params query)))

(defn set-body-scrolling!
  [enable?]
  (set! js/document.body.style.overflow (if enable? "auto" "hidden")))

(defn y-space []
  [:div {:style {:height 16}}])

(defn parse-integers
  [s]
  (->> s
       (re-seq #"-?\d+") ;; Match optional '-' followed by digits
       (map #(js/parseInt % 10))))
