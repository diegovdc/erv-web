(ns wilson-tunings.intervals
  "Shared parsing for interval and ratio text across editor inputs and tools.

  Ratio text may be an integer, a slash ratio, or a finite decimal/scientific
  number. Whitespace around `/` is ignored. Ratios are returned as `erv` exact
  values; decimal input is rationalized from the parsed number. A trailing
  `c` or `C` marks an interval as cents and is handled by `parse-interval`."
  (:require
   [clojure.string :as str]
   [com.gfredericks.exact :as exact]
   [erv.utils.conversions :as conv]
   [erv.utils.exact :as erv-exact]))

(def ^:private number-pattern
  #"^[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?$")

(def ^:private integer-pattern
  #"^[+-]?\d+$")

(defn- text
  [value]
  (some-> value str str/trim))

(defn- parse-exact-integer
  [value]
  (erv-exact/parse-ratio
   (if (str/starts-with? value "+")
     (subs value 1)
     value)))

(defn- parse-exact-number
  [value]
  (cond
    (re-matches integer-pattern value)
    (parse-exact-integer value)

    (re-matches number-pattern value)
    (let [number (js/Number value)]
      (when (and (not (js/Number.isNaN number))
                 (js/Number.isFinite number))
        (erv-exact/rationalize number)))

    :else nil))

(defn parse-ratio
  "Parse ratio text into an `erv` exact number, or nil when invalid.

  Accepts integers, slash ratios, and decimal/scientific numbers. Ratio
  components may also be decimals. Whitespace around the slash is ignored."
  [value]
  (when-let [text* (text value)]
    (when (seq text*)
      (let [normalized (str/replace text* #"\s*/\s*" "/")
            parts (str/split normalized #"/" -1)]
        (case (count parts)
          1 (parse-exact-number (first parts))
          2 (let [numerator (parse-exact-number (first parts))
                  denominator (parse-exact-number (second parts))]
              (when (and numerator
                         denominator
                         (not (exact/zero? denominator)))
                (try
                  (exact// numerator denominator)
                  (catch :default _ nil))))
          nil)))))

(defn parse-number
  "Parse plain numeric text into a native number, or nil when invalid."
  [value]
  (when-let [text* (text value)]
    (when (re-matches number-pattern text*)
      (let [number (js/Number text*)]
        (when (and (not (js/Number.isNaN number))
                   (js/Number.isFinite number))
          number)))))

(defn parse-cents
  "Parse a plain cents value (without a trailing unit suffix)."
  [value]
  (parse-number value))

(defn parse-interval
  "Parse a positive interval into an exact ratio, or nil when invalid.

  Intervals may be ratios, decimals, or numbers with a trailing `c` for
  cents."
  [value]
  (when-let [text* (text value)]
    (when (seq text*)
      (if (str/ends-with? (str/lower-case text*) "c")
        (let [number (parse-number (subs text* 0 (dec (count text*))))]
          (when (and number (pos? number))
            (erv-exact/rationalize (conv/cents->ratio number))))
        (let [ratio (parse-ratio text*)]
          (when (and ratio (pos? (erv-exact/->native ratio)))
            ratio))))))

(defn- tokens
  [value]
  (->> (str/split (str value) #"[,\s]+")
       (remove str/blank?)))

(defn parse-ratio-list
  "Parse comma/whitespace separated ratios into a vector, or nil when invalid."
  [value]
  (let [tokens* (tokens value)]
    (when (seq tokens*)
      (let [parsed (mapv parse-ratio tokens*)]
        (when (every? some? parsed)
          parsed)))))

(defn parse-positive-ratio-list
  "Like `parse-ratio-list`, but only positive ratios are accepted."
  [value]
  (when-let [ratios (parse-ratio-list value)]
    (when (every? #(pos? (erv-exact/->native %)) ratios)
      ratios)))

(defn parse-interval-list
  "Parse comma/whitespace separated positive intervals."
  [value]
  (let [tokens* (tokens value)]
    (when (seq tokens*)
      (let [parsed (mapv parse-interval tokens*)]
        (when (every? some? parsed)
          parsed)))))
