(ns wilson-tunings.meru-catalog.search
  (:require
   [clojure.string :as str]
   [erv.mos.ratios :as mos]
   [erv.utils.conversions :as conv]
   [erv.utils.core :refer [round2]]
   [erv.utils.exact :as exact]))

(defn coefs->formula
  [coefs]
  (let [terms (->> coefs
                   (sort-by key >)
                   (map (fn [[lag coefficient]]
                          (let [sign (if (neg? coefficient) "-" "+")
                                coefficient (if (neg? coefficient)
                                              (- coefficient)
                                              coefficient)
                                prefix (if (= 1 coefficient) "" coefficient)]
                            [sign (str prefix "Hn-" lag)]))))]
    (str "Hn = "
         (str/join
          (map-indexed
           (fn [index [sign term]]
             (if (zero? index)
               (if (= sign "-") (str "-" term) term)
               (str " " sign " " term)))
           terms)))))

(defn coefs->terms
  [coefs]
  (->> coefs
       (sort-by first)
       vec))

(defn- parse-integer-field
  [value]
  (let [text (some-> value str str/trim)]
    (cond
      (str/blank? text) nil
      (re-matches #"^-?\d+$" text) (js/parseInt text 10)
      :else ::invalid)))

;; TODO: Generalize the parser and UI beyond two recurrence terms.
(defn parse-formula-fields
  [{:keys [formula-a formula-x formula-b formula-y]}]
  (let [a (parse-integer-field formula-a)
        x (parse-integer-field formula-x)
        b (parse-integer-field formula-b)
        y (parse-integer-field formula-y)
        error (cond
                (some #{::invalid} [a x b y])
                "Enter integer values for A, x, B, and y."

                (or (and (integer? a) (zero? a))
                    (and (integer? b) (zero? b)))
                "A and B cannot be zero."

                (or (and (integer? x) (<= x 0))
                    (and (integer? y) (<= y 0)))
                "x and y must be positive integers."

                (and (integer? x) (integer? y) (= x y))
                "x and y must be different."

                :else nil)
        full? (and (integer? a)
                   (integer? x)
                   (integer? b)
                   (integer? y)
                   (nil? error))]
    {:a a
     :x x
     :b b
     :y y
     :error error
     :full? full?
     :coefs (when full? {x a y b})
     :slots (cond-> []
              (or (integer? a) (integer? x))
              (conj {:coefficient (when (integer? a) a)
                     :lag (when (integer? x) x)})

              (or (integer? b) (integer? y))
              (conj {:coefficient (when (integer? b) b)
                     :lag (when (integer? y) y)}))}))

(defn- term-matches-slot?
  [slot [lag coefficient]]
  (and (or (nil? (:coefficient slot))
           (= (:coefficient slot) coefficient))
       (or (nil? (:lag slot))
           (= (:lag slot) lag))))

(defn- slots-match-terms?
  [slots terms]
  (if (empty? slots)
    true
    (let [slot (first slots)]
      (some (fn [[index term]]
              (when (term-matches-slot? slot term)
                (slots-match-terms?
                 (rest slots)
                 (into [] (concat (subvec terms 0 index)
                                  (subvec terms (inc index)))))))
            (map-indexed vector terms)))))

(defn formula-matches?
  [coefs parsed]
  (cond
    (:error parsed) false
    (:full? parsed) (= coefs (:coefs parsed))
    :else (slots-match-terms? (:slots parsed) (coefs->terms coefs))))

(defn search-formula
  [data parsed]
  (filter #(formula-matches? (:coefs %) parsed) data))

(defn favorite-results
  [data favorites]
  (filter (fn [series]
            (contains? favorites (coefs->formula (:coefs series))))
          data))

(defn find-exact-formula
  [data coefs]
  (some (fn [series]
          (when (= coefs (:coefs series))
            series))
        data))

(defn- parse-number-field
  [value]
  (let [text (some-> value str str/trim)]
    (cond
      (str/blank? text) nil
      :else (let [n (js/Number text)]
              (if (js/isFinite n) n ::invalid)))))

(defn- parse-ratio-field
  [value]
  (let [text (some-> value str str/trim)]
    (cond
      (str/blank? text) nil
      :else
      (let [normalized (str/replace text #"\s*/\s*" "/")
            parts (str/split normalized #"/" -1)]
        (if (= 2 (count parts))
          (let [numerator (parse-number-field (first parts))
                denominator (parse-number-field (second parts))]
            (if (and (number? numerator)
                     (number? denominator)
                     (not (zero? denominator)))
              (/ numerator denominator)
              ::invalid))
          (let [number (parse-number-field normalized)]
            (if (number? number) number ::invalid)))))))

(defn- parse-generator-value
  [units value]
  (if (= units :ratio)
    (parse-ratio-field value)
    (parse-number-field value)))

(defn- generator-bounds
  [center range units]
  (let [center-cents (if (= units :ratio)
                       (conv/ratio->cents center)
                       center)
        range-cents (if (= units :ratio)
                      (conv/ratio->cents range)
                      range)]
    {:center-cents center-cents
     :range-cents range-cents
     :lower-cents (- center-cents range-cents)
     :upper-cents (+ center-cents range-cents)}))

(defn default-generator-range
  [units]
  (if (= (keyword (or units :cents)) :ratio)
    1.01
    10))

(defn parse-generator-filter
  [{:keys [generator-center
           generator-range
           generator-units]}]
  (let [units (keyword (or generator-units :cents))]
    (if-not (#{:cents :ratio} units)
      {:error "Choose cents or ratio as the generator unit."}
      (let [center (parse-generator-value units generator-center)
            range (if (str/blank? (some-> generator-range str str/trim))
                    (default-generator-range units)
                    (parse-generator-value units generator-range))
            bounds (when (and (number? center) (number? range))
                     (generator-bounds center range units))]
        (cond
          (nil? center)
          {:error "Generator center is required."}

          (= ::invalid center)
          {:error (if (= units :ratio)
                    "Enter a ratio like 3/2 or a decimal like 1.5."
                    "Enter a numeric generator center.")}

          (= ::invalid range)
          {:error (if (= units :ratio)
                    "Enter a ratio or decimal generator range."
                    "Enter a numeric generator range.")}

          (and (= units :ratio) (< center 1))
          {:error "Generator ratio must be at least 1."}

          (and (= units :ratio) (< range 1))
          {:error "Range ratio must be at least 1."}

          (neg? range)
          {:error "Generator range must be non-negative."}

          (and bounds (neg? (:lower-cents bounds)))
          {:error "Generator range cannot extend below 0 cents."}

          :else
          {:center center
           :range range
           :units units})))))

(defn generator-equivalence
  [{:keys [generator-center generator-units]}]
  (let [units (keyword (or generator-units :cents))
        center (when (#{:cents :ratio} units)
                 (parse-generator-value units generator-center))]
    (when (and (number? center)
               (if (= units :ratio) (>= center 1) (>= center 0)))
      (if (= units :ratio)
        {:units :ratio
         :raw (some-> generator-center str str/trim)
         :ratio center
         :cents (conv/ratio->cents center)}
        {:units :cents
         :raw (some-> generator-center str str/trim)
         :ratio (conv/cents->ratio center)
         :cents center}))))

(defn- generator-range-equivalence
  [{:keys [generator-center generator-range generator-units]}]
  (let [units (keyword (or generator-units :cents))]
    (when (= units :ratio)
      (let [center (parse-generator-value :ratio generator-center)
            range-text (if (str/blank? (some-> generator-range str str/trim))
                         (str (default-generator-range :ratio))
                         generator-range)
            range (parse-generator-value :ratio range-text)]
        (when (and (number? center)
                   (>= center 1)
                   (number? range)
                   (>= range 1))
          (let [{:keys [range-cents lower-cents upper-cents]}
                (generator-bounds center range :ratio)]
            (when (not (neg? lower-cents))
              {:raw (some-> range-text str str/trim)
               :range range
               :range-cents range-cents
               :lower-cents lower-cents
               :upper-cents upper-cents})))))))

(defn generator-preview
  [filter-data]
  (let [{:keys [units raw ratio cents]} (generator-equivalence filter-data)
        range-info (when (= units :ratio)
                     (generator-range-equivalence filter-data))]
    (case units
      :ratio (str (when (str/includes? (or raw "") "/") (str raw " = "))
                  (round2 4 ratio) " = " (round2 2 cents) "¢"
                  (when range-info
                    (let [{:keys [raw range range-cents
                                  lower-cents upper-cents]} range-info]
                      (str "; range " raw
                           (when (str/includes? (or raw "") "/")
                             (str " = " (round2 4 range)))
                           " = " (round2 2 range-cents) "¢"
                           "; search "
                           (round2 2 lower-cents) "–"
                           (round2 2 upper-cents) "¢"))))
      :cents (str raw "¢ ≈ ratio " (round2 4 ratio))
      nil)))

(defn generator-in-range?
  [g {:keys [center range units]}]
  (let [{:keys [lower-cents upper-cents]} (generator-bounds center range units)
        g-cents (conv/ratio->cents g)]
    (and (>= g-cents lower-cents)
         (<= g-cents upper-cents))))

(defn filter-results
  [data {:keys [generator Ls-pattern size]}]
  (filter
   (fn [{:keys [g mos/analysis]}]
     (and (if generator
            (generator-in-range? g generator)
            true)
          (if Ls-pattern
            (some #(= Ls-pattern (:Ls %)) analysis)
            true)
          (if size
            (some #(= size (:size %)) analysis)
            true)))
   data))

(defn- pattern->Ls
  [pattern]
  (let [frequencies (frequencies pattern)]
    (str (get frequencies \L 0) "L"
         (get frequencies \s 0) "s")))

(defn- analysis-from-meta
  [meta]
  (let [s-cents (:mos/s.cents meta)
        l-cents (:mos/L.cents meta)
        pattern (:mos/pattern meta)]
    {:size (:size meta)
     :Ls-pattern pattern
     :Ls (pattern->Ls pattern)
     :Ls-diff (round2 2 (- l-cents s-cents))
     :s (round2 2 s-cents)
     :L (round2 2 l-cents)}))

(defn build-mos-analysis
  [g]
  (let [generator (exact/rationalize (round2 3 g))]
    (->> (mos/gen->scale-data-vec generator 2 :max-len 100)
         (map (comp analysis-from-meta :meta))
         (sort-by :size)
         vec)))

(defn formula-entry-from-convergence
  [coefs convergence]
  (let [g (get-in convergence [:forward :dominant-value])]
    (if (and (get-in convergence [:forward :converges?])
             (number? g))
      {:formula {:coefs coefs
                 :g g
                 :mos/analysis (build-mos-analysis g)}}
      {:error :not-forward-convergent})))

(defn valid-generated-formula?
  [entry]
  (let [coefs (:coefs entry)]
    (and (map? entry)
         (map? coefs)
         (>= (count coefs) 2)
         (every? (fn [[lag coefficient]]
                   (and (integer? lag)
                        (pos? lag)
                        (integer? coefficient)
                        (not (zero? coefficient))))
                 coefs)
         (number? (:g entry))
         (sequential? (:mos/analysis entry)))))

(defn merge-generated-formulas
  [db-data stored]
  (let [db-data (vec db-data)
        generated (loop [entries (seq stored)
                         seen (set (map :coefs db-data))
                         out []]
                    (if-let [entry (first entries)]
                      (let [coefs (:coefs entry)]
                        (if (or (not (valid-generated-formula? entry))
                                (contains? seen coefs))
                          (recur (next entries) seen out)
                          (recur (next entries)
                                 (conj seen coefs)
                                 (conj out entry))))
                      out))]
    {:data (into db-data generated)
     :generated generated}))
