(ns wilson-tunings.scale-archive
  (:require
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.walk :as walk]
   [erv.utils.exact :as exact]
   [erv.utils.scale :as scale-utils]
   [reagent.core :as r]
   [wilson-tunings.favorites :as favorites]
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
    :scales-base-url "/archives/scala-archive/"}
   {:id :semantic-danielou-53
    :label "Semantic Danielou 53"
    :directory-url "/archives/semantic-danielou-53-directory.edn"
    :scales-base-url "/archives/semantic-danielou-53/"}
   {:id :narenratan-scale-library
    :label "Narenratan Scale Library"
    :directory-url "/archives/narenratan-scale-library-directory.edn"
    :scales-base-url "/archives/narenratan-scale-library/"}])

(def default-archive-id :scala-archive)
(defonce selected-archive-id (r/atom nil))

(defn archive-database
  [archive-id]
  (some (fn [database]
          (when (= archive-id (:id database))
            database))
        archive-databases))

(defn current-database
  []
  (archive-database @selected-archive-id))

(def default-filters
  {:size ""
   :description ""
   :filename ""
   :rational :any
   :favorites? false})

(defonce archive-directory (r/atom nil))
(defonce directory-error (r/atom nil))
(defonce directory-promise (atom nil))
(defonce directory-request-token (atom 0))
(defonce filters (r/atom default-filters))
(defonce page (r/atom 0))
(defonce scale-cache (r/atom {}))
(defonce scale-promises (r/atom {}))
(defonce scale-errors (r/atom {}))
(defonce selected-id (r/atom nil))

(defonce mini-size (r/atom ""))
(defonce mini-rational (r/atom :any))
(defonce mini-favorites-only? (r/atom false))
(defonce mini-selected-id (r/atom nil))
(defonce mini-rotation (r/atom 0))
(defonce mini-rotation-input (r/atom "0"))
(defonce mini-request-token (r/atom 0))

(defn- scale-cache-key
  [database id]
  (when (and database (some? id))
    [(:id database) id]))

(defn- current-scale-cache-key
  [id]
  (scale-cache-key (current-database) id))

(defn- cached-scale
  [id]
  (when-let [key (current-scale-cache-key id)]
    (get @scale-cache key)))

(defn- cached-scale-error
  [id]
  (when-let [key (current-scale-cache-key id)]
    (get @scale-errors key)))

(defn- scale-loading?
  [id]
  (when-let [key (current-scale-cache-key id)]
    (contains? @scale-promises key)))

(defn valid-entry?
  [{:keys [id filename]}]
  (and (string? id)
       (not (str/blank? id))
       (or (nil? filename)
           (string? filename))))

(defn entry-label
  "Display label for an archive entry. Unnamed scales are identified by ID."
  [{:keys [id filename]}]
  (if (str/blank? filename)
    id
    filename))

(defn- unique-entries-by-id
  [entries]
  (loop [remaining (seq entries)
         seen #{}
         result []]
    (if-let [entry (first remaining)]
      (let [id (:id entry)]
        (if (contains? seen id)
          (recur (next remaining) seen result)
          (recur (next remaining)
                 (conj seen id)
                 (conj result entry))))
      result)))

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
         (str/includes? (lower-trim (entry-label entry)) filename-query))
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
  "Parse an archive scale value. Exact intervals stay exact when the period is
  exact; a native period normalizes note ratios to native values."
  [text]
  (let [parsed (-> text quote-exact-numbers edn/read-string)
        scale (normalize-native-period-ratios
               (restore-exact-values parsed))]
    (mapv identity scale)))

(defn- archive-whitespace?
  [ch]
  (or (= ch " ")
      (= ch "\n")
      (= ch "\r")
      (= ch "\t")
      (= ch ",")))

(defn- skip-archive-whitespace
  [text index]
  (let [n (count text)]
    (loop [i index]
      (cond
        (>= i n) i
        (archive-whitespace? (.charAt text i)) (recur (inc i))
        (= ";" (.charAt text i))
        (let [newline (.indexOf text "\n" i)]
          (recur (if (neg? newline) n (inc newline))))
        :else i))))

(defn- scan-archive-string
  [text start]
  (let [n (count text)]
    (loop [i (inc start)
           escaped? false]
      (cond
        (>= i n) (throw (ex-info "Unterminated string in scale archive file"
                                 {}))
        escaped? (recur (inc i) false)
        (= "\\" (.charAt text i)) (recur (inc i) true)
        (= "\"" (.charAt text i)) (inc i)
        :else (recur (inc i) false)))))

(defn- archive-token-delimiter?
  [ch]
  (or (archive-whitespace? ch)
      (= ch "\"")
      (= ch "}")
      (= ch "]")
      (= ch ")")
      (= ch ";")))

(defn- scan-archive-atom
  [text start]
  (let [n (count text)]
    (loop [i start]
      (if (or (>= i n)
              (archive-token-delimiter? (.charAt text i)))
        i
        (recur (inc i))))))

(declare scan-archive-value)

(defn- scan-archive-delimited
  [text open-index close-ch]
  (let [n (count text)]
    (loop [i (skip-archive-whitespace text (inc open-index))]
      (cond
        (>= i n)
        (throw (ex-info "Unterminated collection in scale archive file" {}))
        (= close-ch (.charAt text i)) (inc i)
        :else (recur (skip-archive-whitespace
                      text
                      (scan-archive-value text i)))))))

(defn- scan-archive-value
  [text start]
  (let [n (count text)
        i (skip-archive-whitespace text start)]
    (when (>= i n)
      (throw (ex-info "Missing value in scale archive file" {})))
    (let [ch (.charAt text i)]
      (cond
        (= ch "\"") (scan-archive-string text i)
        (= ch "{") (scan-archive-delimited text i "}")
        (= ch "[") (scan-archive-delimited text i "]")
        (= ch "(") (scan-archive-delimited text i ")")
        (= ch "#")
        (let [next-i (inc i)
              next-ch (when (< next-i n) (.charAt text next-i))]
          (cond
            (= next-ch "{") (scan-archive-delimited text next-i "}")
            (= next-ch "(") (scan-archive-delimited text next-i ")")
            (= next-ch "_")
            (scan-archive-value
             text
             (scan-archive-value text (inc next-i)))
            :else (scan-archive-atom text i)))
        :else (scan-archive-atom text i)))))

(defn- archive-map-fields
  [text]
  (let [n (count text)
        open (skip-archive-whitespace text 0)]
    (when (or (>= open n)
              (not= "{" (.charAt text open)))
      (throw (ex-info "Scale archive file is not an EDN map" {})))
    (loop [i (skip-archive-whitespace text (inc open))
           fields {}]
      (let [i (skip-archive-whitespace text i)]
        (cond
          (>= i n)
          (throw (ex-info "Unterminated map in scale archive file" {}))
          (= "}" (.charAt text i)) fields
          :else
          (let [key-start i
                key-end (scan-archive-atom text i)]
            (when (= key-start key-end)
              (throw (ex-info "Invalid key in scale archive file" {})))
            (let [key (edn/read-string (subs text key-start key-end))
                  value-start (skip-archive-whitespace text key-end)
                  value-end (scan-archive-value text value-start)]
              (recur (skip-archive-whitespace text value-end)
                     (assoc fields key [value-start value-end])))))))))

(defn- archive-field-text
  [text fields key]
  (when-let [[start end] (get fields key)]
    (subs text start end)))

(defn parse-archive-file
  "Parse a recreated archive file into its metadata map and normalized scale.
  The metadata map is read normally so its quoted :content string is preserved;
  only the :scale value goes through the exact-ratio reader."
  [text]
  (let [fields (archive-map-fields text)
        file-meta (some-> (archive-field-text text fields :meta)
                          edn/read-string)
        scale-text (archive-field-text text fields :scale)]
    (when-not (map? file-meta)
      (throw (ex-info "Scale archive file has no metadata map" {})))
    (when-not (string? scale-text)
      (throw (ex-info "Scale archive file has no scale" {})))
    {:meta file-meta
     :scale (parse-scale-data scale-text)}))

(defn archive-scale-data
  ([entry scale]
   (archive-scale-data entry scale nil))
  ([entry scale file-meta]
   {:meta {:period (:bounding-period (first scale))
           :scale-archive/id (or (:id file-meta) (:id entry))
           :scale-archive/source (:scale entry)
           :scale-archive/source-url (:source file-meta)
           :scale-archive/filename (entry-label entry)
           :scale-archive/description (:description entry)
           :scale-archive/rational? (:rational? entry)
           :scale-archive/size (:size entry)
           :scale-archive/content (when (string? (:content file-meta))
                                    (:content file-meta))
           :scale-archive/rotation 0}
    :scale scale}))

(defn- scale-url
  [entry database]
  (str (:scales-base-url database)
       (js/encodeURIComponent (str (:id entry))) ".edn"))

(defn- ensure-scale!
  [entry]
  (let [database (current-database)
        label (entry-label entry)
        key (scale-cache-key database (:id entry))]
    (cond
      (nil? database)
      (js/Promise.resolve nil)

      (contains? @scale-cache key)
      (js/Promise.resolve (get @scale-cache key))

      (contains? @scale-promises key)
      (get @scale-promises key)

      :else
      (let [promise (-> (js/fetch (scale-url entry database))
                        (.then (fn [response]
                                 (if (.-ok response)
                                   (.text response)
                                   (throw (js/Error.
                                           (tr :scale-archive.error.filename {:filename label}))))))
                        (.then (fn [text]
                                 (let [parsed (parse-archive-file text)]
                                   (swap! scale-cache assoc key parsed)
                                   (swap! scale-errors dissoc key)
                                   parsed)))
                        (.catch (fn [error]
                                  (swap! scale-errors assoc key
                                         (or (.-message error)
                                             (tr :scale-archive.error.scale)))
                                  nil))
                        (.then (fn [parsed]
                                 (swap! scale-promises dissoc key)
                                 parsed)))]
        (swap! scale-promises assoc key promise)
        promise))))

(defn restore-scale-by-id!
  "Fetch an archive scale by id and return it as scale data, applying rotation.

  Resolves to nil when the scale cannot be fetched or parsed."
  ([id] (restore-scale-by-id! id 0))
  ([id rotation]
   (if (or (not (string? id)) (str/blank? id))
     (js/Promise.resolve nil)
     (-> (ensure-scale! {:id id :filename id})
         (.then
          (fn [parsed]
            (when parsed
              (let [file-meta (:meta parsed)
                    base-scale (:scale parsed)
                    note-count (count base-scale)
                    rotation* (if (pos? note-count)
                                (mod (int (or rotation 0)) note-count)
                                0)
                    rotated (if (zero? rotation*)
                              base-scale
                              (scale-utils/rotate-scale rotation* base-scale))
                    rational? (every? #(exact/exact? (:bounded-ratio %))
                                      rotated)
                    entry {:id id
                           :scale (:scale file-meta)
                           :size (or (:size file-meta) note-count)
                           :filename (or (:filename file-meta) id)
                           :description (:description file-meta)
                           :rational? rational?}]
                (assoc-in (archive-scale-data entry rotated file-meta)
                          [:meta :scale-archive/rotation]
                          rotation*)))))))))

(declare ensure-directory! select-archive!)

(defn restore-scale-by-filename!
  "Fetch an archive scale by filename or ID and return it with rotation applied.

  Resolves to nil when the filename is unknown or the scale cannot be loaded."
  ([filename]
   (restore-scale-by-filename! filename 0
                              (or @selected-archive-id
                                  default-archive-id)))
  ([filename rotation]
   (restore-scale-by-filename! filename rotation
                              (or @selected-archive-id
                                  default-archive-id)))
  ([filename rotation archive-id]
   (let [archive-id (cond
                      (nil? archive-id) default-archive-id
                      (archive-database archive-id) archive-id
                      :else nil)]
     (if (or (nil? archive-id)
             (not (string? filename))
             (str/blank? filename))
       (js/Promise.resolve nil)
       (do
         (when (not= archive-id @selected-archive-id)
           (select-archive! archive-id))
         (-> (ensure-directory!)
             (.then
              (fn [entries]
                (when (and (= archive-id @selected-archive-id)
                           entries)
                  (when-let [entry (some (fn [entry]
                                           (when (or (= filename (:filename entry))
                                                     (= filename (:id entry)))
                                             entry))
                                         entries)]
                    (restore-scale-by-id! (:id entry) rotation)))))))))))

(defn- filtered-entries
  []
  (let [entries (filter-entries (or @archive-directory []) @filters)]
    (if (:favorites? @filters)
      (filterv (fn [entry]
                 (favorites/archive-favorite? (:id entry)))
               entries)
      entries)))

(defn- load-page-scales!
  []
  (let [entries (filtered-entries)
        entries* (page-slice entries (page-index entries @page))]
    (doseq [entry entries*]
      (ensure-scale! entry))))

(defn- ensure-directory!
  []
  (let [database (current-database)]
    (cond
      (nil? database)
      (js/Promise.resolve nil)

      @archive-directory
      (do
        (load-page-scales!)
        (js/Promise.resolve @archive-directory))

      @directory-promise
      @directory-promise

      :else
      (let [_ (reset! directory-error nil)
            request-token (swap! directory-request-token inc)
            archive-id (:id database)
            promise
            (-> (js/fetch (:directory-url database))
                (.then (fn [response]
                         (if (.-ok response)
                           (.text response)
                           (throw (js/Error.
                                   (tr :scale-archive.error.directory))))))
                (.then (fn [text]
                         (let [entries (->> (edn/read-string text)
                                            (filter valid-entry?)
                                            unique-entries-by-id
                                            vec)]
                           (when (and (= request-token @directory-request-token)
                                      (= archive-id @selected-archive-id))
                             (reset! archive-directory entries)
                             (load-page-scales!))
                           entries)))
                (.catch (fn [error]
                          (when (= request-token @directory-request-token)
                            (reset! directory-error
                                    (or (.-message error)
                                        (tr :scale-archive.error.directory))))
                          nil))
                (.then (fn [entries]
                         (when (= request-token @directory-request-token)
                           (reset! directory-promise nil))
                         entries)))]
        (reset! directory-promise promise)
        promise))))

(defn- mini-filter-entries
  [rational-only?]
  (let [size-text (str/trim (str (or @mini-size "")))]
    (if (str/blank? size-text)
      []
      (let [entries (->> (filter-entries
                          (or @archive-directory [])
                          {:size size-text
                           :description ""
                           :filename ""
                           :rational (if rational-only? true @mini-rational)})
                         (sort-by (fn [entry]
                                    (str/lower-case (str (entry-label entry))))))]
        (if @mini-favorites-only?
          (filterv (fn [entry]
                     (favorites/archive-favorite? (:id entry)))
                   entries)
          (vec entries))))))

(defn- clear-mini-selection!
  []
  (reset! mini-selected-id nil)
  (reset! mini-rotation 0)
  (reset! mini-rotation-input "0")
  (swap! mini-request-token inc))

(defn- select-archive!
  "Select an archive id (or nil to clear) and load its directory."
  [archive-id]
  (let [archive-id (when-let [database (archive-database archive-id)]
                     (:id database))]
    (if (= archive-id @selected-archive-id)
      (if archive-id
        (ensure-directory!)
        (js/Promise.resolve nil))
      (do
        (reset! selected-archive-id archive-id)
        (reset! archive-directory nil)
        (reset! directory-error nil)
        (reset! directory-promise nil)
        (swap! directory-request-token inc)
        (reset! filters default-filters)
        (reset! page 0)
        (reset! selected-id nil)
        (clear-mini-selection!)
        (if archive-id
          (ensure-directory!)
          (js/Promise.resolve nil))))))

(defn- set-mini-size!
  [value]
  (reset! mini-size value)
  (clear-mini-selection!))

(defn- set-mini-rational!
  [value]
  (reset! mini-rational value)
  (clear-mini-selection!))

(defn- set-mini-favorites-only!
  [value]
  (reset! mini-favorites-only? value)
  (clear-mini-selection!))

(defn- mini-selected-entry
  ([] (mini-selected-entry false))
  ([rational-only?]
   (some (fn [entry]
           (when (and (= (:id entry) @mini-selected-id)
                      (or (not rational-only?)
                          (:rational? entry)))
             entry))
         @archive-directory)))

(defn- commit-mini-entry!
  [entry on-commit]
  (let [id (:id entry)
        token (swap! mini-request-token inc)]
    (reset! mini-selected-id id)
    (reset! mini-rotation 0)
    (reset! mini-rotation-input "0")
    (-> (ensure-scale! entry)
        (.then (fn [parsed]
                 (when (and parsed
                            (= token @mini-request-token)
                            (= id @mini-selected-id))
                   (let [applied? (on-commit
                                   (archive-scale-data
                                    entry
                                    (:scale parsed)
                                    (:meta parsed)))]
                     (when (false? applied?)
                       (clear-mini-selection!)))))))))

(defn- apply-mini-rotation!
  [rotation on-commit rational-only?]
  (when-let [entry (mini-selected-entry rational-only?)]
    (when-let [parsed (cached-scale (:id entry))]
      (let [base-scale (:scale parsed)
            note-count (count base-scale)]
        (when (pos? note-count)
          (let [rotation (mod rotation note-count)
                previous-rotation @mini-rotation
                rotated (scale-utils/rotate-scale rotation base-scale)
                scale-data (-> (archive-scale-data
                                entry rotated (:meta parsed))
                               (assoc-in [:meta :scale-archive/rotation]
                                         rotation))]
            (swap! mini-request-token inc)
            (reset! mini-rotation rotation)
            (reset! mini-rotation-input (str rotation))
            (when (false? (on-commit scale-data))
              (reset! mini-rotation previous-rotation)
              (reset! mini-rotation-input (str previous-rotation)))))))))

(defn- rotate-mini-scale!
  [delta on-commit rational-only?]
  (apply-mini-rotation! (+ @mini-rotation delta) on-commit rational-only?))

(defn- set-mini-rotation-input!
  [value on-commit rational-only?]
  (reset! mini-rotation-input value)
  (let [text (str/trim (str value))]
    (when (re-matches #"-?\d+" text)
      (let [rotation (js/parseInt text 10)]
        (when (and (not (js/Number.isNaN rotation))
                   (not= rotation @mini-rotation))
          (apply-mini-rotation! rotation on-commit rational-only?))))))

(defn sync-mini-selection!
  "Mirror a scale chosen elsewhere into the mini archive browser."
  [scale-data]
  (let [meta* (:meta scale-data)
        archive-id (or (let [source (:scale-archive/source meta*)]
                         (when (archive-database source) source))
                       (when (archive-database @selected-archive-id)
                         @selected-archive-id)
                       default-archive-id)
        id (:scale-archive/id meta*)
        filename (:scale-archive/filename meta*)]
    (when (and archive-id (or id filename))
      (-> (select-archive! archive-id)
          (.then
           (fn [entries]
             (when (and (= archive-id @selected-archive-id)
                        entries)
               (let [entry (or (when id
                                 (some (fn [entry]
                                         (when (= id (:id entry))
                                           entry))
                                       entries))
                               (when filename
                                 (some (fn [entry]
                                         (when (= filename (:filename entry))
                                           entry))
                                       entries)))]
                 (when entry
                   (swap! mini-request-token inc)
                   (reset! mini-size
                           (str (or (:scale-archive/size meta*)
                                    (:size entry)
                                    (count (:scale scale-data)))))
                   (reset! mini-rational :any)
                   (reset! mini-selected-id (:id entry))
                   (reset! mini-rotation
                           (or (:scale-archive/rotation meta*) 0))
                   (reset! mini-rotation-input (str @mini-rotation)))))))))))

(defn- select-entry!
  [entry]
  (reset! selected-id (:id entry))
  (-> (ensure-scale! entry)
      (.then (fn [parsed]
               (when parsed
                 (runtime/set-scale!
                  {:context [(archive-scale-data
                              entry (:scale parsed) (:meta parsed))]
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
  (let [id (:id entry)
        scale (:scale (cached-scale id))
        error (cached-scale-error id)]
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
  (let [{:keys [size description filename rational favorites?]} @filters]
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
     [:label {:style {:display "flex"
                      :align-items "center"
                      :gap 4
                      :padding-bottom 4
                      :font-size "var(--text-xs)"}}
      [:input {:type "checkbox"
               :checked (boolean favorites?)
               :data-testid "scale-archive-filter-favorites"
               :on-change (fn [event]
                            (set-filter! :favorites?
                                         (.. event -target -checked))) :class "ui-check"}]
      (tr :favorites.only)]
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
  [:tr {:key (:id entry)
        :data-testid "scale-archive-row"
        :style {:cursor "pointer"}
        :on-click (fn [_] (select-entry! entry))}
   [:td {:style {:vertical-align "top"
                 :padding "6px 8px 6px 0"}}
    (:description entry)]
   [:td {:style {:vertical-align "top"
                 :padding "6px 8px"}}
    [:div (entry-label entry)]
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
    [:div {:style {:display "flex"
                   :align-items "center"
                   :gap 6}}
     [favorites/favorite-toggle-button
      {:favorite? (favorites/archive-favorite? (:id entry))
       :testid "scale-archive-favorite"
       :on-toggle (fn []
                    (favorites/toggle-archive-favorite! (:id entry)))}]
     [:button {:type "button"
               :aria-label (tr :scale-archive.preview-aria
                                {:filename (entry-label entry)})
               :data-testid "scale-archive-open"
               :on-click (fn [event]
                           (.stopPropagation event)
                           (select-entry! entry)) :class "ui-button"}
      (tr :scale-archive.preview)]]]])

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
           ^{:key (:id entry)}
           [result-row entry])]])]))

(defn- selected-entry
  []
  (when-let [id @selected-id]
    (some (fn [entry]
            (when (= id (:id entry))
              entry))
          @archive-directory)))

(defn- detail-view
  [{:keys [on-choose on-test-note]} entry]
  (let [id (:id entry)
        parsed (cached-scale id)
        scale (:scale parsed)
        error (cached-scale-error id)
        loading? (scale-loading? id)]
    [:div {:data-testid "scale-archive-detail"}
     [:button {:type "button"
               :data-testid "scale-archive-back"
               :on-click (fn [_] (reset! selected-id nil)) :class "ui-button"}
      (tr :scale-archive.back)]
     [:div {:style {:display "flex"
                    :align-items "center"
                    :gap 8}}
      [:h3 {:style {:margin-bottom 4}} (:description entry)]
      [favorites/favorite-toggle-button
       {:favorite? (favorites/archive-favorite? id)
        :testid "scale-archive-detail-favorite"
        :on-toggle (fn []
                     (favorites/toggle-archive-favorite! id))}]]
     [:div {:style {:font-size "var(--text-xs)"
                    :color "var(--color-ink-muted)"
                    :margin-bottom 8}}
      (tr (if (:rational? entry)
            :scale-archive.detail-meta.rational
            :scale-archive.detail-meta.non-rational)
          {:filename (entry-label entry)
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
                               (on-choose (archive-scale-data
                                           entry
                                           (:scale parsed)
                                           (:meta parsed)))) :class "ui-button"}
          (tr :scale-archive.use-scale)]]]

       :else
       [:p (tr :scale-archive.loading-scale)])]))

(defn- archive-select
  [testid]
  (let [selected @selected-archive-id]
    [:label {:style {:display "flex"
                     :flex-direction "column"
                     :gap 2
                     :font-size "var(--text-xs)"}}
     [:span (tr :scale-archive.filter.archive)]
     [:select {:value (if selected (name selected) "")
               :data-testid testid
               :on-change (fn [event]
                            (let [value (.. event -target -value)]
                              (select-archive! (when (seq value)
                                                 (keyword value)))))
               :class "ui-select w-auto"}
      [:option {:value ""} (tr :scale-archive.choose-archive)]
      (for [database archive-databases]
        ^{:key (:id database)}
        [:option {:value (name (:id database))} (:label database)])]]))

(defn- picker-content
  [props]
  (let [error @directory-error
        directory @archive-directory
        entry (selected-entry)
        database (current-database)]
    [:div {:data-testid "scale-archive-picker"}
     [:h2 {:style {:margin-top 0}} (tr :scale-archive.title)]
     [archive-select "scale-archive-archive"]
     (cond
       (nil? database)
       [:p {:style {:margin "8px 0"
                    :font-size "var(--text-xs)"
                    :color "var(--color-ink-muted)"}}
        (tr :scale-archive.choose-archive-first)]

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
  (reset! selected-id nil)
  (ensure-directory!))

(defonce picker-component
  (r/create-class
   {:component-did-mount
    (fn []
      (start-picker!))
    :component-will-unmount
    (fn []
      (reset! selected-id nil))
    :reagent-render
    (fn [props]
      [picker-modal props])}))

(defn picker
  [props]
  [picker-component props])

(defn- mini-browser-view
  [on-commit rational-only?]
  (let [database (current-database)
        archive-selected? (some? database)
        entries (mini-filter-entries rational-only?)
        options (mapv (fn [entry]
                        {:value (:id entry)
                         :label (entry-label entry)
                         :description (:description entry)})
                      entries)
        size-text (str/trim (str (or @mini-size "")))
        selected (mini-selected-entry rational-only?)
        selected-id (when selected (:id selected))
        base-scale (when selected-id
                     (:scale (cached-scale selected-id)))
        directory-ready? (and archive-selected?
                              (some? @archive-directory))
        placeholder (cond
                      (not archive-selected?)
                      (tr :scale-archive.choose-archive-first)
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
      [archive-select "scale-archive-mini-archive"]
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
      (when-not rational-only?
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
          [:option {:value "false"} (tr :scale-archive.filter.non-rational)]]])
      [:label {:style {:display "flex"
                       :align-items "center"
                       :gap 4
                       :padding-bottom 4
                       :font-size "var(--text-xs)"}}
       [:input {:type "checkbox"
                :checked @mini-favorites-only?
                :data-testid "scale-archive-mini-favorites-only"
                :on-change (fn [event]
                             (set-mini-favorites-only!
                              (.. event -target -checked))) :class "ui-check"}]
       (tr :favorites.only)]]
     [quick-select/quick-select
      {:id "editor-scale-archive-mini-select"
       :label (tr :scale-archive.table.scale)
       :value selected-id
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
                                                        (:id entry))
                                                 entry))
                                            entries)]
                        (commit-mini-entry! entry on-commit))))
       :on-left (fn [_] (rotate-mini-scale! -1 on-commit rational-only?))
       :on-right (fn [_] (rotate-mini-scale! 1 on-commit rational-only?))}]
     (when selected
       [:div {:style {:display "flex"
                      :align-items "center"
                      :gap 6
                      :margin-top 8}}
        [favorites/favorite-toggle-button
         {:favorite? (favorites/archive-favorite? selected-id)
          :testid "scale-archive-mini-favorite"
          :on-toggle (fn []
                       (favorites/toggle-archive-favorite! selected-id)
                       (when (and @mini-favorites-only?
                                  (not (favorites/archive-favorite? selected-id)))
                         (clear-mini-selection!)))}]
        [:span {:style {:font-size "var(--text-2xs)"
                        :color "var(--color-ink-muted)"}}
         (entry-label selected)]])
     (when-let [error (when selected-id
                        (cached-scale-error selected-id))]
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
                               on-commit
                               rational-only?)) :class "ui-input w-auto"}]])]))

(defn- mini-browser-component
  []
  (r/create-class
   {:component-did-mount
    (fn [this]
      (ensure-directory!)
      (let [rational-only? (:rational-only? (r/props this))]
        (when-let [entry (mini-selected-entry rational-only?)]
          (ensure-scale! entry))))
    :reagent-render
    (fn [props]
      [mini-browser-view (:on-commit props) (:rational-only? props)])}))

(defonce mini-browser-instance
  (mini-browser-component))

(defn mini-browser
  [props]
  [mini-browser-instance props])
