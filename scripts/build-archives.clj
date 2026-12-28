(require '[archive.core :as core]
         '[archive.datasets :as datasets]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io])

(def target (io/file "archives"))
(def staging (io/file ".archives-build"))

(defn- delete-tree!
  [file]
  (when (.exists file)
    (when (.isDirectory file)
      (doseq [child (.listFiles file)]
        (delete-tree! child)))
    (io/delete-file file true)))

(defn- dependency-root
  []
  (some-> (io/resource "archive/datasets.clj")
          io/file
          .getParentFile
          .getParentFile
          .getParentFile))

(defn- sources-available?
  []
  (every? (fn [{:keys [zip dir]}]
            (let [input (cond
                          zip (core/input-file zip)
                          dir (core/input-file dir))]
              (and input (.exists input))))
          datasets/all))

(defn- copy-bundled-datasets!
  []
  (let [root (dependency-root)]
    (when-not root
      (throw (ex-info "Could not locate the scale-archive dependency"
                      {})))
    (let [source-dir (io/file root "resources" "data-sets")]
      (when-not (.exists source-dir)
        (throw (ex-info "scale-archive has no bundled data-sets directory"
                        {:path (.getPath source-dir)})))
      (doseq [{:keys [name]} datasets/all]
        (let [directory-file (io/file source-dir (str name "-directory.edn"))
              scale-dir (io/file source-dir name)
              entries (when (.exists directory-file)
                        (edn/read-string (slurp directory-file)))]
          (when-not (.exists directory-file)
            (throw (ex-info "Bundled archive directory is missing"
                            {:path (.getPath directory-file)})))
          (io/make-parents (io/file staging (str name "-directory.edn")))
          (io/copy directory-file
                   (io/file staging (str name "-directory.edn")))
          (doseq [id (distinct (keep :id entries))]
            (let [source (io/file scale-dir (str id ".edn"))
                  target (io/file staging name (str id ".edn"))]
              (when-not (.exists source)
                (throw (ex-info "Bundled archive scale file is missing"
                                {:path (.getPath source)})))
              (io/make-parents target)
              (io/copy source target))))))))

(println "Building scale archives from the scale-archive dependency...")
(delete-tree! staging)
(try
  (if (sources-available?)
    (do
      (println "Source archives found; regenerating from upstream sources.")
      (datasets/generate-data-sets! (.getPath staging)))
    (do
      (println "Upstream source zips are not tracked; copying the dependency's bundled datasets.")
      (copy-bundled-datasets!)))
  (delete-tree! target)
  (when-not (.renameTo staging target)
    (throw (ex-info "Could not replace archives directory"
                    {:staging (.getPath staging)
                     :target (.getPath target)})))
  (println "Scale archives written to archives/.")
  (finally
    (delete-tree! staging)))
