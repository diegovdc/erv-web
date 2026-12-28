(require '[archive.datasets :as datasets]
         '[clojure.java.io :as io])

(defn- delete-tree!
  [file]
  (when (.exists file)
    (when (.isDirectory file)
      (doseq [child (.listFiles file)]
        (delete-tree! child)))
    (io/delete-file file true)))

(def target (io/file "archives"))
(def staging (io/file ".archives-build"))

(println "Building scale archives from ../scale-archives...")
(delete-tree! staging)
(try
  (datasets/generate-data-sets! (.getPath staging))
  (delete-tree! target)
  (when-not (.renameTo staging target)
    (throw (ex-info "Could not replace archives directory"
                    {:staging (.getPath staging)
                     :target (.getPath target)})))
  (println "Scale archives written to archives/.")
  (finally
    (delete-tree! staging)))
