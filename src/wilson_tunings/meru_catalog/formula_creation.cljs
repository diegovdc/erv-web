(ns wilson-tunings.meru-catalog.formula-creation
  (:require
   [erv.meru.analysis :as meru-analysis]
   [wilson-tunings.meru-catalog.search :as search]))

;; TODO: Support series that converge backward.
(defn create-formula-entry
  [coefs]
  (try
    (let [convergence (meru-analysis/classify-convergence coefs)]
      (search/formula-entry-from-convergence coefs convergence))
    (catch :default _
      {:error :convergence-unsupported})))
