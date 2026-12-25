(ns wilson-tunings.editor.document
  "Temporary synchronous document store.

  The active editor document lives in app-db. Existing action code still uses
  atom-like updates while those actions are converted to named events."
  (:require [re-frame.core :as rf]))

(defn update!
  [f & args]
  (let [document (apply f @(rf/subscribe [:editor/document]) args)]
    (rf/dispatch-sync [:editor/replace-document document])
    document))

(defn replace!
  [document]
  (rf/dispatch-sync [:editor/replace-document document])
  document)
