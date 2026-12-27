(ns _build_hooks.browser
  (:require [clojure.java.shell :as sh]))

(defn copy-index
  {:shadow.build/stage :flush}
  [state & _args]
  (sh/sh "cp" "src/_build_hooks/index.html" "build/browser")
  (sh/sh "cp"
         "src/_build_hooks/meru-convergences-1_mos-analysis.edn"
         "build/browser")
  (sh/sh "rm" "-rf" "build/browser/archives")
  (sh/sh "cp" "-R" "archives" "build/browser")
  (sh/sh "rm" "-rf" "build/browser/site-icons")
  (sh/sh "cp" "-R" "site-icons" "build/browser")
  state)
