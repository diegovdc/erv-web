(ns wilson-tunings.home
  (:require
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.site-icon :as site-icon]
   [wilson-tunings.utils :refer [href]]))

(defn tool-link
  [route label]
  [:a {:class "ui-link block mb-4 text-xl" :href (href route)} label])

(defn screen []
  [:div {:class "wt__main-screen"}
   [site-icon/page-heading (tr :home.title)]
   [:p (tr :home.prompt)]
   [tool-link :routes/editor (tr :home.tool.editor)]
   [tool-link :routes/mos (tr :home.tool.mos)]
   [tool-link :routes/mos-v2 (tr :home.tool.mos-v2)]
   [tool-link :routes/marwa (tr :home.tool.marwa)]
   [tool-link :routes/cps (tr :home.tool.cps)]
   [tool-link :routes/cps-colors (tr :home.tool.cps-colors)]
   [tool-link :routes/constant-structure-analyzer (tr :home.tool.constant-structure)]
   [tool-link :routes/lattice-maker (tr :home.tool.lattice-maker)]
   [tool-link :routes/beating-analyzer (tr :home.tool.beating-analyzer)]
   [tool-link :routes/meru-catalog (tr :home.tool.meru-catalog)]
   [tool-link :routes/midi-test (tr :home.tool.midi-test)]
   [:div {:class "mt-10"}
    [:h2 (tr :home.tools.non-wilsonian)]
    [tool-link :routes/harmonic-experience
     (tr :home.tool.harmonic-experience)]
    [tool-link :routes/voice-leading (tr :home.tool.voice-leading)]]])
