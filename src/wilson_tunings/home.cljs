(ns wilson-tunings.home
  (:require
   [wilson-tunings.utils :refer [href]]))

(defn tool-link
  [route label]
  [:a {:class "ui-link block mb-4 text-xl" :href (href route)} label])

(defn screen []
  [:div {:class "wt__main-screen"}
   [:h1 "Tools for exploring some of Erv Wilson's scale concepts"]
   [:p "What do you want to see?"]
   [tool-link :routes/editor "Scale editor"]
   [tool-link :routes/mos "Moments of symmetry calculator"]
   [tool-link :routes/mos-v2 "Moments of symmetry calculator (V2)"]
   [tool-link :routes/marwa "Marwa Permutations"]
   [tool-link :routes/cps "CPS Calculator"]
   [tool-link :routes/cps-colors "CPS Color (experiment)"]
   [tool-link :routes/constant-structure-analyzer "Constant Structure Analyzer"]
   [tool-link :routes/lattice-maker "Lattice Maker"]
   [tool-link :routes/beating-analyzer "Beating Analyzer"]
   [tool-link :routes/meru-catalog "Mount Meru Catalog (recurrent series data explorer)"]
   [tool-link :routes/midi-test "MIDI Test"]
   [:div {:class "mt-10"}
    [:h2 "Non-wilsonian tools"]
    [tool-link :routes/voice-leading "Voice Leading Calculator"]]])
