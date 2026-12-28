(ns wilson-tunings.router.routes
  (:require
   [reitit.coercion.malli]
   [wilson-tunings.beating-analyzer.core :as beating-analyzer]
   [wilson-tunings.constant-structure-analyzer.core :as cs-analyzer]
   [wilson-tunings.cps-colors :as cps-colors]
   [wilson-tunings.cps.core :as cps]
   [wilson-tunings.design-system-palettes :as design-system-palettes]
   [wilson-tunings.design-system-tailwind :as design-system-tailwind]
   [wilson-tunings.design-system-tailwind-themes :as design-system-tailwind-themes]
   [wilson-tunings.editor.core :as editor]
   [wilson-tunings.home :as home]
   [wilson-tunings.harmonic-experience.core :as harmonic-experience]
   [wilson-tunings.lattice-maker.core :as lattice-maker]
   [wilson-tunings.marwa :as marwa]
   [wilson-tunings.meru-catalog.core :as meru-library]
   [wilson-tunings.mos :as mos]
   [wilson-tunings.mos2 :as mos2]
   [wilson-tunings.player :as player]
   [wilson-tunings.state :refer [state]]
   [wilson-tunings.osc-bridge :as osc-bridge]
   [wilson-tunings.voice-leading.core :as voice-leading]))

(defn test-route []
  [:div "hola"])

(def routes
  [["/"
    {:name      :routes/home
     :view      #'home/screen
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/editor"
    {:name      :routes/editor
     :view      #'editor/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/design-system-tailwind"
    {:name      :routes/design-system-tailwind
     :design-system? true
     :view      #'design-system-tailwind/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/design-system-tailwind-spectrum"
    {:name      :routes/design-system-tailwind-spectrum
     :design-system? true
     :view      #'design-system-tailwind-themes/spectrum-main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/design-system-tailwind-nocturne"
    {:name      :routes/design-system-tailwind-nocturne
     :design-system? true
     :view      #'design-system-tailwind-themes/nocturne-main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/design-system-tailwind-terrain"
    {:name      :routes/design-system-tailwind-terrain
     :design-system? true
     :view      #'design-system-tailwind-themes/terrain-main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/design-system-palettes"
    {:name      :routes/design-system-palettes
     :design-system? true
     :view      #'design-system-palettes/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/moments-of-symmetry"
    {:name      :routes/mos
     :view      #'mos/main
     :controllers
     [{:start (fn [_params])

       :stop  (fn [_params])}]}]
   ["/moments-of-symmetry-v2"
    {:name      :routes/mos-v2
     :view      #'mos2/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/marwa-permutations"
    {:name      :routes/marwa
     :view      #'marwa/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/cps"
    {:name      :routes/cps
     :view      #'cps/main
     :coercion reitit.coercion.malli/coercion
     :parameters {:query [:map
                          [:tidal-names {:optional true} boolean?]
                          [:factors {:optional true} string?]
                          [:set-size {:optional true} string?]]}
     :controllers [{:start (fn [params]
                             (swap! state
                                    (fn [state*]
                                      (-> state*
                                          (update :factors #(or (:factors params) %))
                                          (update :set-size #(or (:set-size params) %))
                                          (update :period #(or (:period params) %))))))
                    :stop  (fn [_params])
                    :identity (fn [match]
                                (-> match :parameters :query))}]}]
   ["/cps-colors"
    {:name      :routes/cps-colors
     :view      #'cps-colors/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/constant-structure-analyzer"
    {:name      :routes/constant-structure-analyzer
     :view      #'cs-analyzer/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/lattice-maker"
    {:name      :routes/lattice-maker
     :view      #'lattice-maker/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/harmonic-experience"
    {:name      :routes/harmonic-experience
     :view      #'harmonic-experience/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/voice-leading"
    {:name      :routes/voice-leading
     :view      #'voice-leading/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/beating-analyzer"
    {:name      :routes/beating-analyzer
     :view      #'beating-analyzer/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/meru-catalog"
    {:name      :routes/meru-catalog
     :view      #'meru-library/main
     :controllers
     [{:start (fn [_params]
                (meru-library/set-url-sync! true))
       :stop  (fn [_params]
                (meru-library/set-url-sync! false))}]}]
   ["/midi-test"
    {:name      :routes/midi-test
     :view      #'player/test-page
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]
   ["/osc-bridge"
    {:name      :routes/osc-bridge
     :view      #'osc-bridge/main
     :controllers
     [{:start (fn [_params])
       :stop  (fn [_params])}]}]])
