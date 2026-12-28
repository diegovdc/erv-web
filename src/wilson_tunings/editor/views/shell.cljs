(ns wilson-tunings.editor.views.shell
  (:require
   [wilson-tunings.editor.views.layout
    :refer
    [editor-layout]]
   [re-frame.core :as rf]
   [reagent.core :as r]
   [wilson-tunings.meru-catalog.core :as meru]
   [wilson-tunings.lattice :as lattice-config]
   [wilson-tunings.keyboard :as keyboard]
   [wilson-tunings.midi :as midi]
   [wilson-tunings.player :as player]
   [wilson-tunings.editor.subs]))

(def ^:private editor-state (rf/subscribe [:editor/document]))

(def editor-shell
   (r/create-class
   {:component-did-mount
    (fn []
      (rf/dispatch [:editor/load-libraries])
      (rf/dispatch [:editor/load-shared-link])
      (rf/dispatch [:editor/sync-current-runtime])
      (keyboard/install!
       {:on-note-on midi/trigger-note-on!
        :on-note-off midi/trigger-note-off!
        :start-audio! player/ensure-audio!}))
    :component-did-update
    (fn [_ _ _ _]
      (let [{:keys [scale-data visualizer]} @editor-state]
        (when (and (contains? #{:lattice :both} visualizer)
                   (not (lattice-config/ratio-based-scale? scale-data)))
          (rf/dispatch [:editor/set-visualizer :pitch-wheel]))))
    :component-will-unmount
    (fn []
      (keyboard/uninstall!)
      (rf/dispatch [:editor/close-scale-save-dialog])
      (rf/dispatch [:editor/close-scale-explorer])
      (rf/dispatch [:editor/close-session-save-dialog])
      (rf/dispatch [:editor/close-session-library])
      (rf/dispatch [:editor/close-share-dialog])
      (rf/dispatch [:editor/close-overlays])
      (reset! meru/selected-horogram nil)
      (swap! meru/filter-data assoc :favorites-only? false)
      (rf/dispatch [:editor/sync-current-runtime]))
    :reagent-render
    (fn []
      [editor-layout])}))
