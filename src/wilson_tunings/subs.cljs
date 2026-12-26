(ns wilson-tunings.subs
  (:require
   [re-frame.core :as rf :refer [reg-sub]]))

(reg-sub
 :current-route
 (fn [db]
   (:current-route db)))

(reg-sub
 :query-params
 :<- [:current-route]
 (fn [current-route]
   (:query (:parameters current-route))))

(reg-sub
 :theme/ui
 (fn [db]
   (:theme/ui db)))

(reg-sub
 :theme/visualizer
 (fn [db]
   (:theme/visualizer db)))
