(ns app.ui.mapedit
  "Container for the editing activity."
  (:require
   ;;[app.ui.account-forms :as account-forms]
   ;;[app.ui.item-forms :as item-forms]
   ;;[app.ui.sales-report :as sales]
   [app.ui.src-schema :as source]
   ;[app.ui.tar-forms :as target]
   ;[app.ui.map-editor :as editor]
   [com.fulcrologic.rad.control :as control]
   [com.fulcrologic.rad.control-options :as copt]
   [com.fulcrologic.rad.container-options :as co]
   ;;[com.fulcrologic.rad.options-util :refer [child-classes]]
   [com.fulcrologic.rad.container :as container :refer [defsc-container]]
   #?(:cljs [com.fulcrologic.fulcro.dom :as dom]
      :clj  [com.fulcrologic.fulcro.dom-server :as dom])
   [taoensso.timbre :as log]))

(defsc-container MapEdit [this props]
  ;; In the RAD demo, the children were three things each with a file defining these defsc-report.
  ;; It seems reasonable to push everything I have now into a single FORM???
  ;; Forms "obtain data from source(s) for the primary purpose of editing that data." WHEREAS
  ;; Reports "Obtain data from source(s) which is often derived or read-only (may include aggregations, inferences, etc.)."
  {co/children         {:src-schema      source/SourceSchema
                        #_#_:tar-schema      target/SchemaForm
                        #_#_:map-editor      editor/EditorForm}
                       #_{:sales     sales/RealSalesReport       ; defsc-report
                          :customers account-forms/AccountList   ; defsc-report
                          :inventory item-forms/InventoryReport} ; defsc-report
   co/layout           [[{:id :src-schema :width 16} #_{:id :tar-schema :width 8}]
                        #_[{:id :map-editor :width 16}]
                        #_[{:id :src-data   :width 8} {:id :tar-data   :width 8}]]
   co/route            "map-editor"
   co/title            "Mapping"
   ;; I'm thinking to keep something like this for picking source and target schema 
   ;; (And how did I get data? I think I'll need a "Projects" thing under a user dashboard.)
   copt/controls       {::refresh {:type   :button
                                   :label  "Refresh"
                                   :action (fn [container] (control/run! container))}}
  copt/control-layout {:action-buttons [::refresh]
                        ;; these inputs are pulled up from nested reports (any control that is not marked local will be)
                        :inputs         [[:start-date :end-date]]}})
