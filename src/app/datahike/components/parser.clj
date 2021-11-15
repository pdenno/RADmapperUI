(ns app.datahike.components.parser
  (:require
   [app.components.config :refer [config]]
   [app.components.blob-store :as bs]
   ;;[app.datahike.components.auto-resolvers :refer [automatic-resolvers]] ; POD FIX THIS!
   ;;[app.datahike.components.datahike :refer [datahike-connections]]
   [app.datahike.components.delete-middleware :as delete]
   [app.datahike.components.save-middleware :as save]
   [app.model.account :as account]
   [app.model.invoice :as invoice]
   [app.model.schema-db :as schema]
   [app.model.timezone :as timezone]
   [app.model :refer [all-attributes]]
   [com.fulcrologic.rad.attributes :as attr]
   [com.fulcrologic.rad.blob :as blob]
   ;;[com.fulcrologic.rad.database-adapters.datomic :as datomic]
   [com.fulcrologic.rad.form :as form]
   [com.fulcrologic.rad.pathom :as pathom]
   [mount.core :refer [defstate]]
   [app.model.sales :as sales]
   [app.model.item :as item]
   [com.wsscode.pathom.core :as p]
   [com.fulcrologic.rad.type-support.date-time :as dt]
   [com.wsscode.pathom.connect :as pc]))

(pc/defresolver index-explorer [{::pc/keys [indexes]} _]
                {::pc/input  #{:com.wsscode.pathom.viz.index-explorer/id}
                 ::pc/output [:com.wsscode.pathom.viz.index-explorer/index]}
                {:com.wsscode.pathom.viz.index-explorer/index
                 (p/transduce-maps
                   (remove (comp #{::pc/resolve ::pc/mutate} key))
                   indexes)})

(defstate parser
  :start
  (pathom/new-parser config
    [(attr/pathom-plugin all-attributes)
     ;;(form/pathom-plugin save/middleware delete/middleware)
     ;;(datomic/pathom-plugin (fn [_env] {:production (:main datahike-connections)}))
     (blob/pathom-plugin bs/temporary-blob-store {:files         bs/file-blob-store
                                                  :avatar-images bs/image-blob-store})
     {::p/wrap-parser
      (fn transform-parser-out-plugin-external [parser]
        (fn transform-parser-out-plugin-internal [env tx]
          ;; TASK: This should be taken from account-based setting
          (dt/with-timezone "America/Los_Angeles"
            (if (and (map? env) (seq tx))
              (parser env tx)
              {}))))}]
    [;automatic-resolvers
     form/resolvers
     (blob/resolvers all-attributes)
     account/resolvers
     invoice/resolvers
     item/resolvers
     sales/resolvers
     timezone/resolvers
     schema/resolvers
     index-explorer]))
