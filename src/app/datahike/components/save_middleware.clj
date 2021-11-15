(ns app.datahike.components.save-middleware
  (:require
   ;;[app.datahike.components.datahike :refer [datahike-connections]]
   [app.model :as model]
   [com.fulcrologic.rad.middleware.save-middleware :as r.s.middleware]
   ;;[com.fulcrologic.rad.database-adapters.datomic :as datomic]
   [com.fulcrologic.rad.blob :as blob]))

#_(def middleware
  (->
    (datomic/wrap-datomic-save)
    (blob/wrap-persist-images model/all-attributes)
    (r.s.middleware/wrap-rewrite-values)))
