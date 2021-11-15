(ns app.datahike.components.auto-resolvers
  (:require
    [app.model :refer [all-attributes]]
    [mount.core :refer [defstate]]
    [com.fulcrologic.rad.resolvers :as res]
    ;;[com.fulcrologic.rad.database-adapters.datomic :as datomic]
    [taoensso.timbre :as log]))

#_(defstate automatic-resolvers
  :start
  (vec
    (concat
      (res/generate-resolvers all-attributes)
      (datomic/generate-resolvers all-attributes :production))))
