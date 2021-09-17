(ns app.datahike.components.datahike
  (:require
    [com.fulcrologic.rad.database-adapters.datomic :as datomic]
    [mount.core :refer [defstate]]
    [app.model :refer [all-attributes]]
    [app.components.config :refer [config]]))

(defstate ^{:on-reload :noop} datahike-connections
  :start
  (datomic/start-databases all-attributes config))
