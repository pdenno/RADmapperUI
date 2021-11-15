(ns app.datahike.components.datahike
  (:require
   ;;[com.fulcrologic.rad.database-adapters.datomic :as datomic]
   [datahike.api                 :as d]
   [mount.core :refer [defstate]]
   #_[app.model :refer [all-attributes]]
   [app.model.env :as env]
   #_[app.components.config :refer [config]]))

(defstate ^{:on-reload :noop} datahike-connections
  :start
  {:main (d/connect (:schema-db env/env))}
  #_(datomic/start-databases all-attributes config))
