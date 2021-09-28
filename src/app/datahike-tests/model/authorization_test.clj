(ns app.datahike.model.authorization-test
  (:require
   [app.model.authorization :as exauth]
   [app.datahike.model.seed :as seed]
   [app.model :refer [all-attributes]]
   [com.fulcrologic.rad.authorization :as auth]
   [com.fulcrologic.rad.database-adapters.datomic :as datomic]
   [com.fulcrologic.rad.ids :refer [new-uuid]]
   [datahike.api :as d]
   #_[fulcro-spec.core :refer [specification assertions component]]))

#_(def user-db-cfg
  {:store {:backend :file :path "resources/databases/users"}
   :schema-flexibility :write})

#_(def env
  (do (when (d/database-exists? user-db-cfg)
        (d/delete-database user-db-cfg)
        (d/create-database user-db-cfg))
      {:production (d/connect user-db-cfg)}))

#_(defn tryme [] ; specification "login!"
  (let [c   (:production env) ; (datomic/empty-db-connection all-attributes :production)
        _   @(d/transact c [(seed/new-account (new-uuid 1) "tony" "tony@example.com" "letmein"
                              :account/name "Tony")])
        env (datomic/mock-resolver-env :production c)]
    (component "Valid credentials"
      (let [actual (exauth/login! env {:username "tony@example.com" :password "letmein"})]
        (assertions
          "Returns an auth success indicator"
          (::auth/status actual) => :success
          "Returns the auth provider's identity"
          (::auth/provider actual) => :local
          "Returns the account holder's first name"
          (:account/name actual) => "Tony")))
    (component "Bad username"
      (let [actual (exauth/login! env {:username "tny@eample.com" :password "crap"})]
        (assertions
          "Returns an auth failure indicator"
          (::auth/status actual) => :failed
          "Returns the auth provider's identity"
          (::auth/provider actual) => :local)))
    (component "Invalid credentials"
      (let [actual (exauth/login! env {:username "tony@example.com" :password "crap"})]
        (assertions
          "Returns an auth failure indicator"
          (::auth/status actual) => :failed
          "Returns the auth provider's identity"
          (::auth/provider actual) => :local)))))

