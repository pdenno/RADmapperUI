(ns app.model.authorization
  (:require
   [app.datahike.components.database-queries :as queries]
   [com.fulcrologic.fulcro.server.api-middleware :as fmw]
   [com.fulcrologic.rad.authorization :as auth]
   [com.fulcrologic.rad.attributes :as attr]
   [datahike.api :as d]
   [taoensso.encore :as enc]
   [taoensso.timbre :as log]
   [app.model.timezone :as timezone]))

;;; POD Some stuff just to get started (belongs elsewhere). 
(def user-db-cfg
  {:store {:backend :file :path "resources/databases/users"}
   :schema-flexibility :write})

(def env
  (do (when (d/database-exists? user-db-cfg)
        (d/delete-database user-db-cfg)
        (d/create-database user-db-cfg))
      {:production (d/connect user-db-cfg)}))




(defn login!
  "Implementation of login. This is database-specific and is not further generalized for the demo."
  [env {:keys [username password]}]
  (log/info "Attempt login for" username)
  (enc/if-let [{:account/keys   [name]
                :time-zone/keys [zone-id]
                :password/keys  [hashed-value salt iterations]} (queries/get-login-info env username)
               current-hashed-value (attr/encrypt password salt iterations)]
    (if (= hashed-value current-hashed-value)
      (do
        (log/info "Login for" username)
        (let [s {::auth/provider    :local
                 ::auth/status      :success
                 :time-zone/zone-id (-> zone-id :db/ident timezone/datahike-time-zones)
                 :account/name      name}]
          (fmw/augment-response s (fn [resp]
                                    (let [current-session (-> env :ring/request :session)]
                                      (assoc resp :session (merge current-session s)))))))
      (do
        (log/error "Login failure for" username)
        {::auth/provider :local
         ::auth/status   :failed}))
    (do
      (log/fatal "Login cannot find user" username)
      {::auth/provider :local
       ::auth/status   :failed})))

(defn logout!
  "Implementation of logout."
  [env]
  (fmw/augment-response {} (fn [resp] (assoc resp :session {}))))

(defn check-session! [env]
  (log/info "Checking for existing session")
  (or
    (some-> env :ring/request :session)
    {::auth/provider :local
     ::auth/status   :not-logged-in}))

