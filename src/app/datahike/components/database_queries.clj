(ns app.datahike.components.database-queries
  (:require
   [com.fulcrologic.rad.database-adapters.datomic :as datomic]
   [datomic.api :as d]
   ;;[datahike.api                 :as d]
   ;;[datahike.pull-api            :as dp]
   [taoensso.timbre :as log]
   [taoensso.encore :as enc]))

(def debug (atom nil))

(defn get-all-accounts
  [env query-params]
  (if-let [db (some-> (get-in env [::datomic/databases :production]) deref)]
    (let [ids (if (:show-inactive? query-params)
                (d/q [:find '[?uuid ...]
                      :where
                      ['?dbid :account/id '?uuid]] db)
                (d/q [:find '[?uuid ...]
                      :where
                      ['?dbid :account/active? true]
                      ['?dbid :account/id '?uuid]] db))]
      (reset! debug {:db db})
      (mapv (fn [id] {:account/id id}) ids))
    (log/error "No database atom for production schema!")))

(defn get-all-items
  [env {:category/keys [id]}]
  (if-let [db (some-> (get-in env [::datomic/databases :production]) deref)]
    (let [ids (if id
                (d/q '[:find [?uuid ...]
                       :in $ ?catid
                       :where
                       [?c :category/id ?catid]
                       [?i :item/category ?c]
                       [?i :item/id ?uuid]] db id)
                (d/q '[:find [?uuid ...]
                       :where
                       [_ :item/id ?uuid]] db))]
      (mapv (fn [id] {:item/id id}) ids))
    (log/error "No database atom for production schema!")))

(defn get-customer-invoices [env {:account/keys [id]}]
  (if-let [db (some-> (get-in env [::datomic/databases :production]) deref)]
    (let [ids (d/q '[:find [?uuid ...]
                     :in $ ?cid
                     :where
                     [?dbid :invoice/id ?uuid]
                     [?dbid :invoice/customer ?c]
                     [?c :account/id ?cid]] db id)]
      (mapv (fn [id] {:invoice/id id}) ids))
    (log/error "No database atom for production schema!")))

(defn get-all-invoices
  [env query-params]
  (if-let [db (some-> (get-in env [::datomic/databases :production]) deref)]
    (let [ids (d/q [:find '[?uuid ...]
                    :where
                    ['?dbid :invoice/id '?uuid]] db)]
      (mapv (fn [id] {:invoice/id id}) ids))
    (log/error "No database atom for production schema!")))

(defn get-invoice-customer-id
  [env invoice-id]
  (if-let [db (some-> (get-in env [::datomic/databases :production]) deref)]
    (d/q '[:find ?account-uuid .
           :in $ ?invoice-uuid
           :where
           [?i :invoice/id ?invoice-uuid]
           [?i :invoice/customer ?c]
           [?c :account/id ?account-uuid]] db invoice-id)
    (log/error "No database atom for production schema!")))

(defn get-all-categories
  [env query-params]
  (if-let [db (some-> (get-in env [::datomic/databases :production]) deref)]
    (let [ids (d/q '[:find [?id ...]
                     :where
                     [?e :category/label]
                     [?e :category/id ?id]] db)]
      (mapv (fn [id] {:category/id id}) ids))
    (log/error "No database atom for production schema!")))

(defn get-line-item-category [env line-item-id]
  (if-let [db (some-> (get-in env [::datomic/databases :production]) deref)]
    (let [id (d/q '[:find ?cid .
                    :in $ ?line-item-id
                    :where
                    [?e :line-item/id ?line-item-id]
                    [?e :line-item/item ?item]
                    [?item :item/category ?c]
                    [?c :category/id ?cid]] db line-item-id)]
      id)
    (log/error "No database atom for production schema!")))

(defn get-login-info
  "Get the account name, time zone, and password info via a username (email)."
  [{::datomic/keys [databases] :as env} username]
  (enc/if-let [db @(:production databases)]
    (d/pull db [:account/name
                 {:time-zone/zone-id [:db/ident]}
                 :password/hashed-value
                 :password/salt
                 :password/iterations]
            [:account/email username])))

(def demo-schema
  "I got this by running the demo and poking around."
  [#:db{:ident :db/doc, :valueType :db.type/string, :cardinality :db.cardinality/one, :doc "Documentation string for an entity."}
   #:db{:ident :account/id, :valueType :db.type/uuid, :cardinality :db.cardinality/one, :unique :db.unique/identity}
   #:db{:ident :account/name, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :account/primary-address, :valueType :db.type/ref, :cardinality :db.cardinality/one}
   #:db{:ident :account/role, :valueType :db.type/ref, :cardinality :db.cardinality/one}
   #:db{:ident :account/email, :valueType :db.type/string, :cardinality :db.cardinality/one, :unique :db.unique/value}
   #:db{:ident :password/hashed-value, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :password/iterations, :valueType :db.type/long, :cardinality :db.cardinality/one}
   #:db{:ident :password/salt, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :account/active?, :valueType :db.type/boolean, :cardinality :db.cardinality/one}
   #:db{:ident :account/addresses, :valueType :db.type/ref, :cardinality :db.cardinality/many}
   #:db{:ident :account/avatar, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :account/files, :valueType :db.type/ref, :cardinality :db.cardinality/many}
   #:db{:ident :address/id, :valueType :db.type/uuid, :cardinality :db.cardinality/one, :unique :db.unique/identity}
   #:db{:ident :address/street, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :address/city, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :address/state, :valueType :db.type/ref, :cardinality :db.cardinality/one}
   #:db{:ident :address/zip, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :category/id, :valueType :db.type/uuid, :cardinality :db.cardinality/one, :unique :db.unique/identity}
   #:db{:ident :category/label, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :item/id, :valueType :db.type/uuid, :cardinality :db.cardinality/one, :unique :db.unique/identity}
   #:db{:ident :item/name, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :item/category, :valueType :db.type/ref, :cardinality :db.cardinality/one}
   #:db{:ident :item/description, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :item/price, :valueType :db.type/bigdec, :cardinality :db.cardinality/one}
   #:db{:ident :item/in-stock, :valueType :db.type/long, :cardinality :db.cardinality/one}
   #:db{:ident :invoice/id, :valueType :db.type/uuid, :cardinality :db.cardinality/one, :unique :db.unique/identity}
   #:db{:ident :invoice/date, :valueType :db.type/instant, :cardinality :db.cardinality/one}
   #:db{:ident :invoice/line-items, :valueType :db.type/ref, :cardinality :db.cardinality/many}
   #:db{:ident :invoice/customer, :valueType :db.type/ref, :cardinality :db.cardinality/one}
   #:db{:ident :invoice/total, :valueType :db.type/bigdec, :cardinality :db.cardinality/one}
   #:db{:ident :line-item/id, :valueType :db.type/uuid, :cardinality :db.cardinality/one, :unique :db.unique/identity}
   #:db{:ident :line-item/item, :valueType :db.type/ref, :cardinality :db.cardinality/one}
   #:db{:ident :line-item/quantity, :valueType :db.type/long, :cardinality :db.cardinality/one}
   #:db{:ident :line-item/quoted-price, :valueType :db.type/bigdec, :cardinality :db.cardinality/one}
   #:db{:ident :line-item/subtotal, :valueType :db.type/bigdec, :cardinality :db.cardinality/one}
   #:db{:ident :file/id, :valueType :db.type/uuid, :cardinality :db.cardinality/one, :unique :db.unique/identity}
   #:db{:ident :file/sha, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :file.sha/filename, :valueType :db.type/string, :cardinality :db.cardinality/one}
   #:db{:ident :file/uploaded-on, :valueType :db.type/instant, :cardinality :db.cardinality/one}
   #:db{:ident :time-zone/zone-id, :valueType :db.type/ref, :cardinality :db.cardinality/one}])
