(ns app.model.profile2spec
  "Throw-away(?) tool to render Score profile with mapping information embedded as xsd
   as a mapping exploratory specification"
  (:require
   [app.model.db-util            :as du]
   [app.model.env                :as env]
   [app.model.util               :as util :refer [xpath xpath- xml-type?]]
   [app.model.schema-db          :as sdb]
   [clojure.java.io              :as io]
   [clojure.spec.alpha           :as s] 
   [clojure.string               :as str]
   [com.wsscode.pathom.connect   :as pc]
   [datahike.api                 :as d]
   [datahike.pull-api            :as dp]
   [mount.core                   :refer [defstate]]
   [clojure.tools.namespace.repl :as tools :refer [refresh]] ; for debugging
   [taoensso.timbre              :as log]))

(defn spec-elem-dispatch
  [obj]
  (:xml/tag obj))

(defmulti spec-elem #'spec-elem-dispatch)

(defmethod spec-elem :xsd/element
  [obj]
  (let [name (-> obj :xml/attrs :name)]
    (log/info "element:" name)
    (-> {}
        (assoc name (mapv spec-elem (-> obj :xml/content))))))

(defmethod spec-elem :xsd/complexType
  [obj]
  (let [res (mapv spec-elem (:xml/content obj))]
    (if (== 1 (count res))
      (first res)
      res)))

(defmethod spec-elem :xsd/sequence
  [obj]
  (mapv spec-elem (:xml/content obj)))


(defmethod spec-elem :xsd/simpleContent
  [obj]
  (-> {}
      (assoc (-> obj :xml/content first :xml/attrs :name) "get doc")))

(defmethod spec-elem :xsd/attribute
  [obj]
  (-> {}
      (assoc (-> obj :xml/attrs :name)
             (-> obj :xml/content first :xml/content))))

(defmethod spec-elem :xsd/annotation
  [obj]
  (-> obj :xml/content first :xml/content))
   

(defmethod spec-elem :xsd/simpleType
  [_]
  nil)


(defn tryme []
  (as-> "data/schema/oagis-bpc-map-nenad.xsd" ?o
    (sdb/read-clean ?o)
    (dissoc ?o :schema/pathname :schema/sdo :schema/spec  :schema/subversion :schema/type :schema/name :xml/ns-info)
    (mapv spec-elem (-> (xpath ?o :xsd/schema) :xml/content))))

