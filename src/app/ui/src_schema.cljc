(ns app.ui.src-schema
  (:require
   [app.ui.codemirror :as cm]
   ;;[app.ui.source-data :as source-data]
   [com.fulcrologic.fulcro.components :as comp :refer [defsc]]
   [com.fulcrologic.fulcro.data-fetch :as df]   
   [com.fulcrologic.fulcro.application :as app]
   [com.fulcrologic.fulcro.components :as comp]
   [com.fulcrologic.fulcro.mutations :refer [defmutation]]
   #?(:clj  [com.fulcrologic.fulcro.dom-server :as dom :refer [div]]
      :cljs [com.fulcrologic.fulcro.dom :as dom :refer [div]])
   [com.fulcrologic.semantic-ui.modules.accordion.ui-accordion-content   :refer [ui-accordion-content]]
   [taoensso.timbre :as log]))

(defmutation toggle-content [_]
  (action [{:keys [state]}]
          (log/info "toggle-content state=" @state)
          (swap! state #(update % :ui/visible? not))))

(def item2-options {:style {:paddingTop "0" :paddingBottom "0" :paddingLeft "20px"}})

(defsc SchemaPart [this {:sdb/keys [elem-id]
                         :ui/keys [visible?]
                         :schema-part/keys [name type min-occurs max-occurs] :as props}]
  {:query [:sdb/elem-id :schema-part/name :schema-part/type :schema-part/min-occurs
           :schema-part/max-occurs :ui/visible?]
   :ident :sdb/elem-id} ; POD really? Not (fn [] [:sbd/elem-id elem-id]) ?
  (let [content (str elem-id " " name " " type)]
    (log/info "SchemaPart props=" props)
    (ui-accordion-content
     {:key elem-id
      :onClick #(comp/transact! this [(toggle-content {})])
      :active visible?
      :content (div item2-options (dom/i :.dropdown.icon) content)})))

(def ui-schema-part (comp/factory SchemaPart {:keyfn :sdb/elem-id})) ; Everything that you map over should have a :keyfn.

(defsc SchemaListItem [_ {:keys [sdb/schema-id schema/name]}]
  {:query [:sdb/schema-id :schema/name] 
   :ident :sdb/schema-id} ; POD really? Not (fn [] [:sbd/schema-id schema-id]) ?
  ;; Since mapping over these (see SourceSchema below), they should have a unique :key. 
  (dom/option {:key (str schema-id) :value (str schema-id)} name))

(def ui-schema-list-item (comp/factory SchemaListItem {:keyfn :sdb/schema-id}))

;;; POD No body; no need for a factory?
(defsc SchemaListInfo [_ {:list/keys [id]}]
  {:query [:list/id {:list/schemas (comp/get-query SchemaListItem)}]
   :ident (fn [] [:list/id id])})

(defsc SourceStructure [_ {:sdb/keys [schema-id] :as props}]
  {:query [:sdb/schema-id {:model/sequence (comp/get-query SchemaPart)}]
   :ident (fn [] [:ui/schema-structure ::source])
   :initial-state (fn [_] [:placeholder/id ::source])}
  (log/info "SourceStructure props=" props)
  (map ui-schema-part (:model/sequence props)))

(def ui-source-structure (comp/factory SourceStructure))

(defmutation set-schema [{:keys [app state] :sdb/keys [schema-id] :ui/keys[src-tar?]}]
  (action [{:keys [state]}]
          (let [ident [:sdb/schema-id schema-id]]
            (case src-tar?
              ::source (df/load! app ident SourceStructure {:target [:root/source-schema]})
              #_#_::target (df/load! app ident TargetStructure {:target [:root/target-schema]})))))

(defn source-set? [props] (= :sdb/schema-id (-> props :root/source-schema first)))
(defn target-set? [props] (= :sdb/schema-id (-> props :root/target-schema first)))

(defsc StructurePlaceholder [_ {:placeholder/keys [id]}]
  {:query [:placeholder/id]
   :ident (fn [] [:placeholder/id id])
   :initial-state (fn [p] [:placeholder/id (:placeholder/id p)])}
  (div :.ui.placeholder.segment
       (div :.ui.field
            (dom/label {:style {:color "red"}} "Make a selection above."))))

(def ui-structure-placeholder (comp/factory StructurePlaceholder))

(defsc StructureSwitcher [this {:keys [ui/src-tar?] :as props}]
  ;; POD This isn't really a union query anymore! Unions use a lambda and return a map!
  {:query [:ui/src-tar?
           {:root/source-schema (comp/get-query SourceStructure)}
           #_{:root/target-schema (comp/get-query TargetStructure)}
           {:root/menu-source {:list/schemas (comp/get-query SchemaListItem)}}]
   :ident :ui/src-tar?}
  (div
   (dom/select
    :.ui.search.dropdown
    {:onChange (fn [arg]
                 (comp/transact!
                  this
                  `[(set-schema {:sdb/schema-id ~(js/parseInt (.. arg -target -value))
                                 :ui/src-tar? ~src-tar?})]))}
    (let [schemas (-> props :root/menu-source :list/schemas)]
      (into [(dom/option {:key 0 :value ""}
                         (if (= src-tar? ::source)
                           "Select Source Schema"
                           "Select Target Schema"))]
            (mapv ui-schema-list-item schemas))))
   (case src-tar? ; It visits this code with props updated, which is why anything works at all!
     ::source (if (source-set? props)      ; Just send what is needed!
                (ui-source-structure (:root/source-schema props))
                (ui-structure-placeholder {}))
     #_#_::target (if (target-set? props)
                (ui-target-structure (:root/target-schema props))
                (ui-structure-placeholder {})))))

(def ui-structure-switcher (comp/factory StructureSwitcher {:keyfn :ui/src-tar?}))

(defsc SourceSchema [this props]
  {:query [{:root/source-schema (comp/get-query SourceStructure)}]
   :ident (fn [] [:ui/src-tar? ::source])}
   (div :.ui.column ; value of :root/menu-source is the *map* described by the query!
        (ui-structure-switcher (assoc props :ui/src-tar? ::source))))

(defn load-schema [app]
  (df/load! app :message-schema         SchemaListInfo {:target [:root/menu-source]})
  (df/load! app [:file/id :map-spec   ] cm/Editor)
  (df/load! app [:file/id :source-data] cm/Editor))
  
