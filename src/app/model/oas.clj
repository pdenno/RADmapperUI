(ns app.model.oas
  "Read and manipulate OAS specs"
  (:require
   [app.model.oas-tables      :refer [schema-tables]]
   [clj-yaml.core             :as yaml]
   [clojure.walk              :as walk]
   [taoensso.timbre           :as log]))

;;; ToDo:
;;;    - Rewrite the (-> spec slurp yaml/read-string) and put all the OAS keywords in the spec namespace (e.g. "oas").
;;;      The data is hierarchical: I think the thing to do here is to use a rewrite multimethod. Rename all the keywords and call
;;;      the appropriate multi for each subtree. 
;;;
;;;    - Maybe replace the :$ref stuff with specs.
;;;      Here is one: [{:$ref "#/components/schemas/decimal"} {:example "1800"}]}, ; Some of these actually have decimals in them.
;;;      Here are all the schemas contained in the example [:token :normalizedString :string :decimal
;;;      :cl310_1_oacl_currencycodecontenttype_c4c7892ab835480895b142ca41930292 :dateTime :date
;;;      :post-invoice-oagis-id-1e362ba7973d463c9e6e98135cb0d21d]

(def diag (atom nil))

;;; POD could be simplified. (Merge in letfn.)
#_(defn rewrite-oas
  "Simplify the clojure-ized yaml OAS spec by using ns-qualified keywords in a few places:
     (1) Push :type, :required and :additional-properties into :meta/props keys. 
     (2) Collapse :properties.
     (3) Rewrite lists as vectors."
  [raw-oas-map]
  (letfn [(rw-oas [obj]
            (cond (map? obj) (reduce-kv (fn [m k v]
                                          (cond (= k :type)
                                                (assoc-in m [:oas/meta-info :type] (keyword v)),
                                                (= k :additionalProperties)
                                                (assoc-in m [:oas/meta-info :additional-properties] v),
                                                (= k :required)
                                                (assoc-in m [:oas/meta-info :required] (mapv keyword v)),
                                                (= k :properties)
                                                (reduce-kv (fn [mm kk vv] (assoc mm kk (rw-oas vv))) m v), 
                                                :else (assoc m k (rw-oas v))))
                                        {}
                                        obj),
                  (coll? obj) (mapv rw-oas obj), 
                  :else obj))]
    (rw-oas raw-oas-map)))

;;; POD Should this "go deep" on schema :js/properties, or should there be a caller to do that?
(defn rewrite-keys
  "Return the map with the argument keys (a set) qualified to the
   argument ns, oas, js, js+ etc. where that property is defined."
  [table m]
  (let [qualified (->> table :fields (map :field-name))
        base2qualified (zipmap (->> qualified (map name) (map keyword)) qualified)]
    (reduce-kv (fn [m k v]
                 (if-let [new-k (base2qualified k)]
                   (assoc m new-k v)
                   (assoc m     k v)))
               {}
               m)))

(defn rewrite-dispatch [tag _obj] tag)
(defmulti rewrite #'rewrite-dispatch)

(defmethod rewrite :top [_ m]
  (->> m 
      (rewrite-keys (:OAS schema-tables))
      (reduce-kv (fn [m tag v] (assoc m tag (rewrite tag v))) {})))

(defmethod rewrite :oas/components [_ m] ; The tag is the name of a property. 
  (->> m
       (rewrite-keys (:ComponentObject schema-tables))
       (reduce-kv (fn [m tag v] (assoc m tag (rewrite tag v))) {})))

;;; POD Replace this with a cond of Malli m/validate for the argument object???
(defn ref-obj?
  "Returns true if the argument is a reference object."
  [x]
  (and (map? x) (contains? x :js/$ref)))

(defmethod rewrite :oas/schemas [_ m] ; m is a map of SchemaObject | ReferenceObject
  ;; :typedef {:type :map :base-type #{:SchemaObject :ReferenceObject}}
  (log/info ":oas/schema")
  (let [schema-table (merge (:SchemaObject schema-tables)
                            (:ReferenceObject schema-tables))]
    (reduce-kv (fn [m schema-name v]
                 (as-> m ?m
                   (assoc ?m schema-name (rewrite-keys schema-table v))
                   (if (ref-obj? ?m)
                     (assoc-in ?m [schema-name :mm/type] :ReferenceObject)
                     (assoc-in ?m [schema-name :mm/type] :SchemaObject))))
               {}
               m)))

(defmethod rewrite :default [tag obj]
  (log/warn "No method:" tag)
  obj)

;;; (rewrite* "data/schema/Invoice-EP-2021-08-02-post.yml" :rewrite? true)
(defn rewrite* [filename & {:keys [rewrite?] :or {rewrite? true}}]
  (cond->> filename
    true slurp 
    true yaml/parse-string
    rewrite? (rewrite :top)))

;;; {:allOf [{:$ref "#/components/schemas/normalizedString"} {:example "125484"}]},
#_(defn remove-desc&meta-info
  "Argument is a oas-map. Remove recursively :description :meta/info."
  [obj]
  (cond (map? obj) (reduce-kv (fn [m k v]
                                (if (#{:description :meta/info} k)
                                  m,
                                  (assoc m k (remove-desc&meta-info v))))
                              {}
                              obj),
        (coll? obj) (filterv identity (mapv remove-desc&meta-info obj))
        :else obj))

#_(defn example-data
  "Return a nested map of data keys and example data."
  [obj]
  (let [obj (remove-desc&meta-info obj)]
    (cond (and (map? obj) (= #{:allOf} (-> obj keys set)))
          (if (#{:$ref  :example} (->> (:allOf obj) (map keys) flatten set))
            (cond (and (map? obj) (= #{:$ref} (-> obj keys set))) nil,
                  :else :nyi))
          :nyi)))

(def remit-to-party-data
  {:identifier
   {:content "125484"
    :schemeIdentifier "NA"
    :typeCode "PartyIdentification"
    :accountIdentifier "1232323"
    :name "Mary's Accounting Services"
    :location {:postalAddress
               {:addressLine "543 Accounting Way"
                :cityName "Le Roy"
                :countrySubDivisionCode {:items {:content "MN" :typeCode "State"}}
                :countryCode "USA"
                :postalCode "55951"}},
    :contact {:items
              {:personName {:formattedName "Mary Precise"}}
              :jobTitle {:allOf [ {:example "Lead Accountant"}]},
              :telephoneCommunication {:items {:typeCode "Work",
                                               :identifier "01.507.555.4321"}}
              :emailAddressCommunication {:identifier "Mary.Precise@marysaccounting.com"}}}})

(def remit-to-party
  {:description "A group of business terms providing information about the Payee, i.e. the role that receives the payment.",
   :meta/info {:type :object, :additional-properties false},
   :identifier
   {:description
    "Either (1) An identifier for the Payee OR (2) An identifier issued by an official registrar that identifies the Payee as a legal entity or person.\nBPC/UBL:  /Invoice/cac:PayeeParty/cac:PartyIdentification/cbc:ID OR\nBPC/UBL:  /Invoice/cac:PayeeParty/cac:PartyLegalEntity/cbc:CompanyID",
    :meta/info {:type :object, :required [:content], :additional-properties false},
    :content {:allOf [{:$ref "#/components/schemas/normalizedString"} {:example "125484"}]},
    :schemeIdentifier
    {:allOf
     [{:$ref "#/components/schemas/token"}
      {:description
       "Either (1) The identification scheme identifier of the Payee identifier, or (2) The identification scheme identifier of the Payee legal registration identifier.  See associated Type Code element.\n(1) BPC/UBL: /Invoice/cac:PayeeParty/cac:PartyIdentification/cbc:ID/@schemeID\n(2) BPC/UBL: /Invoice/cac:PayeeParty/cac:PartyLegalEntity/cbc:CompanyID/@schemeID",
       :example "NA"}]},
    :typeCode
    {:allOf
     [{:$ref "#/components/schemas/token"}
      {:description
       "Either (1) PartyID or (2) PartyLegalID.\n(1) BPC/UBL: EXISTS(/Invoice/cac:PayeeParty/cac:PartyIdentification/cbc:ID)\n(2) BPC/UBL: EXISTS(/Invoice/cac:PayeeParty/cac:PartyLegalEntity/cbc:CompanyID)",
       :example "PartyIdentification"}]}},
   :accountIdentifier {:allOf [{:$ref "#/components/schemas/normalizedString"} {:example "1232323"}]},
   :name
   {:allOf
    [{:$ref "#/components/schemas/string"}
     {:description
      "The name of the Payee.                                                                                                                         \nBPC/UBL: /Invoice/cac:PayeeParty/cac:PartyName/cbc:Name",
      :example "Mary's Accounting Services"}]},
   :location
   {:meta/info {:type :object, :additional-properties false},
    :postalAddress
    {:description "A group of business terms providing information to the Remit To Address.\nBPC/UBL: /Invoice/cac:PayeeParty/cac:Party/cac:PostalAddress",
     :meta/info {:type :object, :additional-properties false},
     :addressLine
     {:meta/info {:type :array},
      :items
      {:allOf
       [{:$ref "#/components/schemas/string"}
        {:description "Supplier - Accounts Receivable street address.\nBPC/UBL:  /Invoice/cac:PayeeParty/cac:Party/cac:PostalAddress/cac:AddressLine/cbc:Line", :example "543 Accounting Way"}]}},
     :cityName
     {:allOf
      [{:$ref "#/components/schemas/string"}
       {:description "The common name of the city, town or village, where the Suppplier - Accounts Receivable address is located.\nBPC/UBL: /Invoice/cac:PayeeParty/cac:Party/cac:PostalAddress/cbc:CityName",
        :example "Le Roy"}]},
     :countrySubDivisionCode
     {:description "The subdivision of a country.\nBPC/UBL: /Invoice/cac:PayeeParty/cac:Party/cac:PostalAddress/cbc:CountrySubentity",
      :meta/info {:type :array},
      :items
      {:meta/info {:type :object, :required [:content], :additional-properties false},
       :content {:allOf [{:$ref "#/components/schemas/token"} {:example "MN"}]},
       :typeCode {:allOf [{:$ref "#/components/schemas/token"} {:description "State, Province or County", :example "State"}]}}},
     :countryCode
     {:allOf
      [{:$ref "#/components/schemas/token"}
       {:description
        "A code that identifies the country.                                                                                                     \nBPC/UBL: /Invoice/cac:PayeeParty/cac:Party/cac:PostalAddress",
        :example "USA"}]},
     :postalCode
     {:allOf
      [{:$ref "#/components/schemas/normalizedString"}
       {:description "The identifier for an addressable group of properties according to the relevant postal service.\nBPC/UBL: /Invoice/cac:PayeeParty/cac:Party/cac:PostalAddress/cbc:PostalZone",
        :example "55951"}]}}},
   :contact
   {:description "A group of business terms providing contact information relevant for the Supplier - Accounts Receivable.\nBPC/UBL:  /Invoice/cac:PayeeParty/cac:Party/cac:Contact",
    :meta/info {:type :array},
    :items
    {:meta/info {:type :object, :additional-properties false},
     :personName
     {:meta/info {:type :object, :additional-properties false},
      :formattedName
      {:allOf [{:$ref "#/components/schemas/string"} {:description "A contact point for a legal entity or person.\nBPC/UBL:  /Invoice/cac:PayeeParty/cac:Party/cac:Contact/cbc:Name", :example "Mary Precise"}]}},
     :jobTitle {:allOf [{:$ref "#/components/schemas/string"} {:example "Lead Accountant"}]},
     :telephoneCommunication
     {:meta/info {:type :array},
      :items
      {:meta/info {:type :object, :additional-properties false},
       :typeCode {:allOf [{:$ref "#/components/schemas/token"} {:example "Work"}]},
       :identifier
       {:allOf
        [{:$ref "#/components/schemas/normalizedString"} {:description "A phone number for the contact point.\nBPC/UBL: /Invoice/cac:PayeeParty/cac:Party/cac:Contact/cbc:Telephone", :example "01.507.555.4321"}]}}},
     :emailAddressCommunication
     {:meta/info {:type :object, :additional-properties false},
      :identifier
      {:allOf
       [{:$ref "#/components/schemas/normalizedString"}
        {:description "An e-mail address for the contact point.\nBPC/UBL: /Invoice/cac:PayeeParty/cac:Party/cac:Contact/cbc:ElectronicMail", :example "Mary.Precise@marysaccounting.com"}]}}}}})
