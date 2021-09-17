(ns app.model
  (:require
    [app.model.timezone :as timezone]
    [app.model.account :as account]
    [app.model.item :as item]
    [app.model.invoice :as invoice]
    [app.model.line-item :as line-item]
    [app.model.address :as address]
    [app.model.category :as category]
    [app.model.file :as m.file]
    [app.model.sales :as sales]
    [com.fulcrologic.rad.attributes :as attr]))

(def all-attributes (vec (concat
                           account/attributes
                           address/attributes
                           category/attributes
                           item/attributes
                           invoice/attributes
                           line-item/attributes
                           m.file/attributes
                           sales/attributes
                           timezone/attributes)))

(def all-attribute-validator (attr/make-attribute-validator all-attributes))
