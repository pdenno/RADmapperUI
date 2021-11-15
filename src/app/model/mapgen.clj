(ns app.model.mapgen
  "Generate JSONatta-like language corresponding to discovered-structure information."
  (:require
   [app.model.util :as util]
   [app.model.builtins :as bi]
   [camel-snake-kebab.core :as csk]
   [clojure.string :as str]
   [clojure.set :as sets]
   [clojure.spec.alpha :as s]
   [taoensso.timbre :as log]))

;;; ToDo: Make this additionally capable of generating JSONatta-like JSON, or XML. 
(defn jsonatta-var-name
  "Make the argument string look like a JSONatta-like variable name.
   CamelCase and starts with a $."
  [s]
  (-> s (str/replace #"\s" "-")
      str/capitalize
      csk/->PascalCase
      (->> (str "$"))))

;;; Additionally would have oas-invoice, etc. 
(defn oas-invoice
  "Template function to generate a OAS invoice"
  [map-data])

;;; POD currently seems pointless. 
(defn gen-map-spec
  "Generate a JSONatta-like mapping specification (a string) for the argument info map."
  [template-fn map-data]
  (template-fn map-data))

(defn tryme []
  (let [discovered (bi/$readSpreadsheet "./data/spreadsheets/ExpressPackInvoiceMatch.xlsx" "discovered-structure")
        sheet-names (->> discovered  (map :sheet) distinct)
        sheet-vars  (->> sheet-names (map jsonatta-var-name))]
    (gen-map-spec
     oas-invoice
     {:base-excel "./data/spreadsheets/ExpressPackInvoiceMatch.xlsx"
      :read-sheets (zipmap sheet-vars sheet-names)})))




    
