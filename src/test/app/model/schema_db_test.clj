(ns app.model.schema-db-test
  (:require
   [app.model.schema-db          :as sdb]
   [clojure.test         :refer  [deftest is testing]]
   [datahike.api                 :as d]
   [datahike.pull-api            :as dp]
   [taoensso.timbre              :as log]))

(def conn
  (binding [log/*config* (assoc log/*config* :min-level :info)]
    (d/connect sdb/db-cfg)))

;;; Currently unused is (:cct/ObjectClass :cct/PrimitiveType :cct/UsageRule :cct/components
;;;  :cct/sc-id :cct/sc-type :cct/sc-use :cct/supplemental :component/doc-string :schema/codes)
;;; but then, some files aren't reading correctly. 
#_(deftest all-db-schema-props-used 
  (testing "That every :db/ident of the sdb/db-schema is being used."
    (is (empty? (remove (fn [ident] (d/q `[:find ?name . :where [? ~ident ?name]] @conn))
                        (map :db/ident sdb/db-schema))))))

;;; POD This should be generalized, of course! It is just a reminder. 
;;; When things get settled, write a whole lot of spec. 
(deftest ubl-have-short-name
  (testing "That every UBL message schema has a short name"
    (is (empty? (d/q '[:find [?f ...] :where
                       [?ent :schema/short-name :short-name-not-found]
                       [?ent :schema/pathname ?f]]
                     @conn)))))

;;; POD I think this is a tautology, considering how fix-includes! works.
(deftest schema-referenced-as-include-exists
  (testing "that every schema referenced as include actually exists"
    (is  (let [included
               (d/q '[:find [?i ...]
                      :where
                      [_ :schema/include ?i]] @conn)]
           (every? #(-> % sdb/get-schema not-empty) included)))))

(deftest schema-term-reference
  (testing "That terms are found and are well-formed."
    (let [ubl-invoice "urn:oasis:names:specification:ubl:schema:xsd:Invoice-2"
          oagis-invoice "urn:oagis-10.6:Invoice"]
      (is (let [result  (-> (sdb/term-ref "cbc:IssueDate" ubl-invoice)
                            (update :sp/function #(dissoc % :db/id))
                            (dissoc :db/id))]
            (= {:sp/function #:fn{:base "udt:DateType",
                                  :component-type :BBIE,
                                  :type :restriction},
                :sp/name "IssueDateType",
                :mm/access-method :imported-typedef}
               result)))
      (is (let [result (sdb/term-ref "InvoiceType" ubl-invoice )]
            (and (== 54 (-> result :model/sequence count))
                 (= (:mm/access-method result) :inlined-typedef))))
      (is (let [result (sdb/term-ref "cac:InvoiceLine" ubl-invoice )]
            (and (== 30 (-> result :model/sequence count))
                 (= (:mm/access-method result) :imported-typedef))))
      (is (= {:sp/function {:fn/type :gelem}, 
              :sp/name "Invoice",
              :sp/type "InvoiceType",
              :mm/access-method :model-sequence-name}
             (-> (sdb/term-ref "Invoice" oagis-invoice)
                 (update :sp/function #(dissoc % :db/id))                 
                 (dissoc :db/id)))))))




