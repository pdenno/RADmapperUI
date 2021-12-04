(ns app.model.mm2clj-test
  "Test the rewrite of parse trees. m2c/rewrite* is a toplevel function"
  (:require
   [app.model.mm2clj   :as m2c]
   [app.model.mm-user]
   [clojure.test       :refer  [deftest is testing]]))

;;; (app.model.mm2clj-test/for-testing-in-mmp)
(defn for-testing-in-mmp
  "Convenience for REPL-based exploration while in app.model.mmp"
  []
  (binding [*ns* (find-ns 'app.model.mmp)]
    (alias 'bi  'app.model.builtins)
    (alias 'm2c 'app.model.mm2clj)))

;;; (not= #"abc" #"abc") so don't bother testing things containing regular expressions.
(deftest expression-rewrites
  (testing "Some :ptag/exp translations to clj"
    (is (= 1                                                    (m2c/rewrite* :ptag/exp "1" :rewrite? true)))
    (is (= [1 2 3]                                              (m2c/rewrite* :ptag/exp "[1, 2, 3]" :rewrite? true)))
    (is (= '(bi/+ 1 2)                                          (m2c/rewrite* :ptag/exp "1 + 2"  :rewrite? true)))
    (is (= '(range 1 (inc 5))                                   (m2c/rewrite* :ptag/exp "[1..5]" :rewrite? true)))
    (is (= '(bi/filter-aref $A 1)                               (m2c/rewrite* :ptag/exp "$A[1]"  :rewrite? true)))
    (is (= '(bi/$sum (bi/access $v "field"))                    (m2c/rewrite* :ptag/exp "$sum($v.field)" :rewrite? true)))
    (is (= '(bi/$sum (bi/access (bi/access "a") "b"))           (m2c/rewrite* :ptag/exp "$sum(a.b)" :rewrite? true)))
    (is (= '(bi/+ (bi/access (bi/access (bi/access (bi/access "a") "b") "c") "d") (bi/access (bi/access "e") "f"))
           (m2c/rewrite* :ptag/exp "a.b.c.d + e.f" :rewrite? true :debug? true)))
    (is (= '(bi/+ (bi/access "a") (bi/* (bi/access "b") ($f (bi/+ (bi/access "c") (bi/access "d")))))
           (m2c/rewrite* :ptag/exp "a + b * $f(c + d)" :rewrite? true)))
    (is (= (m2c/rewrite* :ptag/exp "$var.a + b.c.(P * Q)" :rewrite? true)
           '(bi/+ (bi/access $var "a") (bi/map-path (bi/* (bi/access "P") (bi/access "Q")) (bi/access (bi/access "b") "c")))))
    (is (= '(bi/+ (bi/+ (bi/access $var "a") (bi/map-path (bi/* (bi/access "P") (bi/access "Q")) (bi/access (bi/access "b") "c"))) (bi/access "d"))
           (m2c/rewrite* :ptag/exp "$var.a + b.c.(P * Q) + d" :rewrite? true)))
    (is (= '(bi/+ (bi/+ (bi/access $var "a") (bi/map-path (bi/* (bi/access "P") (bi/access "Q")) (bi/access (bi/access "b") "c")))
                  (bi/map-path (bi/* (bi/access "M") (bi/access "N")) (bi/access "d")))
           (m2c/rewrite* :ptag/exp "$var.a + b.c.(P * Q) + d.(M * N)" :rewrite? true)))
    (is (= '(bi/map-path (bi/* (bi/access "P") (bi/access "Q")) (bi/access (bi/access (bi/access $var "a") "b") "c"))
           (m2c/rewrite* :ptag/exp "$var.a.b.c.(P * Q)" :rewrite? true)))
    (is (= '(-> (fn [$v $i $a] (< (bi/access $v "cbc_InvoicedQuantity") 0))
                             (with-meta {:params '[$v $i $a], :body '(< (bi/access $v "cbc_InvoicedQuantity") 0)}))
           (m2c/rewrite* :ptag/fn-def "function($v,$i,$a) { $v.cbc_InvoicedQuantity < 0 }" :rewrite? true)))
    (is (= '(fn [] (let [$inc (-> (fn [$v] (bi/+ $v 1)) (with-meta {:params '[$v], :body '(bi/+ $v 1)}))]
                     (bi/$map [1 2 3] $inc)))
           (m2c/rewrite* :ptag/CodeBlock "($inc := function($v) { $v + 1}; $map([1, 2, 3], $inc))" :rewrite? true)))
    (is (= '(bi/$sum
             (bi/access
              (bi/access
               (bi/$filter
                (bi/access $v "InvoiceLine")
                (-> (fn [$v $i $a] (< (bi/access $v "Quantity") 0))
                                 (with-meta {:params '[$v $i $a], :body '(< (bi/access $v "Quantity") 0)})))
               "Price")
              "PriceAmount"))
           (m2c/rewrite* :ptag/exp "$sum($filter($v.InvoiceLine, function($v,$i,$a) { $v.Quantity < 0 }).Price.PriceAmount)" :rewrite? true)))
    ;; Currently here. This one excusable for now  <=====================================================================================================
    (is (= '(bi/$sum (bi/map-path (bi/access $v "InvoiceLine") (bi/access "Price" "PriceAmount")))
           (m2c/rewrite* :ptag/exp "$sum($v.InvoiceLine.(Price.PriceAmount))" :rewrite? true)))))

(deftest expr-executions
  (testing "execution of small expressions"
    (is (= {"match" "foo", "index" 2, "groups" []}
           (m2c/rewrite* :ptag/CodeBlock "$match(\"bbfoovar\", /foo/)" :execute? true)))
    (is (= {"match" "xababy", "index" 6, "groups" ["ab"]}
           (m2c/rewrite* :ptag/CodeBlock "$match(\"foobarxababy\",/\\d*x(ab)+y/)" :execute? true)))))

(deftest code-block-executions
  (testing "execution of code bodies"
    (is (= [2 3 4 5 6] (m2c/rewrite* :ptag/CodeBlock "($inc := function($i)    {$i + 1};  $map([1..5], $inc))"    :execute? true)))
    (is (= 15          (m2c/rewrite* :ptag/CodeBlock "($add := function($i, $j){$i + $j}; $reduce([1..5], $add))" :execute? true)))
    (is (= "b"         (m2c/rewrite* :ptag/CodeBlock "($v := ['a', 'b', 'c' 'd']; $v[1])"  :execute? true)))
    (is (= "a"         (m2c/rewrite* :ptag/CodeBlock "($v := ['a', 'b', 'c' 'd']; $v[-4])" :execute? true)))
    (is (= "a"         (m2c/rewrite* :ptag/CodeBlock "($v := ['a', 'b', 'c' 'd']; $v[0])" :execute? true)))))

(deftest user-guide-tests
  (testing "small code examples from the user's guide"
    (is (= ["20898" "07010-35445" "10878"]
           (m2c/rewrite* :ptag/CodeBlock "data/map-examples/iteration/i1.mmp" :file? true :execute? true)))
    (is (= ["20898" "10878"]
           (m2c/rewrite* :ptag/CodeBlock "data/map-examples/iteration/i2.mmp" :file? true :execute? true)))
    #_(is (= ["20898" "10878"]
           (m2c/rewrite* :ptag/CodeBlock "data/map-examples/iteration/i3.mmp" :file? true :execute? true)))
    (is (= "123-456-7890" (m2c/rewrite* :ptag/CodeBlock "data/map-examples/iteration/i4.mmp" :file? true :execute? true)))
    #_(is (= [68.9, 21.67, 137.8, 107.99]
             (m2c/rewrite* :ptag/CodeBlock "data/map-examples/iteration/i6.mmp" :file? true :execute? true)))))

(deftest whole-spec
  (testing "Whole file translation"
    (is true)
    #_(is (= {:Invoice
            [{:InvoiceHeader
              [{:ID "TOSL108"}
               {:DocumentIDSet {:ID nil, :typeCode "ToDo", :DocumentDateTime "2009-12-15 ", :Note "Ordered in our booth at the convention."}}
               {:DocumentReference {:ID nil}}
               {:Status {:Reason nil}}
               {:EffectiveTimePeriod [{:cbc_StartDate "2009-11-01"} {:cbc_EndDate "2009-11-30"}]}
               {:StartDateTime "2009-11-01"}
               {:EndDateTime "2009-11-30"}
               {:TotalAmount 1436.5}
               {:TotalReturned -28.96}
               {:SpreadsheetQtyOnHand 4332.0}]}
             {:SupplierParty {:ID "Supp123", :Name "The Sellercompany Incorporated"}}
             {:CustomerParty {:BuyerContact {:ID nil}}}
             {:PurchaseOrderReference {:ID 123, :DocumentIDSet {:ID nil, :typeCode "guess", :DocumentDateTime nil}}}
             {:ContractReference {:ID "Contract321", :Status {:EffectiveTimePeriod {:StartDateTime nil, :EndDateTime nil}}}}
             {:Payment {:PaymentTerm {:Description "Penalty percentage 10% from due date", :DueDateTime nil, :typeCode 380}}}]}
           (m2c/rewrite* :ptag/CodeBlock "data/map-examples/medium-ata.mmap" :file? true :execute? true)))))

;;; Here is one I don't like: If only one Price meets this qualification, it returns it as a value, not a vector of one element.
;;; More generally, see http://docs.jsonata.org/processing. 
;;; Account.Order.Product.Price[$ > 100]

;;; Here are some simple ones :execute? = true:
;;; ($ = {"a" : 2, "b" : 3}; a*b)
;;; ($ = {"a": {"b": 2}, "c" : {"d" : 3}}; a.b*c.d)


;;; Here are some for :simplify? = true:
;;; a.b.c
;;; a.(b * c)
;;; a + b*c 

;;; Here are some for :rewrite? = true
;;; a.b.c + d.e.f
