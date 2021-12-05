(ns app.model.mmp-test
  "Test parsing"
  (:require
   [app.model.mmp :as mmp]
   [app.model.mm2clj :as m2c]
   [clojure.test :refer  [deftest is testing]]))

(deftest tokenizer
  (testing "various tokenizer challenges."
    (is (= [{:tkn "This is a string.", :line 1, :col 1} {:tkn :eof, :line 1, :col 20}]
           (mmp/tokenize "'This is a string.'")))
    (is (= [{:tkn "hello's world", :line 1, :col 1} {:tkn :eof, :line 1, :col 17}]
           (mmp/tokenize "'hello\\'s world'")))))

(deftest regexp
  (testing "translation of regular expression"
    (is (= "abc123" (re-matches (-> (mmp/regex-from-string "/^abc\\d+$/") :tkn) "abc123")))))

(deftest continuable
  (testing "whether mmp/continuable works as expected."
    (is (= {:next-tkns [\. \(], :operand-tag :ptag/field}
           (-> "a.(P * Q)" mmp/tokenize mmp/make-pstate mmp/operand-exp?)))
    ;; Another -nil +nil !
    #_(is (= {:next-tkns [\[ {:field-name "x", :_type :JaField}], :operand-tag :ptag/field}
           (-> "a[x < 5]" mmp/tokenize mmp/make-pstate mmp/operand-exp?)))
    (is (= {:next-tkns [\. \{], :operand-tag :ptag/field}
           (-> "a.{'foo' : 5}" mmp/tokenize mmp/make-pstate mmp/operand-exp?)))))

(deftest parse-structures
  (testing "that parsing does the right things"
    ;; I can't see the problem in the following! (get -nil +nil)
    #_(is (= {:_type :JaBinOpExp,
            :exp1 {:field-name "a", :_type :JaField}, :bin-op \., :exp2 {:_type :JaBinOpExp,
             :exp1 {:field-name "b", :_type :JaField}, :bin-op \., :exp2 {:_type :JaBinOpExp,
              :exp1 {:field-name "c", :_type :JaField}, :bin-op \., :exp2 {:_type :JaBinOpExp,
               :exp1 {:field-name "d", :_type :JaField}, :bin-op \., :exp2 {:field-name "e", :_type :JaField}}}}}
           (m2c/rewrite* :ptag/exp "a.b.c.d.e" :simplify? true)))))
