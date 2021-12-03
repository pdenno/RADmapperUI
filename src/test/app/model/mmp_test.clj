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

(deftest continuable
  (testing "whether mmp/continuable works as expected."
    (is (= {:next-tkn \., :operand-tag :ptag/fn-call}
           (-> "$sum(1)." mmp/tokenize mmp/make-pstate mmp/operand-exp?)))))

(deftest parse-structures
  (testing "that parsing does the right things"
    (is (= {:_type :JaBinOpExp,
            :exp1 {:_type :JaField, :field-name "a"}, :bin-op \., :exp2  {:_type :JaBinOpExp, 
              :exp1 {:_type :JaField, :field-name "b"}, :bin-op \., :exp2 {:_type :JaBinOpExp, 
                :exp1 {:_type :JaField, :field-name "c"}, :bin-op \., :exp2 {:_type :JaBinOpExp, 
                                                                             :exp1 {:_type :JaField, :field-name "d"}, :bin-op \., :exp2 {:_type :JaField, :field-name "e"}}}}}
           (m2c/rewrite* :ptag/exp "a.b.c.d.e" :simplify? true)
           ;; POD The following is not the same thing. I haven't investigated it.
           #_(->> "a.b.c.d.e" mmp/tokenize mmp/make-pstate (mmp/parse :ptag/exp) :result)))))

