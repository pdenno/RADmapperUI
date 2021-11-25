(ns app.model.mmp-test
  "Test parsing"
  (:require
   [app.model.mmp :as mmp]
   [clojure.test       :refer  [deftest is testing]]))

(defn m-pstate [str]
  (->> str mmp/tokenize mmp/make-pstate))

(deftest continuable
  (testing "Whether mmp/continuable works as expected"
    (is (= :fn-call (-> "$sum(1)." mmp/tokenize mmp/make-pstate  mmp/continuable?)))))
