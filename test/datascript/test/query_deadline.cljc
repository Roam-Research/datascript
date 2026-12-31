(ns datascript.test.query-deadline
  (:require
   [clojure.test :as t :refer [is are deftest testing]]
   [datascript.core :as d]
   [datascript.timeout :as deadline]
   #?(:cljs [datascript.js :as djs]))
  #?(:clj
     (:import
      [clojure.lang ExceptionInfo])))

(deftest timeout
  (is (thrown-with-msg?
       ExceptionInfo
       #"Query and/or pull expression took too long to run."
       (d/q '[:find  ?e1
              :in    $ ?e1 %
              :where (long-query ?e1)
              :timeout 1000]
            []
            1
            '[[(long-query ?e1) [(inc ?e1) ?e1+1] (long-query ?e1+1)]])))
  (is (thrown-with-msg?
       ExceptionInfo
       #"Query and/or pull expression took too long to run."
       (d/q '{:find    [?e1]
              :in      [$ ?e1 %]
              :where   [(long-query ?e1)]
              :timeout 1000}
            []
            1
            '[[(long-query ?e1) [(inc ?e1) ?e1+1] (long-query ?e1+1)]]))))

#?(:clj
   (defn a-fun
     [t]
     (Thread/sleep ^long t)
     1))

#?(:clj
   (deftest deadline-no-cache
     (let [q '[:find  ?r .
               :in $ ?t
               :where [(datascript.test.query-deadline/a-fun ?t) ?r]
               :timeout 1000]]
       (is (thrown-with-msg?
            ExceptionInfo
            #"Query and/or pull expression took too long to run."
            (d/q q [] 2000)))
       ;; if deadline is cached, this will throw too
       (is (= 1 (d/q q [] 10))))))

(deftest test-pull-deadline
  (let [db (d/db-with (d/empty-db) [[:db/add 1 :name "Ada"]])]
    ;; Make this deadline deterministically expired, without a clock race.
    (with-redefs [deadline/to-deadline (fn [ms] (when (= 123 ms) 1))]
      (is (thrown-with-msg? ExceptionInfo #"took too long"
            (d/pull db [:name] 1 {:timeout 123})))
      (is (thrown-with-msg? ExceptionInfo #"took too long"
            (d/pull-many db [:name] [1] {:timeout 123})))
      #?(:cljs
         (do
           (is (thrown-with-msg? ExceptionInfo #"took too long"
                 (djs/pull db "[:name]" 1 #js {"timeout" 123})))
           (is (thrown-with-msg? ExceptionInfo #"took too long"
                 (djs/pull_many db "[:name]" #js [1] #js {"timeout" 123})))
           (is (= {":name" "Ada"} (js->clj (djs/pull db "[:name]" 1))))))
      (is (= {:name "Ada"} (d/pull db [:name] 1)))
      (is (= [{:name "Ada"}] (d/pull-many db [:name] [1]))))))

(deftest test-query-timeout-with-bound-function-results
  ;; The timeout checkpoint must preserve upstream's result unification (#490).
  (is (= #{[[:a :a] :a]}
        (d/q '[:find ?pair ?x
               :in $ ?first ?second
               :where
               [_ _ ?pair]
               [(?first ?pair) ?x]
               [(?second ?pair) ?x]
               :timeout 5000]
          [[1 :pair [:a :a]] [2 :pair [:b :c]]] first second))))
