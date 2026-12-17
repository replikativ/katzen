(ns katzen.acset.schema-tx-test
  (:require [clojure.test :refer [deftest is]]
            [datahike.api :as d]
            [katzen.acset.datahike :as kd]))

(def example
  {:objects [:Person] :attr-types [:String]
   :homs [{:name :crm/friend :dom :Person :codom :Person :cardinality :many}]
   :attrs [{:name :crm/name :dom :Person :codom :String}]})

(deftest strict-planning
  (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write}
        _ (d/create-database cfg)
        c (d/connect cfg)
        before @c
        tx (kd/schema-tx before example)
        reason (fn [s]
                 (try (kd/schema-tx @c s) nil
                      (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))]
    (try
      (is (= 3 (count tx)))
      (is (identical? before @c))
      (d/transact c [[:db.fn/call kd/schema-tx example]])
      (is (= [] (kd/schema-tx @c example)))
      (is (= tx (kd/schema-tx before example)))
      (doseq [[path value expected]
              [[[:attrs 0 :codom] :Instant ::kd/incompatible]
               [[:attrs 0 :codom] :Typo ::kd/unknown-scalar]
               [[:attrs 0 :unique] :db.unique/value ::kd/incompatible]
               [[:homs 0 :codom] :Unknown ::kd/unknown-target]
               [[:homs 0 :cardinality] :none ::kd/invalid-column]
               [[:homs 0 :cardinality] :one ::kd/incompatible]
               [[:homs 0 :name] :crm/name ::kd/duplicate-column]]]
        (is (= expected (reason (assoc-in example path value)))))
      (finally (d/release c) (d/delete-database cfg)))))
