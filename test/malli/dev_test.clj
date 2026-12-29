(ns malli.dev-test
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.dev :as md]
            [malli.dev.pretty :as pretty]
            [malli.instrument :as mi]))

(defn plus
  {:malli/schema [:=> [:cat :int] [:int {:max 6}]]}
  [x] (inc x))

(defn ->plus [] plus)

(deftest start!-test
  (testing "malli.dev/start!"
    (testing "without starting"
      (is (thrown? ClassCastException ((->plus) "2")))
      (is (= 7 ((->plus) 6))))

    (testing "instrumentation after starting"
      (md/start! {:ns *ns*})
      (is (thrown-with-msg? Exception #":malli.core/invalid-input" ((->plus) "2")))
      (is (thrown-with-msg? Exception #":malli.core/invalid-output" ((->plus) 6)))
      (md/stop!))

    (testing "instrumentation after starting with reporter"
      (md/start! {:ns *ns* :report (pretty/thrower)})
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" ((->plus) "2")))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function return value" ((->plus) 6)))
      (md/stop!))))

(deftest metadata-reinstrumentation-test
  (let [ns-sym (gensym "malli.dev-test.reload-")
        n (create-ns ns-sym)]
    (try
      (binding [*ns* n]
        (clojure.core/refer 'clojure.core)
        (eval '(defn f {:malli/schema [:=> [:cat :int] :any]} [x] x))
        (eval '(defn g {:malli/schema [:=> [:cat :int] :any]} [x] x))
        (let [v (ns-resolve n 'f)]
          (md/start! {:filters [(mi/-filter-var #(identical? v %))] :report (pretty/thrower)})
          (is (= 1 (v 1)))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v "x")))

          (testing "redefining a function with the same metadata schema"
            (eval '(defn f {:malli/schema [:=> [:cat :int] :any]} [x] [x]))
            (is (= [1] (v 1)))
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v "x"))))

          (testing "filters still exclude other vars"
            (let [g (ns-resolve n 'g)]
              (is (= "x" (g "x")))
              (eval '(defn g {:malli/schema [:=> [:cat :int] :any]} [x] [x]))
              (is (= ["x"] (g "x")))))

          (testing "explicit collection updates the registered metadata schema"
            (eval '(defn f {:malli/schema [:=> [:cat :string] :any]} [x] [x]))
            (mi/collect! {:ns ns-sym})
            (is (= ["x"] (v "x")))
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v 1)))
            (eval '(defn f {:malli/schema [:=> [:cat :string] :any]} [x] [x x]))
            (is (= ["x" "x"] (v "x")))
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v 1))))

          (testing "explicit unstrument does not add a new wrapper"
            (mi/unstrument! {:filters [(mi/-filter-var #(identical? v %))]})
            (is (= [1 1] (v 1))))

          (testing "stop removes reinstrumentation"
            (md/start! {:filters [(mi/-filter-var #(identical? v %))] :report (pretty/thrower)})
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v 1)))
            (md/stop!)
            (is (not (contains? (.getWatches ^clojure.lang.Var v) ::md/watch)))
            (is (= [1 1] (v 1)))
            (eval '(defn f {:malli/schema [:=> [:cat :int] :any]} [x] x))
            (is (= "x" (v "x"))))

          (testing "redefinition does not restore a schema that is now filtered out"
            (md/start! {:filters [(fn [n s d]
                                    (and (= ns-sym n)
                                         (= 'f s)
                                         (= [:=> [:cat :int] :any] (m/form (:schema d)))))]
                        :report (pretty/thrower)})
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v "x")))
            (eval '(defn f {:malli/schema [:=> [:cat :string] :any]} [x] [x]))
            (mi/collect! {:ns ns-sym})
            (eval '(defn f {:malli/schema [:=> [:cat :string] :any]} [x] [x x]))
            (is (= ["x" "x"] (v "x")))
            (is (= [1 1] (v 1))))

          (testing "redefinition does not restore a deregistered schema"
            (md/start! {:filters [(mi/-filter-var #(identical? v %))] :report (pretty/thrower)})
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v 1)))
            (swap! @#'m/-function-schemas* update :clj dissoc ns-sym)
            (eval '(defn f {:malli/schema [:=> [:cat :string] :any]} [x] x))
            (is (= 1 (v 1))))

          (testing "caller-supplied data does not switch to the collected schema"
            (mi/collect! {:ns ns-sym})
            (let [d (assoc (get-in (m/function-schemas) [ns-sym 'f])
                           :schema (m/function-schema [:=> [:cat :int] :any]))]
              (md/start! {:data {ns-sym {'f d}} :report (pretty/thrower)})
              (is (= 1 (v 1)))
              (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v "x")))
              (eval '(defn f {:malli/schema [:=> [:cat :string] :any]} [x] x))
              (is (= 1 (v 1)))
              (is (= "x" (v "x")))))))
      (finally
        (md/stop!)
        (swap! @#'m/-function-schemas* update :clj dissoc ns-sym)
        (remove-ns ns-sym)))))
