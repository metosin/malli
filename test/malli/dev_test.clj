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

(deftest redefinition-test
  (let [ns-sym (gensym "malli.dev-test.reload-")
        n (create-ns ns-sym)]
    (try
      (binding [*ns* n]
        (clojure.core/refer 'clojure.core)
        (alias 'm 'malli.core)
        (eval '(defn f {:malli/schema [:=> [:cat :int] :any]} [x] x))
        (eval '(defn g [x] x))
        (eval '(m/=> g [:=> [:cat :int] :any]))
        (let [v (ns-resolve n 'f)
              g (ns-resolve n 'g)]
          (md/start! {:filters [(mi/-filter-ns ns-sym)] :report (pretty/thrower)})
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v "x")))

          (testing "with-redefs does not instrument mocks or replace their metadata"
            (let [mock (with-meta (fn [_] :mock) {:spy true})]
              (with-redefs-fn {v mock}
                #(do
                   (is (identical? mock @v))
                   (is (= (meta mock) (meta @v)))
                   (is (= :mock (v "x"))))))
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v "x"))))

          (testing "collecting metadata after a redefinition restores instrumentation"
            (eval '(defn f {:malli/schema [:=> [:cat :int] :any]} [x] [x]))
            (is (= [1] (v 1)))
            (mi/collect! {:ns ns-sym})
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v "x"))))

          (testing "a changed schema is not enforced until collection"
            (eval '(defn f {:malli/schema [:=> [:cat :string] :any]} [x] [x]))
            (is (= ["x"] (v "x")))
            (is (= [1] (v 1)))
            (mi/collect! {:ns ns-sym})
            (is (= ["x"] (v "x")))
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (v 1))))

          (testing "removing metadata does not enforce the previous schema"
            (eval '(defn f [x] [x]))
            (is (= [1] (v 1))))

          (testing "re-evaluating only defn loses m/=> instrumentation"
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (g "x")))
            (eval '(defn g [x] [x]))
            (is (= ["x"] (g "x")))
            (eval '(m/=> g [:=> [:cat :int] :any]))
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid function arguments" (g "x"))))))
      (finally
        (md/stop!)
        (swap! @#'m/-function-schemas* update :clj dissoc ns-sym)
        (remove-ns ns-sym)))))
