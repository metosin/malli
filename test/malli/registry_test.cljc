(ns malli.registry-test
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.registry :as mr]))

(deftest mutable-test
  (let [registry* (atom (m/default-schemas))
        registry (mr/mutable-registry registry*)
        register! (fn [t ?s] (swap! registry* assoc t ?s))]
    (testing "default registy"
      (is (thrown? #?(:cljs js/Error, :default Exception) (m/validate :str "kikka" {:registry registry})))
      (register! :str (m/-string-schema))
      (is (true? (m/validate :str "kikka" {:registry registry}))))
    (register! ::int-pair (m/schema [:tuple :int :int]))
    (is (thrown-with-msg?
          #?(:cljs js/Error, :default Exception)
          #?(:cljs #":malli\.core/invalid-schema"
             :default #":malli\.core/infinitely-expanding-schema")
          (m/schema [::int-pair {:foo :bar}] {:registry registry})))))

(deftest composite-test
  (let [registry* (atom {})
        register! (fn [t ?s] (swap! registry* assoc t ?s))
        registry (mr/composite-registry
                  {:map (m/-map-schema)}
                  (mr/mutable-registry registry*)
                  (mr/dynamic-registry))]

    ;; register
    (register! :maybe (m/-maybe-schema))

    ;; use
    (binding [mr/*registry* {:string (m/-string-schema)}]
      (is (true? (m/validate
                  [:map [:maybe [:maybe :string]]]
                  {:maybe "sheep"}
                  {:registry registry})))
      (is (= #{:string :map :maybe} (-> registry (mr/-schemas) (keys) (set)))))))

(deftest lazy-registry-test
  (let [loads (atom [])
        registry (mr/lazy-registry
                  (m/default-schemas)
                  (fn [type registry]
                    (let [lookup {"AWS::ApiGateway::UsagePlan" [:map {:closed true}
                                                                [:Type [:= "AWS::ApiGateway::UsagePlan"]]
                                                                [:Description {:optional true} string?]
                                                                [:UsagePlanName {:optional true} string?]]
                                  "AWS::AppSync::ApiKey" [:map {:closed true}
                                                          [:Type [:= "AWS::AppSync::ApiKey"]]
                                                          [:ApiId string?]
                                                          [:Description {:optional true} string?]]}
                          schema (some-> type lookup (m/schema {:registry registry}))]
                      (swap! loads conj type)
                      schema)))
        new-loads! #(first (reset-vals! loads []))
        CloudFormation (m/schema [:multi {:lazy-refs true, :dispatch :Type}
                                  "AWS::ApiGateway::Stage"
                                  "AWS::ApiGateway::UsagePlan"
                                  "AWS::AppSync::ApiKey"]
                                 {:registry registry})]

    (testing "nothing is loaded"
      (is (= [] (new-loads!))))

    (testing "validating a schema pulls schema"
      (let [f (m/validator CloudFormation)]
        (is (= [] (new-loads!)))
        (is (f {:Type "AWS::AppSync::ApiKey"
                :ApiId "123"
                :Description "apkey"}))
        (is (= ["AWS::AppSync::ApiKey"] (new-loads!)))))

    (testing "pulling more"
      (let [f (m/validator CloudFormation)]
        (is (= [] (new-loads!)))
        (is (f {:Type "AWS::ApiGateway::UsagePlan"}))
        (is (= ["AWS::ApiGateway::UsagePlan"] (new-loads!)))))))

(deftest recursive-lazy-registry-test
  (let [loads (atom [])
        registry (mr/lazy-registry
                  (m/default-schemas)
                  (fn [type registry]
                    (let [lookup {::List [:multi {:lazy-refs true :dispatch :op}
                                          ::Nil
                                          ::Cons]
                                  ::Nil [:map [:op [:enum ::Nil]]]
                                  ::Cons [:map [:op [:enum ::Cons]] [:car :any] [:cdr ::List]]}
                          schema (some-> type lookup (m/schema {:registry registry}))]
                      (swap! loads conj type)
                      schema)))
        new-loads! #(first (reset-vals! loads []))
        List (m/schema ::List {:registry registry})]
    (testing "::Cons and ::Nil are lazily loaded"
      (is (= [::List] (new-loads!))))
    (testing "the first two levels are lazily pulled, then cached"
      (let [f (m/validator List)]
        (testing "nothing is pulled to create validator"
          (is (= [] (new-loads!))))
        (testing "validating the first ::Nil the first time pulls"
          (is (f {:op ::Nil}))
          (is (= [::Nil] (new-loads!))))
        (testing "validating the first ::Nil the second time is cached"
          (is (f {:op ::Nil}))
          (is (= [] (new-loads!))))
        (testing "validating the first ::Cons the first time pulls"
          (is (f {:op ::Cons
                  :car "first"
                  :cdr {:op ::Nil}}))
          (is (= [::Cons] (new-loads!))))
        (testing "validating the first ::Cons the second time is cached"
          (is (f {:op ::Cons
                  :car "first"
                  :cdr {:op ::Nil}}))
          (is (= [] (new-loads!))))
        (testing "not further pulls are needed"
          (testing "for nested good values"
            (is (f (nth (iterate
                          (fn [x]
                            {:op ::Cons
                             :car "elem"
                             :cdr x})
                          {:op ::Nil})
                        10)))
            (is (= [] (new-loads!))))
          (testing "for nested bad values"
            (is (not (f {:op ::Cons
                         :car "first"
                         :cdr {:op ::Cons
                               :car "second"
                               :cdr "junk"}})))
            (is (= [] (new-loads!)))))))))

(deftest composite-registry-schemas-cache-test
  (let [local {:a (m/-int-schema)}
        defaults (m/default-schemas)]
    (testing "merged schemas are identical while the children are unchanged"
      (let [registry (mr/composite-registry local defaults)
            schemas (mr/-schemas registry)]
        (is (= (merge defaults local) schemas))
        (is (identical? schemas (mr/-schemas registry)))
        (is (identical? schemas (mr/-schemas registry)))))

    (testing "first registry wins, like with -schema"
      (let [a (m/-int-schema), b (m/-string-schema)
            registry (mr/composite-registry {:x a} {:x b, :y b})]
        (is (identical? a (mr/-schema registry :x)))
        (is (identical? a (:x (mr/-schemas registry))))
        (is (identical? b (:y (mr/-schemas registry))))))

    (testing "empty and single registries"
      (is (nil? (mr/-schemas (mr/composite-registry))))
      (is (identical? local (mr/-schemas (mr/composite-registry local)))))

    (testing "mutable-registry changes are picked up"
      (let [registry* (atom {})
            registry (mr/composite-registry local (mr/mutable-registry registry*))
            schemas (mr/-schemas registry)]
        (is (= #{:a} (set (keys schemas))))
        (is (identical? schemas (mr/-schemas registry)))
        (swap! registry* assoc :b (m/-string-schema))
        (let [schemas' (mr/-schemas registry)]
          (is (= #{:a :b} (set (keys schemas'))))
          (is (identical? schemas' (mr/-schemas registry)))
          (swap! registry* dissoc :b)
          (is (= #{:a} (set (keys (mr/-schemas registry)))))
          (is (thrown? #?(:cljs js/Error, :default Exception) (m/schema :b {:registry registry})))
          (reset! registry* {:c (m/-string-schema)})
          (is (= #{:a :c} (set (keys (mr/-schemas registry)))))
          (is (true? (m/validate :c "c" {:registry registry}))))))

    (testing "dynamic-registry bindings are picked up"
      (let [registry (mr/composite-registry local (mr/dynamic-registry))
            schemas (mr/-schemas registry)
            bound {:b (m/-string-schema)}]
        (is (= #{:a} (set (keys schemas))))
        (binding [mr/*registry* bound]
          (is (= #{:a :b} (set (keys (mr/-schemas registry)))))
          (is (identical? (mr/-schemas registry) (mr/-schemas registry))))
        (is (= #{:a} (set (keys (mr/-schemas registry)))))))

    (testing "nil schemas from a child"
      (let [registry (mr/composite-registry local (mr/var-registry))]
        (is (= local (mr/-schemas registry)))
        (is (identical? (mr/-schemas registry) (mr/-schemas registry))))
      (let [registry (mr/composite-registry (mr/var-registry) local defaults)
            schemas (mr/-schemas registry)]
        (is (= (merge defaults local) schemas))
        (is (identical? schemas (mr/-schemas registry))))
      (is (nil? (mr/-schemas (mr/composite-registry (mr/var-registry) (mr/var-registry))))))

    (testing "nested composite registries"
      (let [registry* (atom {})
            inner (mr/composite-registry (mr/mutable-registry registry*) defaults)
            outer (mr/composite-registry local inner (mr/var-registry))
            schemas (mr/-schemas outer)]
        (is (= (merge defaults local) schemas))
        (is (identical? schemas (mr/-schemas outer)))
        (swap! registry* assoc :b (m/-string-schema))
        (let [schemas' (mr/-schemas outer)]
          (is (not (identical? schemas schemas')))
          (is (= (conj (set (keys defaults)) :a :b) (set (keys schemas'))))
          (is (identical? schemas' (mr/-schemas outer))))))

    (testing "local registries of equal schemas share the scope"
      (let [schema (m/schema [:schema {:registry {::a :int}} [:tuple [:ref ::a] [:ref ::a]]])
            scopes (->> (m/children (m/deref schema))
                        (map #(-> % m/options :registry mr/-schemas)))]
        (is (= 2 (count scopes)))
        (is (apply identical? scopes))
        (is (identical? (first scopes)
                        (-> schema m/deref m/children first m/options :registry mr/-schemas)))))))
