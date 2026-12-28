(ns malli.json-schema-test
  (:require #?(:cljs ["ajv/dist/2020" :as ajv2020])
            [clojure.test.check.generators :as gen]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.core-test]
            [malli.json-schema :as json-schema]
            [malli.util :as mu]))

(defn transform-and-check [& args]
  #?(:clj
     (apply json-schema/transform args)
     :cljr
     (apply json-schema/transform args)
     :cljs
     (let [out (apply json-schema/transform args)
           ^js ajv (ajv2020.)]
       (when-not (.validateSchema ajv (clj->js out))
         (throw (ex-info "JSON Schema failed validation!" {:schema (first args)
                                                           :json-schema out
                                                           :errors (.-errors ajv)})))
       out)))

(def expectations
  [;; predicates
   [pos-int? {:type "integer", :minimum 1}]
   [pos? {:type "number" :exclusiveMinimum 0}]
   [float? {:type "number"}]
   ;; comparators
   [[:> 6] {:type "number", :exclusiveMinimum 6}]
   [[:>= 6] {:type "number", :minimum 6}]
   [[:< 6] {:type "number", :exclusiveMaximum 6}]
   [[:<= 6] {:type "number", :maximum 6}]
   [[:= "x"] {:const "x"}]
   ;; base
   [[:not string?] {:not {:type "string"}}]
   [[:and int? pos-int?] {:allOf [{:type "integer"}
                                  {:type "integer", :minimum 1}]}]
   [[:or int? string?] {:anyOf [{:type "integer"} {:type "string"}]}]
   [[:orn [:i int?] [:s string?]] {:anyOf [{:type "integer"} {:type "string"}]}]
   [[:map
     [:a string?]
     [:b {:optional true} string?]
     [:c {:optional false} string?]]
    {:type "object"
     :properties {:a {:type "string"}
                  :b {:type "string"}
                  :c {:type "string"}}
     :required [:a :c]}]
   [[:map
     [:x :int]
     [::m/default [:map-of :int :int]]]
    {:type "object"
     :properties {:x {:type "integer"}}
     :required [:x]
     :additionalProperties {:type "integer"}}]
   [[:map
     [:x :int]
     [::m/default [:fn {:json-schema/default {:x 1}, :gen/gen (gen/return {})} map?]]]
    {:type "object"
     :properties {:x {:type "integer"}}
     :required [:x]
     :default {:x 1}}]
   [[:map
     [:x :int]
     [::m/default [:map
                   [:y :int]
                   [::m/default [:map
                                 [:z :int]
                                 [::m/default [:map-of :int :int]]]]]]]
    {:type "object",
     :additionalProperties {:type "integer"},
     :properties {:x {:type "integer"}
                  :y {:type "integer"}
                  :z {:type "integer"}},
     :required [:x :y :z]}]
   [[:multi {:dispatch :type
             :decode/string '(fn [x] (update x :type keyword))}
     [:sized [:map {:gen/fmap '#(assoc % :type :sized)} [:type keyword?] [:size int?]]]
     [:human [:map {:gen/fmap '#(assoc % :type :human)} [:type keyword?] [:name string?] [:address [:map [:country keyword?]]]]]
     [::m/default :string]]
    {:oneOf [{:type "object",
              :properties {:type {:type "string"}
                           :size {:type "integer"}},
              :required [:type :size]}
             {:type "object",
              :properties {:type {:type "string"},
                           :name {:type "string"},
                           :address {:type "object"
                                     :properties {:country {:type "string"}}
                                     :required [:country]}},
              :required [:type :name :address]}
             {:type "string"}]}]
   [[:map-of string? string?] {:type "object"
                               :additionalProperties {:type "string"}}]
   [[:vector string?] {:type "array", :items {:type "string"}}]
   [[:sequential string?] {:type "array", :items {:type "string"}}]
   [[:set string?] {:type "array"
                    :items {:type "string"}
                    :uniqueItems true}]
   [[:enum 1 2 "3"] {:enum [1 2 "3"]}]
   [[:enum 1 2 3] {:type "integer" :enum [1 2 3]}]
   [[:enum 1.1 2.2 3.3] {:type "number" :enum [1.1 2.2 3.3]}]
   [[:enum "kikka" "kukka"] {:type "string" :enum ["kikka" "kukka"]}]
   [[:enum :kikka :kukka] {:type "string" :enum [:kikka :kukka]}]
   [[:enum 'kikka 'kukka] {:type "string" :enum ['kikka 'kukka]}]
   [[:maybe string?] {:oneOf [{:type "string"} {:type "null"}]}]
   [[:tuple string? string?] {:type "array"
                              :prefixItems [{:type "string"} {:type "string"}]
                              :items false}]
   [[:re "^[a-z]+\\.[a-z]+$"] {:type "string", :pattern "^[a-z]+\\.[a-z]+$"}]
   [[:fn {:gen/elements [1]} int?] {}]
   [:any {}]
   [:some {}]
   [:nil {:type "null"}]
   [[:string {:min 1, :max 4}] {:type "string", :minLength 1, :maxLength 4}]
   [[:int {:min 1, :max 4}] {:type "integer", :minimum 1, :maximum 4}]
   [[:float {:min 1, :max 4}] {:type "number", :minimum 1, :maximum 4}]
   [[:double {:min 1, :max 4}] {:type "number", :minimum 1, :maximum 4}]
   [:keyword {:type "string"}]
   [:qualified-keyword {:type "string"}]
   [:symbol {:type "string"}]
   [:qualified-symbol {:type "string"}]
   [:uuid {:type "string", :format "uuid"}]

   [[:=> :cat int?] {} :fn]
   [[:-> :cat int?] {} :fn]
   [[:function [:=> :cat int?]] {} :fn]
   [ifn? {}]

   [integer? {:type "integer"}]
   #?@(:clj  [[ratio? {:type "number"}]
              [rational? {:type "number"}]]
       :cljs [])
   ;; protocols
   [(reify
      m/Schema
      (-properties [_])
      (-parent [_] (reify m/IntoSchema (-type [_]) (-type-properties [_])))
      (-form [_])
      (-validator [_] int?)
      (-walk [t w p o] (m/-outer w t p nil o))
      json-schema/JsonSchema
      (-accept [_ _ _] {:type "array"})) {:type "array"}]
   ;; type-properties
   [malli.core-test/Over6 {:type "integer", :format "int64", :minimum 6}]
   [[malli.core-test/Over6 {:json-schema/example 42}] {:type "integer", :format "int64", :minimum 6, :example 42}]])

(deftest json-schema-test
  (doseq [[schema json-schema] expectations]
    (is (= json-schema (transform-and-check schema))))

  (testing "full override"
    (is (= {:type "string" :format "custom-file-format"}
           (transform-and-check
            [:map {:json-schema {:type "string" :format "custom-file-format"}} [:file any?]]))))

  (testing "Having all attributes optional in input should not output a required at all even empty. JSON-Schema validation will failed on this
            (see http://json-schema.org/understanding-json-schema/reference/object.html#required-properties and
             the rule: \"In Draft 4, required must contain at least one string.\")"
    (is (= {:type "object",
            :properties {:s {:type "string"}
                         :i {:type "integer"}}}
           (transform-and-check
            [:map
             [:s {:optional true} :string]
             [:i {:optional true} :int]]))))

  (testing "map-entry overrides"
    (is (= {:type "object",
            :properties {:x1 {:title "x", :type "string"},
                         :x2 {:title "x"},
                         :x3 {:title "x", :type "string", :default "x"},
                         :x4 {:title "x-string", :default "x2" :type "string" :format "uri"},
                         :x5 {:type "number"}}, ;; NB! :default 3 gets overridden on the map-entry level!
            :required [:x1 :x2 :x3 :x4 :x5]}
           (transform-and-check
            [:map
             [:x1 {:json-schema/title "x"} :string]
             [:x2 {:json-schema {:title "x"}} [:string {:json-schema/default "x"}]]
             [:x3 {:json-schema/title "x"} [:string {:json-schema/default "x"}]]
             [:x4 {:json-schema/title "x-string"} [:string {:json-schema {:default "x2" :type "string" :format "uri"}}]]
             [:x5 {:json-schema {:type "number"}} [:string {:json-schema {:default 3}}]]]))))

  (testing "with properties"
    (is (= {:allOf [{:type "integer"}]
            :title "age"
            :description "blabla"
            :default 42}
           (transform-and-check
            [:and {:title "age"
                   :description "blabla"
                   :default 42} int?])))
    (is (= {:allOf [{:type "integer"}]
            :title "age2"
            :description "blabla2"
            :default 422
            :example 422}
           (transform-and-check
            [:and {:title "age"
                   :json-schema/title "age2"
                   :description "blabla"
                   :json-schema/description "blabla2"
                   :default 42
                   :json-schema/default 422
                   :json-schema/example 422} int?])))))

(deftest util-schemas-test
  (let [registry (merge (m/default-schemas) (mu/schemas))]

    (testing "merge"
      (is (= {:title "merge",
              :type "object",
              :properties {:x {:type "integer", :example 42},
                           :y {:type "integer"},
                           :z {:type "integer"}},
              :required [:x :y :z]}
             (transform-and-check
              [:merge {:title "merge"}
               [:map [:x {:json-schema/example 42} int?] [:y int?]]
               [:map [:z int?]]]
              {:registry registry}))))

    (testing "union"
      (is (= {:title "union",
              :type "object",
              :properties {:x {:anyOf [{:type "integer"} {:type "string"}]}
                           :y {:type "integer"}},
              :required [:x :y]}
             (transform-and-check
              [:union {:title "union"}
               [:map [:x int?] [:y int?]]
               [:map [:x string?]]]
              {:registry registry}))))

    (testing "select-keys"
      (is (= {:title "select-keys"
              :type "object"
              :properties {:x {:type "integer"}}
              :required [:x]}
             (transform-and-check
              [:select-keys {:title "select-keys"}
               [:map [:x int?] [:y int?]]
               [:x]]
              {:registry registry}))))))

(deftest references-test
  (testing "absolute doc root definitions are created for ref schemas"
    (is (= {:$ref "#/definitions/Order",
            :definitions {"Country" {:type "object",
                                     :properties {:name {:type "string"
                                                         :enum [:FI :PO]},
                                                  :neighbors {:type "array"
                                                              :items {:$ref "#/definitions/Country"}}},
                                     :required [:name :neighbors]},
                          "Burger" {:type "object",
                                    :properties {:name {:type "string"},
                                                 :description {:type "string"},
                                                 :origin {:oneOf [{:$ref "#/definitions/Country"} {:type "null"}]},
                                                 :price {:type "integer"
                                                         :minimum 1}},
                                    :required [:name :origin :price]},
                          "OrderLine" {:type "object",
                                       :properties {:burger {:$ref "#/definitions/Burger"},
                                                    :amount {:type "integer"}},
                                       :required [:burger :amount]},
                          "Order" {:type "object",
                                   :properties {:lines {:type "array"
                                                        :items {:$ref "#/definitions/OrderLine"}},
                                                :delivery {:type "object",
                                                           :properties {:delivered {:type "boolean"},
                                                                        :address {:type "object",
                                                                                  :properties {:street {:type "string"},
                                                                                               :zip {:type "integer"},
                                                                                               :country {:$ref "#/definitions/Country"}},
                                                                                  :required [:street :zip :country]}},
                                                           :required [:delivered :address]}},
                                   :required [:lines :delivery]}}}
           (transform-and-check
            [:schema
             {:registry {"Country" [:map
                                    [:name [:enum :FI :PO]]
                                    [:neighbors [:vector [:ref "Country"]]]]
                         "Burger" [:map
                                   [:name string?]
                                   [:description {:optional true} string?]
                                   [:origin [:maybe "Country"]]
                                   [:price pos-int?]]
                         "OrderLine" [:map
                                      [:burger "Burger"]
                                      [:amount int?]]
                         "Order" [:map
                                  [:lines [:vector "OrderLine"]]
                                  [:delivery [:map
                                              [:delivered boolean?]
                                              [:address [:map
                                                         [:street string?]
                                                         [:zip int?]
                                                         [:country "Country"]]]]]]}}
             "Order"]))))
  (testing "circular definitions are not created"
    (is (= {:$ref "#/definitions/Foo", :definitions {"Foo" {:type "integer"}}}
           (transform-and-check
            [:schema {:registry {"Foo" :int}} "Foo"]))))
  (testing "circular definitions are not created for closed schemas"
    (is (= {:$ref "#/definitions/Foo", :definitions {"Foo" {:type "integer"}}}
           (transform-and-check
            (mu/closed-schema [:schema {:registry {"Foo" :int}} "Foo"])))))
  (testing "definition path can be changed"
    (is (= {:type "object"
            :properties {:foo {:$ref "#/foo/bar/Foo"}}
            :required [:foo]
            :definitions {"Foo" {:type "integer"}}}
           (transform-and-check
            [:schema {:registry {"Foo" :int}} [:map [:foo "Foo"]]]
            {:malli.json-schema/definitions-path "#/foo/bar/"})))))

(deftest mutual-recursion-test
  (is (= {:$ref "#/definitions/Foo"
          :definitions {"Bar" {:$ref "#/definitions/Foo"}
                        "Foo" {:items {:$ref "#/definitions/Bar"} :type "array"}}}
         (transform-and-check [:schema {:registry {"Foo" [:vector [:schema "Bar"]] ;; NB! :schema instead of :ref
                                                     "Bar" [:ref "Foo"]}}
                                 "Foo"])))
  (is (= {:$ref "#/definitions/Foo"
          :definitions {"Bar" {:$ref "#/definitions/Foo"}
                        "Foo" {:items {:$ref "#/definitions/Bar"} :type "array"}}}
         (transform-and-check [:schema {:registry {"Foo" [:vector [:ref "Bar"]]
                                                     "Bar" [:ref "Foo"]}}
                                 "Foo"])))
  (is (= {:$ref "#/definitions/Bar",
          :definitions {"Bar" {:$ref "#/definitions/Foo"},
                        "Foo" {:items {:$ref "#/definitions/Bar"}, :type "array"}}}
         (transform-and-check [:schema {:registry {"Foo" [:vector [:ref "Bar"]]
                                                     "Bar" [:ref "Foo"]}}
                                 "Bar"]))))

(deftest function-schema-test
  (is (= {} (transform-and-check [:=> [:cat int? int?] int?]))))

(deftest additional-properties-test
  (is (= {:type "object"
          :properties {:name {:type "string"}}
          :required [:name]
          :additionalProperties false}
         (transform-and-check [:map {:closed true} [:name :string]]))))

(def UserId :string)

(def User
  [:map {:registry {:a.b/c :double
                    :a/b.c :double
                    ::location [:tuple :a.b/c :a/b.c]
                    `description :string}}
   [:id #'UserId]
   ::location
   `description
   [:friends {:optional true} [:set [:ref #'User]]]])

(deftest ref-test
  (is (= {:type "object"
          :properties {:id {:$ref "#/definitions/malli.json-schema-test.UserId"},
                       ::location {:$ref "#/definitions/malli.json-schema-test.location"},
                       `description {:$ref "#/definitions/malli.json-schema-test.description"},
                       :friends {:type "array", :items {:$ref "#/definitions/malli.json-schema-test.User"}, :uniqueItems true}},
          :required [:id :malli.json-schema-test/location `description],
          :definitions {"a..b.c" {:type "number"}
                        "a.b.c" {:type "number"}
                        "malli.json-schema-test.UserId" {:type "string"},
                        "malli.json-schema-test.location" {:type "array",
                                                           :prefixItems [{:$ref "#/definitions/a.b.c"}
                                                                         {:$ref "#/definitions/a..b.c"}],
                                                           :items false},
                        "malli.json-schema-test.description" {:type "string"},
                        "malli.json-schema-test.User" {:type "object",
                                                       :properties {:id {:$ref "#/definitions/malli.json-schema-test.UserId"},
                                                                    ::location {:$ref "#/definitions/malli.json-schema-test.location"},
                                                                    `description {:$ref "#/definitions/malli.json-schema-test.description"},
                                                                    :friends {:type "array",
                                                                              :items {:$ref "#/definitions/malli.json-schema-test.User"},
                                                                              :uniqueItems true}},
                                                       :required [:id ::location `description]}}}

         (transform-and-check User))))

(deftest registry-test
  (is (= {:properties {:s {:$ref "#/definitions/malli.json-schema-test.foo"}} :required [:s] :type "object"
          :definitions {"malli.json-schema-test.foo" {:type "string"}}}
         (transform-and-check [:map {:registry {::foo :string}} [:s ::foo]])))
  (is (= {:properties {:s {:$ref "#/definitions/malli.json-schema-test.foo"}} :required [:s] :type "object"
          :definitions {"malli.json-schema-test.foo" {:type "string"}}}
         (transform-and-check [:map [:s ::foo]] {:registry (merge (m/default-schemas) {::foo :string})})))
  (is (= {:properties {:s {:$ref "#/definitions/malli.json-schema-test.foo"}} :required [:s] :type "object"
          :definitions {"malli.json-schema-test.foo" {:type "string"}}}
         (transform-and-check [:map [:s [:schema ::foo]]] {:registry (merge (m/default-schemas) {::foo :string})})))
  (is (= {:properties {:s {:$ref "#/definitions/malli.json-schema-test.foo"}} :required [:s] :type "object"
          :definitions {"malli.json-schema-test.foo" {:type "string"}} }
         (transform-and-check [:map [:s [:ref ::foo]]] {:registry (merge (m/default-schemas) {::foo :string})}))))

(deftest if-conditional-test
  (testing ":if schema with then and else branches produces if/then/else keys"
    (let [if-then-else-schema [:if
                               [:map ["type" [:= "credit"]]]
                               [:map ["card-number" :string]]
                               [:map ["iban" :string]]]]
      (is (= {:if   {:properties {"type" {:const "credit"}}
                     :required   ["type"]}
              :then {:properties {"card-number" {:type "string"}}
                     :required
                     ["card-number"]}
              :else {:properties {"iban" {:type "string"}}
                     :required   ["iban"]}}
             (json-schema/transform if-then-else-schema)))))
  (testing ":if schema without else branch produces if/then without else key"
    (let [if-then-schema [:if
                          [:map ["region" [:= "EU"]]]
                          [:map ["iban" :string]]]]
      (is (= {:if   {:properties {"region" {:const "EU"}}
                     :required   ["region"]}
              :then {:properties {"iban" {:type "string"}}
                     :required   ["iban"]}}
             (json-schema/transform if-then-schema)))))
  (testing "multiple conditions are wrapped in allOf"
    (let [multiple-conditions-schema [:and
                                      [:if
                                       [:map ["type" [:= "credit"]]]
                                       [:map ["card-number" :string]]
                                       [:map ["cash" :boolean]]]
                                      [:if
                                       [:map ["region" [:= "EU"]]]
                                       [:map ["iban" :string]]
                                       [:map ["swift" :string]]]]]
      (is (= {:allOf
              [{:if   {:properties {"type" {:const "credit"}}
                       :required   ["type"]}
                :then {:properties {"card-number" {:type "string"}} :required
                       ["card-number"]}
                :else {:properties {"cash" {:type "boolean"}}
                       :required   ["cash"]}}
               {:if   {:properties {"region" {:const "EU"}}
                       :required   ["region"]}
                :then {:properties {"iban" {:type "string"}}
                       :required   ["iban"]}
                :else {:properties {"swift" {:type "string"}}
                       :required   ["swift"]}}]}
             (json-schema/transform multiple-conditions-schema)))))
  (testing "nested :if in then branch is recursively transformed"
    (let [nested-schema [:if
                         [:map ["type" [:= "credit"]]]
                         [:if
                          [:map ["region" [:= "EU"]]]
                          [:map ["iban" :string]]
                          [:map ["swift" :string]]]
                         [:map ["cash" :boolean]]]]
      (is (= {:if   {:properties {"type" {:const "credit"}}
                     :required   ["type"]}
              :then {:if   {:properties {"region" {:const "EU"}}
                            :required   ["region"]}
                     :then {:properties {"iban" {:type "string"}}
                            :required   ["iban"]}
                     :else {:properties {"swift" {:type "string"}}
                            :required   ["swift"]}}
              :else {:properties {"cash" {:type "boolean"}}
                     :required   ["cash"]}}
             (json-schema/transform nested-schema)))))
  (testing "allOf produced by :and recurses correctly into the if-then-else schema and does not overlap or conflict"
    (let [other-allof-definitions-schema [:and
                                          [:map ["shape" string?]]
                                          [:if
                                           [:map ["shape" [:= "ball"]]]
                                           [:map ["radius" int?]]
                                           [:map ["side" double?]]]]]
      (is (= {:allOf [{:properties {"shape" {:type "string"}}
                       :required   ["shape"]
                       :type       "object"}
                      {:if   {:properties {"shape" {:const "ball"}}
                              :required   ["shape"]}
                       :else {:properties {"side" {:type "number"}}
                              :required   ["side"]}
                       :then {:properties {"radius" {:type "integer"}}
                              :required   ["radius"]}}]}
             (json-schema/transform other-allof-definitions-schema)))))
  (testing "can override type omission"
    (let [type-emitting-schema [:if {:omit-condition-type false}
                                [:map ["planet" [:= "Earth"]]]
                                [:map ["habitable" [:= true]]
                                 ["population" integer?]]
                                [:map ["habitable" [:= false]]]]
          result (json-schema/transform type-emitting-schema)]
      (is (= "object" (get-in result [:if :type])))
      (is (= "object" (get-in result [:then :type])))
      (is (= "object" (get-in result [:else :type]))))))