(ns malli.clj-kondo
  #?(:cljs (:require-macros [malli.clj-kondo]))
  (:require [fipp.edn :as fipp]
            [malli.core :as m]
            #?(:clj [clojure.java.io :as io])))

(declare transform)

(defn value->type
  [lit]
  (cond
    (string? lit) :string
    (keyword? lit) :keyword
    (integer? lit) :int
    (char? lit) :char
    (number? lit) :number
    (symbol? lit) :symbol
    :else :any))

(defn type-set
  [values]
  ;; clj-kondo only support sets of simple types (no "special operator")
  (if (= 1 (count (set values)))
    (first values)
    (let [res (into (sorted-set)
                    (mapcat (fn [v] (cond (keyword? v) [v]
                                          (= :keys (:op v)) (if (:nilable v) [:map :nil] [:map])
                                          (set? v) v
                                          :else [:any])))
                    values)]
      (if (contains? res :any)
        :any
        res))))

(defmulti accept (fn [name _schema _children _options] name) :default ::default)

(defmethod accept ::default [_ schema _ _] (if (m/-function-schema? schema) :fn :any))
(defmethod accept 'any? [_ _ _ _] :any)
(defmethod accept 'some? [_ _ _ _] :any) ;;??
(defmethod accept 'number? [_ _ _ _] :number)
(defmethod accept 'integer? [_ _ _ _] :int)
(defmethod accept 'int? [_ _ _ _] :int)
(defmethod accept 'pos-int? [_ _ _ _] :pos-int)
(defmethod accept 'neg-int? [_ _ _ _] :neg-int)
(defmethod accept 'nat-int? [_ _ _ _] :nat-int)
(defmethod accept 'nat-int? [_ _ _ _] :nat-int)
(defmethod accept 'pos? [_ _ _ _] :pos-int)
(defmethod accept 'neg? [_ _ _ _] :neg-int)
(defmethod accept 'float? [_ _ _ _] :double)
(defmethod accept 'double? [_ _ _ _] :double)
(defmethod accept 'boolean? [_ _ _ _] :boolean)
(defmethod accept 'string? [_ _ _ _] :string)
(defmethod accept 'ident? [_ _ _ _] :symbol) ;;??
(defmethod accept 'simple-ident? [_ _ _ _] :symbol) ;;??
(defmethod accept 'qualified-ident? [_ _ _ _] :symbol) ;;??
(defmethod accept 'keyword? [_ _ _ _] :keyword)
(defmethod accept 'simple-keyword? [_ _ _ _] :keyword)
(defmethod accept 'qualified-keyword? [_ _ _ _] :keyword)
(defmethod accept 'symbol? [_ _ _ _] :symbol)
(defmethod accept 'simple-symbol? [_ _ _ _] :symbol)
(defmethod accept 'qualified-symbol? [_ _ _ _] :symbol)
(defmethod accept 'uuid? [_ _ _ _] :any) ;;??
(defmethod accept 'uri? [_ _ _ _] :any) ;;??
(defmethod accept 'decimal? [_ _ _ _] :double) ;;??
(defmethod accept 'inst? [_ _ _ _] :any) ;;??
(defmethod accept 'seqable? [_ _ _ _] :seqable)
(defmethod accept 'indexed? [_ _ _ _] :vector) ;;??
(defmethod accept 'map? [_ _ _ _] :map)
(defmethod accept 'vector? [_ _ _ _] :vector)
(defmethod accept 'list? [_ _ _ _] :list)
(defmethod accept 'seq? [_ _ _ _] :seq)
(defmethod accept 'char? [_ _ _ _] :char)
(defmethod accept 'set? [_ _ _ _] :set)
(defmethod accept 'nil? [_ _ _ _] :nil)
(defmethod accept 'false? [_ _ _ _] :boolean) ;;??
(defmethod accept 'true? [_ _ _ _] :boolean) ;;??
(defmethod accept 'zero? [_ _ _ _] :int) ;;??
#?(:clj (defmethod accept 'rational? [_ _ _ _] :double)) ;;??
(defmethod accept 'coll? [_ _ _ _] :coll)
(defmethod accept 'empty? [_ _ _ _] :seq) ;;??
(defmethod accept 'associative? [_ _ _ _] :associative)
(defmethod accept 'sequential? [_ _ _ _] :sequential)
(defmethod accept 'ratio? [_ _ _ _] :int) ;;??
#?(:clj (defmethod accept 'bytes? [_ _ _ _] :array))
(defmethod accept 'ifn? [_ _ _ _] :ifn)
(defmethod accept 'fn? [_ _ _ _] :fn)

(defmethod accept :> [_ _ _ _] :number) ;;??
(defmethod accept :>= [_ _ _ _] :number) ;;??
(defmethod accept :< [_ _ _ _] :number) ;;??
(defmethod accept :<= [_ _ _ _] :number) ;;??
(defmethod accept := [_ _ children _] (value->type (first children)))
(defmethod accept :not= [_ _ _ _] :any) ;;??

(defn intersection-type
  [type-coll]
  ;; with some type hierarchy, we could use the most specific type instead
  (or (some #(when (not= :any %) %) type-coll) :any))

(defmethod accept :and [_ _ children _] (intersection-type children))
(defmethod accept :andn [_ _ children _] (intersection-type (map last children)))
(defmethod accept :or [_ _ children _] (type-set children))
(defmethod accept :orn [_ _ children _] (type-set (map last children))) ;;??
(defmethod accept :not [_ _ _ _] :any) ;;??

(defmethod accept :map [_ _ children _]
  (let [{req true opt false} (->> children (group-by (m/-comp not :optional second)))
        opt (apply array-map (mapcat (fn [[k _ s]] [k s]) opt))
        req (apply array-map (mapcat (fn [[k _ s]] [k s]) req))]
    (cond-> {:op :keys}, (seq opt) (assoc :opt opt), (seq req) (assoc :req req))))

(defmethod accept :map-of [_ _ _ _] :map) ;;??
(defmethod accept :vector [_ _ _ _] :vector)
(defmethod accept :sequential [_ _ _ _] :sequential)
(defmethod accept :set [_ _ _ _] :set)
(defmethod accept :enum [_ _ children _]
  (->> children (map value->type) (type-set)))

(defmethod accept :maybe [_ _ [child] _]
  (cond
    (= :keys (:op child)) (assoc child :nilable true)
    (and (keyword? child) (not= :any child)) (keyword "nilable" (name child))
    (set? child) (conj child :nil)
    :else child))
(defmethod accept :tuple [_ _ _ _] :vector)
(defmethod accept :multi [_ _ children _] (type-set (map last children)))
(defmethod accept :re [_ _ _ _] :string)
(defmethod accept :fn [_ _ _ _] :any)
(defmethod accept :ref [_ _ _ _] :any) ;;??
(defmethod accept :schema [_ schema _ options] (transform (m/deref schema) options))

(defmethod accept ::m/schema [_ schema _ options] (transform (m/deref schema) options))
(defmethod accept ::m/val [_ _ children _] (first children))

(defmethod accept :any [_ _ _ _] :any)
(defmethod accept :nil [_ _ _ _] :nil)
(defmethod accept :string [_ _ _ _] :string)
(defmethod accept :int [_ _ _ _] :int)
(defmethod accept :double [_ _ _ _] :double)
(defmethod accept :boolean [_ _ _ _] :boolean)
(defmethod accept :keyword [_ _ _ _] :keyword)
(defmethod accept :qualified-keyword [_ _ _ _] :keyword)
(defmethod accept :symbol [_ _ _ _] :symbol)
(defmethod accept :qualified-symbol [_ _ _ _] :symbol)
(defmethod accept :uuid [_ _ _ _] :any) ;;??

(defn -seqable-or-rest [[child] {:keys [arity]}]
  (if (= arity :varargs)
    {:op :rest :spec child}
    :seqable))

(defmethod accept :+ [_ _ children options] (-seqable-or-rest children options))
(defmethod accept :* [_ _ children options] (-seqable-or-rest children options))
(defmethod accept :? [_ _ children options] (-seqable-or-rest children options))
(defmethod accept :repeat [_ _ children options] (-seqable-or-rest children options))

(defmethod accept :cat [_ _ children _] children)
(defmethod accept :catn [_ _ children _] (mapv last children))
(defmethod accept :alt [_ _ _ _] :any) ;;??
(defmethod accept :altn [_ _ _ _] :any) ;??

(defmethod accept :merge [_ schema _ options] (transform (m/deref schema) options))
(defmethod accept :union [_ schema _ options] (transform (m/deref schema) options))
(defmethod accept :select-keys [_ schema _ options] (transform (m/deref schema) options))

(defn- -walk [schema _ children options] (accept (m/type schema) schema children options))

(defn -transform [?schema options] (m/walk ?schema -walk options))

#?(:clj
   (defn -file-in-kondo-dir [options & paths]
     (apply io/file (into (get options :clj-kondo-dir-path []) paths))))

#?(:clj
   (defn -types-dir-name
     "Creates a directory name such as `malli-types-cljs` or `malli-types-clj`."
     [key]
     (str "malli-types-" (name key))))

#?(:clj
   (defn -config-file-path [key options]
     (-file-in-kondo-dir options ".clj-kondo" "imports" "metosin" (-types-dir-name key) "config.edn")))

;;
;; public api
;;

#?(:clj
   (defn clean!
     "Cleans existing configurations from .clj-kondo directory"
     ([options]
      (clean! :clj options))
     ([key options]
      (.delete (-config-file-path key options))
      ;; These are remnants from old locations where malli used to store the configuration files
      (.delete (-file-in-kondo-dir options ".clj-kondo" "metosin" (-types-dir-name key) "config.edn"))
      (.delete (-file-in-kondo-dir options ".clj-kondo" "configs" "malli" "config.edn")))))

(defn transform
  ([?schema]
   (transform ?schema nil))
  ([?schema options]
   (-transform ?schema options)))

#?(:clj
   (defn save!
     "config:
      - :clj-kondo-dir-path : optional, path to the .clj-kondo directory"
     ([config]
      (save! config :clj))
     ([config key]
      (save! config key nil))
     ([config key options]
      (let [cfg-file (-config-file-path key options)]
        (io/make-parents cfg-file)
        (spit cfg-file (with-out-str (fipp/pprint config {:width 120})))
        config))))

(defn from [{?schema :schema :keys [ns name]}]
  (let [ns-name (-> ns str symbol)
        schema (m/function-schema ?schema)]
    (reduce
     (fn [acc schema]
       (let [{:keys [input output arity min]} (m/-function-info schema)
             args (transform input {:arity arity})
             ret (transform output)]
         (conj acc (cond-> {:ns ns-name
                            :name name
                            :arity arity
                            :args args
                            :ret ret}
                     (= arity :varargs) (assoc :min-arity min)))))
     [] (or (seq (m/-function-schema-arities schema))
            (m/-fail! ::from-requires-function-schema {:schema schema})))))

(defn collect
  ([] (collect nil))
  ([ns]
   (let [-collect (fn [k] (or (nil? ns) (= k (symbol (str ns)))))]
     (for [[k vs] (m/function-schemas) :when (-collect k) [_ v] vs v (from v)] v))))

(defn- -arity-sort-key [arity]
  ;; fixed arities in numeric order, :varargs last
  (if (number? arity) [0 arity] [1 arity]))

(defn- -sorted-arities [arities]
  (into (sorted-map-by #(compare (-arity-sort-key %1) (-arity-sort-key %2))) arities))

(defn- -sorted-namespaces [namespaces]
  (into (sorted-map)
        (for [[ns fns] namespaces]
          [ns (into (sorted-map)
                    (for [[f config] fns]
                      [f (update config :arities -sorted-arities)]))])))

(defn linter-config [xs]
  (let [config (reduce
                (fn [acc {:keys [ns name arity] :as data}]
                  (assoc-in
                   acc [:linters :type-mismatch :namespaces ns name :arities arity]
                   (select-keys data [:args :ret :min-arity])))
                {:linters {:unresolved-symbol {:exclude ['(malli.core/=>)]}}} xs)]
    ;; sort for stable output, independent of function registration order
    (cond-> config
      (get-in config [:linters :type-mismatch :namespaces])
      (update-in [:linters :type-mismatch :namespaces] -sorted-namespaces))))

#?(:clj
   (defn emit!
     ([] (emit! {}))
     ([options] (-> (collect) (linter-config) (save! :clj options)) nil)))

(defn collect-cljs
  ([] (collect-cljs nil))
  ([ns]
   (let [-collect (fn [k] (or (nil? ns) (= k (symbol (str ns)))))]
     (for [[k vs] (m/function-schemas :cljs) :when (-collect k) [_ v] vs v (from v)] v))))

#?(:cljs
   (defn get-kondo-config []
     (-> (collect-cljs) (linter-config))))

#?(:cljs
   (defn- print!* [config]
     (js/console.log (with-out-str (fipp/pprint config {:width 120})))))

#?(:cljs
   (defn print-cljs! []
     (-> (get-kondo-config) (print!*)) nil))
