(ns malli.registry
  (:refer-clojure :exclude [type])
  #?(:clj (:import (java.util HashMap Map))))

#?(:cljs (goog-define mode "default")
   :clj  (def mode (or (System/getProperty "malli.registry/mode") "default"))
   :cljr (def mode (or (Environment/GetEnvironmentVariable "MALLI_REGISTRY_MODE") "default"))
   :default (def mode "default"))

#?(:cljs (goog-define type "default")
   :clj  (def type (or (System/getProperty "malli.registry/type") "default"))
   :cljr (def type (or (Environment/GetEnvironmentVariable "MALLI_REGISTRY_TYPE") "default"))
   :default (def type "default"))

(defprotocol Registry
  (-schema [this type] "returns the schema from a registry")
  (-schemas [this] "returns all schemas from a registry"))

(defn registry? [x]
  #?(:clj (instance? malli.registry.Registry x)
     :cljr (instance? malli.registry.Registry x)
     :cljs (implements? malli.registry.Registry x)
     :default (satisfies? Registry x)))

(defn fast-registry [m]
  (let [fm #?(:clj (doto (HashMap. 1024 0.25) (.putAll ^Map m)), :default m)]
    (reify
      Registry
      (-schema [_ type] #?(:clj (.get fm type), :cljs (.get fm type), :default (get fm type)))
      (-schemas [_] m))))

(defn simple-registry [m]
  (reify
    Registry
    (-schema [_ type] (m type))
    (-schemas [_] m)))

(defn registry [?registry]
  (cond (nil? ?registry) nil
        (registry? ?registry) ?registry
        (map? ?registry) (simple-registry ?registry)
        (satisfies? Registry ?registry) ?registry))

;;
;; custom
;;

(def ^:private registry* (atom (simple-registry {})))

(defn set-default-registry! [?registry]
  (if-not #?(:cljs (identical? mode "strict")
             :default (= mode "strict"))
    (reset! registry* (registry ?registry))
    (throw (ex-info "can't set default registry, invalid mode" {:mode mode, :type type}))))

(defn ^:no-doc custom-default-registry []
  (reify
    Registry
    (-schema [_ type] (-schema @registry* type))
    (-schemas [_] (-schemas @registry*))))

(defn composite-registry [& ?registries]
  (let [registries (mapv registry ?registries)
        n (count registries)
        ;; [child-schemas merged-schemas] of the last merge, always replaced as one
        ;; immutable pair. Merged schemas are reused for as long as each child returns
        ;; the identical schemas, so unchanged registries have identical -schemas.
        cache (atom nil)]
    (reify
      Registry
      (-schema [_ type] (some #(-schema % type) registries))
      (-schemas [_]
        (let [children (mapv -schemas registries)
              cached @cache]
          (if (and cached
                   (let [cached-children (nth cached 0)]
                     (loop [i 0]
                       (or (= i n)
                           (and (identical? (nth children i) (nth cached-children i))
                                (recur (inc i)))))))
            (nth cached 1)
            (let [merged (reduce merge (rseq children))]
              (reset! cache [children merged])
              merged)))))))

(defn mutable-registry [db]
  (reify
    Registry
    (-schema [_ type] (-schema (registry @db) type))
    (-schemas [_] (-schemas (registry @db)))))

(defn var-registry []
  (reify
    Registry
    (-schema [_ type] (if (var? type) @type))
    (-schemas [_])))

(def ^:dynamic *registry* {})

(defn dynamic-registry []
  (reify
    Registry
    (-schema [_ type] (-schema (registry *registry*) type))
    (-schemas [_] (-schemas (registry *registry*)))))

(defn lazy-registry [default-registry provider]
  (let [cache* (atom {})
        registry* (atom default-registry)]
    (reset!
     registry*
     (composite-registry
      default-registry
      (reify
        Registry
        (-schema [_ name]
          (or (@cache* name)
              (when-let [schema (provider name @registry*)]
                (swap! cache* assoc name schema)
                schema)))
        (-schemas [_] @cache*))))))

(defn schema
  "finds a schema from a registry"
  [registry type]
  (-schema registry type))

(defn schemas
  "finds all schemas from a registry"
  [registry]
  (-schemas registry))
