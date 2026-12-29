(ns malli.dev
  (:require [malli.clj-kondo :as clj-kondo]
            [malli.core :as m]
            [malli.dev.pretty :as pretty]
            [malli.instrument :as mi]))

(defn -log!
  ([text] (-log! text (pretty/-printer)))
  ([text printer] (pretty/-log! text printer)))

(defn -capture-fail!
  ([] (-capture-fail! nil))
  ([{:keys [report] :or {report (pretty/reporter)}}]
   (alter-var-root
    #'m/-fail!
    (fn [f] (-> (fn -fail!
                  ([type] (-fail! type nil))
                  ([type data] (let [e (m/-exception type data)]
                                 (report type data)
                                 (throw e))))
                (with-meta {::original f}))))))

(defn -uncapture-fail! []
  (alter-var-root #'m/-fail! (fn [f] (-> f meta ::original (or f)))))

(defonce ^:private -watched-vars* (atom #{}))

(defn- -instrument! [options]
  (let [vars (mi/instrument! options)
        schemas (m/function-schemas)]
    (doseq [v vars :when (and v (mi/-schema v))]
      (let [{:keys [ns name]} (meta v)
            n (ns-name ns)
            registered (get-in schemas [n name])]
        ;; Reapply only schemas taken from the registry, not caller-supplied overrides.
        (when (= registered (get-in (get options :data schemas) [n name]))
          (swap! -watched-vars* conj v)
          (add-watch v ::watch
                     (bound-fn [_ _ old new]
                       ;; Ignore instrumentation itself and explicitly restoring the original.
                       (when-let [original (::mi/original (meta old))]
                         (when (and (fn? new)
                                    (not (::mi/original (meta new)))
                                    (not (identical? original new))
                                    (mi/-schema v))
                           (when-let [data (get-in (m/function-schemas) [n name])]
                             (mi/instrument! (assoc options :data {n {name data}}))))))))))
    vars))

;;
;; Public API
;;

(defn stop!
  "Stops instrumentation and reinstrumentation for all function vars and removes clj-kondo type annotations."
  []
  (remove-watch @#'m/-function-schemas* ::watch)
  (run! #(remove-watch % ::watch) @-watched-vars*)
  (reset! -watched-vars* #{})
  (->> (mi/unstrument!) (count) (format "unstrumented %d function vars") (-log!))
  (clj-kondo/save! {})
  (-uncapture-fail!)
  (-log! "dev-mode stopped"))

(defn start!
  "Collects defn schemas from all loaded namespaces and starts instrumentation for
   a filtered set of function Vars (e.g. `defn`s). See [[malli.core/-instrument]]
   for possible options. Re-instruments if the function schemas change or a function
   with a collected metadata schema is redefined in the same Var. Collect again
   after changing metadata schemas and restart after replacing a namespace.
   Also emits clj-kondo type annotations."
  ([] (start! {:report (pretty/reporter)}))
  ([options]
   (with-out-str (stop!))
   (-capture-fail! options)
   (mi/collect! {:ns (all-ns)})
   (let [watch (bound-fn [_ _ old new]
                 (->> (for [[n d] (:clj new)
                            :let [no (get-in old [:clj n])]
                            [s d] d
                            :when (not= d (get no s))]
                        [[n s] d])
                      (into {})
                      (reduce-kv assoc-in {})
                      (assoc options :data)
                      (-instrument!))
                 (clj-kondo/emit! options))]
     (add-watch @#'m/-function-schemas* ::watch watch))
   (let [count (->> (-instrument! options) (count))]
     (when (pos? count) (-log! (format "instrumented %d function vars" count))))
   (clj-kondo/emit! options)
   (-log! "dev-mode started")))
