(ns host-smoke
  "Minimal cross-host smoke test for malli.

  Loads malli.core (always) and probes the portable sibling namespaces
  (malli.util, malli.error, malli.transform) one at a time, then exercises a
  few operations through whatever loaded. Prints one line per check and exits
  non-zero if anything failed, so it can gate a CI job.

  It is written to run unchanged on the JVM, ClojureCLR, clojurust and
  Basilisp. Each host invokes it its own way, for example:

      clojure -M:test:host-smoke
      basilisp run -p src -p scripts -c \"(require 'host-smoke)(host-smoke/-main)\"
      dotnet Clojure.Main.exe -p src -p scripts -e \"(require 'host-smoke)(host-smoke/-main)\""
  (:require [malli.core :as m]))

(def ^:private failures (atom 0))

(defn- check [label expected actual]
  (let [ok? (= expected actual)]
    (when-not ok? (swap! failures inc))
    (println (if ok? "ok  " "FAIL") label "=>" (pr-str actual))))

(defn- try-require [ns-sym]
  (try
    (require ns-sym)
    (println "load ok  " ns-sym)
    true
    (catch #?(:clj Throwable, :cljr Exception, :cljs :default, :cljrs Exception, :lpy python/Exception) e
      (println "load FAIL" ns-sym "-" (ex-message e))
      false)))

(defn- call [sym & args] (apply (resolve sym) args))

(defn run
  "Runs the checks, prints a line each, and returns the number of failures."
  [& _]
  (reset! failures 0)
  (println "host:" #?(:clj (str (class (Object.))) :default "non-jvm"))
  (let [schema (m/schema [:map [:x :int] [:y [:vector :string]]])]
    (check "core/validate ok" true (m/validate schema {:x 1 :y ["a"]}))
    (check "core/validate bad" false (m/validate schema {:x 1 :y [1]})))
  (when (try-require 'malli.util)
    (check "util/assoc" [:map [:x :int] [:z :boolean]]
           (m/form (call 'malli.util/assoc (m/schema [:map [:x :int]]) :z :boolean)))
    (check "util/select-keys" [:map [:x :int]]
           (m/form (call 'malli.util/select-keys (m/schema [:map [:x :int] [:y :int]]) [:x]))))
  (when (try-require 'malli.error)
    (check "error/humanize" {:x ["should be an integer"]}
           (call 'malli.error/humanize (m/explain [:map [:x :int]] {:x "a"}))))
  (when (try-require 'malli.transform)
    (check "transform/string" {:x 42}
           (m/decode [:map [:x :int]] {:x "42"} (call 'malli.transform/string-transformer)))
    (check "transform/strip-extra" {:x 42}
           (m/decode [:map [:x :int]] {:x 42 :y 1} (call 'malli.transform/strip-extra-keys-transformer))))
  (println (if (zero? @failures) "ALL OK" (str @failures " FAILED")))
  @failures)

(defn -main [& _]
  (let [f (run)]
    #?(:clj (System/exit f)
       :default (when (pos? f) (throw (ex-info "host smoke failed" {:failures f}))))))
