(ns malli.sci
  ;; nbb also reads :cljs and bb also reads :clj, so their keys have to be first
  #?@(:org.babashka/nbb []
      :bb []
      :clj [(:require [borkdude.dynaload :as dynaload])]
      :cljs [(:require [borkdude.dynaload :as dynaload])]))

(defn- -sci-evaluator [options fail! eval-string* init fork]
  (fn [] (if (and @eval-string* @init @fork)
           (let [ctx (init options)]
             (eval-string* ctx "(alias 'm 'malli.core)")
             (fn eval [s]
               (eval-string* (fork ctx) (str s))))
           fail!)))

(defn evaluator [options fail!]
  #?(:org.babashka/nbb
     (fn []
       (fn [form]
         (load-string (str "(ns user (:require [malli.core :as m]))\n" form))))
     :bb
     (fn []
       (fn [form]
         (load-string (str "(ns user (:require [malli.core :as m]))\n" form))))
     :clj (-sci-evaluator options fail!
                          (dynaload/dynaload 'sci.core/eval-string* {:default nil})
                          (dynaload/dynaload 'sci.core/init {:default nil})
                          (dynaload/dynaload 'sci.core/fork {:default nil}))
     :cljs (-sci-evaluator options fail!
                           (dynaload/dynaload 'sci.core/eval-string* {:default nil})
                           (dynaload/dynaload 'sci.core/init {:default nil})
                           (dynaload/dynaload 'sci.core/fork {:default nil}))
     ;; no SCI on other platforms: behave as on the JVM without SCI on the classpath
     :default (fn [] fail!)))
