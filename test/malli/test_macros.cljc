(ns malli.test-macros
  #?(:cljs (:require-macros [malli.test-macros])))

#?(:cljs nil
   :default
   (defmacro when-env [s & body]
     (when #?(:cljr (Environment/GetEnvironmentVariable s)
              :default (System/getenv s))
       `(do ~@body))))
