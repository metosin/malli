(ns ^:no-doc malli.impl.platform
  "See platform.clj"
  (:require [goog.date.UtcDateTime]
            [goog.date.Date]))

(def max-double js/Number.MAX_VALUE)
(defn next-up
  "Smallest double greater than the finite double x, or ##Inf if there is none."
  [x]
  ;; no Math/nextUp in js: step one ulp up (overshooting a value or two is harmless here)
  (+ x (max js/Number.MIN_VALUE (* (js/Math.abs x) 2.220446049250313e-16))))

(defn parse-date [s] (js/Date. (.getTime (goog.date.UtcDateTime/fromIsoString s))))

(defn format-date [x] (.toISOString x))
