(ns ^:no-doc malli.impl.platform
  "Host functions that have no portable Clojure version. Malli has a file for each
  supported platform, with the same vars unless the docstring says otherwise:
  `platform.clj` (Clojure, babashka), `platform.cljs` and `platform.cljr`.

  To try Malli on another platform, add your own `malli.impl.platform` with these vars
  to the source path. This is an internal namespace without any stability promises:
  the vars can change in any release."
  (:import (java.net URI)
           (java.time Instant ZoneId)
           (java.time.format DateTimeFormatter DateTimeFormatterBuilder)
           (java.time.temporal ChronoField)
           (java.util Date)))

(def max-double Double/MAX_VALUE)
(defn next-up
  "Smallest double greater than the finite double x, or ##Inf if there is none."
  [x]
  (Math/nextUp (double x)))

(defn parse-uri
  "Throws if the string isn't a valid URI. Not needed on ClojureScript."
  [s]
  (URI. s))

(def ^:private ^DateTimeFormatter parse-date-format
  (-> (DateTimeFormatterBuilder.)
      (.appendPattern "yyyy-MM-dd['T'HH:mm:ss]")
      (.optionalStart)
      (.appendFraction ChronoField/MICRO_OF_SECOND, 0, 9, true)
      (.optionalEnd)
      (.optionalStart)
      (.appendOffset "+HHMMss", "Z")
      (.optionalEnd)
      (.optionalStart)
      (.appendOffset "+HH:MM:ss", "Z")
      (.optionalEnd)
      (.parseDefaulting ChronoField/HOUR_OF_DAY 0)
      (.parseDefaulting ChronoField/OFFSET_SECONDS 0)
      (.toFormatter)))

(defn parse-date
  "ISO 8601 string to the `inst?` type of the platform. No offset means UTC.
  Throws if the string isn't a valid date."
  [s]
  (Date/from (Instant/from (.parse parse-date-format s))))

(def ^:private ^DateTimeFormatter format-date-format
  (-> (DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ss.SSSXXX")
      (.withZone (ZoneId/of "UTC"))))

(defn format-date
  "`inst?` value to an ISO 8601 string in UTC, with milliseconds."
  [x]
  (.format format-date-format (Instant/ofEpochMilli (inst-ms x))))
