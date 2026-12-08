(ns gesso.assurance.reference-clock
  "Independent pinned retained transaction clock decisions."
  (:import (java.time Instant)))

(defn- frame-instant [micros]
  (when (and (integer? micros) (<= Long/MIN_VALUE micros Long/MAX_VALUE))
    (Instant/ofEpochSecond (Math/floorDiv (long micros) 1000000)
                           (* 1000 (Math/floorMod (long micros) 1000000)))))

(defn implicit-system-time [micros prior]
  ;; The selected providers use max(log timestamp, latest completed time +
  ;; one microsecond) for implicit times, including after aborted txs.
  (when-let [stamp (frame-instant micros)]
    (cond
      (nil? prior) stamp
      (not (and (instance? Instant prior)
                (zero? (mod (.getNano ^Instant prior) 1000))
                (not (.isBefore ^Instant prior (frame-instant Long/MIN_VALUE)))
                (.isBefore ^Instant prior (frame-instant Long/MAX_VALUE)))) nil
      (.isAfter stamp ^Instant prior) stamp
      :else (.plusNanos ^Instant prior 1000))))

(def clock-profile :xtdb-2.2.0-beta1/selected-retained-clock-decision-v1)

(defn- clock-instant? [x]
  (and (instance? Instant x)
       (zero? (mod (.getNano ^Instant x) 1000))
       (not (.isBefore ^Instant x (frame-instant Long/MIN_VALUE)))
       (not (.isAfter ^Instant x (frame-instant Long/MAX_VALUE)))))

(defn- resolve-clock
  [profile strict? frame-micros requested prior]
  (let [report {:profile profile :authority :none :certificate :not-issued}
        fail #(assoc report :status :unsupported :reason %)]
    (cond
      (nil? (frame-instant frame-micros)) (fail :invalid-clock-frame)
      (not (or (nil? requested) (clock-instant? requested))) (fail :invalid-requested-system-time)
      (not (or (nil? prior) (clock-instant? prior))) (fail :invalid-prior-system-time)
      :else
      (let [rejected? (and requested prior
                        (or (.isBefore ^Instant requested ^Instant prior)
                            (and strict? (= requested prior))))
            default? (or (nil? requested) rejected?)
            resolved (if default? (implicit-system-time frame-micros prior) requested)]
        (if-not resolved
          (fail :retained-clock-overflow)
          (assoc report :status :resolved :system-time resolved
                 :decision (if rejected? :reject-before-execution :execute)
                 :time-source (cond (not default?) :explicit
                                    (= resolved (frame-instant frame-micros)) :frame
                                    :else :smoothed)
                 :reason (if rejected? :invalid-system-time :clock-admitted)))))))

(defn resolve-retained-clock
  "Legacy beta1 clock decision; equal explicit timestamps are admitted.
   Not the XTDB 2.2.1 provider contract."
  [frame-micros requested prior]
  (resolve-clock clock-profile false frame-micros requested prior))

(def clock-221-profile :xtdb-2.2.1/selected-retained-clock-decision-v1)

(defn resolve-retained-clock-221
  "Predict the 2.2.1 clock decision from log frame microseconds, the
   requested envelope time, and the preceding completed transaction time.
   Equal or older explicit times are rejected before execution and assigned
   the implicit clock time. Clock-only diagnostic; no source authentication
   or prediction of commit. Legacy replay consumers remain separate."
  [frame-micros requested prior]
  (resolve-clock clock-221-profile true frame-micros requested prior))

(def clocked-input-profile :xtdb-2.2.1/selected-retained-clocked-replay-input-v11)

