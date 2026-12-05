(ns gesso.assurance.example.claim-startup-observation
  "Shared paired startup observation contract. Historical fixture evidence,
   never installation authority or browser adoption."
  (:require [clojure.java.io :as io]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.live.browser.artifact :as artifact]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint])
  (:import [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.util HexFormat]))

(defn- resource-descriptor [path]
  (when-let [resource (io/resource path)]
    (let [bytes (.getBytes (slurp resource :encoding "UTF-8") StandardCharsets/UTF_8)]
      {:algorithm :sha-256
       :digest (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") bytes))
       :size (alength bytes)})))

(defn served-assets-match?
  "Compare the exact selected asset inventory with the runtime receipt and
   current pinned companion resources. Trusted observation, not authentication."
  [runtime assets]
  (let [htmx (resource-descriptor "META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.min.js")
        sse (resource-descriptor "META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.js")]
    (boolean (and runtime htmx sse
                  (= {"/claim-assets/runtime.js" runtime
                      "/claim-assets/htmx.js" htmx
                      "/claim-assets/sse.js" sse} assets)))))

(defn report [original receipt counts events]
  (let [artifact (:artifact receipt)
        fingerprint (:source-fingerprint original)
        [bad refused good served] events
        closed-probe {:ring-get 503 :ring-post 503 :http-get 503 :http-runtime 503
                      :actual-marker true}
        complete? (and (vector? events) (build/receipt? receipt)
                       (= 4 (count events))
                       (= [[:miswired :pre-traffic-check] [:miswired :startup-refusal]
                           [:valid :pre-traffic-check] [:valid :served-assets]]
                          (mapv (juxt :case :boundary) events))
                       (= fingerprint (:source-fingerprint bad) (:source-fingerprint good) (:source-fingerprint served))
                       (= artifact (:candidate-artifact bad) (:candidate-artifact good))
                       (= :after-pre-acquisition-check (:fault-injection bad) (:fault-injection refused))
                       (= :none (:fault-injection good))
                       (= (assoc closed-probe :expected-marker false) (:probe bad))
                       (= (assoc closed-probe :expected-marker true) (:probe good))
                       (= (:expected-source-id bad) (:expected-source-id good) (:actual-source-id good))
                       (string? (:expected-source-id bad))
                       (not (empty? (:expected-source-id bad)))
                       (= (str (:expected-source-id bad) "-wrong") (:actual-source-id bad))
                       (= (select-keys bad [:source-fingerprint :expected-source-id :actual-source-id :candidate-artifact])
                          (select-keys refused [:source-fingerprint :expected-source-id :actual-source-id :candidate-artifact]))
                       (= (:actual-source-id good) (:source-id served))
                       (= [200 200 200] (:http-statuses served))
                       (= {:reason :initializer-not-observed :ring-status 503 :listener-drained? true
                           :live-closed? true :worker-status :stopped}
                          (select-keys refused [:reason :ring-status :listener-drained? :live-closed? :worker-status]))
                       (= (get-in original [:requirements :claim/route :path]) (:route served))
                       (= :checked-before-request-admission (:activation served))
                       (served-assets-match? artifact (:assets served)))
        passed? (and complete? (= #{:test :pass :fail :error} (set (keys counts)))
                     (pos-int? (:test counts)) (pos-int? (:pass counts))
                     (= 0 (:fail counts) (:error counts)))]
    {:application-id (:application-id original) :source-fingerprint fingerprint
     :artifact artifact :manifest (:stamp receipt) :counts counts :observations events
     :observation-complete? (boolean complete?)
     :selected-http-startup (if passed? :passed :failed)
     :browser-requirements {:authorization :unobserved :submission :unobserved :competition :unobserved}
     :application-qualification :incomplete :authority :none :certificate :not-issued}))

(defn matches?
  "Recheck paired facts from a trusted job against its bound original source
   and current browser manifest. Require the exact pre-dispatch receipt."
  [binding facts]
  (let [{:keys [receipt counts events]} facts
        original (requirements/describe! (model/model-source))]
    (and (= #{:receipt :counts :events} (set (keys facts)))
         (= (:application-id original) (:application-id binding))
         (= (:source-fingerprint original) (:source-fingerprint binding))
         (map? counts) (vector? events) (every? map? events)
         (build/receipt? receipt)
         (= receipt (get-in binding [:artifact-binding :receipt]))
         (= (:stamp receipt)
            (artifact/stamp (entrypoint/compile-browser-assembly! (boot/browser-declaration))))
         (= :passed (:selected-http-startup (report original receipt counts events))))))
