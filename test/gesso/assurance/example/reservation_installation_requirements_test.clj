(ns gesso.assurance.example.reservation-installation-requirements-test
  "The selected owner gate must not trust an independently valid reader."
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.operational-installation-inventory :as inventory]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.application-preflight :as application]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.outbox.host :as host]))

(deftest owner-requires-original-reservation-reader
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom [])
           callback (fn [& _] (swap! calls conj :callback) nil)
           inputs {:executors {:slot/reserve callback :slot/release callback}
                   :principal-fn callback :authorized? callback
                   :query callback :render callback}
           prepare authoring/prepare-backbone!
           options (atom nil)
           original (with-redefs [authoring/prepare-backbone!
                                  (fn [opts] (reset! options opts) (prepare opts))]
                      (reservation/prepare-backbone! inputs))
           artifact (fixture/child-path dir "reservation.js")
           _ (fixture/record-artifact! (:backbone original) artifact)
           delegate (fn [_] {:status 404 :body "Not found"})
           transport {:assembled-operations {:authorize-request? callback}
                      :assembled-fragments {:resolve-id callback}
                      :assembled-sse {:resolve-id callback}}
           base (merge transport {:xtdb-config {} :source-id physical/outbox-source-id
                                  :rules-context {} :live-options {:rules []}
                                  :worker-options {:worker-id "reader-floor" :poll-ms 20}
                                  :http-jdk {}})]
       (doseq [[mutate requirement] [[#(assoc-in % [:fragments :reservation-slot :swap] :innerHTML) :reader-target]
                                     [#(assoc-in % [:scopes :reservation-slot :label] "Foreign") :reader-scope]
                                     [identity nil]]]
         (let [prepared (prepare (update @options :live-declaration
                                         (fn [declare] (comp mutate declare))))
               assembly (authoring/require-application! reservation/application-id (:backbone prepared) artifact)
               expected (assoc inputs :compiled (:compiled prepared) :transport-options transport)
               checked (atom false)
               admitted (atom false)
               owner (atom nil)
               config (assoc base :pre-traffic-check!
                             (fn check! [system]
                               (reset! owner system)
                               (is (= 503 (:status ((:biff.ring/handler system)
                                                    {:request-method :get :uri (:fragment-route reservation/surface)}))))
                               (inventory/require-reservation-routes! system assembly delegate)
                               (reset! checked true)
                               (inventory/require-reservation-deployment! system assembly delegate expected
                                                                           (assoc base :pre-traffic-check! check!))
                               (reset! admitted true)))
               result (try (host/start! assembly delegate config)
                           (catch clojure.lang.ExceptionInfo e e))]
           (try
             (is (application/application-assembly? assembly))
             (is @checked "Real owner passed route inventory")
             (if requirement
               (do (is (= ::reservation/reader-requirement-mismatch (:error/type (ex-data result))))
                   (is (= requirement (:requirement (ex-data result))))
                   (is (false? @admitted))
                   (is (not (host/installed-binding-matches? @owner assembly delegate))))
               (do (is (map? result))
                   (is @admitted)))
             (is (empty? @calls))
             (finally (when (map? result) (host/stop! result))))))))))
