(ns gesso.assurance.example.reservation-installation-requirements-test
  "The selected owner gate must not trust independently valid substitutions."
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
           reserve (fn [& _] (swap! calls conj :reserve) nil)
           release (fn [& _] (swap! calls conj :release) nil)
           foreign (fn [& _] (swap! calls conj :foreign) nil)
           inputs {:executors {:slot/reserve reserve :slot/release release}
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
       (doseq [[mutate requirement] [[#(update % :live-declaration (fn [declare] (comp (fn [live] (assoc-in live [:fragments :reservation-slot :swap] :innerHTML)) declare))) :reader-target]
                                     [#(update % :live-declaration (fn [declare] (comp (fn [live] (assoc-in live [:scopes :reservation-slot :label] "Foreign")) declare))) :reader-scope]
                                     [#(-> % (assoc-in [:operation-options :slot/reserve :execute!] release)
                                             (assoc-in [:operation-options :slot/release :execute!] reserve)) :executor]
                                     [#(assoc-in % [:operation-options :slot/reserve :execute!] foreign) :executor]
                                     [#(assoc-in % [:operation-options :slot/release :execute!] foreign) :executor]
                                     [#(assoc % :principal-fn foreign) :principal]
                                     [#(update % :live-declaration (fn [declare] (comp (fn [live] (assoc-in live [:scopes :reservation-slot :authorized?] foreign)) declare))) :authorized?]
                                     [#(update % :live-declaration (fn [declare] (comp (fn [live] (assoc-in live [:fragments :reservation-slot :query] foreign)) declare))) :query]
                                     [#(update % :live-declaration (fn [declare] (comp (fn [live] (assoc-in live [:fragments :reservation-slot :render] foreign)) declare))) :render]
                                     [#(update % :live-declaration (fn [declare] (comp (fn [live] (assoc live :response foreign)) declare))) :reader-response]
                                     [#(update % :live-declaration (fn [declare] (comp (fn [live] (dissoc live :response)) declare))) :reader-response]
                                     [identity nil]]]
         (let [prepared (prepare (mutate @options))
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
               (do (if (#{:executor :principal} requirement)
                     (do (is (= ::inventory/effect-binding-mismatch (:error/type (ex-data result))))
                         (is (= :unobserved-or-mismatched (get-in (ex-data result) [:report :bindings requirement]))))
                     (if (#{:authorized? :query :render} requirement)
                       (do (is (= ::inventory/deployment-binding-mismatch (:error/type (ex-data result))))
                           (is (= :unobserved-or-mismatched (get-in (ex-data result) [:report :reader-callbacks requirement]))))
                       (do (is (= ::reservation/reader-requirement-mismatch (:error/type (ex-data result))))
                           (is (= requirement (:requirement (ex-data result)))))))
                   (is (false? @admitted))
                   (is (not (host/installed-binding-matches? @owner assembly delegate))))
               (do (is (map? result))
                   (is @admitted)))
             (is (empty? @calls))
             (finally (when (map? result) (host/stop! result))))))))))
