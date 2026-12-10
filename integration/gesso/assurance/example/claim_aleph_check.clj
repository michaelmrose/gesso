(ns gesso.assurance.example.claim-aleph-check
  "Opt-in real Aleph HTTP/1 Claim delivery, retaining the framework gate."
  (:require [aleph.http :as http]
            [aleph.netty :as netty]
            [clojure.edn :as edn]
            [clojure.test :as t :refer [deftest is]]
            [gesso.assurance.example.claim-aleph-observation :as observation]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.operational-provider-profile :as providers]
            [gesso.assurance.operational-envelope :as envelope]
            [gesso.assurance.example.claim-profile-report :as report]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.physical-single-node-aleph-writes :as writes]
            [gesso.live.outbox.claim-physical-test :as claim]
            [gesso.live.outbox.http-aleph-qualification-main :as framework])
  (:import [java.net InetSocketAddress]))

(defn- listener! [handler retired]
  (let [capture (writes/prepare! handler)
        server (http/start-server (:handler capture)
                                 {:socket-address (InetSocketAddress. "127.0.0.1" 0)
                                  :http-versions [:http1] :transport :nio :shutdown-timeout 0
                                  :http1-pipeline-transform (:http1-pipeline-transform capture)})]
    (try
      (let [port (netty/port server)]
        (when-not (and (integer? port) (pos? port))
          (throw (ex-info "Missing Aleph loopback port" {})))
        {:base-url (str "http://127.0.0.1:" port) :handler handler
         :close! (fn []
                   ((:retire-channels! capture))
                   (.close ^java.io.Closeable server)
                   (reset! retired {:adapter :aleph-http1-test-listener
                                    :retired ((:channel-status capture))}))})
      (catch Throwable t
        (.close ^java.io.Closeable server)
        (throw t)))))

(defn- verify-collector! [facts]
  (let [job-id :claim-job/aleph
        id observation/control-id
        root "/checkout/gesso"
        r (run/bind-run! (selection/freeze! {:profile-id profile/profile-id :selected-job-ids #{job-id}})
                         "00000000-0000-0000-0000-000000000001"
                         (apply str (repeat 40 "a")) (run/environment))
        inventory (-> (run/shard-config! r root) (dissoc :version) (update :jobs #(vec (sort-by :id %))))
        m (assoc inventory :format :shard/jobs :version 1 :inventory-sha256 (#'run/inventory-sha256 inventory))
        j (first (:jobs m)) job (:id j)
        row (controls/observation {:binding (:binding r) :job-id job-id} job-id id
                                  :boundary/live-acquisition :accepted facts)
        corr (fn [exit]
               (run/correlate! r root m
                 [{:format :shard/job-result :version 1 :id job :runtime (:runtime j)
                   :inventory-sha256 (:inventory-sha256 m) :status (if (zero? exit) :passed :failed)
                   :exit-code exit :log (str "logs/" job ".log")}]
                 {job [{:format :gesso.assurance/job-exit :version 1 :binding (:binding r)
                        :job-id job-id :shard-job-id job :exit-code exit}]}))
        evaluate (fn [rs exit] (report/report! r (corr exit) {job rs}))
        status (fn [rs exit] (get-in (evaluate rs exit) [:gates id :status]))
        valid (evaluate [row] 0)]
    (is (= row (edn/read-string (pr-str row))))
    (is (= :passed (status [row] 0)))
    (is (= :tested (get-in valid [:gates id :evidence-class])))
    (is (= 21 (count (:required-gates valid))))
    (is (= :blocked (:status valid)))
    (is (= :none (:release-authority valid)))
    (is (= :incomplete (status [] 0)))
    (is (= :failed (status [row] 1)))
    (doseq [f [#(assoc-in % [:physical :construction :source-fingerprint] "stale")
               #(assoc-in % [:transport :adapter] :jdk)
               #(assoc % :installed-handler? false)
               #(assoc-in % [:transport :retired :owned-channels] 1)
               #(assoc-in % [:stream :version] "HTTP_2")
               #(assoc-in % [:stream :path] "/streams/request-list?scope=l2")
               #(assoc-in % [:event :invalidation :id] "l2")
               #(assoc-in % [:event :progression] nil)
               #(assoc % :commit-basis nil)
               #(assoc % :outbox #{})
               #(assoc % :leases #{})
               #(update % :leases (fn [ls] (set (map (fn [l] (assoc l :basis (:commit-basis %))) ls))))
               #(assoc-in % [:read :wire] "%ZZ")
               #(assoc-in % [:read :progression] nil)
               #(assoc-in % [:read :auth] {:status :anonymous})
               #(assoc-in % [:read :row :status] :open)
               #(assoc-in % [:fragment :status] 403)
               #(assoc-in % [:fragment :body] "wrong target")]]
      (is (= :failed (status [(update row :facts f)] 0))))
    (is (= :failed (status [(assoc row :boundary :boundary/http-admission)] 0)))
    (doseq [bad [[(assoc-in row [:binding :run-id] "crossed")]
                 [(assoc row :job-id :claim-job/startup)] [row row]]]
      (is (thrown? clojure.lang.ExceptionInfo (evaluate bad 0))))))

(def ^:dynamic *envelope-tests* nil)

(deftest installed-claim-aleph-delivery
  (let [run-binding (:binding (controls/current-context))
        provider-report (when (:operational-job-fingerprint run-binding) (providers/observe! run-binding :aleph))
        facts (atom []) retired (atom nil)
        counts (ref t/*initial-report-counters*)]
    (binding [claim/*claim-test-listener* #(listener! % retired)
              claim/*claim-delivery-observer* #(swap! facts conj %)
              claim/*claim-recovery-modes* [:valid]
              t/*report-counters* counts]
      (t/test-vars [#'claim/distinct-claim-commands-contend-for-one-primary-assignment]))
    (println "Claim physical Aleph fixture:" @counts)
    (let [fixture-passed? (and (= 1 (:test @counts)) (pos? (:pass @counts))
                               (zero? (:fail @counts)) (zero? (:error @counts)))
          _ (is fixture-passed?)
          _ (is (= 1 (count @facts)))
          observed (assoc (first @facts) :transport @retired)
          matched? (observation/matches? (profile/describe!) observed)]
      (is matched? (pr-str observed))
      (when (and fixture-passed? (= 1 (count @facts)) matched?)
        (verify-collector! observed)
        (when (and provider-report (not= provider-report (providers/observe! run-binding :aleph)))
          (throw (ex-info "Aleph provider changed." {})))
        (controls/emit! :claim-job/aleph observation/control-id :boundary/live-acquisition :accepted
                        (cond-> observed
                          provider-report (assoc :provider-profile provider-report)
                          (and provider-report *envelope-tests*)
                          (assoc :operating-envelope {:scope :reviewed-aleph-envelope-v1
                                                      :run-fingerprint (:run-fingerprint run-binding)
                                                      :tests *envelope-tests*})))))))

(defn -main [& args]
  (try
    (let [tests (apply framework/qualify! args)
          {:keys [test pass fail error] :as result} (binding [*envelope-tests* tests]
                                                   (t/run-tests 'gesso.assurance.example.claim-aleph-check))]
      (when-not (and (= 1 test) (pos? pass) (zero? fail) (zero? error))
        (throw (ex-info "Claim Aleph qualification failed" result))))
    (finally (shutdown-agents))))
