(ns gesso.assurance.example.claim-browser-observation-test
  (:require [clojure.test :as t :refer [deftest is]]
            [gesso.assurance.example.claim-browser-observation :as observation]
            [gesso.assurance.example.claim-browser-matrix-observation :as matrix]
            [gesso.assurance.example.claim-reader-observation :as reader-observation]
            [gesso.assurance.operational-browser-inventory :as operational]
            [gesso.assurance.operational-claim-browser-job :as browser-job]
            [gesso.assurance.claim-generation-build-job :as generation-build]
            [gesso.assurance.claim-generation-fixture :as generation-fixture]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-provider-profile :as providers]
            [gesso.assurance.operational-job-observation :as job-observation]
            [gesso.assurance.operational-reservation-browser-inventory :as reservation-browser]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.example.claim-command-observation :as command]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-report :as report]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.chromium :as chromium]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression-http]
            [gesso.live.source :as source]
            [gesso.live.flow :as flow]
            [gesso.live.transport.sse :as sse]
            [manifold.stream :as stream]))

(def ^:private boundaries
  [:chromium-launch [:page-ready "helper-1"] [:page-ready "helper-2"]
   [:page-ready "reader"] :three-subscriptions :competing-settlements
   :worker-acknowledgment :reader-advisory :reader-wrong-target-refused :reader-refresh-adopted :reader-second-refresh-adopted
   :reader-obsolete-target-refused :reader-current-refresh-adopted])

(def ^:private passing-counts {:test 1 :pass 99 :fail 0 :error 0})

(deftest claim-build-selects-the-document-bound-realization
  (let [expected (boot/browser-declaration)
        calls (atom [])]
    (with-redefs [build/build-application-artifact!
                  (fn [& args] (swap! calls conj (vec args)) :built)]
      (is (= :built (boot/build-browser! "claim.js")))
      (is (= [[expected "claim.js"
               {:realization-options-var
                'gesso.assurance.example.claim-browser-realization/realization-options}]]
             @calls)))))

(deftest matrix-report-requires-every-original-observation-in-order
  (let [report #(observation/matrix-report {:completed %} passing-counts)]
    (is (= :passed (:status (report boundaries))))
    (is (nil? (:first-missing-observation (report boundaries))))
    (is (= :none (:authority (report boundaries))))
    (is (= :not-issued (:certificate (report boundaries))))
    (doseq [n (range (count boundaries))]
      (let [r (report (subvec boundaries 0 n))]
        (is (= :incomplete (:status r)))
        (is (= (nth boundaries n) (:first-missing-observation r)))))
    (let [substituted (assoc boundaries 4 :synthetic-http-evidence)]
      (is (= :incomplete (:status (report substituted))))
      (is (= :three-subscriptions (:first-missing-observation (report substituted)))))
    (is (= :incomplete (:status (report (conj boundaries :duplicate)))))))

(deftest matrix-report-refuses-failed-and-empty-executions
  (doseq [counts [(assoc passing-counts :fail 1)
                  (assoc passing-counts :error 1)
                  (assoc passing-counts :test 0)
                  (assoc passing-counts :pass 0)]]
    (let [r (observation/matrix-report {:completed boundaries} counts)]
      (is (= :incomplete (:status r)))
      (is (= :installed-host-or-cleanup (:first-missing-observation r)))))
  (is (= :incomplete (:status (observation/matrix-report
                                {:completed boundaries :first-missing-observation :cleanup}
                                passing-counts)))))

(deftest matrix-stage-retains-first-failed-observation
  (let [events (atom {:completed [] :first-missing-observation nil})
        counters (ref t/*initial-report-counters*)
        stage @#'observation/stage!
        result (binding [observation/*matrix-observations* events t/*report-counters* counters]
                 (stage :chromium-launch (constantly :launched))
                 (mapv (fn [id]
                         (try (stage id #(throw (ex-info "blocked" {})))
                              (catch clojure.lang.ExceptionInfo e (ex-data e))))
                       [[:page-ready "helper-1"] :reader-advisory]))]
    (is (= [:chromium-launch] (:completed @events)))
    (is (= [[:page-ready "helper-1"] [:page-ready "helper-1"]]
           (mapv :first-missing-observation result)))
    (let [events (atom {:completed [] :first-missing-observation nil})
          r (binding [observation/*matrix-observations* events t/*report-counters* counters]
              (try (stage :three-subscriptions #(dosync (alter counters update :fail inc)))
                   (catch clojure.lang.ExceptionInfo e (ex-data e))))]
      (is (= :three-subscriptions (:first-missing-observation r)))
      (is (empty? (:completed @events))))))

(deftest failed-race-retains-helper-specific-network-and-server-cut
  (let [events (atom {:completed (subvec boundaries 0 5)
                      :first-missing-observation :competing-settlements})
        captures {"helper-1" {:posts (atom []) :responses (atom []) :failures (atom [])}
                  "helper-2" {:posts (atom [:request]) :responses (atom []) :failures (atom ["net::ERR_ABORTED"])}}
        retain @#'observation/retain-race-failure!]
    (binding [observation/*matrix-observations* events]
      (retain [:settlement "helper-1"] captures (constantly ["helper-2"])))
    (let [r (observation/matrix-report @events (assoc passing-counts :error 1))]
      (is (= :incomplete (:status r)))
      (is (= :competing-settlements (:first-missing-observation r)))
      (is (= {:phase [:settlement "helper-1"]
              :network {"helper-1" {:posts 0 :responses 0 :request-failures []}
                        "helper-2" {:posts 1 :responses 0 :request-failures ["net::ERR_ABORTED"]}}
              :server-invocations ["helper-2"]} (:race-failure r))))
    (binding [observation/*matrix-observations* events]
      (retain [:click "helper-2"] captures #(throw (ex-info "diagnostic unavailable" {}))))
    (is (= "diagnostic unavailable" (get-in @events [:race-failure :server-invocations :message])))
    (is (= :incomplete (:status (observation/matrix-report
                                (assoc @events :completed boundaries :first-missing-observation nil)
                                passing-counts))))))

(deftest held-claim-observer-requires-initial-read-without-changing-other-observers
  (let [seen (atom [])
        file (java.io.File/createTempFile "claim-observer-test-" ".js")]
    (try
      (with-redefs-fn {#'chromium/start! (constantly :harness)
                       #'chromium/stop! (fn [_] nil)
                       #'observation/observe-page!
                       (fn [& args]
                         (swap! seen conj [observation/*require-initial-claim-read*
                                           (nth args 4) (nth args 5)]))}
        (fn []
          (observation/pending! "base" (.getPath file) {} (constantly {}) (constantly nil))
          (observation/unresolved-reload! false "base" (.getPath file) {} identity (constantly nil) (constantly nil))
          (observation/unresolved-reload! true "base" (.getPath file) {} identity (constantly nil) (constantly nil))
          (observation/unresolved-reload! false "base" (.getPath file) {} identity (constantly nil) (constantly nil) (constantly nil))
          (observation/submit! "base" (.getPath file) {})))
      (is (= [[true "helper-1" true] [true "helper-1" true]
              [true "helper-1" true] [true "helper-1" true]
              [false "helper-1" true]] @seen))
      (is (false? observation/*require-initial-claim-read*))
      (with-redefs [chromium/wait-for-js! (fn [page expression] [page expression])]
        (is (= [:page "() => window.claimInitialReadReady?.() === true"]
               (#'observation/await-initial-claim-read! :page))))
      (finally (.delete file)))))

(deftest pending-failure-retains-pre-release-network-cut-and-original-cause
  (let [capture {:posts (atom [:posted]) :responses (atom []) :failures (atom [])}
        cause (ex-info "pending predicate failed" {:original true})
        failure @#'observation/pending-failure
        browser {:events [{:phase "htmx:beforeSend" :status "pending"}]
                 :current {:status "open"}}
        result (failure :provisional-visible capture
                        #(do (swap! (:responses capture) conj :late-response) browser)
                        cause)]
    (is (identical? cause (ex-cause result)))
    (is (= {:phase :provisional-visible
            :network {:posts 1 :responses 0 :request-failures []}
            :browser browser :original-failure {:original true}}
           (ex-data result)))
    (let [result (failure :server-held capture #(throw (ex-info "page unavailable" {})) cause)]
      (is (identical? cause (ex-cause result)))
      (is (= 1 (get-in (ex-data result) [:network :responses])))
      (is (= "page unavailable" (get-in (ex-data result) [:browser :message]))))))

(deftest second-notice-requires-fresh-scoped-delivery-and-carried-requirement
  (let [src (source/create)
        scope {:topic :example/request-list :id "l1"}
        req (progression/requirement :basis/second-fixture)
        wire (progression/requirement->wire req)
        state {:selected "r1" :note "second local note" :focus "claim-local-note"
               :selection [2 7 "backward"] :scroll 96}
        accepts? #(#'matrix/second-notice-matches? state %)]
    (try
      (let [sub (source/subscribe src scope)
            unrelated (source/subscribe src (assoc scope :id "l2"))
            invalidation (assoc scope :change/kind :claim-observation/continuity-probe :progression req)
            delivery (source/emit! src invalidation)
            received (deref (stream/take! sub) 2000 ::timeout)
            notice (sse/live-event-payload (flow/invalidation-event received))
            facts {:emitted wire :header (progression-http/encode-request-progression req)
                   :notice notice :probe-counts [0 1] :counts-before [2 2] :counts-after [2 2]
                   :preserved? true :local-before state :local-after state}]
        (is (= :emitted (:status delivery)))
        (is (= 1 (:attempted delivery)))
        (is (= invalidation received))
        (is (= ::timeout @(stream/try-take! unrelated ::timeout 25 ::timeout)))
        (is (accepts? facts))
        (let [required (operational/required-report)]
          (is (= :observed (:second-scoped-notice required)))
          (is (not (jobs/report-matches? required (dissoc required :second-scoped-notice)))))
        (doseq [bad [(assoc facts :probe-counts [1 1])
                     (assoc facts :probe-counts [0 2])
                     (assoc facts :counts-before [1 1])
                     (assoc facts :counts-after [3 3])
                     (assoc facts :preserved? false)
                     (assoc-in facts [:local-after :focus] "foreign")
                     (assoc-in facts [:notice :invalidation :id] "l2")
                     (assoc-in facts [:notice :invalidation :change/kind] :updated)
                     (assoc-in facts [:notice :progression] (progression/requirement->wire (progression/requirement :basis/old)))
                     (assoc facts :header nil)
                     (assoc facts :header (progression-http/encode-request-progression (progression/requirement :basis/old)))]]
          (is (not (accepts? bad)))))
      (finally (source/close! src)))))

(defn- held-response [body]
  (let [cut {:counts [4 3] :original-current? true :xhr-bound? true
             :xhr-status 0 :before-swaps 0 :after-swaps 0 :terminal-events 0}]
    {:status 200 :body body :same-bytes? true
     :before-replacement cut :before-delivery (assoc cut :original-current? false)}))

(deftest obsolete-response-must-be-fetched-before-replacement-and-delivered-unchanged
  (let [body "<section id=\"request-list-l1\">claimed</section>"
        facts {:status 200 :response-body body :held-response (held-response body)}
        required (operational/required-report)]
    (is (matrix/held-response-matches? facts))
    (is (= :observed (:retained-obsolete-response required)))
    (is (not (jobs/report-matches? required (dissoc required :retained-obsolete-response))))
    (doseq [bad [(dissoc facts :held-response)
                 (assoc-in facts [:held-response :status] 503)
                 (assoc-in facts [:held-response :body] "different bytes")
                 (assoc-in facts [:held-response :same-bytes?] false)
                 (assoc-in facts [:held-response :before-replacement :original-current?] false)
                 (assoc-in facts [:held-response :before-delivery :original-current?] true)
                 (assoc-in facts [:held-response :before-replacement :xhr-bound?] false)
                 (assoc-in facts [:held-response :before-delivery :counts] [4 4])
                 (assoc-in facts [:held-response :before-delivery :xhr-status] 200)
                 (assoc-in facts [:held-response :before-delivery :before-swaps] 1)
                 (assoc-in facts [:held-response :before-delivery :terminal-events] 1)
                 (assoc facts :status 503)]]
      (is (not (matrix/held-response-matches? bad))))))

(defn- selected-progression-fixture [target req second-req]
  (let [floor (progression/requirement :basis/page)
        first-min (progression/compose floor req)
        first-adopted (progression/requirement :basis/first)
        second-min (progression/compose first-adopted second-req)
        second-adopted (progression/requirement :basis/second)
        encode progression-http/encode-request-progression
        step (fn [minimum basis before after]
               {:request (encode minimum)
                :response (progression-http/encode-response-witness
                           {:version 1 :fragment-id target :minimum minimum :basis basis
                            :advances (mapv #(progression/advance % basis)
                                           (disj (progression/required-bases minimum) basis))})
                :before (encode before) :after (encode after)})]
    {:initial (progression-http/encode-initial-document target :basis/page)
     :steps [(step first-min :basis/first nil nil)
             (step first-min :basis/first nil first-adopted)
             (step second-min :basis/second first-adopted second-adopted)
             (step second-adopted :basis/third second-adopted second-adopted)
             (step second-adopted :basis/third second-adopted (progression/requirement :basis/third))]}))

(deftest selected-reader-progression-requires-network-and-retention-correspondence
  (let [target "request-list-l1"
        trace (selected-progression-fixture target (progression/requirement :notice) (progression/requirement :next))
        reader {:progression-trace trace
                :wrong-target {:header (get-in trace [:steps 0 :request])}
                :header (get-in trace [:steps 1 :request])
                :continuity {:second-notice {:header (get-in trace [:steps 2 :request])}}}
        accepts? #(matrix/reader-progression-matches? target %)]
    (is (accepts? reader))
    (is (= :observed (:reader-progression (operational/required-report))))
    (doseq [bad [(dissoc reader :progression-trace)
                 (assoc-in reader [:progression-trace :initial] nil)
                 (assoc-in reader [:progression-trace :initial] (progression-http/encode-initial-document target :unrelated))
                 (update-in reader [:progression-trace :steps] pop)
                 (assoc-in reader [:progression-trace :steps 0 :after] (get-in trace [:steps 1 :after]))
                 (assoc-in reader [:progression-trace :steps 1 :response] nil)
                 (assoc-in reader [:progression-trace :steps 1 :after] nil)
                 (assoc-in reader [:progression-trace :steps 2 :before] nil)
                 (assoc-in reader [:progression-trace :steps 3 :after] (get-in trace [:steps 4 :after]))
                 (assoc-in reader [:progression-trace :steps 4 :request] (get-in trace [:steps 1 :request]))
                 (assoc-in reader [:progression-trace :steps 4 :response] (get-in trace [:steps 1 :response]))
                 (assoc reader :header nil)
                 (assoc-in reader [:continuity :second-notice :header] nil)]]
      (is (not (accepts? bad))))))

(deftest matrix-collector-requires-correlated-complete-paired-facts
  ;; Only the HTTP race and installed artifact evidence are real here.
  ;; Browser stages, reader facts and Shard receipts are synthetic controls
  ;; for the validator; never emit them as observed browser evidence.
  (fixture/with-temp-dir
    (fn [dir]
      (let [path (fixture/child-path dir "claim.js")
            _ (spit path "/* opaque HTTP test artifact */")
            receipt (build/record-generated-artifact!
                     (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)
            counts (ref t/*initial-report-counters*) events (atom []) race (atom {})
            _ (binding [t/*report-counters* counts
                        recovery/*source-owned-claim-artifact* path
                        recovery/*source-owned-claim-compete* :http
                        recovery/*source-owned-claim-qualification-events* events
                        recovery/*command-control-facts* race]
                (t/test-vars [#'recovery/source-owned-claim-startup-with-recorded-artifact]))
            req (progression/requirement :basis/fixture)
            wire (progression/requirement->wire req)
            first-state {:selected "r1" :note "first local note" :focus "claim-local-note"
                         :selection [1 5 "forward"] :scroll 48}
            second-state {:selected "r1" :note "second local note" :focus "claim-local-note"
                          :selection [2 7 "backward"] :scroll 96}
            swap (fn [state n]
                   {:before state :after state :method "GET" :status 200 :counts [n n]
                    :stable-root? true :stable-refresh? true :replaced-target? true
                    :stable-invalidation? true :replaced-controls? true
                    :request-owners [{:owner-matches? true :target-matches? true}]
                    :trigger "gesso:live-refresh" :captures [{:count 3 :target-matches? true}]
                    :restores [{:count 3 :target-matches? true}]
                    :canonical {:target "request-list-l1" :status "claimed" :helper "helper-1" :claim-control-count 0}})
            second-req (progression/requirement :basis/second-fixture)
            second-wire (progression/requirement->wire second-req)
            reader {:continuity {:before-competition first-state :after-advisory first-state
                                 :second-notice {:emitted second-wire :header (progression-http/encode-request-progression second-req)
                                                 :notice {:invalidation {:topic :example/request-list :id "l1"
                                                                         :change/kind :claim-observation/continuity-probe
                                                                         :progression second-wire}
                                                          :progression second-wire}
                                                 :probe-counts [0 1] :counts-before [2 2] :counts-after [2 2]
                                                 :preserved? true :local-before second-state :local-after second-state}
                                 :swaps [(swap first-state 2) (swap second-state 3)]}
                    :notices [{:invalidation {:topic :example/request-list :id "l1" :progression wire}
                               :progression wire}]
                    :header (progression-http/encode-request-progression req)
                    :requests-before 0 :responses-before 0 :advisory-preserved? true :requests-after 2 :responses-after 2 :method "GET" :status 200
                    :before {:target "request-list-l1" :status "open" :helper "unassigned"}
                    :after {:target "request-list-l1" :status "claimed" :helper "helper-1" :claim-control-count 0}
                    :stable-root? true :stable-refresh? true :replaced-target? true
                    :wrong-target (let [body (str "<section id=\"request-list-l1\"><span data-field=\"status\">claimed</span><span data-field=\"helper\">helper-1</span>" reader-observation/local-controls-html "</section>")]
                                    {:source-body body :response-body (matrix/wrong-body! "request-list-l1" body)
                                     :source-status 200 :response-status 200 :method "GET"
                                     :header (progression-http/encode-request-progression req)
                                     :observed-target "request-list-l2"
                                     :swap {:target "request-list-l1" :response-target "request-list-l2"
                                            :should-swap false :prevented true}
                                     :preserved? true :counts [1 1 1]})}
            trace (selected-progression-fixture "request-list-l1" req second-req)
            reader (-> reader
                       (assoc :progression-trace trace :header (get-in trace [:steps 1 :request]))
                       (assoc-in [:wrong-target :header] (get-in trace [:steps 0 :request]))
                       (assoc-in [:continuity :second-notice :header] (get-in trace [:steps 2 :request])))
            body (get-in reader [:wrong-target :source-body])
            canonical {:target "request-list-l1" :status "claimed" :helper "helper-1"}
            reader (assoc reader :obsolete-acquisition
                          {:refused {:method "GET" :status 200 :response-body body
                                     :held-response (held-response body)
                                     :before canonical :after canonical :counts [4 4]
                                     :local-before second-state :local-after second-state
                                     :bound-original? true :replacement-before-response? true
                                     :original-unchanged? true :replacement-unchanged? true
                                     :stable-root? true :stable-refresh? true
                                     :swap [{:bound-target? true :should-swap false :prevented true}]
                                     :after-swaps 0 :terminal-events 1 :continuity-counts [0 0]}
                           :current (assoc (swap second-state 5) :response-body body :replaced-current? true)})
            facts {:startup {:receipt receipt :counts @counts :events @events}
                   :matrix {:completed boundaries :first-missing-observation nil
                            ;; Synthetic page-specific network observations,
                            ;; not acquired from Chromium in this JVM test.
                            :race-posts {"helper-1" {:posts [(first (:commands @race))] :responses 1}
                                         "helper-2" {:posts [(second (:commands @race))] :responses 1}}}
                   :race @race :reader reader}
            job-id :claim-job/browser-matrix root "/checkout/gesso"
            r (run/bind-run! (selection/freeze! {:profile-id profile/profile-id
                                                :artifact-path "target/claim.js"
                                                :selected-job-ids #{job-id}})
                             "00000000-0000-0000-0000-000000000001"
                             (apply str (repeat 40 "a")) (run/environment) receipt)
            inventory (-> (run/shard-config! r root) (dissoc :version) (update :jobs #(vec (sort-by :id %))))
            m (assoc inventory :format :shard/jobs :version 1 :inventory-sha256 (#'run/inventory-sha256 inventory))
            j (first (:jobs m)) job (:id j)
            rows (mapv #(controls/observation {:binding (:binding r) :job-id job-id} job-id %
                                              :boundary/browser-adoption (matrix/outcome %) facts) matrix/control-ids)
            corr (fn [exit]
                   (run/correlate! r root m
                     [{:format :shard/job-result :version 1 :id job :runtime (:runtime j)
                       :inventory-sha256 (:inventory-sha256 m) :status (if (zero? exit) :passed :failed)
                       :exit-code exit :log (str "logs/" job ".log")}]
                     {job [{:format :gesso.assurance/job-exit :version 1 :binding (:binding r)
                            :job-id job-id :shard-job-id job :exit-code exit}]}))
            evaluate (fn [rs exit] (report/report! r (corr exit) {job rs}))
            statuses (fn [rs exit] (mapv #(get-in (evaluate rs exit) [:gates % :status]) matrix/control-ids))]
        (is (= 1 (:test @counts)))
        (is (zero? (+ (:fail @counts) (:error @counts))))
        (is (command/race-matches? (:binding r) @race))
        (is (matrix/matches? (:binding r) facts))
        ;; Synthetic browser facts exercise only the comparison, not the fresh
        ;; build or Chromium premise of the explicit job.
        (let [sample {:passed? true :matched? true
                      :report (observation/matrix-report (:matrix facts) @counts)
                      :facts facts}
              compared (operational/compare! receipt receipt sample)]
          (is (= (operational/required-report) (dissoc compared :artifact :counts)))
          (is (= #{operational/job-id} (:mismatched-jobs (jobs/review! {operational/job-id {:browser compared}}))))
          (is (= :not-established (:full-continuity compared)))
          (doseq [bad [(assoc sample :passed? false)
                       (assoc sample :matched? false)
                       (assoc-in sample [:report :status] :incomplete)
                       (update-in sample [:report :completed] pop)
                       (assoc-in sample [:facts :reader :stable-refresh?] false)
                       (assoc-in sample [:facts :startup :receipt :artifact :digest] "foreign")]]
            (is (thrown? clojure.lang.ExceptionInfo (operational/compare! receipt receipt bad))))
          (is (thrown? clojure.lang.ExceptionInfo (operational/compare! receipt nil sample)))
          (doseq [bad [(assoc compared :host :jvm)
                       (assoc compared :compilation :recorded-fixture)
                       (assoc compared :boundaries [])
                       (assoc compared :wrong-target :unobserved)]]
            (is (= #{operational/job-id} (:mismatched-jobs (jobs/review! {operational/job-id {:browser bad}}))))))
        (is (= [:passed :passed :passed] (statuses rows 0)))
        (is (= 21 (count (:required-gates (evaluate rows 0)))))
        (is (= :blocked (:status (evaluate rows 0))))
        (is (= :none (:release-authority (evaluate rows 0))))
        (is (= [:incomplete :incomplete :incomplete] (statuses [] 0)))
        (is (= [:passed :incomplete :incomplete] (statuses [(first rows)] 0)))
        (is (= [:failed :failed :failed] (statuses rows 1)))
        (doseq [f [#(update-in % [:matrix :completed] pop)
                   #(assoc-in % [:matrix :first-missing-observation] :reader-refresh-adopted)
                   #(update-in % [:matrix] dissoc :race-posts)
                   #(assoc-in % [:matrix :race-posts "helper-1" :posts] [])
                   #(update-in % [:matrix :race-posts "helper-2" :posts] (fn [posts] (into posts posts)))
                   #(assoc-in % [:matrix :race-posts "helper-1" :posts] (get-in % [:matrix :race-posts "helper-2" :posts]))
                   #(assoc-in % [:matrix :race-posts "helper-2" :responses] 2)
                   #(assoc-in % [:startup :counts :fail] 1)
                   #(assoc-in % [:startup :receipt :stamp] {})
                   #(assoc-in % [:race :source-fingerprint] "stale")
                   #(assoc-in % [:race :transactions 1 :committed] true)
                   #(assoc-in % [:race :commands 1 :command-id] (get-in % [:race :commands 0 :command-id]))
                   #(assoc-in % [:reader :notices] [])
                   #(assoc-in % [:reader :notices 0 :invalidation :id] "l2")
                   #(assoc-in % [:reader :header] nil)
                   #(update % :reader dissoc :progression-trace)
                   #(assoc-in % [:reader :progression-trace :steps 1 :after] nil)
                   #(assoc-in % [:reader :requests-before] 1)
                   #(assoc-in % [:reader :responses-before] 1)
                   #(assoc-in % [:reader :advisory-preserved?] false)
                   #(update % :reader dissoc :advisory-preserved?)
                   #(assoc-in % [:reader :requests-after] 3)
                   #(assoc-in % [:reader :after :claim-control-count] 1)
                   #(assoc-in % [:reader :replaced-target?] false)
                   #(update-in % [:reader :continuity] dissoc :second-notice)
                   #(assoc-in % [:reader :continuity :after-advisory :focus] "foreign")
                   #(assoc-in % [:reader :continuity :swaps 0 :after :selection] [0 0 "none"])
                   #(assoc-in % [:reader :continuity :swaps 1 :after :selected] "none")
                   #(assoc-in % [:reader :continuity :swaps 1 :after :scroll] 0)
                   #(assoc-in % [:reader :continuity :swaps 1 :after :note] "first local note")
                   #(assoc-in % [:reader :continuity :swaps 1 :stable-refresh?] false)
                   #(assoc-in % [:reader :continuity :swaps 1 :trigger] "load")
                   #(assoc-in % [:reader :continuity :swaps 0 :replaced-controls?] false)
                   #(assoc-in % [:reader :continuity :swaps 1 :stable-invalidation?] false)
                   #(assoc-in % [:reader :continuity :swaps 1 :request-owners] [])
                   #(assoc-in % [:reader :continuity :swaps 1 :request-owners 0 :owner-matches?] false)
                   #(assoc-in % [:reader :continuity :swaps 1 :request-owners 0 :target-matches?] false)
                   #(update-in % [:reader :continuity :swaps 1 :request-owners] (fn [rows] (into rows rows)))
                   #(assoc-in % [:reader :obsolete-acquisition :current :stable-invalidation?] false)
                   #(assoc-in % [:reader :continuity :swaps 1 :replaced-target?] false)
                   #(assoc-in % [:reader :continuity :swaps 1 :counts] [2 2])
                   #(assoc-in % [:reader :continuity :swaps 1 :restores 0 :target-matches?] false)
                   #(update-in % [:reader :continuity :swaps] pop)
                   #(update-in % [:reader] dissoc :continuity)
                   #(assoc-in % [:reader :wrong-target :response-body] (get-in % [:reader :wrong-target :source-body]))
                   #(assoc-in % [:reader :wrong-target :swap :prevented] false)
                   #(assoc-in % [:reader :wrong-target :swap :should-swap] true)
                   #(assoc-in % [:reader :wrong-target :observed-target] "request-list-l1")
                   #(assoc-in % [:reader :wrong-target :preserved?] false)
                   #(assoc-in % [:reader :wrong-target :header] nil)
                   #(assoc-in % [:reader :wrong-target :counts] [2 2 1])
                   #(update-in % [:reader] dissoc :wrong-target)
                   #(update-in % [:reader] dissoc :obsolete-acquisition)
                   #(update-in % [:reader :obsolete-acquisition :refused] dissoc :held-response)
                   #(assoc-in % [:reader :obsolete-acquisition :refused :held-response :same-bytes?] false)
                   #(assoc-in % [:reader :obsolete-acquisition :refused :bound-original?] false)
                   #(assoc-in % [:reader :obsolete-acquisition :refused :replacement-before-response?] false)
                   #(assoc-in % [:reader :obsolete-acquisition :refused :original-unchanged?] false)
                   #(assoc-in % [:reader :obsolete-acquisition :refused :replacement-unchanged?] false)
                   #(assoc-in % [:reader :obsolete-acquisition :refused :swap 0 :prevented] false)
                   #(assoc-in % [:reader :obsolete-acquisition :refused :swap 0 :bound-target?] false)
                   #(assoc-in % [:reader :obsolete-acquisition :refused :after-swaps] 1)
                   #(assoc-in % [:reader :obsolete-acquisition :refused :continuity-counts] [1 1])
                   #(assoc-in % [:reader :obsolete-acquisition :refused :response-body] "foreign")
                   #(update-in % [:reader :obsolete-acquisition :refused] dissoc :local-before)
                   #(assoc-in % [:reader :obsolete-acquisition :refused :local-after :note] "overwritten")
                   #(assoc-in % [:reader :obsolete-acquisition :refused :local-after :focus] "foreign")
                   #(assoc-in % [:reader :obsolete-acquisition :refused :local-after :selection] [0 0 "none"])
                   #(assoc-in % [:reader :obsolete-acquisition :refused :local-after :scroll] 0)
                   #(assoc-in % [:reader :obsolete-acquisition :current :replaced-current?] false)
                   #(assoc-in % [:reader :obsolete-acquisition :current :counts] [4 4])
                   #(assoc-in % [:reader :obsolete-acquisition :current :stable-root?] false)
                   #(update-in % [:reader :obsolete-acquisition] dissoc :current)]]
          (is (= [:failed :failed :failed] (statuses (mapv #(update % :facts f) rows) 0))))
        (is (= [:failed :failed :failed] (statuses (assoc-in rows [1 :facts :reader :stable-root?] false) 0)))
        (doseq [bad [(assoc-in rows [0 :binding :run-id] "crossed") (conj rows (first rows))]]
          (is (thrown? clojure.lang.ExceptionInfo (evaluate bad 0))))))))


(deftest pending-reload-requires-separate-held-and-settled-history
  ;; Actual held HTTP/provider history, synthetic browser snapshots. Never
  ;; emit the synthetic observations from this comparison test.
  (fixture/with-temp-dir
    (fn [dir]
      (let [path (fixture/child-path dir "claim.js")
            _ (spit path "/* opaque pending HTTP test artifact */")
            receipt (build/record-generated-artifact!
                     (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)
            counts (ref t/*initial-report-counters*) events (atom []) facts (atom {})
            _ (binding [t/*report-counters* counts
                        recovery/*source-owned-claim-artifact* path
                        recovery/*source-owned-claim-pending* :http
                        recovery/*source-owned-claim-qualification-events* events
                        recovery/*command-control-facts* facts]
                (t/test-vars [#'recovery/source-owned-claim-startup-with-recorded-artifact]))
            command (assoc @facts :http-statuses [200])
            initial {:target "request-list-l1" :status "open" :helper "unassigned" :active 0 :controls 1}
            final {:target "request-list-l1" :status "claimed" :helper "helper-1" :active 0 :controls 0}
            history {:before initial :held {:snapshot (assoc initial :status "pending" :active 1)
                                             :posts 1 :responses 0 :stable-shell? true
                                             :server {:unreleased? true :invocation-count 1 :history-unchanged? true
                                                      :requests (:before command) :assignments [] :commands []}}
                     :settled final :stable-shell? true
                     :reload {:status 200 :snapshot final :posts 1 :responses 1 :fresh-document? true
                              :asset-statuses [200] :asset-matches? true}
                     :command (first (:commands command)) :http-status 200}
            sample {:passed? true :facts {:startup {:receipt receipt :counts @counts :events @events}
                                          :command command :pending-reload history}}
            compared (operational/compare-pending! receipt receipt sample)
            job operational/job-id
            reports {:browser (operational/required-report) :pending-reload compared
                     :unresolved-reload (operational/unresolved-required-report)
                     :reservation-browser (reservation-browser/required-report)
                     :build-inputs (inputs/required-report :browser)}]
        (is (= 1 (:test @counts)))
        (is (zero? (+ (:fail @counts) (:error @counts))))
        (is (= (operational/pending-required-report) (dissoc compared :artifact :counts)))
        (is (= #{job} (:matched-jobs (jobs/review! {job reports}))))
        (doseq [bad [(dissoc reports :browser) (dissoc reports :pending-reload) (dissoc reports :unresolved-reload)
                     (dissoc reports :reservation-browser) (dissoc reports :build-inputs)
                     (assoc-in reports [:pending-reload :host] :jvm)
                     (assoc-in reports [:pending-reload :settled-reload] :unobserved)]]
          (is (= #{job} (:mismatched-jobs (jobs/review! {job bad})))))
        (doseq [bad [(assoc sample :passed? false)
                     (update sample :facts dissoc :pending-reload)
                     (assoc-in sample [:facts :startup :counts :fail] 1)
                     (assoc-in sample [:facts :command :transactions 0 :committed] false)
                     (assoc-in sample [:facts :command :action-matches?] false)
                     (assoc-in sample [:facts :pending-reload :command :operation] :other)
                     (assoc-in sample [:facts :pending-reload :held :responses] 1)
                     (assoc-in sample [:facts :pending-reload :held :server :history-unchanged?] false)
                     (assoc-in sample [:facts :pending-reload :held :server :commands] [{}])
                     (assoc-in sample [:facts :pending-reload :held :snapshot :active] 0)
                     (assoc-in sample [:facts :pending-reload :held :stable-shell?] false)
                     (assoc-in sample [:facts :pending-reload :stable-shell?] false)
                     (assoc-in sample [:facts :pending-reload :settled :controls] 1)
                     (assoc-in sample [:facts :pending-reload :reload :posts] 2)
                     (assoc-in sample [:facts :pending-reload :reload :fresh-document?] false)
                     (assoc-in sample [:facts :pending-reload :reload :asset-matches?] false)
                     (assoc-in sample [:facts :pending-reload :reload :snapshot :helper] "helper-2")]]
          (is (thrown? clojure.lang.ExceptionInfo (operational/compare-pending! receipt receipt bad))))
        (is (thrown? clojure.lang.ExceptionInfo (operational/compare-pending! receipt nil sample)))))))


(deftest unresolved-reload-server-cut-without-browser-credit
  (fixture/with-temp-dir
    (fn [dir]
      (let [path (fixture/child-path dir "claim.js")
            _ (spit path "/* opaque held-response HTTP artifact */")
            _ (build/record-generated-artifact!
               (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)
            counts (ref t/*initial-report-counters*)]
        (binding [t/*report-counters* counts
                  recovery/*source-owned-claim-artifact* path
                  recovery/*source-owned-claim-unresolved-reload* :http]
          (t/test-vars [#'recovery/source-owned-claim-startup-with-recorded-artifact]))
        (is (= 1 (:test @counts)))
        (is (pos? (:pass @counts)))
        (is (zero? (+ (:fail @counts) (:error @counts))))))))


(deftest unresolved-recovery-requires-both-independent-histories
  ;; Actual installed HTTP/provider cuts. The synthetic snapshots below
  ;; test the comparator only and must never be emitted as browser evidence.
  (fixture/with-temp-dir
    (fn [dir]
      (let [path (fixture/child-path dir "claim.js")
            _ (spit path "/* opaque recovery HTTP test artifact */")
            receipt (build/record-generated-artifact!
                     (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)
            sample (fn [missing?]
                     (let [counts (ref t/*initial-report-counters*) events (atom []) facts (atom nil)
                           _ (binding [t/*report-counters* counts
                                       recovery/*source-owned-claim-artifact* path
                                       recovery/*source-owned-claim-unresolved-reload* (when-not missing? :http)
                                       recovery/*source-owned-claim-missing-reload* (when missing? :http)
                                       recovery/*source-owned-claim-qualification-events* events
                                       recovery/*unresolved-reload-facts* facts]
                               (t/test-vars [#'recovery/source-owned-claim-startup-with-recorded-artifact]))
                           initial {:target "request-list-l1" :status "open" :helper "unassigned" :active 0 :controls 1}
                           canonical (if missing? initial (assoc initial :status "claimed" :helper "helper-1" :controls 0))
                           wire (protocol/command->wire (:command @facts))
                           history (assoc @facts :settlement (:settlement @facts)
                                          :held (assoc initial :status "pending" :active 1 :checkpoint wire :notice? true :posts 1 :responses 0)
                                          :reload (assoc canonical :checkpoint wire :notice? true :posts 1 :responses 0
                                                                   :http-status 200 :fresh-document? true :asset-statuses [200] :asset-matches? true)
                                          :final (assoc canonical :checkpoint (when missing? wire) :notice? missing? :posts 2 :responses 1)
                                          :recovery-response (if missing? {:status 403 :recovery-only "true" :body "Command request not admitted." :cache-control "no-store"}
                                                                         {:status 200 :recovery-only "true" :body nil :cache-control nil}))]
                       (is (= 1 (:test @counts)))
                       (is (zero? (+ (:fail @counts) (:error @counts))))
                       {:passed? true :facts {:startup {:receipt receipt :counts @counts :events @events} :recovery history}}))
            committed (sample false) missing (sample true)
            compare! #(operational/compare-unresolved! receipt receipt %1 %2)
            report (compare! committed missing)]
        (is (= (operational/unresolved-required-report) (dissoc report :artifact :counts)))
        ;; Synthetic successor descriptor: test the directional comparator,
        ;; not actual browser generation qualification.
        (let [successor (update-in receipt [:artifact :digest]
                                   #(if (= % (apply str (repeat 64 "a")))
                                      (apply str (repeat 64 "b")) (apply str (repeat 64 "a"))))
              compare-generation! #(operational/compare-compatible! receipt successor %)]
          (is (= {:from (:artifact receipt) :to (:artifact successor)
                  :counts (get-in committed [:facts :startup :counts])
                  :resolution :already-incorporated :retained-cut :matched}
                 (compare-generation! committed)))
          (is (thrown? clojure.lang.ExceptionInfo (operational/compare-compatible! receipt receipt committed)))
          (is (thrown? clojure.lang.ExceptionInfo (compare-generation! missing)))
          (is (thrown? clojure.lang.ExceptionInfo (compare-generation! (assoc-in committed [:facts :recovery :reload :asset-matches?] false)))))
        (doseq [bad [(assoc missing :passed? false)
                     (assoc-in missing [:facts :recovery :reload :checkpoint] nil)
                     (assoc-in missing [:facts :recovery :final :notice?] false)
                     (assoc-in missing [:facts :recovery :final :checkpoint] nil)
                     (assoc-in missing [:facts :recovery :recovery-response :status] 200)
                     (assoc-in missing [:facts :recovery :recovery-response :cache-control] nil)
                     (assoc-in missing [:facts :recovery :server-after :history-unchanged?] false)
                     (assoc-in missing [:facts :recovery :server-before :invocations] [{}])
                     (assoc-in missing [:facts :recovery :final :posts] 3)
                     (assoc-in missing [:facts :recovery :reload :asset-matches?] false)
                     (assoc-in missing [:facts :recovery :recovery-command] (get-in missing [:facts :recovery :command]))]]
          (is (thrown? clojure.lang.ExceptionInfo (compare! committed bad))))
        (doseq [bad [(assoc-in committed [:facts :recovery :settlement :outcome] :other)
                     (assoc-in committed [:facts :recovery :server-before :transactions 0 :committed] false)
                     (assoc-in committed [:facts :recovery :final :notice?] true)]]
          (is (thrown? clojure.lang.ExceptionInfo (compare! bad missing))))
        ;; Coordinated substitution of both cuts cannot hide journal-less
        ;; writes or extra documents in the original transaction.
        (doseq [mutate [#(conj % {:tx-id 999 :writes {:requests 1}})
                        #(conj % {:tx-id 999 :writes {:gesso_transition_evidence 1}})
                        #(conj % {:tx-id 999 :writes {:memberships 1}})
                        #(conj % {:tx-id 999 :writes {:gesso_initializations 1}})
                        #(conj % {:tx-id 999 :writes {:gesso_publication_manifests 1}})
                        #(assoc-in % [0 :writes :request_assignments] 2)
                        #(assoc-in % [0 :writes :gesso_transition_evidence] 0)]]
          (let [bad (-> committed
                        (update-in [:facts :recovery :server-before :write-inventory] mutate)
                        (update-in [:facts :recovery :server-after :write-inventory] mutate))]
            (is (thrown? clojure.lang.ExceptionInfo (compare! bad missing)))))
        (is (thrown? clojure.lang.ExceptionInfo (compare! committed nil)))
        (is (thrown? clojure.lang.ExceptionInfo (compare! committed committed)))))))


(deftest settled-reload-diagnostics-require-old-stream-and-structured-error
  (let [base "http://fixture" page (str base "/claim-observer")
        url (str base "/streams/request-list?scope=l1")
        event {:type "error" :text "Event" :page-url page
               :location (str base "/claim-assets/htmx.js:0:27519")}
        marker {:type "info" :text (str "GESSO-CLAIM-RELOAD-STREAM " url) :page-url page}
        error (assoc event :kind :console-error)
        failure {:old? true :method "GET" :url url :resource-type "eventsource"
                 :failure "net::ERR_ABORTED"}
        matches? #(observation/pending-reload-diagnostics-match? base %1 %2 %3)]
    (is (matches? [] [] []))
    (is (matches? [] [] [failure]))
    (is (matches? [error] [event marker] [failure]))
    (doseq [[errors console failures]
            [[[error] [event] [failure]]
             [[error] [event marker] []]
             [[error] [marker event] [failure]]
             [[error] [event marker marker] [failure]]
             [[error error] [event event marker] [failure]]
             [[error] [event marker] [(assoc failure :old? false)]]
             [[error] [event marker] [(assoc failure :url (str base "/foreign"))]]
             [[error] [event marker] [(assoc failure :failure "net::ERR_FAILED")]]
             [[error] [event marker] [failure failure]]
             [[error] [event (assoc marker :page-url "http://foreign")] [failure]]
             [[(assoc error :kind :web-error)] [event marker] [failure]]
             [[(assoc error :location "http://foreign/htmx.js:0:27519")] [event marker] [failure]]
             [[] [marker] [failure]]
             [[] [] [(assoc failure :old? false)]]]]
      (is (not (matches? errors console failures))))))

(deftest committed-reload-requires-exact-old-post-and-paired-stream
  (let [base "http://fixture" page (str base "/claim-observer")
        url (str base "/streams/request-list?scope=l1")
        event {:type "error" :text "Event" :page-url page
               :location (str base "/claim-assets/htmx.js:0:27519")}
        marker {:type "info" :text (str "GESSO-CLAIM-RELOAD-STREAM " url) :page-url page}
        error (assoc event :kind :console-error)
        stream {:old? true :method "GET" :url url :resource-type "eventsource"
                :failure "net::ERR_ABORTED"}
        post {:old? true :method "POST" :url (str base "/operations/request/claim")
              :resource-type "xhr" :failure "net::ERR_ABORTED"}
        matches? #(observation/committed-reload-diagnostics-match? base %1 %2 %3)]
    (is (matches? [] [] [post]))
    (is (matches? [] [] [stream post]))
    (is (matches? [error] [event marker] [post stream]))
    (doseq [[errors console failures]
            [[[] [] []]
             [[] [] [stream]]
             [[] [] [post post]]
             [[] [] [(assoc post :old? false)]]
             [[] [] [(assoc post :url (str base "/other"))]]
             [[] [] [(assoc post :failure "net::ERR_FAILED")]]
             [[] [] [(assoc post :resource-type "fetch")]]
             [[error] [event] [post stream]]
             [[error] [event marker] [post (assoc stream :old? false)]]
             [[error] [event marker] [post]]
             [[(assoc error :kind :web-error)] [event marker] [post stream]]
             [[] [] [post stream (assoc post :old? false)]]]]
      (is (not (matches? errors console failures))))))

(deftest supplement-stage-retains-entered-boundary-without-claiming-success
  (let [stage! @#'browser-job/stage!
        result (atom nil)
        lines (with-out-str
                (reset! result (stage! :missing-reload (constantly {:passed? false})))
                (try (stage! :reservation-browser #(throw (ex-info "blocked" {})))
                     (catch clojure.lang.ExceptionInfo _)))]
    (is (= {:passed? false} @result))
    (is (= [{:operational-browser-stage :missing-reload :event :started}
            {:operational-browser-stage :missing-reload :event :returned}
            {:operational-browser-stage :reservation-browser :event :started}]
           (mapv clojure.edn/read-string (clojure.string/split-lines lines))))))

(deftest supplement-stops-at-failed-committed-reload
  ;; Exercise job sequencing, not compiler or physical browser qualification.
  ;; The ordinary JVM lane deliberately excludes the CLJS compiler.
  (let [modes (atom [])
        provider-calls (atom [])
        counts {:test 1 :pass 217 :fail 0 :error 1}
        failure (with-redefs [job-observation/current-context (constantly nil)
                              inputs/observe! (fn [& _] :inputs)
                              providers/observe! (fn [binding lane]
                                                   (swap! provider-calls conj [binding lane])
                                                   (providers/expected-report binding lane))
                              inputs/require-current! (fn [& _] nil)
                              chromium/chromium-executable (constantly "fixture")
                              boot/build-browser! (constantly :receipt)
                              entrypoint/compile-browser-assembly! (constantly :manifest)
                              build/verify-generated-artifact! (constantly :receipt)
                              operational/compare! (constantly :matrix)
                              operational/compare-pending! (constantly :pending)
                              observation/run-observation! (fn [_ mode]
                                                             (swap! modes conj mode)
                                                             (if (= "unresolved-reload" mode)
                                                               {:passed? false :facts {:startup {:counts counts}}}
                                                               {:passed? true}))]
                  (try (browser-job/execute!) nil
                       (catch clojure.lang.ExceptionInfo e (ex-data e))))]
    (is (= [[{:run-fingerprint "standalone"} :compiler]] @provider-calls))
    (is (= ["matrix" "pending-reload" "unresolved-reload"] @modes))
    (is (= {:phase :unresolved-reload :counts counts} failure))))

(deftest supplement-refuses-compiler-origin-failure-before-build
  (let [builds (atom 0)
        refusal {:reason :ambiguous-resource :resource "cljs/util.cljc" :count 0}
        failure (with-redefs [job-observation/current-context (constantly nil)
                              inputs/observe! (constantly :inputs)
                              chromium/chromium-executable (constantly "fixture")
                              providers/observe! (fn [binding lane]
                                                   (is (= {:run-fingerprint "standalone"} binding))
                                                   (is (= :compiler lane))
                                                   (throw (ex-info "Compiler origin rejected" refusal)))
                              boot/build-browser! (fn [& _] (swap! builds inc))]
                  (try (browser-job/execute!) nil
                       (catch clojure.lang.ExceptionInfo e (ex-data e))))]
    (is (= refusal failure))
    (is (zero? @builds))))

(deftest missing-reload-classifies-only-exact-request-identities
  (let [classify @#'observation/missing-failure-origin
        post (String. "same") old (String. "same") foreign (String. "same")
        state {:injected-post post :reload-cut [old]}]
    (is (= post old foreign))
    (is (= :injected-post (classify state post)))
    (is (= :reload-cut (classify state old)))
    (is (= :unexpected (classify state foreign)))
    (is (= :unexpected (classify (dissoc state :reload-cut) old)))))

(deftest missing-reload-captures-active-identities-at-navigation-cut
  (let [base "http://fixture" callbacks (atom {})
        state (atom {:active [] :failures []})
        page (java.lang.reflect.Proxy/newProxyInstance
              (.getClassLoader com.microsoft.playwright.Page)
              (into-array Class [com.microsoft.playwright.Page])
              (reify java.lang.reflect.InvocationHandler
                (invoke [_ _ method args]
                  (let [name (.getName method)]
                    (when (contains? #{"onRequest" "onRequestFinished" "onRequestFailed"} name)
                      (swap! callbacks assoc name (aget ^objects args 0)))
                    nil))))
        request (fn [method path resource]
                  (reify com.microsoft.playwright.Request
                    (method [_] method)
                    (url [_] (str base path))
                    (resourceType [_] resource)
                    (failure [_] "net::ERR_ABORTED")))
        post (request "POST" "/operations/request/claim" "xhr")
        fragment #(request "GET" "/fragments/request-list?scope=l1" "xhr")
        finished (fragment) old (fragment) new (fragment)
        event! (fn [name req] (.accept ^java.util.function.Consumer (get @callbacks name) req))
        prepare! @#'observation/prepare-missing-reload!
        arm! @#'observation/arm-missing-reload!
        check! @#'observation/check-missing-reload-diagnostics!]
    (prepare! state nil page)
    (doseq [r [finished old post]] (event! "onRequest" r))
    (event! "onRequestFinished" finished)
    (swap! state assoc :injected-post post)
    (event! "onRequestFailed" post)
    (with-redefs [chromium/evaluate (fn [p script]
                                     (is (identical? page p))
                                     (is (re-find #"claimReloadArmed = true" script)))]
      (arm! state page))
    (is (= 1 (count (:reload-cut @state))))
    (is (identical? old (first (:reload-cut @state))))
    (event! "onRequest" new)
    (event! "onRequestFailed" old)
    (is (= [:injected-post :reload-cut] (mapv :origin (:failures @state))))
    (let [diagnostics (fn [_] {:console [] :request-failures (mapv #(dissoc % :origin) (:failures @state))})]
      (with-redefs [chromium/browser-errors (constantly []) chromium/diagnostics diagnostics]
        (is (true? (check! base state nil)))
        (with-redefs [chromium/diagnostics (constantly {:console [] :request-failures []})]
          (is (thrown? clojure.lang.ExceptionInfo (check! base state nil))))
        (event! "onRequestFailed" new)
        (is (= :unexpected (:origin (last (:failures @state)))))
        (is (thrown? clojure.lang.ExceptionInfo (check! base state nil)))))))

(deftest deliberate-missing-reload-diagnostics-are-narrow
  (let [base "http://fixture" url (str base "/operations/request/claim")
        page (str base "/claim-observer") stream-url (str base "/streams/request-list?scope=l1")
        failure {:origin :injected-post :url url :method "POST" :resource-type "xhr" :failure "net::ERR_ABORTED"}
        fragment {:origin :reload-cut :url (str base "/fragments/request-list?scope=l1")
                  :method "GET" :resource-type "xhr" :failure "net::ERR_ABORTED"}
        stream (assoc fragment :url stream-url :resource-type "eventsource")
        resource {:kind :console-error :type "error" :page-url page :location (str url ":0:0")
                  :text "Failed to load resource: the server responded with a status of 403 (Forbidden)"}
        send {:kind :console-error :type "error" :page-url page :location (str base "/claim-assets/htmx.js:1") :text "htmx:sendError"}
        abort (assoc send :text "htmx:sendAbort")
        event (assoc send :text "Event")
        marker {:type "info" :page-url page :text (str "GESSO-CLAIM-RELOAD-STREAM " stream-url)}
        matches? #(observation/missing-reload-diagnostics-match? base %1 %2 %3)]
    (is (matches? [] [] [failure]))
    (is (matches? [resource send] [] [failure]))
    (is (matches? [resource abort] [] [failure fragment]))
    (is (matches? [resource abort event] [event marker] [failure stream fragment]))
    (is (matches? [] [] [failure stream]))
    (doseq [[errors console failures]
            [[[] [] []]
             [[] [] [(assoc failure :failure "net::ERR_BLOCKED_BY_ADMINISTRATOR")]]
             [[] [] [failure failure]]
             [[] [] [(assoc failure :origin :unexpected)]]
             [[] [] [(assoc failure :resource-type "fetch")]]
             [[] [] [failure (assoc fragment :origin :unexpected)]]
             [[] [] [failure (assoc fragment :url (str base "/foreign"))]]
             [[] [] [failure (assoc fragment :failure "net::ERR_FAILED")]]
             [[] [] [failure fragment fragment]]
             [[] [] [failure (assoc stream :origin :unexpected)]]
             [[event] [event] [failure stream]]
             [[event] [event marker] [failure]]
             [[(assoc resource :location (str base "/foreign"))] [] [failure]]
             [[(assoc send :kind :web-error)] [] [failure]]
             [[(assoc send :page-url "http://foreign")] [] [failure]]
             [[resource resource] [] [failure]]
             [[send abort] [] [failure]]]]
      (is (not (matches? errors console failures))))))

(deftest matrix-page-failure-distinguishes-navigation-initialization-and-assertions
  (let [phase! @#'observation/page-phase!
        stage! @#'observation/stage!
        failure (fn [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))]
    (doseq [[phase kind] [[:navigation :exception]
                          [:document-response :assertion]
                          [:runtime-initialization :exception]
                          [:runtime-asset :assertion]
                          [:application-state :assertion]]]
      (let [events (atom {:completed [:chromium-launch] :first-missing-observation nil})
            counters (ref t/*initial-report-counters*)
            expected {:principal "helper-1" :phase phase :kind kind}
            [initial later]
            (binding [observation/*matrix-observations* events t/*report-counters* counters]
              [(failure #(stage! [:page-ready "helper-1"]
                           (fn [] (phase! "helper-1" phase
                                    (fn [] (if (= :exception kind)
                                             (throw (ex-info "simulated boundary failure" {}))
                                             (dosync (alter counters update :fail inc))))))))
               (failure #(phase! "reader" :navigation (fn [] (throw (ex-info "later failure" {})))))])
            report (observation/matrix-report @events passing-counts)]
        (is (= [:page-ready "helper-1"] (:first-missing-observation initial)))
        (is (= {} later))
        (is (= [:chromium-launch] (:completed report)))
        (is (= [:page-ready "helper-1"] (:first-missing-observation report)))
        (is (= expected (:page-failure report)))
        (is (= :incomplete (:status report)))
        (is (= :none (:authority report)))))
    (let [events (atom {:completed [] :first-missing-observation nil})
          result (binding [observation/*matrix-observations* events t/*report-counters* (ref t/*initial-report-counters*)]
                   (phase! "reader" :application-state (constantly :ready)))]
      (is (= :ready result))
      (is (= {:completed [] :first-missing-observation nil} @events)))))

(deftest recovery-write-inventory-includes-journal-less-writes
  (let [inputs [{:tx-id 10 :ops [["ASSERT TRUE"]
                                 [:put-docs :requests {:xt/id "r1"}]
                                 [:put-docs {:into :requests :valid-from :fixture} {:xt/id "r1"}]
                                 [:put-docs :gesso_commands {:xt/id "c1"}]]}
                {:tx-id 11 :ops [[:put-docs :gesso_live_outbox {:xt/id "outbox"}]]}
                {:tx-id 12 :ops [[:put-docs :request_assignments {:xt/id "a1"}]]}
                {:tx-id 13 :ops [[:put-docs :gesso_transition_evidence {:xt/id "c1"}]]}
                {:tx-id 14 :ops [[:put-docs :memberships {:xt/id "helper-1"}]]}
                {:tx-id 15 :ops [[:put-docs {:into :gesso_initializations :valid-from :fixture} {:xt/id "root"}]]}
                {:tx-id 16 :ops [[:put-docs :gesso_publication_manifests {:xt/id "manifest"}]]}]]
    (is (= [{:tx-id 10 :writes {:requests 2 :gesso_commands 1}}
            {:tx-id 12 :writes {:request_assignments 1}}
            {:tx-id 13 :writes {:gesso_transition_evidence 1}}
            {:tx-id 14 :writes {:memberships 1}}
            {:tx-id 15 :writes {:gesso_initializations 1}}
            {:tx-id 16 :writes {:gesso_publication_manifests 1}}]
           (operational/recovery-write-inventory inputs)))))

(deftest reload-requires-the-selected-generation-runtime-bytes
  (let [old (.getBytes "old runtime" java.nio.charset.StandardCharsets/UTF_8)
        new (.getBytes "new runtime" java.nio.charset.StandardCharsets/UTF_8)
        matches? #'observation/reload-asset-matches?]
    (is (matches? old [200] [old]))
    (is (matches? new [200] [new]))
    (is (not (matches? new [200] [old])))
    (is (not (matches? new [] [])))
    (is (not (matches? new [304] [new])))
    (is (not (matches? new [200 200] [new new])))))

(deftest managed-generation-observer-selects-compiled-incompatible-artifact
  ;; Isolate orchestration: no compiler, Chromium or physical qualification
  ;; credit. The actual observer must convey the incompatible artifact to
  ;; the original downstream exercise, not let it choose a fixture fallback.
  (let [snapshot {:inputs :current}
        old {:receipt {:artifact :old}}
        new {:receipt {:artifact :new}}
        incompatible {:path "incompatible.js" :receipt {:artifact :incompatible}}
        counts {:test 1 :pass 3 :fail 0 :error 0}
        seen (atom [])]
    (with-redefs-fn
      {#'browser-job/compile-generation! (fn [& _] nil)
       #'browser-job/compile-incompatible! (fn [& _] incompatible)
       #'generation-build/snapshot! (constantly snapshot)
       #'generation-build/verified-pair! (fn [& _] [old new])
       #'generation-build/exercise-browser! (fn [& _] :browser-observation)
       #'operational/compare-compatible! (fn [& _] :compatible)
       #'generation-build/exercise-incompatible!
       (fn [old-path new-path]
         (swap! seen conj [old-path new-path generation-fixture/*incompatible-artifact*])
         counts)}
      (fn []
        (binding [generation-fixture/*incompatible-artifact* "prior.js"]
          (let [report (#'browser-job/observe-generations! {:run-fingerprint "run"}
                                                          "old.js" "new.js")]
            (is (= [["old.js" "new.js" "incompatible.js"]] @seen))
            (is (= counts (get-in report [:incompatible :counts])))
            (is (= :incompatible (get-in report [:incompatible :rejected-artifact])))
            (is (= "run" (:run-fingerprint report)))
            (is (= "prior.js" generation-fixture/*incompatible-artifact*))))))))
