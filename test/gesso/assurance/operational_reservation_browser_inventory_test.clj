(ns gesso.assurance.operational-reservation-browser-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-reservation-browser-inventory :as inventory]
            [gesso.assurance.operational-reservation-writer-inventory :as writers]
            [gesso.choreo.identity :as identity]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox :as outbox]))

(defn- synthetic-facts [receipt]
  ;; Comparator unit inputs only. No browser run and no emission of evidence.
  (let [initial (physical/initial-document "s1")
        reserved (assoc initial :status "reserved" :claims 1 :revision 1 :updated-at "v1494-revision-1")
        released (assoc initial :revision 2 :updated-at "v1494-revision-2")
        cut (fn [row calls intents] {:row row :calls calls :intents intents :refusals [] :history {row 1}})
        snapshot (fn [status operation] {:status status :targets 1
                                         :controls (if operation [(get-in (reservation/describe!) [:routes operation :path])] []) :active 0})
        command (fn [op suffix] (protocol/command {:operation op :arguments {:slot-id "s1"}
                            :command-id (identity/command-id (str "command-" suffix))
                            :execution-id (identity/execution-id (str "execution-" suffix))
                            :observed-basis {:tx-id 42 :system-time "2026-09-08T00:00:01Z"}}))
        action (fn [c] (assoc (select-keys c [:operation :arguments :observed-basis]) :plan-key (:operation c) :target-id "reservation-slot-s1"))
        transition (fn [c row next-op]
                     {:command c :action (action c)
                      :settlement (protocol/settlement (merge (select-keys c [:command-id :execution-id])
                                     {:resolution :confirmed :outcome (:operation c)
                                      :authoritative (protocol/authoritative {:presence :present :basis (:observed-basis c)
                                                                             :projection (physical/physical->abstract row)})}))
                      :http-status 200 :posts 1 :responses 1 :csrf-matches? true
                      :writer (snapshot (:status row) next-op) :reader (snapshot (:status row) nil)})
        reserve (command :slot/reserve "reserve") release (command :slot/release "release") denied (command :slot/release "reader")
        assets {"/reservation-assets/htmx.js" [{:status 200 :matches? true}]
                "/reservation-assets/sse.js" [{:status 200 :matches? true}]
                "/reservation-assets/runtime.js" [{:status 200 :matches? true}]}
        page (fn [role operation] {:role role :status 200 :assets assets :snapshot (snapshot "available" operation)})
        required #{writers/bootstrap :slot/reserve :slot/release}
        reserve-id (random-uuid) release-id (random-uuid)
        middle (cut reserved [:slot/reserve] #{reserve-id})
        {:keys [fragment-route stream-route publication-topic]} reservation/surface
        sample (fn [op before after id]
                 {:path op :before before :after after :commit-status :committed
                  :intents (:intents (outbox/prepare! {:intent-ids [id] :source-id physical/outbox-source-id
                                                     :operation op :purpose :gesso.live/refresh}
                                                    [{:topic publication-topic :id "s1" :change/kind :updated}]))})]
    {:passed? true :receipt receipt :pages [(page :writer :slot/reserve) (page :reader nil)] :subscriptions 2
     :cuts [(cut initial [] #{}) middle middle (cut released [:slot/reserve :slot/release] #{reserve-id release-id})]
     :transitions [(transition reserve reserved :slot/release) (transition release released :slot/reserve)]
     :denied {:command denied :action (action denied) :status 403 :body "Command request not admitted." :cache-control "no-store" :reader (snapshot "reserved" nil)}
     :admissions (mapv (fn [principal c] {:principal principal :command c
                                         :path (get-in (reservation/describe!) [:routes (:operation c) :path])})
                       [:actor/writer :actor/reader :actor/writer] [reserve denied release])
     :reader-scope {:allowed {:path fragment-route :query "scope=s1" :status 200 :cache-control "no-store"
                              :fragment {:tag :section :attrs {:id "reservation-slot-s1"}
                                         :content [{:tag :span :attrs nil :content ["reserved"]}]}}
                    :denied [{:path fragment-route :query "scope=other" :status 403 :body "Fragment request not admitted."}
                             {:path stream-route :query "scope=other" :status 403 :body "Forbidden"}]
                    :foreign-events [[:authorize fragment-route "other" :actor/reader false]
                                     [:authorize stream-route "other" :actor/reader false]]
                    :subscriptions [2 2] :before (snapshot "reserved" nil) :after (snapshot "reserved" nil)}
     :writer-samples [(sample :slot/reserve initial reserved reserve-id) (sample :slot/release reserved released release-id)]
     :writer-report {:scope writers/inventory-scope :source-fingerprint (:source-fingerprint (reservation/describe!)) :required-writers required :observed-writers required
                     :missing-writers #{} :unmatched-sample-indices #{} :retained-snapshot :observed :unmatched-version-times 0
                     :unmatched-version-rows 0 :missing-version-rows 0}}))

(deftest reservation-browser-report-requires-the-complete-lifecycle
  (fixture/with-temp-dir
   (fn [dir]
     (let [path (fixture/child-path dir "synthetic.js")
           _ (spit path "/* comparator only */")
           receipt (build/record-generated-artifact! (entrypoint/compile-browser-assembly! (reservation/browser-declaration)) path)
           facts (synthetic-facts receipt)
           compare! #(inventory/compare! receipt receipt %)
           report (compare! facts)
           job :operational-job/claim-browser
           reports (assoc (get-in (jobs/describe!) [:jobs job :reports]) :reservation-browser report)]
       (is (= (inventory/required-report) (dissoc report :artifact)))
       (is (= #{job} (:matched-jobs (jobs/review! {job reports}))))
       (is (= #{job} (:mismatched-jobs (jobs/review! {job (dissoc reports :reservation-browser)}))))
       (doseq [field [:reader-scope :originating-intents]]
         (is (= #{job} (:mismatched-jobs (jobs/review! {job (update reports :reservation-browser dissoc field)})))))
       (doseq [bad [(assoc facts :passed? false)
                    (assoc facts :receipt {})
                    (assoc-in facts [:pages 1 :assets "/reservation-assets/runtime.js" 0 :matches?] false)
                    (assoc-in facts [:pages 0 :assets "/reservation-assets/htmx.js" 0 :matches?] false)
                    (assoc-in facts [:pages 1 :assets "/reservation-assets/sse.js" 0 :status] 404)
                    (update-in facts [:pages 0 :assets] dissoc "/reservation-assets/sse.js")
                    (update-in facts [:pages 1 :assets "/reservation-assets/runtime.js"] conj {:status 200 :matches? true})
                    (assoc-in facts [:pages 0 :assets "/reservation-assets/foreign.js"] [{:status 200 :matches? true}])
                    (assoc-in facts [:pages 0 :snapshot :controls] ["/foreign/reserve"])
                    (assoc-in facts [:transitions 1 :reader :targets] 2)
                    (assoc-in facts [:pages 1 :snapshot :controls] ["reserve"])
                    (assoc facts :subscriptions 1)
                    (update facts :transitions pop)
                    (assoc-in facts [:transitions 0 :responses] 2)
                    (assoc-in facts [:transitions 1 :settlement :execution-id] (identity/execution-id "foreign"))
                    (assoc-in facts [:transitions 1 :reader :status] "reserved")
                    (assoc-in facts [:transitions 1 :action :target-id] "foreign")
                    (assoc-in facts [:cuts 3 :row :claims] 1)
                    (assoc-in facts [:cuts 2 :history] {})
                    (assoc-in facts [:cuts 2 :calls] [:slot/reserve :slot/release])
                    (assoc-in facts [:cuts 2 :intents] #{:foreign})
                    (assoc-in facts [:denied :status] 200)
                    (assoc-in facts [:admissions 1 :principal] nil)
                    (assoc-in facts [:admissions 1 :command] {})
                    (assoc-in facts [:denied :action :arguments] {})
                    (assoc-in facts [:denied :body] "outcome disclosed")
                    (dissoc facts :reader-scope)
                    (assoc-in facts [:reader-scope :allowed :fragment :attrs :id] "reservation-slot-other")
                    (assoc-in facts [:reader-scope :denied 0 :status] 200)
                    (assoc-in facts [:reader-scope :denied 1 :body] "private slot")
                    (assoc-in facts [:reader-scope :subscriptions] [2 3])
                    (update-in facts [:reader-scope :foreign-events] conj [:query "/foreign" "other" :actor/reader])
                    (assoc-in facts [:reader-scope :after :controls] ["/release"])
                    (dissoc facts :writer-samples)
                    (update facts :writer-samples #(vec (reverse %)))
                    (assoc-in facts [:writer-samples 0 :intents 0 :xt/id] (random-uuid))
                    (assoc-in facts [:writer-samples 1 :intents 0 :gesso.live.outbox/subject-id] "other")
                    (assoc-in facts [:writer-samples 1 :intents 0 :gesso.live.outbox/operation] :slot/reserve)
                    (assoc-in facts [:writer-samples 0 :before] {})
                    (assoc-in facts [:writer-report :unmatched-version-times] 1)
                    (assoc-in facts [:writer-report :unmatched-version-rows] 1)
                    (assoc-in facts [:writer-report :missing-version-rows] 1)
                    (update facts :writer-report dissoc :unmatched-version-rows)
                    (update facts :writer-report dissoc :missing-version-rows)
                    (assoc-in facts [:writer-report :scope] :selected-reservation-retained-writer-inventory)
                    (assoc-in facts [:writer-report :observed-writers] #{:slot/reserve})]]
         (is (thrown? clojure.lang.ExceptionInfo (compare! bad))))))))
