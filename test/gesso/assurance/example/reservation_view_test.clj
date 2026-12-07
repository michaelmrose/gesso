(ns gesso.assurance.example.reservation-view-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.original-rule-requirements :as original-rules]
            [gesso.assurance.example.reservation-view :as view]
            [gesso.assurance.rule-eval :as rule]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.http :as http]
            [gesso.choreo.project :as project]
            [gesso.choreo.verify :as verify]
            [gesso.live.application-preflight :as application]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.model :as live-model]
            [gesso.live.optimistic.choreo :as choreo]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.ui :as ui]))

(defn- inputs []
  {:executors {:slot/reserve identity :slot/release identity}
   :principal-fn (constantly fixture/trusted-principal)
   :authorized? (constantly false) :query (fn [_ id] {:id id})
   :render (fn [{:keys [id]}] [:section {:id id}])})

(defn- button [control]
  (first (filter #(and (vector? %) (= :button (first %)))
                 (tree-seq sequential? seq control))))

(defn- rendered-action [control]
  (edn/read-string (get (second (button control)) ui/optimistic-action-attr)))

(deftest release-projection-and-rendered-affordance
  (fixture/with-temp-dir
   (fn [dir]
     (let [input (inputs)
           {:keys [backbone]} (reservation/prepare-backbone! input)
           artifact (fixture/child-path dir "reservation.js")
           _ (fixture/record-artifact! backbone artifact)
           {:keys [assembly browser compiled capabilities]} (reservation/prepare! (assoc input :artifact-path artifact))
           ctx (ui/with-optimistic-operation-capabilities {:anti-forgery-token "render-token"} capabilities)
           observed {:slot-id "s1" :state {:slot/status :reserved}
                     :permitted-operations #{:slot/reserve :slot/release}
                     :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"} :csrf "csrf"}
           release (reservation/derive-command! :slot/release)
           control (view/operation-control ctx :slot/release observed)
           target (live-model/fragment-dom-id compiled :reservation-slot "s1")
           surface [:section {:id target} control]
           action (rendered-action control)
           report (application/check-rendered-surface assembly :reservation surface)
           attrs (second (button control))]
       (is (= release (reservation/require-command! :slot/release release)))
       (is (= :slot/release (get-in release [:command :states :gesso.live.optimistic/execute-authoritative :operation])))
       (is (= #{:browser :authority} (set (keys (:plans release)))))
       (is (every? project/executable-plan? (vals (:plans release))))
       (is (= (get-in release [:plans :browser]) (get-in browser [:plan-registry :plans :slot/release])))
       (let [states (get-in release [:command :states])
             cases (get-in states [:gesso.live.optimistic/branch-resolution :cases])]
         (is (= protocol/settlement-resolutions (set (keys cases))))
         (doseq [[resolution destination] cases]
           (is (= :return (get-in states [destination :op])))
           (is (= resolution (get-in states [destination :outcome])))))
       (is (= "reservation-slot-s1" target))
       (is (= {:operation :slot/release :plan-key :slot/release :arguments {:slot-id "s1"}
               :target-id target :observed-basis (:basis observed)} action))
       (is (= "/__gesso_proving/slot/release" (:hx-post attrs) (get-in release [:route :path])))
       (is (= "none" (:hx-swap attrs)))
       (is (:valid? report) (pr-str (:errors report)))
       (is (= [{:operation :slot/release :plan-key :slot/release :method :post :path (:hx-post attrs)}]
              (mapv #(select-keys % [:operation :plan-key :method :path]) (ui/rendered-choreo-affordances surface))))
       (is (nil? (view/operation-control ctx :slot/reserve observed)))
       (let [available (assoc-in observed [:state :slot/status] :available)]
         (is (nil? (view/operation-control ctx :slot/release available)))
         (is (= :slot/reserve (:operation (rendered-action (view/operation-control ctx :slot/reserve available))))))
       (doseq [v [(assoc observed :permitted-operations #{}) (assoc observed :csrf nil) (assoc observed :csrf " ")]]
         (is (nil? (view/operation-control ctx :slot/release v))))
       (is (thrown? clojure.lang.ExceptionInfo (view/operation-control {} :slot/release observed)))
       (is (thrown? clojure.lang.ExceptionInfo (view/operation-control ctx :slot/release (assoc observed :slot-id ""))))
       (is (thrown? clojure.lang.ExceptionInfo (view/operation-control ctx :slot/release (assoc observed :state {}))))
       (let [wrong-button (with-meta (assoc-in (button control) [1 :hx-post] "/__gesso_proving/slot/reserve") (meta (button control)))
             wrong-surface [:section {:id target} wrong-button]
             wrong-report (application/check-rendered-surface assembly :reservation wrong-surface)
             render-response (application/wrap-application-handler assembly http/html-response)
             available (assoc-in observed [:state :slot/status] :available)
             reserve [:section {:id target} (view/operation-control ctx :slot/reserve available)]]
         (is (false? (:valid? wrong-report)))
         (doseq [[node path] [[surface "/__gesso_proving/slot/release"] [reserve "/__gesso_proving/slot/reserve"]]]
           (let [response (render-response node)]
             (is (= 200 (:status response)))
             (is (.contains (:body response) (str "hx-post=\"" path "\"")))))
         (is (= :rendered-surface-preflight-failed
                (:error/kind (fixture/error-data #(render-response wrong-surface)))))
         (is (= 200 (:status (render-response surface)))))))))

(deftest source-command-refuses-reduced-and-foreign-projections
  (let [original (reservation/derive-command! :slot/release)
        branch [:states :gesso.live.optimistic/branch-resolution :cases]
        terminal (get-in (:command original) (conj branch :rejected))
        smaller (-> (:command original) (update-in branch dissoc :rejected) (update :states dissoc terminal))
        checked (verify/verify! smaller {:entry-knowledge (choreo/command-entry-knowledge {:name :slot/release-optimistic :operation :slot/release})})
        candidate (assoc original :command (:choreography checked) :plans (project/project-all checked))]
    (is (verify/verified? checked))
    (doseq [bad [candidate (reservation/derive-command! :slot/reserve)
                 (assoc-in original [:route :path] "/wrong") (update original :plans dissoc :authority)]]
      (is (= ::reservation/command-mismatch (:error/type (fixture/error-data #(reservation/require-command! :slot/release bad))))))
    (is (= ::reservation/unknown-operation (:error/type (fixture/error-data #(reservation/derive-command! :request/claim)))))
    (let [catalog (pilot/reservation-catalog)
          changed (update catalog :operations (fn [ops] (mapv #(if (= :slot/release (:id %)) (assoc-in % [:construction :guard :expression] [:= [:read :slot/status] [:literal :available]]) %) ops)))
          {:keys [capabilities]} (reservation/prepare-backbone! (inputs))
          ctx (ui/with-optimistic-operation-capabilities {} capabilities)
          observed {:slot-id "s1" :state {:slot/status :reserved} :permitted-operations #{:slot/release}
                    :csrf "csrf" :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}}]
      (is (some? (view/operation-control ctx :slot/release observed)))
      (with-redefs [pilot/reservation-catalog (constantly changed)]
        ;; A changed selected business rule is refused at source admission,
        ;; rather than rendering a control using the substituted policy.
        (doseq [run [#(view/operation-control ctx :slot/release observed)
                     #(reservation/require-command! :slot/release original)]]
          (let [error (fixture/error-data run)]
            (is (= ::original-rules/value-use-site-mismatch (:error/type error)))
            (is (= {:expected {[:= 2 :reserved] 1} :actual {[:= 2 :available] 1}}
                   (get-in error [:mismatched-literals [:guards :slot/release]])))))))))

(deftest view-guard-requires-original-report-before-rendering
  (let [evaluate rule/evaluate-rule!
        observed {:slot-id "s1" :state {:slot/status :reserved}
                  :permitted-operations #{:slot/reserve :slot/release} :csrf "csrf"}
        calls (atom 0)
        run #(view/operation-control {} :slot/release observed)
        refusal (fn [f] (:reason (fixture/error-data f)))]
    (with-redefs [ui/post-button (fn [& _] (swap! calls inc) :rendered)]
      (doseq [mutate [#(dissoc % :type-version)
                      #(with-meta % {:forged true})
                      #(assoc % :value false)
                      #(update % :expression with-meta {:forged true})]]
        (is (= :rule-result-mismatch
               (with-redefs [rule/evaluate-rule! (fn [& args] (mutate (apply evaluate args)))]
                 (refusal run)))))
      (is (= :rule-result-mismatch
             (with-redefs [rule/evaluate-rule! (fn [d t _] (evaluate d t (:state observed)))]
               (refusal #(view/operation-control {} :slot/release
                                                (assoc-in observed [:state :slot/status] :available))))))
      (is (zero? @calls))
      (is (= :rendered (run)))
      (is (nil? (view/operation-control {} :slot/reserve observed)))
      (is (nil? (view/operation-control {} :slot/release (assoc observed :permitted-operations #{}))))
      (is (= 1 @calls)))))


(deftest page-reader-requires-affirmative-authorization-and-rechecks-handoff
  (doseq [[decision handoff expected events]
          [[false true 403 [:authorize]]
           [{:status :denied} true 403 [:authorize]]
           [true false 403 [:authorize :query :render :authorize]]
           [true {:status :denied} 403 [:authorize :query :render :authorize]]
           [true true 200 [:authorize :query :render :authorize]]]]
    (let [calls (atom [])
          permission (atom decision)
          compiled (:compiled
                    (reservation/prepare-backbone!
                     (assoc (inputs)
                            :authorized? (fn [_ _] (swap! calls conj :authorize) @permission)
                            :query (fn [_ id] (swap! calls conj :query) {:id id})
                            :render (fn [{:keys [id]}]
                                      (swap! calls conj :render)
                                      (reset! permission handoff)
                                      [:section {:id (reservation/target-id id)} "protected projection"]))))
          request {:request-method :get :uri view/page-uri}
          response (view/page-response compiled request "s1")]
      (is (= expected (:status response)))
      (is (= events @calls))
      (is (= "no-store" (get-in response [:headers "cache-control"])))
      (if (= 200 expected)
        (is (.contains (:body response) "protected projection"))
        (is (= "Denied" (:body response))))
      (reset! calls [])
      (is (= 403 (:status (view/page-response compiled (assoc request :headers {"gesso-live-progression" "malformed"}) "s1"))))
      (is (empty? @calls)))))

(deftest page-applies-selected-fragment-content-admission
  (let [rendered (atom nil)
        calls (atom [])
        compiled (:compiled
                  (reservation/prepare-backbone!
                   (assoc (inputs)
                          :authorized? (fn [_ _] (swap! calls conj :authorize) true)
                          :query (fn [_ id] (swap! calls conj :query) id)
                          :render (fn [id] (swap! calls conj :render)
                                    [:section {:id (reservation/target-id id)} @rendered]))))
        request {:request-method :get :uri view/page-uri}
        response! #(view/page-response compiled request "s1")]
    (doseq [bad [[:script "undeclared()"] [:img {:onerror "undeclared()"}]
                 [:iframe {:src "/other"}] [:a {:href "javascript:undeclared()"} "other"]]]
      (reset! rendered bad)
      (reset! calls [])
      (let [response (response!)]
        (is (= 500 (:status response)))
        (is (= "no-store" (get-in response [:headers "cache-control"])))
        (is (= "Invalid selected page content." (:body response)))
        (is (= [:authorize :query :render] @calls))))
    (reset! rendered (map identity [[:span "ordinary"]]))
    (reset! calls [])
    (let [response (response!)]
      (is (= 200 (:status response)))
      (is (= [:authorize :query :render :authorize] @calls))
      (is (.contains (:body response) "<span>ordinary</span>"))
      (is (= ["/reservation-assets/htmx.js" "/reservation-assets/sse.js" "/reservation-assets/runtime.js"]
             (mapv second (re-seq #"<script[^>]*\bsrc=\"([^\"]+)\"[^>]*>" (:body response)))))
      (is (= 3 (count (re-seq #"<script\b" (:body response)))))
      (is (re-find #"<script(?=[^>]*src=\"/reservation-assets/runtime.js\")(?=[^>]*\bdefer(?:[= >]))[^>]*>"
                   (:body response))))))
