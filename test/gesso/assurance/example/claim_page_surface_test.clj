(ns gesso.assurance.example.claim-page-surface-test
  (:require [clojure.edn :as edn]
            [gesso.live.core :as live]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression-http]
            [clojure.test :refer [deftest is]]
            [clojure.walk :as walk]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.choreo.identity :as identity]
            [gesso.live.outbox.model-publication :as publication]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.live.application-preflight.fixture :as fixture]
            [xtdb.api :as xt]
            [xtdb.node :as xtn])
  (:import [java.nio.charset StandardCharsets]))

(defn- edit-id [body id f]
  (walk/postwalk (fn [node]
                   (if (and (vector? node) (= id (:id (second node))))
                     (f node) node)) body))

(defn- edit-reader [body f]
  (walk/postwalk (fn [node]
                   (if (and (vector? node)
                            (= "request-list-l1" (:data-gesso-live-fragment (second node))))
                     (f node) node)) body))

(defn- edit-invalidation [body f]
  (walk/postwalk (fn [node]
                   (if (and (vector? node)
                            (= "request-list-l1" (:data-gesso-live-invalidation (second node))))
                     (f node) node)) body))

(deftest original-page-surface-is-enforced-before-rendering
  (let [calls (atom 0)
        inputs {:executor (fn [& _] (throw (AssertionError. "Unexpected command")))
                :principal-fn (constantly fixture/trusted-principal)
                :may-read? #(not= :denied (:reader %))
                :may-claim? #(= :helper (:reader %))
                :csrf-for (fn [ctx] (if (:no-token? ctx) "" "recovery-token"))}
        prepared (boot/prepare-backbone! inputs)
        shell (#'boot/shell prepared (:may-read? inputs) (:may-claim? inputs)
                             (:csrf-for inputs) (.getBytes "runtime" StandardCharsets/UTF_8))
        page (fn [reader & [extra]] (shell (merge {:request-method :get :uri "/claim-observer" :reader reader} extra)))
        render @#'boot/page-node
        recovery-id "claim-recover"
        notice-id "claim-recovery-status"
        target-id "request-list-l1"
        cases [[(fn [body] (edit-id body target-id (constantly nil))) :fragment-target]
               [(fn [body] (edit-reader body #(assoc-in % [1 :hx-get] "/fragments/foreign?scope=l1"))) :reader-routes]
               [(fn [body] (edit-reader body #(assoc-in % [1 :sse-connect] "/streams/request-list?scope=l2"))) :reader-routes]
               [(fn [body] (edit-reader body #(assoc-in % [1 :hx-get] "/fragments/request-list"))) :reader-routes]
               [(fn [body] (edit-reader body #(assoc-in % [1 :data-gesso-live-acquisition-policy] "explicit-refresh"))) :reader-policy]
               [(fn [body] (edit-reader body #(update % 1 dissoc :data-gesso-live-fragment))) :reader-owner]
               [(fn [body] (edit-reader body #(assoc-in % [1 :hx-target] "#foreign"))) :reader-structure]
               [(fn [body] (edit-reader body #(assoc-in % [1 :hx-swap] "innerHTML"))) :reader-delivery]
               [(fn [body] (edit-reader body #(assoc-in % [1 :hx-swap] "none"))) :reader-structure]
               [(fn [body] (edit-reader body #(assoc-in % [1 "data-hx-swap"] "outerHTML"))) :reader-delivery]
               [(fn [body] (edit-invalidation body #(assoc-in % [1 :sse-swap] "foreign-event"))) :reader-delivery]
               [(fn [body] (edit-invalidation body #(assoc-in % [1 :sse-connect] "/streams/foreign"))) :reader-structure]
               [(fn [body] (edit-invalidation body #(assoc-in % [1 "data-sse-connect"] "/streams/foreign"))) :reader-structure]
               [(fn [body] (edit-reader body #(update % 1 dissoc :data-gesso-live-initial-progression))) :initial-document-progression]
               [(fn [body] (edit-reader body #(assoc-in % [1 :data-gesso-live-initial-progression] "bad"))) :initial-document-progression]
               [(fn [body] (edit-reader body #(assoc-in % [1 :data-gesso-live-initial-progression]
                                                        (progression-http/encode-initial-document target-id :foreign)))) :initial-document-progression]
               [(fn [body] (edit-reader body #(conj % [:span {:data-gesso-live-initial-progression "duplicate"}]))) :initial-document-progression]
               [(fn [body] (edit-id body notice-id #(conj % [:form {} [:input {:type "text"}]]))) :recovery-notice]
               [(fn [body] (edit-id body notice-id #(conj % ["button" {"id" recovery-id :type "button"}]))) :recovery-control]
               [(fn [body] (edit-id body target-id #(conj % [:span#claim-recovery-status]))) :recovery-notice]
               [(fn [body] (edit-id body notice-id (constantly nil))) :recovery-notice]
               [(fn [body] (edit-id body notice-id #(assoc-in % [1 :hidden] false))) :recovery-notice]
               [(fn [body] (edit-id body recovery-id (constantly nil))) :recovery-control]
               [(fn [body] (edit-id body recovery-id #(assoc-in % [1 :data-csrf] "foreign"))) :recovery-control]
               [(fn [body] (edit-id body recovery-id #(assoc-in % [1 :type] "submit"))) :recovery-control]
               [(fn [body] (edit-id body recovery-id #(assoc-in % [1 :disabled] true))) :recovery-control]
               [(fn [body] (edit-id body recovery-id #(assoc-in % [1 :hx-post] "/operations/request/claim"))) :recovery-control]
               [(fn [body] (edit-id body recovery-id #(assoc-in % [1 :hidden] true))) :recovery-control]
               [(fn [body] (edit-id body notice-id #(assoc-in % [1 :hx-swap-oob] "true"))) :recovery-notice]
               [(fn [body] (edit-id body notice-id #(conj % [:button {:id recovery-id :type "button" :data-csrf "recovery-token"}]))) :recovery-control]
               [(fn [body] (let [notice (atom nil)
                                 removed (edit-id body notice-id #(do (reset! notice %) nil))]
                             (edit-id removed target-id #(conj % @notice)))) :recovery-notice]
               [(fn [body] (edit-id body target-id #(conj % ["script" {:src "/foreign.js"}]))) :scripts]
               [(fn [body] (walk/postwalk #(if (and (vector? %) (= "/claim-assets/sse.js" (:src (second %)))) nil %) body)) :scripts]
               [(fn [body] (walk/postwalk #(if (and (vector? %) (= "/claim-assets/runtime.js" (:src (second %))))
                                             (update % 1 dissoc :defer) %) body)) :scripts]]]
    (with-redefs-fn {#'boot/projection! (fn [ctx] (swap! calls inc)
                                        {:row (if (:open? ctx) {:status :open} {:status :claimed :helper "helper-1"})
                                         :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}})}
      (fn []
        (let [good (page :helper) read-only (page :reader) no-token (page :helper {:no-token? true})]
          (is (= 200 (:status good) (:status read-only) (:status no-token)))
          (is (re-find #"data-gesso-live-acquisition-policy=\"automatic\"" (:body good)))
          (is (re-find #"data-gesso-live-acquisition-policy=\"explicit-refresh\"" (:body read-only)))
          (is (re-find #"id=\"claim-recover\"" (:body good)))
          (is (not (re-find #"id=\"claim-recover\"" (:body read-only))))
          (is (not (re-find #"id=\"claim-recover\"" (:body no-token))))
          (is (every? #(re-find #"id=\"claim-recovery-status\"" (:body %)) [good read-only no-token])))
        (is (= 403 (:status (page :denied))))
        (is (= 3 @calls))
        (doseq [[mutate requirement] cases]
          (with-redefs-fn {#'boot/page-node (fn [& args] (mutate (apply render args)))}
            #(let [error (fixture/error-data (fn [] (page :helper)))]
               (is (= ::boot/invalid-boot (:error/type error)) requirement)
               (is (= :page-surface-mismatch (:reason error)) requirement)
               (is (= requirement (:requirement error))))))
        (with-redefs-fn {#'boot/page-node (fn [& args]
                                          (edit-id (apply render args) notice-id
                                            #(conj % [:button {:id recovery-id :type "button" :data-csrf "unexpected"}])))}
          #(is (= :recovery-control (:requirement (fixture/error-data (fn [] (page :reader)))))))
        (let [open (page :helper {:open? true})]
          (is (= 200 (:status open)))
          (is (re-find #"id=\"claim-request\"" (:body open)))
          (is (re-find #"id=\"claim-recover\"" (:body open))))
        ;; The original sampled Claim affordance must survive actual page
        ;; construction, not merely the static preparation sample.
        (doseq [[reader extra mutate]
                [[:helper {:open? true} #(edit-id % "claim-request" (constantly nil))]
                 [:helper {:open? true} #(edit-id % "claim-request" (fn [node] (with-meta node nil)))]
                 [:helper {:open? true} #(edit-id % "claim-request" (fn [node] (assoc-in node [1 :hx-post] "/foreign")))]
                 [:reader {:open? true} #(edit-id % target-id (fn [node] (conj node [:button {:type "button" :hx-post "/operations/request/claim"} "Claim"])))]]]
          (with-redefs-fn {#'boot/page-node (fn [& args] (mutate (apply render args)))}
            #(let [error (fixture/error-data (fn [] (page reader extra)))]
               (is (= ::boot/invalid-boot (:error/type error)))
               (is (= :page-surface-mismatch (:reason error)))
               (is (= :claim-affordance (:requirement error))))))
        (is (= 200 (:status (page :helper))))))))

(deftest page-uses-one-role-and-credential-observation
  (let [roles (atom []) tokens (atom 0) reads (atom 0)
        inputs {:executor (fn [& _] (throw (AssertionError. "Unexpected command")))
                :principal-fn (constantly fixture/trusted-principal)
                :may-read? #(not (:denied? %))
                :may-claim? (fn [_] (let [role (first @roles)] (swap! roles subvec 1) role))
                :csrf-for (fn [ctx] (let [n (swap! tokens inc)]
                                      (get ctx :token (str "page-token-" n))))}
        prepared (boot/prepare-backbone! inputs)
        shell (#'boot/shell prepared (:may-read? inputs) (:may-claim? inputs)
                             (:csrf-for inputs) (.getBytes "runtime" StandardCharsets/UTF_8))
        page (fn [decisions & [extra]]
               (reset! roles decisions)
               (reset! tokens 0)
               (reset! reads 0)
               (shell (merge {:request-method :get :uri "/claim-observer"} extra)))]
    (with-redefs-fn {#'boot/projection! (fn [ctx] (swap! reads inc)
                                        {:row {:status (get ctx :status :open)}
                                         :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}})}
      (fn []
        (let [response (page [true false false]) body (:body response)]
          (is (= 200 (:status response)))
          (is (= [false false] @roles))
          (is (= 1 @tokens @reads))
          (is (re-find #"data-gesso-live-acquisition-policy=\"automatic\"" body))
          (is (re-find #"id=\"claim-request\"" body))
          (is (re-find #"data-csrf=\"page-token-1\"" body))
          (is (= 2 (count (re-seq #"page-token-1" body)))))
        (let [response (page [false true true]) body (:body response)]
          (is (= 200 (:status response)))
          (is (= [true true] @roles))
          (is (zero? @tokens))
          (is (= 1 @reads))
          (is (re-find #"data-gesso-live-acquisition-policy=\"explicit-refresh\"" body))
          (is (not (re-find #"id=\"claim-(request|recover)\"|page-token-" body))))
        (let [response (page [true false false] {:status :claimed}) body (:body response)]
          (is (= 200 (:status response)))
          (is (= [false false] @roles))
          (is (= 1 @tokens @reads))
          (is (not (re-find #"id=\"claim-request\"" body)))
          (is (re-find #"data-csrf=\"page-token-1\"" body)))
        (let [response (page [true true true]) body (:body response)]
          (is (= 200 (:status response)))
          (is (= 1 @tokens))
          (is (= 2 (count (re-seq #"page-token-1" body)))))
        (doseq [token [nil "" " \t" 42 ["bad"]]]
          (let [response (try (page [true true true] {:token token})
                              (catch Exception _ {:status :threw :body ""}))]
            (is (= 200 (:status response)))
            (is (= 1 @tokens @reads))
            (is (not (re-find #"id=\"claim-(request|recover)\"" (:body response))))))
        (is (= 403 (:status (page [true false false] {:denied? true}))))
        (is (= [true false false] @roles))
        (is (zero? @tokens))
        (is (zero? @reads))))))

(deftest original-fragment-and-page-bindings-are-enforced
  (let [inputs {:executor (fn [& _] (throw (AssertionError. "Unexpected command")))
                :principal-fn (constantly fixture/trusted-principal)
                :may-read? #(not= :denied (:reader %))
                :may-claim? #(= :helper (:reader %))
                :csrf-for (constantly "session-token")}
        prepared (boot/prepare-backbone! inputs)
        shell (#'boot/shell prepared (:may-read? inputs) (:may-claim? inputs)
                             (:csrf-for inputs) (.getBytes "runtime" StandardCharsets/UTF_8))
        read! (fn [surface ctx]
                (case surface
                  :page (shell (assoc ctx :request-method :get :uri "/claim-observer"))
                  :fragment (live/render-fragment-response (:compiled prepared) ctx :request-list "l1")))
        render @#'boot/render-fragment
        helper {:reader :helper :open? true}
        change-action (fn [node k v]
                        (update-in node [1 :data-gesso-live-optimistic]
                                   #(pr-str (assoc (edn/read-string %) k v))))
        mutations [(constantly nil)
                   #(vector :form {} %)
                   #(change-action % :arguments {:request-id "r2"})
                   #(change-action % :target-id "foreign")
                   #(change-action % :observed-basis {:tx-id 42 :system-time "2026-09-08T00:00:00Z"})
                   #(assoc-in % [1 :hx-swap] "outerHTML")
                   #(assoc-in % [1 "ID"] "foreign")
                   #(assoc-in % [1 "TYPE"] "submit")
                   #(assoc-in % [1 "HX-POST"] "/foreign")
                   #(assoc-in % [1 :data-hx-post] "/operations/request/claim")
                   #(assoc-in % [1 :data-hx-get] "/foreign")
                   #(assoc-in % [1 "HX-HEADERS"] "{}")
                   #(assoc-in % [1 "data-hx-headers"] "{}")
                   #(assoc-in % [1 "DATA-GESSO-LIVE-OPTIMISTIC"] "{}")
                   #(assoc-in % [1 "HX-SWAP"] "outerHTML")
                   #(assoc-in % [1 "data-hx-swap"] "outerHTML")
                   #(assoc-in % [1 :disabled] true)
                   #(assoc-in % [1 "DISABLED"] "false")
                   #(assoc-in % [1 :hidden] true)
                   #(assoc-in % [1 :inert] true)
                   #(assoc-in % [1 :hx-disable] "")
                   #(assoc-in % [1 "data-hx-disable"] "")
                   #(assoc-in % [1 :hx-trigger] "change")
                   #(assoc-in % [1 "data-hx-trigger"] "click once")
                   #(assoc % 1 (assoc (second %) :hx-trigger "click" "data-hx-trigger" "click"))
                   #(assoc-in % [1 :hx-headers] "{\"x-gesso-proving-csrf\":\"foreign\"}")]]
    (with-redefs-fn {#'boot/projection! (fn [ctx]
                                        {:row {:status (if (:open? ctx) :open :claimed)}
                                         :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}})}
      (fn []
        (doseq [surface [:page :fragment]]
          (let [response (read! surface helper)]
            (is (= 200 (:status response)))
            (is (re-find #"id=\"claim-request\"" (:body response)))
            (is (re-find #"session-token" (:body response))))
          (doseq [ctx [{:reader :reader :open? true} {:reader :helper :open? false}]]
            (let [response (read! surface ctx)]
              (is (= 200 (:status response)))
              (is (not (re-find #"id=\"claim-request\"" (:body response))))
              (is (= (and (= :page surface) (= :helper (:reader ctx)))
                     (boolean (re-find #"id=\"claim-recover\"" (:body response)))))))
          (doseq [mutate [(fn [node] (assoc-in node [2 2] "claimed"))
                          (fn [node] (assoc-in node [3 2] "helper-2"))
                          (fn [node] (assoc node 2 nil))
                          (fn [node] (conj node ["span" {"data-field" "status"} "open"]))
                          (fn [node] (assoc-in node [3 1 "data-field"] "helper"))]]
            (with-redefs-fn {#'boot/render-fragment (fn [& args] (mutate (apply render args)))}
              #(let [error (fixture/error-data (fn [] (read! surface helper)))]
                 (is (= ::boot/invalid-boot (:error/type error)) surface)
                 (is (= :reader-projection (:requirement error)) surface))))
          ;; Physical boolean attributes disable by presence, not their
          ;; string value. False/nil Hiccup values are not emitted.
          (with-redefs-fn {#'boot/render-fragment
                           (fn [& args] (edit-id (apply render args) "claim-request"
                                                #(update % 1 assoc :disabled false :hidden nil :hx-trigger "click"
                                                         :data-hx-headers false "HX-SWAP" nil)))}
            #(is (= 200 (:status (read! surface helper)))))
          (doseq [mutate [#(assoc-in % [1 :hidden] true)
                          #(assoc-in % [1 "INERT"] "false")
                          #(assoc-in % [1 :data-hx-disable] "")
                          #(update % (dec (count %)) (fn [form] [:fieldset {:disabled true} form]))]]
            (with-redefs-fn {#'boot/render-fragment (fn [& args] (mutate (apply render args)))}
              #(let [error (fixture/error-data (fn [] (read! surface helper)))]
                 (is (= ::boot/invalid-boot (:error/type error)) surface)
                 (is (= :claim-affordance (:requirement error)) surface))))
          (doseq [mutate mutations]
            (with-redefs-fn {#'boot/render-fragment (fn [& args]
                                                    (edit-id (apply render args) "claim-request" mutate))}
              #(let [error (fixture/error-data (fn [] (read! surface helper)))]
                 (is (= ::boot/invalid-boot (:error/type error)) surface)
                 (is (= :claim-affordance (:requirement error)) surface)))))
        (doseq [extra [[:button {:id "claim-recover" :type "button"}]
                       ["button" {"id" "claim-recover" :type "button"}]
                       [:button#claim-recover {:type "button"}]
                       [:button {:id :claim-recover :type "button"}]
                       ["script" {:src "/foreign.js"}]
                       [:div {"data-gesso-live-fragment" "foreign"}]]]
          (with-redefs-fn {#'boot/render-fragment (fn [& args] (conj (apply render args) extra))}
            #(is (= :page-only-elements
                    (:requirement (fixture/error-data (fn [] (read! :fragment helper))))))))))))


(deftest selected-reader-query-is-bound-to-scope-and-exact-projection
  (let [calls (atom [])
        provider (fn [& _] (throw (AssertionError. "Unexpected effect")))
        inputs {:executor provider :principal-fn provider :may-read? (constantly true)
                :may-claim? (constantly false) :csrf-for provider}
        compiled (:compiled (boot/prepare-backbone! inputs))
        read! #(live/query-fragment compiled {} :request-list %)
        basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}
        result (atom {:basis basis :rows [{:status :open}]})]
    (with-redefs [frontier/q-with-basis! (fn [ctx query]
                                         (swap! calls conj [ctx query])
                                         @result)]
      (doseq [id [nil "l2" :l1 ""]]
        (is (nil? (live/fragment-dom-id compiled :request-list id)))
        (is (= :gesso.live/not-authorized (:error/type (fixture/error-data #(read! id))))))
      (is (empty? @calls))
      (is (= "request-list-l1" (live/fragment-dom-id compiled :request-list "l1")))
      (is (= {:status :open} (:row (read! "l1"))))
      (is (= ["primary-r1" "l1" "r1" "l1"] (subvec (second (first @calls)) 1)))
      (is (= basis (:basis (read! "l1"))))
      (reset! result {:basis basis :rows [{:status :claimed :helper "helper-1"}]})
      (is (= {:status :claimed :helper "helper-1"} (:row (read! "l1"))))
      (doseq [bad [{:basis basis :rows []}
                   {:basis basis :rows [{:status :open} {:status :open}]}
                   {:basis nil :rows [{:status :open}]}
                   {:basis basis :rows [{:status :open :helper "helper-1"}]}
                   {:basis basis :rows [{:status :claimed}]}
                   {:basis basis :rows [{:status :claimed :helper "foreign"}]}
                   {:basis basis :rows [{:status :cancelled}]}]]
        (reset! result bad)
        (is (= :reader-projection-mismatch
               (:reason (fixture/error-data #(read! "l1")))))))))


(deftest physical-reader-selects-only-original-scoped-assignment
  ;; Isolated provider with deliberately inconsistent states; this is not a
  ;; managed host or evidence that its writer policy admits those mutations.
  (with-open [node (xtn/start-node {})]
    (let [request {:xt/id "r1" :status :open :request/location-id "l1"}
          assignment {:xt/id "primary-r1" :request-id "r1"
                      :helper "helper-1" :request/location-id "l1"}
          decoy (assoc assignment :xt/id "other-r1" :helper "helper-2")
          read! #(#'boot/projection! {:xtdb/connectable node})
          put! (fn [table row] (xt/execute-tx node [[:put-docs table row]]))
          refused? #(= :reader-projection-mismatch (:reason (fixture/error-data read!)))]
      (put! :requests request)
      (put! :request_assignments decoy)
      (let [before (read!)]
        (is (= {:status :open} (:row before)))
        (is (some? (:basis before))))
      (put! :requests (assoc request :status :claimed))
      (is (refused?) "A decoy assignment cannot supply a claimed helper")
      (put! :request_assignments assignment)
      (is (= {:status :claimed :helper "helper-1"} (:row (read!))))
      (put! :request_assignments (assoc assignment :request/location-id "l2"))
      (is (refused?) "A foreign location cannot supply a claimed helper")
      (put! :request_assignments (assoc assignment :request-id "r2"))
      (is (refused?) "A foreign request cannot supply a claimed helper")
      (put! :request_assignments assignment)
      (put! :requests (assoc request :status :claimed :request/location-id "l2"))
      (is (refused?) "A request outside the selected scope cannot be rendered")
      (put! :requests (assoc request :status :claimed))
      (is (= {:status :claimed :helper "helper-1"} (:row (read!)))))))

(deftest physical-page-rechecks-current-authority-without-changing-render-basis
  (with-open [node (xtn/start-node {})]
    ;; The reader must see an empty assignment table, not a missing table.
    (xt/execute-tx node (claim/schema-ops))
    (let [gate (atom [])
          reads (atom [])
          intervene? (atom true)
          inputs {:executor (fn [& _] (throw (AssertionError. "Unexpected command")))
                  :principal-fn (constantly fixture/trusted-principal)
                  :may-read? (fn [ctx]
                               (let [row (first (live/q ctx ["SELECT allowed FROM reader_access WHERE _id = ?" "reader"]))]
                                 (swap! gate conj [row (live/progression ctx) (:gesso.live/selected-read-clock ctx)])
                                 (when (compare-and-set! intervene? true false)
                                   (xt/execute-tx node [[:put-docs :reader_access {:xt/id "reader" :allowed false}]]))
                                 (true? (:allowed row))))
                  :may-claim? (constantly false)
                  :csrf-for (fn [_] (throw (AssertionError. "Unexpected credential")))}
          prepared (boot/prepare-backbone! inputs)
          shell (#'boot/shell prepared (:may-read? inputs) (:may-claim? inputs)
                             (:csrf-for inputs) (.getBytes "runtime" StandardCharsets/UTF_8))
          request {:request-method :get :uri "/claim-observer" :xtdb/node node :xtdb/connectable node}
          original frontier/q-with-basis!]
      (xt/execute-tx node [[:put-docs :requests {:xt/id "r1" :status :open :request/location-id "l1"}]
                          [:put-docs :reader_access {:xt/id "reader" :allowed true}]])
      (with-redefs [frontier/q-with-basis! (fn [ctx query]
                                           (let [result (original ctx query)]
                                             (swap! reads conj [result (live/progression ctx) (:gesso.live/selected-read-clock ctx)])
                                             result))]
        (let [response (shell request)]
          (is (= 403 (:status response)))
          (is (= "Denied" (:body response)))
          (is (= "no-store" (get-in response [:headers "cache-control"])))
          (is (= 2 (count @gate)))
          (is (= [{:allowed true} {:allowed false}] (mapv first @gate)))
          (is (= 1 (count @reads)))
          (is (= (subvec (first @gate) 1) (subvec (first @reads) 1)))
          (is (= [{:status :open}] (get-in @reads [0 0 :rows]))))
        (is (= 403 (:status (shell request))))
        (is (= 1 (count @reads)))
        (xt/execute-tx node [[:put-docs :reader_access {:xt/id "reader" :allowed true}]])
        (let [response (shell request)
              [_ wire] (re-find #"data-gesso-live-initial-progression=\"([^\"]+)\"" (:body response))]
          (is (= 200 (:status response)))
          (is (= (progression/requirement (get-in @reads [1 0 :basis]))
                 (progression-http/decode-initial-document "request-list-l1" wire))))
        (is (= 2 (count @reads)))))))


(deftest selected-settlement-projector-shares-reader-and-durable-disposition
  (with-open [node (xtn/start-node {})]
    (let [calls (atom [])
          projector (boot/build-settlement-projector!
                     (fn [i r] (swap! calls conj [i r]) {:resolution :rejected}))
          config {:operation :request/claim :submission-mode! (constantly :reconcile)
                  :construct! (fn [& _] (throw (AssertionError. "Unexpected construction")))
                  :may-disclose? (constantly true) :project! projector}
          executor (publication/build-executor config)
          fingerprint (:source-fingerprint (requirements/describe! (model/model-source)))
          check! #(#'boot/require-settlement-projector! % fingerprint)
          invocation {:operation :request/claim :arguments {:request-id "r1"}
                      :principal (identity/principal "helper-1") :ctx {:xtdb/connectable node}}
          won {:status :incorporated :outcome {:outcome :request/claimed :helper "helper-1"}}
          lost {:status :incorporated :outcome {:outcome :request/not-claimable :reason :already-claimed}}
          loser (assoc invocation :principal (identity/principal "helper-2"))
          request {:xt/id "r1" :status :claimed :request/location-id "l1"}
          assignment {:xt/id "primary-r1" :request-id "r1" :helper "helper-1" :request/location-id "l1"}
          reason (fn [f] (:reason (fixture/error-data f)))]
      (is (identical? projector (publication/registered-projector executor)))
      (is (nil? (check! executor)))
      (doseq [foreign [(fn [i] (executor i))
                       (publication/build-executor (assoc config :project! (fn [i r] (projector i r))))]]
        (is (= :settlement-projector-mismatch (reason #(check! foreign)))))
      (is (= :settlement-projector-mismatch
             (reason #(#'boot/require-settlement-projector! executor "foreign-source"))))
      ;; Reject unrelated durable outcome and invocation before touching the node.
      (doseq [[i r] [[loser won] [(assoc invocation :arguments {:request-id "r2"}) won]
                     [(assoc invocation :operation :request/cancel) won]
                     [invocation (assoc won :status :unresolved)]
                     [invocation (assoc won :outcome {:outcome :unknown})]]]
        (is (= :settlement-outcome-mismatch (reason #(projector i r)))))
      (is (empty? @calls))
      (xt/execute-tx node [[:put-docs :requests request]
                          [:put-docs :request_assignments (assoc assignment :xt/id "decoy" :helper "helper-2")]])
      (is (= :reader-projection-mismatch (reason #(projector invocation won))))
      (is (empty? @calls))
      (xt/execute-tx node [[:put-docs :request_assignments assignment]])
      (let [read (#'boot/projection! (:ctx invocation))]
        (doseq [[i r expected] [[invocation won :confirmed]
                                [invocation (assoc won :status :replay) :already-incorporated]
                                [loser lost :rejected]
                                [loser (assoc lost :status :replay) :rejected]]]
          (let [settlement (projector i r)]
            (is (= expected (:resolution settlement)))
            (is (= (:outcome (:outcome r)) (:outcome settlement)))
            (is (= (:row read) (get-in settlement [:authoritative :projection])))
            (is (= (:basis read) (get-in settlement [:authoritative :basis]))))))
      (is (= 4 (count @calls)))
      (xt/execute-tx node [[:put-docs :request_assignments (assoc assignment :request/location-id "l2")]])
      (is (= :reader-projection-mismatch (reason #(projector invocation (assoc won :status :replay)))))
      (is (= 4 (count @calls))))))
