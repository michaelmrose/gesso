(ns gesso.assurance.example.claim-page-surface-test
  (:require [clojure.edn :as edn]
            [gesso.live.core :as live]
            [clojure.test :refer [deftest is]]
            [clojure.walk :as walk]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.live.application-preflight.fixture :as fixture])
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
