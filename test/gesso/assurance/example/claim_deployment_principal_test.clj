(ns gesso.assurance.example.claim-deployment-principal-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [clojure.xml :as xml]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.choreo.identity :as identity]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.http-operation :as transport]
            [ring.util.codec :as codec])
  (:import [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]))

(defn- rows [node]
  (into {} (for [table ["requests" "request_assignments" "memberships" "gesso_commands" "gesso_transition_evidence"]]
             [table (set (xtdb/q-from node (str "SELECT *, _system_from FROM " table)))])))

(defn- exercise! [options invocations]
  (let [helper (identity/principal "helper-1")
        reader (identity/principal "reader")
        sessions (atom {"session-a" helper "session-b" reader})
        calls (atom []) gates (atom 0)
        issuer (fn [ctx]
                 (let [principal (get @sessions (get-in ctx [:headers "x-fixture-session"]))]
                   (when (= :post (:request-method ctx)) (swap! calls conj principal))
                   principal))
        policy {:deployment-id :fixture/claim-deployment :request-gate-policy :fixture/csrf
                :principal-session-policy :fixture/session-lookup}
        options (assoc options :principal-fn issuer :authority-policy policy
                       :may-read? #(some? (issuer %)) :may-claim? #(= helper (issuer %))
                       ;; Intentionally independent from the session issuer.
                       :authorize-request? (fn [ctx]
                                             (swap! gates inc)
                                             (= "boot-csrf" (get-in ctx [:headers "x-gesso-proving-csrf"]))))
        owner (boot/install-private! options)
        system (:system owner) node (:xtdb/connectable system)
        base (get-in system [host/listener-key :base-url])
        binding (host/read-command-authority-binding! system)
        page "/claim-observer" fragment "/fragments/request-list?scope=l1"
        stream "/streams/request-list?scope=l1"]
    (try
      (is (= policy (:policy binding)))
      (is (= binding (get-in (boot/read-private-installation! owner) [:installation :command-authority :binding])))
      (is (= :not-established (get-in owner [:installation :command-authority :qualification])))
      (is (identical? issuer (get-in owner [:assembly :operation-acquisition-assembly :execution-assembly :server :principal-fn])))
      (with-open [client (HttpClient/newHttpClient)]
        (let [request (fn [path session]
                        (-> (HttpRequest/newBuilder (URI/create (str base path)))
                            (.timeout (Duration/ofSeconds 20))
                            (.header "x-fixture-session" session)
                            ;; An unrelated raw identity header must not select the principal.
                            (.header "fixture-principal" "helper-2")))
              send! #(.send client (.build %) (HttpResponse$BodyHandlers/ofString))
              get! #(send! (request %1 %2))]
          (is (= 503 (.statusCode (get! page "session-a"))))
          (is (empty? @calls))
          (is (true? (boot/activate-private-for-probe! owner)))
          (let [view (get! page "session-a")
                attrs (-> (re-find #"<button\b[^>]*id=\"claim-request\"[^>]*>.*?</button>" (.body view))
                          (.getBytes StandardCharsets/UTF_8) ByteArrayInputStream. xml/parse :attrs)
                action (edn/read-string (:data-gesso-live-optimistic attrs))
                cmd (protocol/command (assoc (select-keys action [:operation :arguments :observed-basis])
                                             :command-id (identity/command-id "deployment-principal")
                                             :execution-id (identity/execution-id "deployment-attempt")))
                post! (fn [session recovery?]
                        (send! (cond-> (-> (request (:hx-post attrs) session)
                                           (.header "x-gesso-proving-csrf" "boot-csrf")
                                           (.header "content-type" "application/x-www-form-urlencoded")
                                           (.POST (HttpRequest$BodyPublishers/ofString
                                                   (codec/form-encode {transport/command-parameter (pr-str (protocol/command->wire cmd))}))))
                                 recovery? (.header "x-gesso-recovery-only" "true"))))]
            (is (= 200 (.statusCode view) (.statusCode (get! fragment "session-a"))))
            (let [before (rows node)]
              (is (= 403 (.statusCode (post! "unknown-session" false))))
              (is (= before (rows node)))
              (is (empty? @invocations)))
            (is (= 200 (.statusCode (post! "session-a" false))))
            (is (= [nil helper] @calls))
            (is (= 1 (count @invocations)))
            (is (= helper (:principal (first @invocations))))
            (is (= binding (host/read-command-authority-binding! system)))
            (is (= [{:helper "helper-1"}] (xtdb/q-from node "SELECT helper FROM request_assignments")))
            (is (= helper (get-in (first (xtdb/q-from node "SELECT * FROM gesso_commands")) [:gesso.command/binding :principal])))
            (let [before (rows node)]
              (swap! sessions dissoc "session-a")
              (is (= 403 (.statusCode (post! "session-a" false))))
              (is (= 403 (.statusCode (post! "session-a" true))))
              (doseq [path [page fragment stream]]
                (is (= 403 (.statusCode (get! path "session-a")))))
              (is (= 200 (.statusCode (get! fragment "session-b"))))
              (is (= [nil helper nil nil] @calls))
              (is (= 4 @gates))
              (is (= 1 (count @invocations)))
              (is (= before (rows node)))))))
      (finally (boot/stop! owner)))))

(deftest installed-principal-issuer-governs-command-and-private-acquisition
  (with-redefs-fn
    {#'recovery/check-source-owned-boot!
     (fn [options _winner _before invocations & _] (exercise! options invocations))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))
