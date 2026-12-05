(ns gesso.assurance.example.claim-command-observation
  "Selected installed Claim transaction and canceled-response evidence.
   The observer and retained XTDB inputs are trusted premises, not proof."
  (:require [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.choreo.identity :as identity]
            [gesso.model.command-resolution :as resolution]))

(def race-controls [:claim-control/winning-claim :claim-control/losing-claim])
(def recovery-control :claim-control/response-loss-recovery)

(defn- subject-matches? [binding facts]
  (let [original (requirements/describe! (model/model-source))]
    (and (= (:application-id original) (:application-id binding))
         (= (:source-fingerprint original) (:source-fingerprint binding)
            (:source-fingerprint facts)))))

(defn- command [id execution]
  {:command-id (identity/command-id id) :execution-id (identity/execution-id execution)
   :operation :request/claim :arguments {:request-id "r1"}})

(defn- journal [cmd helper alternative time]
  (resolution/command-record
   (assoc (dissoc cmd :execution-id) :principal (identity/principal helper))
   (get-in (model/outcome-declarations) [(model/alternative-id helper alternative) :outcome]) time))

(def ^:private winner (command "claim-1" "boot-claim"))
(def ^:private loser (command "boot-competitor" "boot-competitor-execution"))
(def ^:private recovery (command "claim-1" "boot-claim-recovery"))
(def ^:private before {:xt/id "r1" :status :open :revision 0 :created-at "t0"
                       :updated-at "t0" :request/location-id "l1"})
(def ^:private after (assoc before :status :claimed :revision 1 :updated-at "t1"))
(def ^:private assignment {:xt/id "primary-r1" :request-id "r1" :helper "helper-1"
                          :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"})
(def ^:private accepted (journal winner "helper-1" :accept "t1"))
(def ^:private refused (journal loser "helper-2" :refuse "t2"))

(defn- settlement [cmd status outcome]
  (assoc (select-keys cmd [:command-id :execution-id])
         :resolution status :outcome outcome :projection {:status :claimed :helper "helper-1"}))

(defn- invocation [cmd helper]
  (assoc cmd :principal (identity/principal helper)))

(defn- tx [committed record requests assignments]
  {:committed committed :journals [record] :requests requests :assignments assignments})

(defn- history-matches? [actual expected]
  (and (vector? actual) (= (count expected) (count actual))
       (every? map? actual)
       (every? integer? (map :tx-id actual))
       (apply < (map :tx-id actual))
       (= expected (mapv #(dissoc % :tx-id) actual))))

(defn- common [facts commands invocations settlements journals statuses]
  (and (= commands (:commands facts))
       (= invocations (:invocations facts))
       (= settlements (:settlements facts))
       (= statuses (:http-statuses facts))
       (= journals (:journals facts))
       (= [before] (:before facts)) (= [after] (:requests facts))
       (= [assignment] (:assignments facts))
       (= [:observed :observed] (:history-statuses facts))
       (true? (:history-prefix? facts)) (true? (:action-matches? facts))))

(defn- race-with-commands-matches? [binding facts winner loser]
  (let [accepted (journal winner "helper-1" :accept "t1")
        refused (journal loser "helper-2" :refuse "t2")]
    (and (subject-matches? binding facts)
         (= #{:source-fingerprint :commands :invocations :settlements :http-statuses
              :journals :before :requests :assignments :history-statuses :history-prefix?
              :action-matches? :transactions} (set (keys facts)))
         (common facts [winner loser] #{(invocation winner "helper-1") (invocation loser "helper-2")}
                 [(settlement winner :confirmed :request/claimed)
                  (settlement loser :rejected :request/not-claimable)] #{accepted refused} [200 200])
         (history-matches? (:transactions facts)
                           [(tx true accepted [after] [assignment])
                            (tx false (journal loser "helper-2" :accept "t1") [after]
                                [(assoc assignment :helper "helper-2")])
                            (tx true refused [] [])]))))

(defn race-matches? [binding facts]
  (race-with-commands-matches? binding facts winner loser))

(defn browser-race-matches?
  "Same selected physical race, with identities actually allocated by browsers."
  [binding facts]
  (let [commands (:commands facts)
        [a b] commands]
    (and (vector? commands) (= 2 (count commands))
         (every? #(and (= #{:command-id :execution-id :operation :arguments} (set (keys %)))
                       (identity/command-id? (:command-id %))
                       (identity/execution-id? (:execution-id %))
                       (= :request/claim (:operation %)) (= {:request-id "r1"} (:arguments %))) commands)
         (not= (:command-id a) (:command-id b))
         (not= (:execution-id a) (:execution-id b))
         (race-with-commands-matches? binding facts a b))))

(defn browser-single-matches?
  "One browser-allocated command, committed once through the installed host."
  [binding facts]
  (let [commands (:commands facts) c (first commands)]
    (and (vector? commands) (= 1 (count commands))
         (= #{:command-id :execution-id :operation :arguments} (set (keys c)))
         (identity/command-id? (:command-id c)) (identity/execution-id? (:execution-id c))
         (= :request/claim (:operation c)) (= {:request-id "r1"} (:arguments c))
         (subject-matches? binding facts)
         (= #{:source-fingerprint :commands :invocations :settlements :http-statuses
              :journals :before :requests :assignments :history-statuses :history-prefix?
              :action-matches? :transactions} (set (keys facts)))
         (let [record (journal c "helper-1" :accept "t1")]
           (and (common facts [c] #{(invocation c "helper-1")}
                        [(settlement c :confirmed :request/claimed)] #{record} [200])
                (history-matches? (:transactions facts) [(tx true record [after] [assignment])]))))))

(defn recovery-matches? [binding facts]
  (and (subject-matches? binding facts)
       (= #{:source-fingerprint :commands :invocations :settlements :http-statuses
            :journals :before :requests :assignments :history-statuses :history-prefix?
            :action-matches? :transactions :recovery-command :cancellation :recovery-cut} (set (keys facts)))
       (common facts [winner] #{(invocation winner "helper-1")}
               [(settlement recovery :already-incorporated :request/claimed)] #{accepted} [200])
       (= recovery (:recovery-command facts))
       (= {:pending-before? true :cancel-return true :exceptional? true :cancellation-exception? true}
          (:cancellation facts))
       (= {:same-rows? true :same-history? true :invocation-count 1 :unauthorized-status 403}
          (:recovery-cut facts))
       (history-matches? (:transactions facts) [(tx true accepted [after] [assignment])])))

(def conflict-control :claim-control/conflicting-replay)

(defn conflict-matches?
  "The selected installed Ring fixture refuses changed arguments and changed
   principals for both durable outcomes in submit and reconcile modes."
  [binding facts]
  (let [loser (command "claim-2" "e-claim-2")
        rejected (journal loser "helper-2" :refuse "t2")
        denied {:status 403 :headers {"cache-control" "no-store"
                                      "content-type" "text/plain; charset=utf-8"}
                :body "Command request not admitted."}
        expected (vec
                  (for [mode [:submit :reconcile]
                        [record other] [[accepted "helper-2"] [rejected "helper-1"]]
                        allowed? [true false]
                        :let [original (:gesso.command/binding record)
                              changed (if allowed?
                                        (assoc original :arguments {:request-id "r2"})
                                        (assoc original :principal (identity/principal other)))]]
                    {:mode mode
                     :execution-id (identity/execution-id
                                    (str "conflict-" (name mode) "-" (resolution/record-id original) "-" allowed?))
                     :disclosure {:requested changed :record record :allowed? allowed?}
                     :disclosure-count 1 :response denied
                     :policy {:outcome :returned :window :matched-local-policy-outcome-window
                              :origin? true :calls 0}
                     :frames {:outcome :returned :window :matched-local-policy-window
                              :origin? true :same-capture? true :claims 0 :events 0}
                     :projection-counts [6 6]
                     :construction-count 2 :recovery-count 1
                     :history-status :observed :same-history? true :same-rows? true
                     :same-policy-events? true :same-preparations? true
                     :retained-records [record]}))]
    (and (subject-matches? binding facts)
         (= #{:source-fingerprint :journals :attempts} (set (keys facts)))
         (= #{accepted rejected} (:journals facts))
         (= expected (:attempts facts)))))

(defn revoked-matches?
  "Both original bindings lose and regain disclosure permission after commitment.
   Denial must not project the outcome; restored permission only reads it."
  [binding facts]
  (let [rejected (journal (command "claim-2" "e-claim-2") "helper-2" :refuse "t2")
        denied {:status 403 :headers {"cache-control" "no-store"
                                      "content-type" "text/plain; charset=utf-8"}
                :body "Command request not admitted."}
        expected (vec
                  (for [[i [mode record]] (map-indexed vector
                                                      (for [mode [:submit :reconcile]
                                                            record [accepted rejected]]
                                                        [mode record]))
                        allowed? [false true]
                        :let [original (:gesso.command/binding record)
                              outcome (get-in record [:gesso.command/outcome :outcome])
                              execution (identity/execution-id
                                         (str "conflict-" (name mode) "-" (resolution/record-id original) "-" allowed?))
                              n (+ 2 i)]]
                    {:mode mode :execution-id execution
                     :revoked-principals (if allowed? #{} #{(:principal original)})
                     :disclosure {:requested original :record record :allowed? allowed?}
                     :disclosure-count (if allowed? 2 1)
                     :response (if allowed?
                                 {:status 200
                                  :settlement {:command-id (:command-id original) :execution-id execution
                                               :resolution (if (= record accepted) :already-incorporated :rejected)
                                               :outcome outcome}
                                  :projection {:status :claimed :helper "helper-1"}}
                                 denied)
                     :policy {:outcome :returned :window :matched-local-policy-outcome-window
                              :origin? true :calls 0}
                     :frames {:outcome :returned :window :matched-local-policy-window
                              :origin? true :same-capture? true :claims 0 :events 0}
                     :projection-counts [n (if allowed? (inc n) n)]
                     :construction-count 2 :recovery-count 1
                     :history-status :observed :same-history? true :same-rows? true
                     :same-policy-events? true :same-preparations? true
                     :retained-records [record]}))]
    (and (subject-matches? binding facts)
         (= #{:source-fingerprint :journals :attempts} (set (keys facts)))
         (= #{accepted rejected} (:journals facts))
         (= expected (:attempts facts)))))
