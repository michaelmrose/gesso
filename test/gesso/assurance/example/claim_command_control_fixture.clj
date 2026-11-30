(ns gesso.assurance.example.claim-command-control-fixture
  "Correlate actual command observations with synthetic job receipts."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [is]]
            [gesso.assurance.example.claim-command-observation :as command]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-report :as report]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]))

(defn verify! [facts race?]
  (let [job-id :claim-job/commands
        root "/checkout/gesso"
        r (run/bind-run! (selection/freeze! {:profile-id profile/profile-id :selected-job-ids #{job-id}})
                         "00000000-0000-0000-0000-000000000001"
                         (apply str (repeat 40 "a")) (run/environment))
        inventory (-> (run/shard-config! r root) (dissoc :version) (update :jobs #(vec (sort-by :id %))))
        m (assoc inventory :format :shard/jobs :version 1 :inventory-sha256 (#'run/inventory-sha256 inventory))
        j (first (:jobs m)) job (:id j)
        ids (if race? command/race-controls [command/recovery-control])
        rows (mapv (fn [id outcome]
                     (controls/observation {:binding (:binding r) :job-id job-id} job-id id
                                           (if race? :boundary/transaction :boundary/command-admission) outcome facts))
                   ids (if race? [:accepted :refused] [:accepted]))
        corr (fn [exit]
               (run/correlate! r root m
                 [{:format :shard/job-result :version 1 :id job :runtime (:runtime j)
                   :inventory-sha256 (:inventory-sha256 m) :status (if (zero? exit) :passed :failed)
                   :exit-code exit :log (str "logs/" job ".log")}]
                 {job [{:format :gesso.assurance/job-exit :version 1 :binding (:binding r)
                        :job-id job-id :shard-job-id job :exit-code exit}]}))
        evaluate (fn [observations exit] (report/report! r (corr exit) {job observations}))
        statuses (fn [e] (mapv #(get-in e [:gates % :status]) ids))
        all #(vec (repeat (count ids) %))
        valid (evaluate rows 0)]
    (is (= rows (edn/read-string (pr-str rows))))
    (is (= (all :passed) (statuses valid)) (pr-str facts))
    (is (= 21 (count (:required-gates valid))))
    (is (= :blocked (:status valid)))
    (is (= :none (:release-authority valid)))
    (is (= (all :incomplete) (statuses (evaluate [] 0))))
    (is (= (all :failed) (statuses (evaluate rows 1))))
    (doseq [f (concat [#(assoc % :source-fingerprint "stale")
                       #(assoc % :history-prefix? false)
                       #(assoc % :action-matches? false)
                       #(assoc % :journals #{})
                       #(assoc-in % [:requests 0 :revision] 2)
                       #(assoc-in % [:settlements 0 :command-id] :crossed)
                       #(assoc-in % [:transactions 0 :committed] false)
                       #(assoc-in % [:transactions 0 :assignments] [])]
                      (if race?
                        [#(assoc-in % [:transactions 1 :committed] true)
                         #(assoc-in % [:transactions 2 :requests] (:requests %))
                         #(assoc-in % [:transactions 2 :tx-id] (get-in % [:transactions 0 :tx-id]))]
                        [#(assoc-in % [:cancellation :cancel-return] false)
                         #(assoc-in % [:recovery-cut :same-history?] false)
                         #(assoc-in % [:recovery-cut :invocation-count] 2)
                         #(assoc-in % [:recovery-command :execution-id] (get-in % [:commands 0 :execution-id]))]))]
      (is (= (all :failed) (statuses (evaluate (mapv #(update % :facts f) rows) 0)))))
    (when race?
      (is (= [:passed :incomplete] (statuses (evaluate [(first rows)] 0))))
      (is (= [:failed :failed] (statuses (evaluate (assoc-in rows [1 :facts :history-prefix?] false) 0)))))
    (doseq [bad [(assoc-in rows [0 :binding :run-id] "stale")
                 (assoc-in rows [0 :job-id] :claim-job/startup)
                 (conj rows (first rows))]]
      (is (thrown? clojure.lang.ExceptionInfo (evaluate bad 0))))
    (when (= (all :passed) (statuses valid))
      (doseq [row rows]
        (controls/emit! job-id (:control-id row) (:boundary row) (:outcome row) facts)))))
