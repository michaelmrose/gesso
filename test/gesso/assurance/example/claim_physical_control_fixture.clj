(ns gesso.assurance.example.claim-physical-control-fixture
  "Exercise the collector with real physical observations and fixture receipts."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [is]]
            [gesso.assurance.example.claim-physical-observation :as physical]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-report :as report]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]))

(defn verify! [facts]
  (let [job-id :claim-job/physical
        root "/checkout/gesso"
        r (run/bind-run! (selection/freeze! {:profile-id profile/profile-id
                                             :selected-job-ids #{job-id}})
                         "00000000-0000-0000-0000-000000000001"
                         (apply str (repeat 40 "a")) (run/environment))
        inventory (-> (run/shard-config! r root) (dissoc :version) (update :jobs #(vec (sort-by :id %))))
        m (assoc inventory :format :shard/jobs :version 1 :inventory-sha256 (#'run/inventory-sha256 inventory))
        j (first (:jobs m)) job (:id j)
        context {:binding (:binding r) :job-id job-id}
        rows (mapv (fn [id boundary outcome]
                     (controls/observation context job-id id boundary outcome facts))
                   physical/control-ids
                   [:boundary/http-admission :boundary/http-admission :boundary/live-acquisition]
                   [:accepted :refused :refused])
        corr (fn [exit]
               (run/correlate! r root m
                 [{:format :shard/job-result :version 1 :id job :runtime (:runtime j)
                   :inventory-sha256 (:inventory-sha256 m) :status (if (zero? exit) :passed :failed)
                   :exit-code exit :log (str "logs/" job ".log")}]
                 {job [{:format :gesso.assurance/job-exit :version 1 :binding (:binding r)
                        :job-id job-id :shard-job-id job :exit-code exit}]}))
        evaluate (fn [observations exit] (report/report! r (corr exit) {job observations}))
        statuses (fn [e] (mapv #(get-in e [:gates % :status]) physical/control-ids))
        valid (evaluate rows 0)]
    (is (= rows (edn/read-string (pr-str rows))))
    (is (= [:passed :passed :passed] (statuses valid)))
    (is (every? #(= :tested (get-in valid [:gates % :evidence-class])) physical/control-ids))
    (is (= 21 (count (:required-gates valid))))
    (is (= :blocked (:status valid)))
    (is (= :none (:release-authority valid)))
    (is (= [:incomplete :incomplete :incomplete] (statuses (evaluate [] 0))))
    (is (= [:passed :incomplete :passed] (statuses (evaluate [(first rows) (peek rows)] 0))))
    (is (= [:failed :failed :failed] (statuses (evaluate rows 1))))
    (doseq [f [#(assoc-in % [:construction :source-fingerprint] "stale")
               #(update-in % [:construction :requirements] dissoc :claim/access)
               #(assoc-in % [:command :status] 403)
               #(assoc-in % [:command :auth :principal-id] :fixture/reader)
               #(assoc-in % [:command :journal-principal] "other")
               #(assoc-in % [:command :settlement-command-id] "crossed")
               #(assoc-in % [:command :journal-arguments :request-id] "other")
               #(assoc-in % [:command :requests 0 :revision] 2)
               #(assoc-in % [:reader-write :auth :status] :anonymous)
               #(assoc-in % [:reader-write :status] 200)
               #(assoc-in % [:reader-write :same-state?] false)
               #(assoc-in % [:reader-write :after :journals] 1)
               #(assoc-in % [:wrong-scope :scope] "l1")
               #(assoc-in % [:wrong-scope :subscriptions-after] 1)
               #(assoc-in % [:wrong-scope :read-count-unchanged?] false)
               #(assoc-in % [:wrong-scope :allowed-status] 403)]]
      (is (= [:failed :failed :failed]
             (statuses (evaluate (mapv #(update % :facts f) rows) 0)))))
    (is (= [:failed :failed :failed]
           (statuses (evaluate (assoc-in rows [1 :facts :reader-write :status] 200) 0))))
    (is (= [:passed :passed :failed]
           (statuses (evaluate (assoc-in rows [2 :boundary] :boundary/http-admission) 0))))
    (doseq [bad [(assoc-in rows [0 :binding :run-id] "stale")
                 (assoc-in rows [0 :job-id] :claim-job/startup)
                 (conj rows (first rows))]]
      (is (thrown? clojure.lang.ExceptionInfo (evaluate bad 0))))))
