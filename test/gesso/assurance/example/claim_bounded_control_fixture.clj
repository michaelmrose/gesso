(ns gesso.assurance.example.claim-bounded-control-fixture
  "Exercise the collector with actual Recife facts and synthetic job receipts."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [is]]
            [gesso.assurance.example.claim-bounded-observation :as observation]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-report :as report]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]))

(defn verify-bounded-controls! [facts]
  (let [job-id :claim-job/bounded
        root "/checkout/gesso"
        r (run/bind-run! (selection/freeze! {:profile-id profile/profile-id :selected-job-ids #{job-id}})
                         "00000000-0000-0000-0000-000000000001"
                         (apply str (repeat 40 "a")) (run/environment))
        inventory (-> (run/shard-config! r root) (dissoc :version) (update :jobs #(vec (sort-by :id %))))
        m (assoc inventory :format :shard/jobs :version 1 :inventory-sha256 (#'run/inventory-sha256 inventory))
        j (first (:jobs m)) job (:id j)
        rows (mapv (fn [id outcome]
                     (controls/observation {:binding (:binding r) :job-id job-id} job-id id
                                           :boundary/model-checker outcome facts))
                   observation/control-ids [:accepted :refused])
        corr (fn [exit]
               (run/correlate! r root m
                 [{:format :shard/job-result :version 1 :id job :runtime (:runtime j)
                   :inventory-sha256 (:inventory-sha256 m) :status (if (zero? exit) :passed :failed)
                   :exit-code exit :log (str "logs/" job ".log")}]
                 {job [{:format :gesso.assurance/job-exit :version 1 :binding (:binding r)
                        :job-id job-id :shard-job-id job :exit-code exit}]}))
        evaluate (fn [rs exit] (report/report! r (corr exit) {job rs}))
        statuses (fn [e] (mapv #(get-in e [:gates % :status]) observation/control-ids))
        valid (evaluate rows 0)]
    (is (= rows (edn/read-string (pr-str rows))))
    (is (= [:passed :passed] (statuses valid)))
    (is (every? #(= :tested (get-in valid [:gates % :evidence-class])) observation/control-ids))
    (is (= 21 (count (:required-gates valid))))
    (is (= :blocked (:status valid)))
    (is (= :none (:release-authority valid)))
    (is (= [:incomplete :incomplete] (statuses (evaluate [] 0))))
    (is (= [:passed :incomplete] (statuses (evaluate [(first rows)] 0))))
    (is (= [:failed :failed] (statuses (evaluate rows 1))))
    (doseq [f [#(assoc % :source-fingerprint "stale")
               #(assoc-in % [:original :depth] 1)
               #(update-in % [:original :operation-ids] pop)
               #(assoc-in % [:mutant :catalog-fingerprint] (get-in % [:original :catalog-fingerprint]))
               #(assoc-in % [:mutant :state-domains :request/revision] [0])
               #(assoc-in % [:good :trace] :error)
               #(assoc-in % [:good :trace-info] {:error :timeout})
               #(assoc-in % [:good :distinct-states] 0)
               #(assoc-in % [:bad :violation :name] :other)
               #(assoc-in % [:bad :modes] #{:original})
               #(assoc % :paths [[] (peek (:paths %))])
               #(assoc % :paths [[] [999]])
               #(assoc % :paths [[] [nil]])
               #(assoc-in % [:replay 1 :source-coordinate] [:other])
               #(assoc-in % [:replay 1 :transition-fingerprint] "stale")
               #(assoc-in % [:replay 1 :violated] #{})
               #(assoc-in % [:replay 1 :after :journal/two] :rejected)]]
      (is (= [:failed :failed] (statuses (evaluate (mapv #(update % :facts f) rows) 0)))))
    (is (= [:failed :failed] (statuses (evaluate (assoc-in rows [1 :facts :good :distinct-states] 0) 0))))
    (is (= [:passed :failed] (statuses (evaluate (assoc-in rows [1 :boundary] :boundary/static-checker) 0))))
    (doseq [bad [(assoc-in rows [0 :binding :run-id] "stale")
                 (assoc-in rows [0 :job-id] :claim-job/startup)
                 (conj rows (first rows))]]
      (is (thrown? clojure.lang.ExceptionInfo (evaluate bad 0))))))
