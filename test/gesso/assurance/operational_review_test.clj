(ns gesso.assurance.operational-review-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.reservation-custody-fixture :as custody]
            [gesso.assurance.example.claim-profile-jobs :as strict]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-release-evidence :as release]
            [gesso.assurance.operational-acceptance-jobs :as supplement]
            [gesso.assurance.operational-inventory :as operational]
            [gesso.assurance.operational-review :as review]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.subject :as subject]))

(defn- inputs [] [(profile/describe!) (strict/jobs) (operational/describe!) (supplement/describe!)])
(def request {:profile-id profile/profile-id :artifact-path "target/claim.js"
              :selected-operational-job-ids supplement/required-job-ids})

(defn- source-text [ns]
  (let [stem (-> (str ns) (str/replace "." "/") (str/replace "-" "_"))]
    (some (fn [file] (when (.isFile file) (slurp file)))
          (for [dir ["src" "test" "integration"] ext [".clj" ".cljc" ".cljs"]]
            (io/file dir (str stem ext))))))

(deftest original-floor-and-actual-scheduled-entrypoints
  (let [report (apply review/review! (inputs))
        plan (selection/freeze! request)
        scheduled (:jobs (selection/shard-config! plan "/checkout/gesso"))]
    (is (= :reviewed-floor-matched (:status report)))
    (is (= 12 (count (:required-capabilities report)) (count (:unqualified-capabilities report))))
    (is (= 32 (count (into #{} (mapcat first) (vals review/capabilities)))))
    (is (= 21 (count (:required-controls report))))
    (is (= 10 (count review/negative-boundaries)))
    (is (= 18 (count scheduled)))
    (is (= (into (:required-strict-jobs report) (:required-supplement-jobs report))
           (set (map #(get-in % [:unit :profile-job-id]) scheduled))))
    (is (= :none (:authority report)))
    (is (= :not-performed (:qualification report)))
    ;; Inspect declarations at the reviewed anchors; not a proof that these
    ;; functions enforce every associated duty or that these jobs ran.
    (doseq [[id [_ _ entry]] review/capabilities]
      (let [source (source-text (namespace entry))]
        (is (some? source) (str id))
        (is (and source (str/includes? source (str "(defn " (name entry)))) (str entry))))
    (doseq [{:keys [command unit]} scheduled]
      (let [id (:profile-job-id unit)
            [_ ns kind] (or (review/strict-routes id) (review/supplement-routes id))]
        (if (= :task kind)
          (is (contains? (:tasks (edn/read-string (slurp "bb.edn"))) (symbol (second command))))
          (let [source (source-text ns)]
            (is (some? source) (str ns))
            (is (and source (str/includes? source (case kind :main "(defn -main" :test-namespace "(deftest "))) (str ns))))))))

(deftest reviewed-formal-route-requires-private-scratch
  (let [[p j o s] (inputs)
        id :claim-job/bounded
        command ["clojure" "-J-Djava.io.tmpdir=/tmp" "-M:test:formal" "-n"
                 "gesso.assurance.example.claim-bounded-recife-test"]
        offered (first (filter #(= id (:id %)) j))]
    (is (= command (:command offered)))
    (is (= :reviewed-floor-matched (:status (review/review! p j o s))))
    (doseq [bad [(into [(first command)] (drop 2 command))
                 (assoc command 1 "-J-Djava.io.tmpdir=.")]]
      (let [report (review/review! p (mapv #(if (= id (:id %)) (assoc % :command bad) %) j) o s)]
        (is (= :blocked (:status report)))
        (is (= #{id} (get-in report [:differences :strict :mismatched])))))))

(deftest omissions-cannot-reduce-reviewed-denominator
  (let [[p j o s :as original] (inputs)
        check (fn [bad section id]
                (let [result (apply review/review! bad)]
                  (is (= :blocked (:status result)))
                  (is (= #{id} (get-in result [:differences section :missing])))
                  (is (= (select-keys (apply review/review! original) [:required-capabilities :required-controls :required-strict-jobs :required-supplement-jobs])
                         (select-keys result [:required-capabilities :required-controls :required-strict-jobs :required-supplement-jobs])))))]
    (doseq [id (keys review/capabilities)]
      (check [p j (update o :capabilities dissoc id)
              (-> s (update :required-capabilities disj id) (update :capability-inventory dissoc id))] :capabilities id))
    (doseq [id (keys (:controls p))]
      (check [(update p :controls dissoc id) (mapv #(update % :controls disj id) j) o s] :controls id))
    (doseq [id (keys review/strict-routes)]
      (check [p (filterv #(not= id (:id %)) j) o s] :strict id))
    (doseq [id (keys review/supplement-routes)]
      (check [p j o (update s :jobs dissoc id)] :supplement id))
    (doseq [id (keys review/negative-boundaries)]
      (is (= #{id} (get-in (review/review! (assoc-in p [:controls id :kind] :positive) j o s)
                           [:differences :controls :mismatched]))))
    (is (= #{:operational-job/claim-browser}
           (get-in (review/review! p j o (update-in s [:jobs :operational-job/claim-browser :reports] dissoc :unresolved-reload))
                   [:differences :supplement :mismatched])))
    (doseq [[id role] [[:operational-job/claim-acquisition :interrupted-publication]
                       [:operational-job/claim-recovery :concurrent-recovery]]]
      (is (= #{id} (get-in (review/review! p j o (update-in s [:jobs id :reports] dissoc role))
                            [:differences :supplement :mismatched]))))
    (is (= #{:claim-job/browser-framework}
           (get-in (review/review! p (mapv #(if (= :claim-job/browser-framework (:id %)) (assoc % :command ["true"]) %) j) o s)
                   [:differences :strict :mismatched])))
    ;; Coordinated source and crosswalk deletion remains an error in the
    ;; actual selection path, not only a detached comparison.
    (let [id :operational/envelope]
      (with-redefs [operational/describe! (constantly (update o :capabilities dissoc id))
                    supplement/describe! (constantly (-> s (update :required-capabilities disj id)
                                                         (update :capability-inventory dissoc id)))]
        (let [error (try (selection/freeze! request) nil (catch clojure.lang.ExceptionInfo e (ex-data e)))]
          (is (= ::review/inventory-drift (:error/type error)))
          (is (= #{id} (get-in error [:report :differences :capabilities :missing]))))))))

(deftest reduced-reservation-report-cannot-be-frozen-as-current
  (let [[p j o s] (inputs)
        id :operational-job/reservation-installed
        path [:jobs id :reports :lifecycle]
        fingerprint (get-in s (conj path :writer :source-fingerprint))
        check (fn [bad]
                (let [report (review/review! p j o bad)]
                  (is (= :blocked (:status report)))
                  (is (= #{id} (get-in report [:differences :supplement :mismatched])))
                  (is (= (:required-supplement-jobs (review/review! p j o s))
                         (:required-supplement-jobs report)))))]
    (doseq [role [:writer :acquisition :unmediated-controls :owned :restart :provisioned]]
      (check (update-in s path dissoc role)))
    (doseq [leaf [[:writer :required-writers] [:acquisition :observed-denials]
                  [:unmediated-controls :same-transaction-unmatched-rows]
                  [:owned :frontier-unchanged?] [:restart :raw-bypass :unexplained-count]
                  [:restart :activation :open-count] [:provisioned :custody :native-observations]
                  [:provisioned :successor :predecessor-captures-excluded?]
                  [:provisioned :lifetime]
                  [:provisioned :lifetime :retained-substitution :log]]]
      (check (update-in s (into path (butlast leaf)) dissoc (last leaf))))
    (doseq [[leaf value] [[[:writer :complete-writer-coverage] :established]
                          [[:restart :activation :http-status] 200]
                          [[:provisioned :custody :native-observations] :qualified]
                          [[:acquisition :source-fingerprint] (str fingerprint "-foreign")]]]
      (check (assoc-in s (into path leaf) value)))
    ;; A current producer offering the old two-role contract cannot freeze
    ;; even with a recomputed fingerprint and unchanged job IDs and route.
    (let [reduced (update-in (dissoc s :fingerprint) path select-keys [:writer :acquisition])
          reduced (assoc reduced :fingerprint
                         (:fingerprint (subject/describe-subject
                                        {:kind :application :id :operational-profile/selected-jobs-v1
                                         :interface reduced})))]
      (is (not= (:fingerprint s) (:fingerprint reduced)))
      (with-redefs [supplement/describe! (constantly reduced)]
        (let [error (try (selection/freeze! request) nil
                         (catch clojure.lang.ExceptionInfo e (ex-data e)))]
          (is (= ::review/inventory-drift (:error/type error)))
          (is (= #{id} (get-in error [:report :differences :supplement :mismatched]))))))))

(deftest selected-release-gates-cannot-be-rebuilt-without-refusal
  (let [specs @#'release/specifications
        gate-ids (into #{} (map first) (mapcat val review/release-gates))]
    (is (= 5 (count gate-ids)))
    (is (= gate-ids (:gates (#'release/inventory))))
    (doseq [[phase rows] specs row rows]
      (with-redefs-fn {#'release/specifications (assoc specs phase (filterv #(not= row %) rows))}
        (fn []
          (let [error (try (#'release/inventory) nil (catch clojure.lang.ExceptionInfo e (ex-data e)))]
            (is (= ::review/inventory-drift (:error/type error)))
            (is (= review/release-gates (:required error)))))))
    (with-redefs-fn {#'release/specifications (assoc-in specs [:completion 1 4] nil)}
      #(is (thrown? clojure.lang.ExceptionInfo (#'release/inventory))))))

(deftest provisioned-lifetime-observations-must-correlate
  (let [ids {:root [1 2] :log [1 3] :storage [1 4]}
        config {:source-id "reservation" :local-custody {:directory-identities ids}}
        predecessor {:status :matched-local-store-owner :source-id "reservation"
                     :directory-identities ids :generation "old"
                     :manifest {:manifest-envelope :matched :manifest-tx-id 10}}
        successor (assoc predecessor :generation "new")
        substitutions (zipmap [:log :storage]
                              (repeat {:distinct-directory? true :reason :local-custody-directory-identity-mismatch
                                       :provider-starts 0 :rollback :drained}))
        report #(custody/lifetime-report config %1 %2 %3 substitutions)
        required (get-in (supplement/describe!) [:jobs :operational-job/reservation-installed :reports :lifecycle :provisioned :lifetime])]
    (is (= required (report predecessor successor successor)))
    (doseq [bad [(report predecessor predecessor predecessor)
                 (report predecessor successor (assoc successor :generation "foreign"))
                 (report predecessor (assoc-in successor [:directory-identities :log] [1 9]) successor)
                 (report predecessor successor (assoc-in successor [:manifest :manifest-tx-id] 11))
                 (report predecessor successor (assoc successor :status :retired))
                 (report (assoc predecessor :source-id "foreign") successor successor)
                 (update required :retained-substitution dissoc :storage)
                 (assoc-in required [:retained-substitution :log :provider-starts] 1)]]
      (is (not (supplement/report-matches? required bad))))))

(deftest original-capability-job-relevance-is-independently-reviewed
  (let [[p j o s] (inputs)
        required (:capability-inventory s)
        job :operational-job/claim-orders
        error-data (fn [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))]
    (is (= :reviewed-floor-matched (:status (review/review! p j o s))))
    ;; Keep every scheduled job, control and original capability intact.
    (doseq [[id row] required]
      (let [jobs (:jobs row)
            changed (if (seq jobs) (disj jobs (first (sort jobs))) #{job})
            report (review/review! p j o (assoc-in s [:capability-inventory id :jobs] changed))]
        (is (= :blocked (:status report)) (str id))
        (is (false? (:crosswalk-current? report)) (str id))
        (is (= #{id} (get-in report [:differences :capability-jobs :mismatched])) (str id))
        (is (= (:required-supplement-jobs (review/review! p j o s))
               (:required-supplement-jobs report)))))
    ;; Rebuild the actual producer's fingerprint, without changing its job inventory.
    (let [links @#'supplement/capability-links
          forged (assoc-in (assoc-in links [:operational/envelope :jobs] #{job})
                          [:operational/envelope :selected] "Unrelated claim-order observation.")
          binding {:run-fingerprint "fixture"}
          origin "fixture-origin"
          observation {:job-id job :binding binding}
          candidate {:binding binding
                     :execution-summary {:combined-selected {:required-supplement-jobs #{job}}}}
          markers {"operational-job-claim-orders" [observation]}
          offered {[:packet 60] {:origin origin :observation observation}}
          assess #(requirements/assess-submission! candidate origin markers offered)]
      (is (= :unrelated-job (get-in (assess) [:observation-dispositions [:packet 60]])))
      (with-redefs-fn {#'supplement/capability-links forged}
        (fn []
          (is (not= (:fingerprint s) (:fingerprint (supplement/describe!))))
          (doseq [consume [#(selection/freeze! request) assess]]
            (let [error (error-data consume)]
              (is (= ::review/inventory-drift (:error/type error)))
              (is (= #{:operational/envelope}
                     (get-in error [:report :differences :capability-jobs :mismatched])))))))
      (is (= :unrelated-job (get-in (assess) [:observation-dispositions [:packet 60]]))))))

(deftest original-framework-inventory-cannot-be-replaced-by-a-self-consistent-description
  (let [[p j original s] (inputs)
        path [:capabilities :operational/rules]
        change (fn [k v] (assoc-in original (conj path k) v))
        reidentify (fn [o]
                     (assoc o :fingerprint (:fingerprint (subject/describe-subject
                                                         {:kind :application :id (:profile-id o)
                                                          :interface (select-keys o [:profile-id :version :capabilities :scope])}))))]
    (is (true? (:inventory-current? (review/review! p j original s))))
    (doseq [changed [(change :source "gesso/assurance/opaque.clj")
                     (change :negative "Accept everything.")
                     (change :positive "Unrelated success.")
                     (change :limit "No limits.")]]
      (let [o (reidentify changed)
            supp (-> s (assoc :operational-fingerprint (:fingerprint o))
                     (assoc-in [:capability-inventory :operational/rules :original] (get-in o path)))
            result (review/review! p j o supp)]
        (is (false? (:inventory-current? result)))
        (is (= :blocked (:status result)))))
    (is (= :blocked (:status (review/review! p j original (assoc s :operational-fingerprint "foreign")))))))
