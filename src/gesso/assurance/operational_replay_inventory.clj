(ns gesso.assurance.operational-replay-inventory
  "Selected trusted HTTP replay samples, not authenticated evidence or authority."
  (:require [clojure.set :as set]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.choreo.identity :as identity]
            [gesso.model.command-resolution :as resolution]))

(defn- binding-of [command principal]
  (resolution/require-binding
   (assoc (select-keys command [:command-id :operation :arguments]) :principal principal)))

(defn- matched-replay [original fingerprint required route sample]
  (try
    (let [{:keys [source-fingerprint original-command command principal
                  record-before record-after history-before history-after
                  invocations-before invocations-after projections response]} sample
          binding (binding-of command principal)
          helper (identity/raw-value principal)
          record (resolution/require-record record-before)
          outcome (:gesso.command/outcome record)
          accepted? (= :request/claimed (:outcome outcome))
          branch (if accepted? :accept :refuse)
          alternative (model/alternative-id helper (if accepted? :replay-accepted :replay-rejected))
          declaration (get-in original [:outcome-declarations (model/alternative-id helper branch)])
          invocation (assoc binding :execution-id (:execution-id original-command)
                            :observed-basis (:observed-basis original-command))
          execution (:execution-id command)
          settled (:settlement response)]
      (when (and (= fingerprint source-fingerprint)
                 (contains? required alternative)
                 (= declaration {:arguments (:arguments binding) :outcome outcome})
                 (= binding (binding-of original-command principal) (:gesso.command/binding record))
                 (identity/execution-id? execution)
                 (identity/execution-id? (:execution-id original-command))
                 (not= execution (:execution-id original-command))
                 (= [record] record-after)
                 (= :observed (:status history-before) (:status history-after))
                 (= coverage/processed-retained-clocked-inputs-profile
                    (:processed-retained-clocked-inputs-profile history-before))
                 (vector? (:clocked-replay-inputs history-before))
                 (= history-before history-after)
                 (vector? invocations-before)
                 (= invocations-before invocations-after)
                 (= [invocation] (filterv #(= (:command-id binding) (:command-id %)) invocations-before))
                 (= [{:command-id (:command-id command) :execution-id execution
                      :status :replay :outcome outcome}] projections)
                 (= route (:route response)) (= 200 (:http-status response))
                 (= (:command-id command) (:command-id settled))
                 (= execution (:execution-id settled))
                 (= (:outcome outcome) (:outcome settled))
                 (= (if accepted? :already-incorporated :rejected) (:resolution settled)))
        alternative))
    (catch clojure.lang.ExceptionInfo _ nil)))

(defn compare-replays!
  "Caller supplies actual same-host serial observations. No generation proof,
   provider call exclusion or fragment/SSE dispatch follows from these samples."
  [samples]
  (when-not (and (vector? samples) (every? map? samples))
    (throw (ex-info "Expected a vector of replay observation maps." {:error/type ::invalid-samples})))
  (let [original (model/model-source)
        {:keys [application-id source-fingerprint requirements]} (requirements/describe! original)
        required (into #{} (keep (fn [{:keys [id construction]}]
                                  (when (empty? (:writes construction)) id)))
                       (get-in original [:catalog :operations]))
        route (select-keys (:claim/route requirements) [:method :path])
        reader (:claim/reader requirements)
        command-route [application-id :command-route (:claim/operation requirements)]
        routes #{command-route [application-id :fragment-route (:fragment reader)]
                 [application-id :stream-route (:fragment reader)]}
        executions (frequencies (map #(get-in % [:command :execution-id]) samples))
        matches (mapv (fn [sample]
                        (when (= 1 (get executions (get-in sample [:command :execution-id])))
                          (matched-replay original source-fingerprint required route sample))) samples)
        observed (into #{} (remove nil?) matches)
        dispatch (if (seq observed) #{command-route} #{})]
    {:scope :selected-claim-replay-observation-comparison
     :source-fingerprint source-fingerprint
     :required-read-only required :observed-read-only observed
     :unobserved-read-only (set/difference required observed)
     :unmatched-sample-indices (into #{} (keep-indexed #(when (nil? %2) %1)) matches)
     :observed-dispatch dispatch :unobserved-dispatch (set/difference routes dispatch)
     :observer-premise :trusted-same-host-sample
     :generation-correspondence :not-established :physical-refinement :not-established
     :authority :none :certificate :not-issued}))
