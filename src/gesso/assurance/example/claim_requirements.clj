(ns gesso.assurance.example.claim-requirements
  "Selected Claim requirement inventory, independent of prepared actions.
   Model declarations supply mapped targets, alternatives and publications;
   the application owns its public surface. Diagnostic only."
  (:require [gesso.assurance.example.claim-settlement :as settlement]
            [gesso.assurance.example.original-rule-requirements :as original-rules]
            [gesso.assurance.subject :as subject]
            [gesso.assurance.transition :as transition]
            [gesso.live.optimistic.execution-preflight :as execution]))

(def application-id :example/two-helper-claim)

(def surface-declaration
  {:operation settlement/operation
   :roles {:browser-role :browser :authority-role :authority}
   :access {:helpers settlement/helpers :reader :fixture/reader}
   :reader {:fragment :request-list :topic :example/request-list :scope "l1" :target-id "request-list-l1"
            :page "/claim-observer" :fragment-route "/fragments/request-list"
            :stream-route "/streams/request-list"
            :static-assets {"/claim-assets/htmx.js" "META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.min.js"
                            "/claim-assets/sse.js" "META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.js"
                            "/claim-assets/runtime.js" :generated-runtime}
            :page-surface {:recovery-notice {:id "claim-recovery-status" :tag :p :role "status" :hidden true}
                           :recovery-control {:id "claim-recover" :tag :button :type "button"}
                           :scripts [{:src "/claim-assets/htmx.js"}
                                     {:src "/claim-assets/sse.js"}
                                     {:src "/claim-assets/runtime.js" :defer true}]}
            :acquisition-policies {:claim-capable :automatic :read-only :explicit-refresh}}
   :route {:method :post :path "/operations/request/claim" :transport :htmx}
   :control {:id "claim-request" :operation settlement/operation
             :arguments settlement/arguments :target-id "request-list-l1"}})

;; Selected claim-capable board sample, not an inventory of all reader states.
(def ^:private required-sampled-affordances #{[:board :request/claim]})

(defn- require! [condition reason]
  (when-not condition
    (throw (ex-info "Invalid selected Claim requirement source."
                    {:error/type ::invalid-source :reason reason}))))

;; Independent selected example requirements. These are not derived from
;; the candidate's target map, outcomes or publication declarations. The
;; model remains the source of the described values; this floor refuses a
;; smaller or differently mapped instance of this fixed example.
(def ^:private required-targets
  {:request/status [:document :requests "r1" :status]
   :request/revision [:document :requests "r1" :revision]
   :assignment/helper [:nullable-document :request_assignments "primary-r1" :helper]
   :membership/one [:document :memberships "helper-1" :active]
   :membership/two [:document :memberships "helper-2" :active]
   :journal/one [:journal-slot "helper-1" :request/claim]
   :journal/two [:journal-slot "helper-2" :request/claim]})

(defn- required-alternative-id [helper branch]
  (keyword (str "fixture.claim." helper) (name branch)))

(def ^:private required-outcomes
  (into {} (for [helper ["helper-1" "helper-2"] branch [:accept :refuse]]
             [(required-alternative-id helper branch)
              {:arguments {:request-id "r1"}
               :outcome (case branch
                          :accept {:outcome :request/claimed :helper helper}
                          :refuse {:outcome :request/not-claimable :reason :already-claimed})}])))

(def ^:private required-publications
  (into {} (for [helper ["helper-1" "helper-2"]
                 branch [:accept :refuse :replay-accepted :replay-rejected]]
             [(required-alternative-id helper branch)
              (when (= :accept branch)
                {:purpose :gesso.live/refresh
                 :contributions [{:target [:document :requests "r1"]
                                  :topic :request :field :request/location-id}
                                 {:target [:document :request_assignments "primary-r1"]
                                  :topic :request-assignment :field :request/location-id}]})])))

(defn- require-mapped-requirements! [model]
  (require! (= required-targets (:target-map model)) :original-target-mismatch)
  (require! (= required-outcomes (:outcome-declarations model)) :original-outcome-mismatch)
  (require! (= required-publications (:publication-derivations model)) :original-publication-mismatch))

(defn describe!
  "Derive the selected original subject without consulting a prepared registry.
   Require the independent selected rule floor before issuing a description,
   including when consumed by browser construction or evidence review."
  [{:keys [catalog target-map outcome-declarations publication-derivations] :as model}]
  (let [{:keys [operation roles access reader route control]} surface-declaration
        alternatives (:declared-operation-ids catalog)
        entries (mapv :id (:operations catalog))
        journal-targets (filter #(= :journal-slot (first %)) (vals target-map))
        row-targets (into #{} (comp (filter #(#{:document :nullable-document} (first %)))
                                    (map #(subvec % 1 3))) (vals target-map))
        publications (mapcat :contributions (vals publication-derivations))
        topics (into #{} (map :topic) publications)
        outcomes (into #{} (map (comp :outcome :outcome val)) outcome-declarations)]
    (require! (= #{:catalog :target-map :outcome-declarations :publication-derivations}
                 (set (keys model))) :invalid-model-owner-input)
    (require! (and (seq alternatives) (= alternatives (set entries))
                   (= (count alternatives) (count entries))
                   (= alternatives (set (keys publication-derivations))))
              :catalog-alternative-inventory-mismatch)
    ;; Validate the original guard/read/assignment/frame declarations before
    ;; deriving any browser or execution assembly. A source fingerprint alone
    ;; is not a check of the guarded relation.
    (doseq [{:keys [id construction]} (:operations catalog)]
      (try
        (transition/build-guarded-replacement! construction)
        (catch clojure.lang.ExceptionInfo e
          (throw (ex-info "Invalid Claim alternative in original model."
                          {:error/type ::invalid-source :reason :invalid-alternative
                           :alternative id :construction-error (ex-data e)} e)))))
    (require! (and (= #{operation} (set (map #(nth % 2) journal-targets)))
                   (= (:helpers access) (set (map second journal-targets)))
                   (= (count (:helpers access)) (count journal-targets)))
              :journal-operation-or-helper-mismatch)
    (require! (and (seq row-targets) (seq topics)
                   (every? #(contains? row-targets (subvec (:target %) 1 3)) publications)
                   (= #{:request/claimed :request/not-claimable} outcomes)
                   (every? alternatives (keys outcome-declarations))
                   (every? #(= (:arguments control) (:arguments %)) (vals outcome-declarations)))
              :mapped-outcome-or-publication-mismatch)
    (original-rules/require-original-rules! application-id catalog)
    (require-mapped-requirements! model)
    (let [requirements {:claim/operation operation :claim/roles roles :claim/access access
                        :claim/alternatives alternatives :claim/protected-rows row-targets
                        :claim/journal-slots (set journal-targets) :claim/outcomes outcome-declarations
                        :claim/reader reader :claim/route route :claim/publication-topics topics
                        :claim/browser-control control}
          identity (subject/describe-subject
                    {:kind :application :id application-id
                     :interface {:version 1 :model model :surface surface-declaration
                                 :required-sampled-affordances required-sampled-affordances}})]
      {:type ::original-requirements :version 1 :application-id application-id
       :source-fingerprint (:fingerprint identity) :requirements requirements
       :required-sampled-affordances required-sampled-affordances
       :authority :none :certificate :not-issued})))

(defn compare-prepared!
  "Recompute original requirements; compare a current execution assembly.
   Missing actions remain required even when a smaller assembly is valid.
   All lanes not observed by this comparison remain explicitly unobserved."
  [model prepared]
  (let [original (describe! model)
        required (:requirements original)
        operation (:claim/operation required)
        current? (execution/execution-assembly? prepared)
        action (when current? (get-in prepared [:server :operations operation]))
        realization (when current? (get-in prepared [:route-assembly :operation-assembly :operations operation]))
        routes (when current? (vals (get-in prepared [:route-assembly :routes])))
        route (:claim/route required)
        matched-route? (some #(and (= operation (:operation %))
                                  (= (:method route) (:method %))
                                  (= (:path route) (:path %))
                                  (= (:transport route) (:required-transport %))) routes)
        check (fn [present? matches?]
                (cond (not current?) :unobserved (not present?) :missing
                      matches? :matched-prepared :else :mismatch))
        dispositions (merge (zipmap (keys required) (repeat :unobserved))
                            {:claim/operation (check (and action realization)
                                                     (= operation (:operation action) (:operation realization)))
                             :claim/roles (check action (= (:claim/roles required)
                                                          (select-keys action [:browser-role :authority-role])))
                             :claim/route (check (some #(= operation (:operation %)) routes) matched-route?)
                             :claim/publication-topics (check action (= (:claim/publication-topics required)
                                                                        (:published-change-topics action)))})]
    (assoc original :prepared-assembly (if current? :current :invalid-or-unavailable)
           :dispositions dispositions
           :missing (into #{} (keep (fn [[id status]] (when (= :missing status) id))) dispositions)
           :status :diagnostic-only)))

(def construction-keys
  #{:claim/operation :claim/roles :claim/route :claim/publication-topics})

(defn construction-observations-match?
  "Recheck paired structural observations against the current original
   inventory, without claiming physical or complete application coverage."
  [model binding facts]
  (let [original (describe! model)
        expected (fn [status missing]
                   (assoc original :prepared-assembly :current :status :diagnostic-only
                          :dispositions (merge (zipmap (keys (:requirements original)) (repeat :unobserved))
                                               (zipmap construction-keys (repeat status)))
                          :missing missing))]
    (and (= #{:accepted :refused :executor-calls} (set (keys facts)))
         (= (:application-id original) (:application-id binding))
         (= (:source-fingerprint original) (:source-fingerprint binding))
         (= 0 (:executor-calls facts))
         (= (expected :matched-prepared #{}) (:accepted facts))
         (= {:error/type :gesso.assurance.example.claim-boot/invalid-boot
             :reason :original-requirements-not-covered
             :requirements-report (expected :missing construction-keys)}
            (:refused facts)))))
