(ns gesso.assurance.example.claim-browser-matrix-observation
  "Selected browser matrix evidence. Browser and fixture observers are trusted."
  (:require [clojure.string :as str]
            [gesso.assurance.example.claim-command-observation :as command]
            [gesso.assurance.example.claim-reader-observation :as reader-observation]
            [gesso.assurance.example.claim-startup-observation :as startup]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression-http]))

(def control-ids [:claim-control/strict-browser-settlement :claim-control/explicit-refresh
                  :claim-control/wrong-target])

(defn outcome [id]
  (if (= :claim-control/wrong-target id) :refused :accepted))

(def wrong-target "request-list-l2")

(defn wrong-body! [target body]
  (let [original (str "<section id=\"" target "\">")]
    (when-not (and (string? body) (str/starts-with? body original)
                   (not= target wrong-target))
      (throw (ex-info "Expected original Claim fragment root" {:target target})))
    (str/replace-first body original (str "<section id=\"" wrong-target "\">"))))

(defn- refusal-matches? [target reader carried]
  (let [{:keys [source-body response-body source-status response-status method header
                observed-target swap preserved? counts] :as refusal} (:wrong-target reader)
        rejected (progression-http/decode-request-progression header)]
    (and (= #{:source-body :response-body :source-status :response-status :method :header
              :observed-target :swap :preserved? :counts} (set (keys refusal)))
         (= 200 source-status response-status) (= "GET" method)
         (= wrong-target observed-target)
         (= response-body (wrong-body! target source-body))
         (str/includes? source-body "data-field=\"status\">claimed<")
         (str/includes? source-body "data-field=\"helper\">helper-1<")
         (str/includes? source-body reader-observation/local-controls-html)
         (= {:target target :response-target wrong-target :should-swap false :prevented true} swap)
         (true? preserved?) (= [1 1 1] counts)
         (some? rejected) (progression/covers? carried rejected)
         (every? #(progression/covers? rejected (progression/wire->requirement (:progression %)))
                 (:notices reader)))))

(def boundaries
  [:chromium-launch [:page-ready "helper-1"] [:page-ready "helper-2"]
   [:page-ready "reader"] :three-subscriptions :competing-settlements
   :worker-acknowledgment :reader-advisory :reader-wrong-target-refused :reader-refresh-adopted :reader-second-refresh-adopted
   :reader-obsolete-target-refused :reader-current-refresh-adopted])

(defn- second-notice-matches? [state facts]
  (let [{:keys [emitted notice header]} facts
        required (progression/wire->requirement emitted)
        carried (progression-http/decode-request-progression header)]
    (and (= #{:emitted :notice :header :probe-counts :counts-before :counts-after
              :preserved? :local-before :local-after} (set (keys facts)))
         (= [0 1] (:probe-counts facts))
         (= [2 2] (:counts-before facts) (:counts-after facts))
         (true? (:preserved? facts))
         (= state (:local-before facts) (:local-after facts))
         (= {:topic :example/request-list :id "l1" :change/kind :claim-observation/continuity-probe}
            (select-keys (:invalidation notice) [:topic :id :change/kind]))
         (= emitted (:progression notice) (get-in notice [:invalidation :progression]))
         (some? carried) (progression/covers? carried required))))

(defn- continuity-matches? [target facts]
  (let [first-state {:selected "r1" :note "first local note" :focus "claim-local-note"
                     :selection [1 5 "forward"] :scroll 48}
        second-state {:selected "r1" :note "second local note" :focus "claim-local-note"
                      :selection [2 7 "backward"] :scroll 96}
        swap (fn [state count]
               {:before state :after state :method "GET" :status 200 :counts [count count]
                :stable-root? true :stable-refresh? true :replaced-target? true
             :stable-invalidation? true :replaced-controls? true
             :request-owners [{:owner-matches? true :target-matches? true}]
                :trigger "gesso:live-refresh"
                :captures [{:count 3 :target-matches? true}]
                :restores [{:count 3 :target-matches? true}]
                :canonical {:target target :status "claimed" :helper "helper-1" :claim-control-count 0}})]
    (and (= {:before-competition first-state :after-advisory first-state
             :swaps [(swap first-state 2) (swap second-state 3)]}
            (dissoc facts :second-notice))
         (second-notice-matches? second-state (:second-notice facts)))))

(defn held-response-matches?
  "Require a completed upstream response before target replacement, with
   neither delivery nor lifecycle effects until the original bytes are released."
  [{:keys [status response-body held-response]}]
  (let [cut {:counts [4 3] :original-current? true :xhr-bound? true
             :xhr-status 0 :before-swaps 0 :after-swaps 0 :terminal-events 0}]
    (= {:status 200 :body response-body :same-bytes? true
        :before-replacement cut :before-delivery (assoc cut :original-current? false)}
       (when (and (= 200 status) (string? response-body) (seq response-body))
         held-response))))

(defn- obsolete-acquisition-matches? [target reader]
  (let [{:keys [refused current]} (:obsolete-acquisition reader)
        canonical {:target target :status "claimed" :helper "helper-1"}
        state {:selected "r1" :note "second local note" :focus "claim-local-note"
               :selection [2 7 "backward"] :scroll 96}
        body (get-in reader [:wrong-target :source-body])]
    (and (= #{:refused :current} (set (keys (:obsolete-acquisition reader))))
         (= {:method "GET" :status 200 :response-body body
             :before canonical :after canonical :counts [4 4]
             :local-before state :local-after state
             :bound-original? true :replacement-before-response? true
             :original-unchanged? true :replacement-unchanged? true
             :stable-root? true :stable-refresh? true
             :swap [{:bound-target? true :should-swap false :prevented true}]
             :after-swaps 0 :terminal-events 1 :continuity-counts [0 0]}
            (dissoc refused :held-response))
         (held-response-matches? refused)
         (= {:before state :after state :method "GET" :status 200 :counts [5 5]
             :stable-root? true :stable-refresh? true :replaced-target? true
             :stable-invalidation? true :replaced-controls? true
             :request-owners [{:owner-matches? true :target-matches? true}]
             :trigger "gesso:live-refresh"
             :captures [{:count 3 :target-matches? true}]
             :restores [{:count 3 :target-matches? true}]
             :canonical (assoc canonical :claim-control-count 0)
             :response-body body :replaced-current? true}
            current))))

(defn race-posts-match?
  "Require one outgoing Claim and one response per initiating page, with
   the same command identities as the ordered physical race."
  [commands posts]
  (and (vector? commands) (= 2 (count commands))
       (= (into {} (map (fn [helper command]
                          [helper {:posts [command] :responses 1}])
                        ["helper-1" "helper-2"] commands))
          posts)))

(defn reader-progression-matches?
  "Compare the five selected physical exchanges with their actual request and
   response carriers and tab-local retention. The independent DOM observations
   still decide whether each replacement was admitted or refused."
  [target {:keys [header wrong-target continuity progression-trace]}]
  (try
    (let [{:keys [initial steps]} progression-trace
          floor (progression-http/decode-initial-document target initial)
          outcomes [:refused :adopted :adopted :refused :adopted]]
      (and (= #{:initial :steps} (set (keys progression-trace)))
           (vector? steps) (= 5 (count steps))
           (= (:header wrong-target) (:request (nth steps 0)))
           (= header (:request (nth steps 1)))
           (= (get-in continuity [:second-notice :header]) (:request (nth steps 2)))
           (loop [previous nil remaining steps dispositions outcomes]
             (if-let [{:keys [request response before after] :as step} (first remaining)]
               (let [minimum (progression-http/decode-request-progression request)
                     witness (progression-http/decode-response-witness response)
                     retained (progression-http/decode-request-progression after)
                     prior (progression-http/decode-request-progression before)]
                 (and (= #{:request :response :before :after} (set (keys step)))
                      (= previous prior)
                      (some? minimum)
                      (progression/covers? minimum (or previous floor))
                      (progression-http/response-witness-matches? witness target minimum)
                      (= retained (if (= :adopted (first dispositions))
                                    (progression/requirement (:basis witness))
                                    prior))
                      (recur retained (next remaining) (next dispositions))))
               (empty? dispositions)))))
    (catch Exception _ false)))

(defn matches? [binding facts]
  (try
    (let [{:keys [startup matrix race reader]} facts
          original (requirements/describe! (model/model-source))
          required (:requirements original)
          surface (:claim/reader required)
          target (:target-id surface)
          {:keys [notices header]} reader
          carried (progression-http/decode-request-progression header)]
      (and (= #{:startup :matrix :race :reader} (set (keys facts)))
           (startup/matches? binding startup)
           (= {:completed boundaries :first-missing-observation nil} (dissoc matrix :race-posts))
           (race-posts-match? (:commands race) (:race-posts matrix))
           (command/browser-race-matches? binding race)
           (= #{:notices :header :requests-before :responses-before :advisory-preserved? :requests-after :responses-after
                :method :status :before :after :stable-root? :stable-refresh? :replaced-target? :wrong-target :continuity
                :obsolete-acquisition :progression-trace} (set (keys reader)))
           (= {:target target :status "open" :helper "unassigned"} (:before reader))
           (= {:target target :status "claimed" :helper "helper-1" :claim-control-count 0} (:after reader))
           (= 0 (:requests-before reader) (:responses-before reader))
           (true? (:advisory-preserved? reader))
           (= 2 (:requests-after reader) (:responses-after reader))
           (refusal-matches? target reader carried)
           (continuity-matches? target (:continuity reader))
           (obsolete-acquisition-matches? target reader)
           (reader-progression-matches? target reader)
           (= "GET" (:method reader)) (= 200 (:status reader))
           (every? true? (map reader [:stable-root? :stable-refresh? :replaced-target?]))
           (vector? notices) (seq notices)
           (every? (fn [event]
                     (and (= {:topic (:topic surface) :id (:scope surface)}
                             (select-keys (:invalidation event) [:topic :id]))
                          (= (:progression event) (get-in event [:invalidation :progression]))
                          (progression/covers? carried (progression/wire->requirement (:progression event))))) notices)))
    (catch Exception _ false)))
