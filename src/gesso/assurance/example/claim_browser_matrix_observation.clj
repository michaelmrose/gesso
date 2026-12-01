(ns gesso.assurance.example.claim-browser-matrix-observation
  "Selected browser matrix evidence. Browser and fixture observers are trusted."
  (:require [clojure.string :as str]
            [gesso.assurance.example.claim-command-observation :as command]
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
         (= {:target target :response-target wrong-target :should-swap false :prevented true} swap)
         (true? preserved?) (= [1 1 1] counts)
         (some? rejected) (progression/covers? carried rejected)
         (every? #(progression/covers? rejected (progression/wire->requirement (:progression %)))
                 (:notices reader)))))

(def boundaries
  [:chromium-launch [:page-ready "helper-1"] [:page-ready "helper-2"]
   [:page-ready "reader"] :three-subscriptions :competing-settlements
   :worker-acknowledgment :reader-advisory :reader-wrong-target-refused :reader-refresh-adopted])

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
           (= {:completed boundaries :first-missing-observation nil} matrix)
           (command/browser-race-matches? binding race)
           (= #{:notices :header :requests-before :requests-after :responses-after
                :method :status :before :after :stable-root? :stable-refresh? :replaced-target? :wrong-target} (set (keys reader)))
           (= {:target target :status "open" :helper "unassigned"} (:before reader))
           (= {:target target :status "claimed" :helper "helper-1" :claim-control-count 0} (:after reader))
           (= 0 (:requests-before reader))
           (= 2 (:requests-after reader) (:responses-after reader))
           (refusal-matches? target reader carried)
           (= "GET" (:method reader)) (= 200 (:status reader))
           (every? true? (map reader [:stable-root? :stable-refresh? :replaced-target?]))
           (vector? notices) (seq notices)
           (every? (fn [event]
                     (and (= {:topic :example/request-list :id (:scope surface)}
                             (select-keys (:invalidation event) [:topic :id]))
                          (= (:progression event) (get-in event [:invalidation :progression]))
                          (progression/covers? carried (progression/wire->requirement (:progression event))))) notices)))
    (catch Exception _ false)))
