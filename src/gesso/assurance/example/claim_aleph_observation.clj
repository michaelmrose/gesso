(ns gesso.assurance.example.claim-aleph-observation
  "Selected real HTTP/1 Claim delivery and subsequent authorized acquisition.
   The external test listener and fixture observer are trusted premises."
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.operational-provider-profile :as providers]
            [gesso.assurance.operational-envelope :as envelope]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-physical-observation :as physical]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression-http]))

(def control-id :claim-control/aleph-delivery)

(defn matches? [binding facts]
  (try
    (let [original (requirements/describe! (model/model-source))
          required (:requirements original)
          reader (:claim/reader required)
          {:keys [physical stream event commit-basis outbox leases read fragment transport installed-handler?]} facts
          {:keys [helper command-id]} (:command physical)
          requirement (progression/wire->requirement (:progression event))
          lease-bases (set (map :basis leases))]
      (and (= #{:physical :stream :event :commit-basis :outbox :leases :read :fragment :transport :installed-handler?} (set (keys (dissoc facts :provider-profile :operating-envelope))))
           (or (not (contains? facts :provider-profile))
               (providers/matches? binding :aleph (:provider-profile facts)))
           (or (not (contains? facts :operating-envelope))
               (envelope/aleph-matches? binding (:operating-envelope facts)))
           (physical/matches? binding physical)
           (true? installed-handler?)
           (= {:adapter :aleph-http1-test-listener
               :retired {:accepting? false :active 0 :owned-channels 0}} transport)
           (= {:path (str (:stream-route reader) "?scope=" (:scope reader))
               :status 200 :version "HTTP_1_1"}
              (dissoc stream :content-type))
           (string? (:content-type stream)) (str/starts-with? (:content-type stream) "text/event-stream")
           (= {:topic :fixture/request-list :id (:scope reader) :gesso.live/scope (:fragment reader)}
              (select-keys (:invalidation event) [:topic :id :gesso.live/scope]))
           (= (:progression event) (get-in event [:invalidation :progression]))
           (set? outbox)
           (= (count (:claim/publication-topics required)) (count outbox) (count (set (map :intent-id outbox))))
           (every? #(and (= #{:intent-id :topic :command-id} (set (keys %))) (uuid? (:intent-id %))) outbox)
           (= (set (map #(hash-map :topic % :command-id command-id) (:claim/publication-topics required)))
              (set (map #(dissoc % :intent-id) outbox)))
           (integer? (xtdb/basis-tx-id commit-basis))
           (set? leases) (seq leases)
           (every? #(and (= #{:intent-id :command-id :topic :basis} (set (keys %)))
                         (contains? outbox (dissoc % :basis))
                         (xtdb/basis-advances? commit-basis (:basis %))) leases)
           (set/subset? (progression/required-bases requirement) lease-bases)
           (= {:status :authenticated :principal-id (get-in required [:claim/access :reader])} (:auth read))
           (= requirement (progression-http/decode-request-progression (:wire read)))
           (progression/covers? (:progression read) requirement)
           (= {:uri (:fragment-route reader) :id (:scope reader) :row {:status :claimed :helper helper}}
              (select-keys read [:uri :id :row]))
           (= {:path (str (:fragment-route reader) "?scope=" (:scope reader))
               :status 200 :version "HTTP_1_1" :cache-control "no-store"}
              (dissoc fragment :body))
           (string? (:body fragment))
           (str/includes? (:body fragment) (str "id=\"" (:target-id reader) "\""))
           (str/includes? (:body fragment) ">claimed<")
           (str/includes? (:body fragment) (str ">" helper "<"))))
    (catch Exception _ false)))
