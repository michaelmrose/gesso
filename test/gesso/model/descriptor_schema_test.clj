(ns gesso.model.descriptor-schema-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.model.descriptor-schema :as schema]
            [gesso.model.tx :as tx]
            [xtdb.api :as xt]
            [xtdb.node :as xtn]))

(def ^:private descriptor
  {:entity-type :widget-item
   :identity {:graph-key :widget/id}
   :version {:revision-key :revision :created-at-key :created-at
             :updated-at-key :updated-at}
   :document-schema
   [:and [:map {:closed true}
          [:xt/id :string]
          [:revision :int] [:created-at :string] [:updated-at :string]
          [:widget/name {:gesso.model/graph :widget/display-name} :string]
          [:widget/private :string]
          [:widget/note {:optional true} :string]
          [:widget/context [:map [:context/label :string]]]]
    [:fn map?]]
   :lookups [:widget/private]})

(def ^:private doc
  {:xt/id "w1" :revision 0 :created-at "t0" :updated-at "t0"
   :widget/name "one" :widget/private "secret" :widget/context {:context/label "nested"}})

(defn- with-field [d field]
  (update-in d [:document-schema 1] conj [field :string]))

(defn- error-data [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest derives-persisted-not-graph-fields
  (let [other (assoc descriptor :entity-type :public/another)
        expected ["_id" "created_at" "revision" "updated_at" "widget$context"
                  "widget$name" "widget$note" "widget$private"]]
    (is (= {"widget_item" expected "another" expected}
           (schema/table-columns! [descriptor other])))
    (is (= (schema/declaration-ops [descriptor other])
           (schema/declaration-ops [other descriptor])))
    (is (= 2 (count (schema/declaration-ops [descriptor other]))))))

(deftest rejects-ambiguous-and-reserved-physical-identities
  (doseq [descriptors [[] [descriptor descriptor]
                       [(assoc descriptor :entity-type :gesso-commands)]
                       [(assoc descriptor :entity-type :xtdb/txs)]
                       [(with-field descriptor :_id)]
                       [(with-field descriptor :xt/valid-from)]]]
    (is (some? (:reason (error-data #(schema/declaration-ops descriptors))))))
  (is (= :gesso.model.tx/aliased-entity-types
         (:error/type (error-data #(schema/declaration-ops
                                    [descriptor (assoc descriptor :entity-type :public/widget_item)])))))
  (is (= :gesso.model.tx/aliased-document-fields
         (:error/type (error-data #(schema/declaration-ops
                                    [(-> descriptor (with-field :widget/foo-bar)
                                         (with-field :widget/foo_bar))])))))
  (let [custom (-> descriptor
                   (assoc-in [:identity :storage-key] :custom-id)
                   (assoc-in [:document-schema 1 2] [:custom-id :string]))]
    (is (= :missing-xtdb-identity
           (:reason (error-data #(schema/declaration-ops [custom])))))))

(deftest declaration-enables-first-guarded-write-and-optional-lookup
  (with-open [node (xtn/start-node {})]
    (let [descriptors [descriptor (assoc descriptor :entity-type :public/another)]
          ops [(tx/format-assertion (tx/assert-document-absent :widget-item "w1"))
               [:put-docs :widget-item doc]]]
      (is (integer? (get-in (schema/declare! node descriptors) [:consistency :tx-id])))
      (is (= [] (xt/q node "SELECT widget$note, widget$private FROM widget_item")))
      (is (= [] (xt/q node "SELECT widget$name FROM another")))
      (xtdb/execute-tx! node ops)
      (is (= [doc] (xt/q node "SELECT * FROM widget_item")))
      (is (= :xtdb/assert-failed
             (try (xtdb/execute-tx! node ops) nil
                  (catch xtdb.api.error.Conflict e (:xtdb.error/code (ex-data e))))))
      (schema/declare! node descriptors)
      (is (= [doc] (xt/q node "SELECT * FROM widget_item"))))))
