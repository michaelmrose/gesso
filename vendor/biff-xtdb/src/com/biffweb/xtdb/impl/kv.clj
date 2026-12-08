(ns com.biffweb.xtdb.impl.kv
  (:require [clojure.set :as set]
            [com.biffweb.core :as biff.core]
            [com.biffweb.xtdb.impl.tx :as tx]
            [taoensso.nippy :as nippy]
            [xtdb.api :as xt]))

(def columns
  {:biff-xtdb-kv/namespace {}
   :biff-xtdb-kv/key       {}
   :biff-xtdb-kv/value     {}})

(def ^:private required-columns
  #{"_id" "biff_xtdb_kv$namespace" "biff_xtdb_kv$key" "biff_xtdb_kv$value"})

(defn ensure-schema!
  "Prepare the KV table on a privately acquired node before exposing handlers.
   Refuse partial existing layouts rather than silently extending them."
  [node]
  (let [observe! (fn []
                   (into #{} (map :column-name)
                         (xt/q node ["SELECT column_name FROM information_schema.columns WHERE table_schema = 'public' AND table_name = 'biff_xtdb_kv'"])))
        check! (fn [actual]
                 (when-not (set/subset? required-columns actual)
                   (throw (ex-info "Biff KV table requires explicit schema migration."
                                   {:reason :incomplete-biff-kv-schema
                                    :missing-columns (set/difference required-columns actual)}))))
        actual (observe!)]
    (if (seq actual)
      (check! actual)
      (do
        (xt/execute-tx node [["CREATE TABLE public.biff_xtdb_kv (_id, \"biff_xtdb_kv$namespace\", \"biff_xtdb_kv$key\", \"biff_xtdb_kv$value\")"]])
        (check! (observe!))))
    nil))

(defn- kv-id [namespace* key*]
  (str namespace* "\n" key*))

(defn set-value [ctx namespace* key* value]
  (biff.core/validate {:biff.core/kv-namespace namespace*
                       :biff.core/kv-key       key*})
  (if (nil? value)
    (tx/execute-tx ctx [[:delete-docs :biff-xtdb-kv (kv-id namespace* key*)]])
    (tx/execute-tx ctx [[:put-docs :biff-xtdb-kv
                         {:xt/id                  (kv-id namespace* key*)
                          :biff-xtdb-kv/namespace (str namespace*)
                          :biff-xtdb-kv/key       key*
                          :biff-xtdb-kv/value     (nippy/fast-freeze value)}]]))
  nil)

(defn get-value [ctx namespace* key*]
  (biff.core/validate {:biff.core/kv-namespace namespace*
                       :biff.core/kv-key       key*})
  (some-> (tx/q ctx {:select [:biff-xtdb-kv/value]
                     :from   [:biff-xtdb-kv]
                     :where  [:= :xt/id (kv-id namespace* key*)]})
          first
          :biff-xtdb-kv/value
          nippy/fast-thaw))

(defn list-keys
  ([ctx namespace*]
   (list-keys ctx namespace* nil))
  ([ctx namespace* key-prefix]
   (biff.core/validate {:biff.core/kv-namespace namespace*
                        :biff.core/kv-prefix    key-prefix})
   (let [where [:= :biff-xtdb-kv/namespace (str namespace*)]
         where (if key-prefix
                 [:and
                  where
                  [:like :biff-xtdb-kv/key (str key-prefix "%")]]
                 where)]
     (mapv :biff-xtdb-kv/key
           (tx/q ctx {:select   [:biff-xtdb-kv/key]
                      :from     [:biff-xtdb-kv]
                      :where    where
                      :order-by [[:biff-xtdb-kv/key :asc]]})))))
