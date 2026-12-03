(ns gesso.assurance.writer-isolation-requirements
  "Canonical five open writer-isolation requirements, shared by selected
   constructions. Descriptions are not evidence, acceptance or authority.")

(def ^:private requirement-namespace "gesso.assurance.reference-writer-isolation")

(defn- id [name] (keyword requirement-namespace (clojure.core/name name)))

(defn specifications []
  (let [bind (id :database-owner-binding)
        local (id :in-process-writer-exclusion)
        external (id :external-writer-exclusion)
        storage (id :storage-and-log-writer-exclusion)]
    [[bind (id :declared-owner-and-database-match-actual-protected-store) #{}]
     [local (id :no-unmediated-raw-alternate-biff-or-diagnostic-writers) #{bind}]
     [external (id :no-unmediated-external-provider-or-network-writers) #{bind}]
     [storage (id :no-unmediated-storage-log-or-restore-mutation) #{bind}]
     [(id :lifecycle-isolation) (id :exclusion-through-acquisition-activation-operation-drain-and-close)
      #{bind local external storage}]]))

(defn describe! [describe subject profile boundary]
  (mapv (fn [[id proposition dependencies]]
          (describe {:id id :subject subject
                     :scope (select-keys subject [:kind :id])
                     :proposition [proposition] :parameters {}
                     :semantic-context {:profile profile}
                     :dependencies dependencies :origin :environment
                     :implementation-boundary boundary}))
        (specifications)))
