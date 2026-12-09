(ns gesso.assurance.release-dependency-policy
  "Packaging exclusions for the temporary XTDB migration dependencies.
   Passing these exclusions is not provider qualification.")

(defn require-packageable! [deps-edn]
  (let [deps (:deps deps-edn)]
    (when (get-in deps ['com.biffweb/xtdb :local/root])
      (throw (ex-info "Publish and qualify the Biff XTDB adapter before packaging Gesso."
                      {:reason :unpublished-biff-xtdb-adapter})))
    ;; Either surviving override is a blocker, even if the adapter has
    ;; already been replaced or only one Netty dependency was changed.
    (let [temporary (into #{} (filter #(= "4.2.9.Final" (get-in deps [% :mvn/version])))
                          ['io.netty/netty-common 'io.netty/netty-buffer])]
      (when (seq temporary)
        (throw (ex-info "Resolve and qualify the temporary Netty overrides before packaging Gesso."
                        {:reason :temporary-netty-overrides :dependencies temporary}))))))
