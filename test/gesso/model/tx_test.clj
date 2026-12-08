(ns gesso.model.tx-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [com.biffweb.core :as biff.core]
   [gesso.live.core :as live]
   [gesso.model.command :as command]
   [gesso.model.tx :as tx]
   [xtdb.api :as xt]
   [xtdb.node :as xtn]))

(def version
  {:revision-key :widget/revision
   :created-at-key :widget/created-at
   :updated-at-key :widget/updated-at})

(def widget-before
  {:xt/id :widget-1
   :widget/name "Before"
   :widget/revision 3
   :widget/created-at :t0
   :widget/updated-at :t1})

(def widget-after
  {:xt/id :widget-1
   :widget/name "After"
   :widget/revision 4
   :widget/created-at :t0
   :widget/updated-at :t2})

(def widget-new
  {:xt/id :widget-2
   :widget/name "New"
   :widget/revision 0
   :widget/created-at :t2
   :widget/updated-at :t2})

(def account-before
  {:xt/id :account-1
   :account/name "Account"
   :widget/revision 8
   :widget/created-at :t0
   :widget/updated-at :t3})

(def account-after
  {:xt/id :account-1
   :account/name "Account changed"
   :widget/revision 9
   :widget/created-at :t0
   :widget/updated-at :t4})

(def widget-create
  (command/create
   :widget
   widget-new
   version))

(def widget-update
  (command/update-command
   :widget
   :rename
   widget-before
   widget-after
   version))

(def account-update
  (command/update-command
   :account
   :rename
   account-before
   account-after
   version))

(def widget-guard
  (command/guard
   :widget
   widget-before
   version))

(def account-guard
  (command/guard
   :account
   account-before
   version))

(def widget-change
  {:topic :widget
   :id :widget-1
   :change/kind :updated})

(def account-change
  {:topic :account
   :id :account-1
   :change/kind :updated})

(defn error-type
  [f]
  (try
    (f)
    nil
    (catch clojure.lang.ExceptionInfo ex
      (:error/type
       (ex-data ex)))))

(deftest assertion-helper-test
  (testing "COUNT(*) uses the corrected HoneySQL aggregate form"
    (is
     (=
      {:assert
       [:= 0
        {:select
         [[[:count '*]]]

         :from
         'widget

         :where
         [:= :widget/name "Widget"]}]}
      (tx/assert-none
       :widget
       [:= :widget/name "Widget"])))

    (is
     (=
      {:assert
       [:= 1
        {:select
         [[[:count '*]]]

         :from
         'widget

         :where
         [:= :widget/name "Widget"]}]}
      (tx/assert-one
       :widget
       [:= :widget/name "Widget"])))

    (is
     (=
      {:assert
       [:>= 1
        {:select
         [[[:count '*]]]

         :from
         'widget

         :where
         [:= :widget/name "Widget"]}]}
      (tx/assert-at-most-one
       :widget
       [:= :widget/name "Widget"]))))

  (testing "document existence helpers add the identity predicate"
    (is
     (=
      (tx/assert-none
       :widget
       [:= :xt/id [:lift :widget-2]])
      (tx/assert-document-absent
       :widget
       :widget-2)))

    (is
     (=
      (tx/assert-one
       :widget
       [:= :xt/id [:lift :widget-1]])
      (tx/assert-document-exists
       :widget
       :widget-1))))

  (testing "assert-document-current uses every declared expected-version check"
    (is
     (=
      {:assert
       [:= 1
        {:select
         [[[:count '*]]]

         :from
         'widget

         :where
         [:and
          [:= :xt/id [:lift :widget-1]]
          [:= :widget/revision [:lift 3]]
          [:= :widget/updated-at [:lift :t1]]]}]}
      (tx/assert-document-current
       :widget
       (:model/expected
        widget-update)))))

  (testing "assertion helpers reject invalid generic targets"
    (is
     (=
      ::tx/invalid-entity-type
      (error-type
       #(tx/assert-document-absent
         "widget"
         :widget-1))))

    (is
     (=
      ::tx/invalid-document-id
      (error-type
       #(tx/assert-document-absent
         :widget
         nil))))))

(deftest fragment-test
  (testing "empty fragment is the composition identity"
    (is
     (=
      {:commands []
       :guards []
       :assertions []
       :changes []}
      tx/empty-fragment))

    (is
     (=
      tx/empty-fragment
      (tx/fragment
       {}))))

  (testing "fragment canonicalizes sequential values to vectors"
    (is
     (=
      {:commands
       [widget-update]

       :guards
       [account-guard]

       :assertions
       [(tx/assert-none
         :widget
         [:= :widget/name "duplicate"])]

       :changes
       [widget-change]}
      (tx/fragment
       {:commands
        (list
         widget-update)

        :guards
        (list
         account-guard)

        :assertions
        (list
         (tx/assert-none
          :widget
          [:= :widget/name "duplicate"]))

        :changes
        (list
         widget-change)}))))

  (testing "fragment validates every contained representation"
    (is
     (=
      ::command/invalid-command
      (error-type
       #(tx/fragment
         {:commands
          [{:not
            :a-command}]}))))

    (is
     (=
      ::command/invalid-guard
      (error-type
       #(tx/fragment
         {:guards
          [{:not
            :a-guard}]}))))

    (is
     (=
      ::tx/invalid-assertions
      (error-type
       #(tx/fragment
         {:assertions
          [{:not
            :an-assertion}]}))))

    (is
     (=
      ::tx/invalid-changes
      (error-type
       #(tx/fragment
         {:changes
          [:not-a-map]})))))

  (testing "unknown fragment keys are rejected"
    (is
     (=
      ::tx/unknown-fragment-keys
      (error-type
       #(tx/fragment
         {:commands
          [widget-update]

          :writes
          []})))))

  (testing "fragment collection values must be sequential"
    (is
     (=
      ::tx/invalid-fragment
      (error-type
       #(tx/fragment
         {:commands
          #{widget-update}})))))

  (testing "fragment itself must be a map"
    (is
     (=
      ::tx/invalid-fragment
      (error-type
       #(tx/fragment
         [:commands
          [widget-update]]))))))

(deftest fragment-convenience-test
  (is
   (=
    {:commands
     [widget-update]

     :guards
     []

     :assertions
     []

     :changes
     []}
    (tx/commands-fragment
     widget-update)))

  (is
   (=
    {:commands
     []

     :guards
     [widget-guard]

     :assertions
     []

     :changes
     []}
    (tx/guards-fragment
     widget-guard)))

  (let [assertion
        (tx/assert-document-absent
         :widget
         :widget-9)]
    (is
     (=
      {:commands
       []

       :guards
       []

       :assertions
       [assertion]

       :changes
       []}
      (tx/assertions-fragment
       assertion))))

  (is
   (=
    {:commands
     []

     :guards
     []

     :assertions
     []

     :changes
     [widget-change]}
    (tx/changes-fragment
     widget-change))))

(deftest compose-test
  (let [assertion-a
        (tx/assert-none
         :widget
         [:= :widget/name "a"])

        assertion-b
        (tx/assert-none
         :account
         [:= :account/name "b"])

        result
        (tx/compose
         {:commands
          [widget-update]

          :assertions
          [assertion-a]

          :changes
          [widget-change]}

         {:commands
          [account-update]

          :guards
          [account-guard]

          :assertions
          [assertion-b]

          :changes
          [account-change]})]

    (testing "composition preserves contribution order"
      (is
       (=
        [widget-update
         account-update]
        (:commands
         result)))

      (is
       (=
        [account-guard]
        (:guards
         result)))

      (is
       (=
        [assertion-a
         assertion-b]
        (:assertions
         result)))

      (is
       (=
        [widget-change
         account-change]
        (:changes
         result))))

    (testing "composition intentionally does not prematurely reject duplicate targets"
      (is
       (=
        [widget-update
         widget-update]
        (:commands
         (tx/compose
          {:commands
           [widget-update]}

          {:commands
           [widget-update]})))))))

(deftest target-test
  (is
   (=
    [:widget
     :widget-1]
    (tx/command-target
     widget-update)))

  (is
   (=
    [:widget
     :widget-1]
    (tx/guard-target
     widget-guard))))

(deftest normalize-guards-test
  (testing "identical repeated guards collapse in first-seen order"
    (is
     (=
      [widget-guard
       account-guard]
      (tx/normalize-guards
       [widget-guard
        widget-guard
        account-guard
        widget-guard]))))

  (testing "conflicting snapshots of one dependency are rejected"
    (let [newer-widget
          (assoc
           widget-before
           :widget/revision
           4
           :widget/updated-at
           :t2)

          conflicting
          (command/guard
           :widget
           newer-widget
           version)]

      (is
       (=
        ::tx/conflicting-guards
        (error-type
         #(tx/normalize-guards
           [widget-guard
            conflicting]))))))

  (testing "guards collection must be sequential"
    (is
     (=
      ::tx/invalid-guards
      (error-type
       #(tx/normalize-guards
         #{widget-guard}))))))

(deftest effective-guards-test
  (testing "a guard identical to an update command's expected version is redundant"
    (is
     (=
      [account-guard]
      (tx/effective-guards
       [widget-update]
       [widget-guard
        account-guard]))))

  (testing "a guard for a create target is contradictory"
    (let [guard
          (command/guard
           :widget
           (assoc
            widget-new
            :widget/revision
            2
            :widget/updated-at
            :later)
           version)]
      (is
       (=
        ::tx/guard-conflicts-with-create
        (error-type
         #(tx/effective-guards
           [widget-create]
           [guard]))))))

  (testing "a guard conflicting with an update command's expected version fails"
    (let [newer
          (assoc
           widget-before
           :widget/revision
           4
           :widget/updated-at
           :later)

          conflicting
          (command/guard
           :widget
           newer
           version)]
      (is
       (=
        ::tx/guard-conflicts-with-command
        (error-type
         #(tx/effective-guards
           [widget-update]
           [conflicting]))))))

  (testing "duplicate mutation targets are rejected"
    (is
     (=
      ::tx/duplicate-command-targets
      (error-type
       #(tx/effective-guards
         [widget-update
          widget-update]
         []))))))

(deftest command-translation-test
  (testing "create commands assert absence and put the command document"
    (is
     (=
      (tx/assert-document-absent
       :widget
       :widget-2)
      (tx/command-precondition
       widget-create)))

    (is
     (=
      [:put-docs
       :widget
       widget-new]
      (tx/command->tx-op
       widget-create))))

  (testing "update commands assert their expected version and put the result"
    (is
     (=
      (tx/assert-document-current
       :widget
       (:model/expected
        widget-update))
      (tx/command-precondition
       widget-update)))

    (is
     (=
      [:put-docs
       :widget
       widget-after]
      (tx/command->tx-op
       widget-update))))

  (testing "guards translate through the exact same current-version assertion"
    (is
     (=
      (tx/assert-document-current
       :account
       (:model/expected
        account-guard))
      (tx/guard-assertion
       account-guard)))))

(deftest transaction-ops-order-test
  (let [explicit-a
        (tx/assert-none
         :widget
         [:= :widget/name "reserved"])

        explicit-b
        (tx/assert-at-most-one
         :account
         [:= :account/name "Account"])

        plan
        {:commands
         [widget-create
          account-update]

         :guards
         [widget-guard]

         :assertions
         [explicit-a
          explicit-b]}

        ops
        (tx/transaction-ops
         plan)]

    (testing "all pre-write assertions are emitted before every write"
      (is
       (=
        [explicit-a
         explicit-b
         (tx/guard-assertion
          widget-guard)
         (tx/command-precondition
          widget-create)
         (tx/command-precondition
          account-update)
         (tx/command->tx-op
          widget-create)
         (tx/command->tx-op
          account-update)]
        ops)))

    (testing "the order makes the transaction's pre-write decision evidence inspectable"
      (is
       (every?
        #(contains?
          %
          :assert)
        (take
         5
         ops)))

      (is
       (=
        [:put-docs
         :put-docs]
        (mapv
         first
         (drop
          5
          ops)))))))

(deftest normalize-plan-test
  (testing "publishing plans default to async"
    (is
     (=
      {:commands
       [widget-update]

       :guards
       []

       :assertions
       []

       :changes
       [widget-change]

       :emit
       :async

       :entry
       nil

       :entry-fn
       nil

       :tx-options
       nil}
      (tx/normalize-plan
       {:commands
        [widget-update]

        :changes
        [widget-change]}))))

  (testing "silent plans may omit semantic changes"
    (is
     (=
      false
      (:emit
       (tx/normalize-plan
        {:commands
         [widget-update]

         :emit
         false})))))

  (testing "publishing requires a semantic change"
    (is
     (=
      ::tx/missing-changes
      (error-type
       #(tx/normalize-plan
         {:commands
          [widget-update]})))))

  (testing "a transaction must mutate at least one document"
    (is
     (=
      ::tx/missing-commands
      (error-type
       #(tx/normalize-plan
         {:changes
          [widget-change]})))))

  (testing "duplicate command targets fail at the final plan boundary"
    (is
     (=
      ::tx/duplicate-command-targets
      (error-type
       #(tx/normalize-plan
         {:commands
          [widget-update
           widget-update]

          :changes
          [widget-change]})))))

  (testing "supported emission modes are explicit"
    (doseq [emit
            [:async
             :sync
             false]]
      (is
       (=
        emit
        (:emit
         (tx/normalize-plan
          {:commands
           [widget-update]

           :changes
           (if
            (false?
             emit)
             []
             [widget-change])

           :emit
           emit})))))

    (is
     (=
      ::tx/invalid-emit
      (error-type
       #(tx/normalize-plan
         {:commands
          [widget-update]

          :changes
          [widget-change]

          :emit
          :eventually})))))

  (testing "entry and entry-fn are alternatives"
    (let [entry-fn
          identity]
      (is
       (=
        {:coalesce-key
         [:widget
          :widget-1]}
        (:entry
         (tx/normalize-plan
          {:commands
           [widget-update]

           :changes
           [widget-change]

           :entry
           {:coalesce-key
            [:widget
             :widget-1]}}))))

      (is
       (identical?
        entry-fn
        (:entry-fn
         (tx/normalize-plan
          {:commands
           [widget-update]

           :changes
           [widget-change]

           :entry-fn
           entry-fn}))))

      (is
       (=
        ::tx/ambiguous-entry
        (error-type
         #(tx/normalize-plan
           {:commands
            [widget-update]

            :changes
            [widget-change]

            :entry
            {}

            :entry-fn
            entry-fn}))))))

  (testing "entry, entry-fn, and tx-options are type checked"
    (is
     (=
      ::tx/invalid-entry
      (error-type
       #(tx/normalize-plan
         {:commands
          [widget-update]

          :changes
          [widget-change]

          :entry
          :not-a-map}))))

    (is
     (=
      ::tx/invalid-entry-fn
      (error-type
       #(tx/normalize-plan
         {:commands
          [widget-update]

          :changes
          [widget-change]

          :entry-fn
          :not-callable}))))

    (is
     (=
      ::tx/invalid-tx-options
      (error-type
       #(tx/normalize-plan
         {:commands
          [widget-update]

          :changes
          [widget-change]

          :tx-options
          [:not
           :a-map]})))))

  (testing "unknown plan keys fail rather than being silently ignored"
    (is
     (=
      ::tx/unknown-plan-keys
      (error-type
       #(tx/normalize-plan
         {:commands
          [widget-update]

          :changes
          [widget-change]

          :authorization-versions
          []}))))))

(deftest prepare-test
  (let [validated
        (atom [])

        expected-unformatted
        (tx/transaction-ops
         {:commands
          [widget-update]

          :guards
          []

          :assertions
          []

          :changes
          [widget-change]})]

    (with-redefs
     [biff.core/validate-with-ex
      (fn [documents]
        (swap!
         validated
         conj
         documents)
        documents)]

      (let [prepared
            (tx/prepare
             {}

             {:commands
              [widget-update]

              :changes
              [widget-change]})]

        (testing "Biff 2 validates each put/patch document batch"
          (is
           (=
            [[widget-after]]
            @validated)))

        (testing "HoneySQL assertions are formatted while XTDB vector writes remain unchanged"
          (is
           (=
            (count
             expected-unformatted)
            (count
             (:tx-ops
              prepared))))

          (is
           (vector?
            (first
             (:tx-ops
              prepared))))

          (is
           (string?
            (first
             (first
              (:tx-ops
               prepared)))))

          (is
           (=
            [:put-docs
             :widget
             widget-after]
            (last
             (:tx-ops
              prepared)))))

        (testing "normalized plan is returned alongside prepared operations"
          (is
           (=
            :async
            (get-in
             prepared
             [:plan
              :emit])))

          (is
           (=
            [widget-change]
            (get-in
             prepared
             [:plan
              :changes])))))))

  (testing "prepare no longer requires Biff 1 Malli options in ctx"
    (with-redefs
     [biff.core/validate-with-ex
      identity]

      (is
       (map?
        (tx/prepare
         {}

         {:commands
          [widget-update]

          :changes
          [widget-change]})))))

  (testing "Biff 2 document validation failures propagate"
    (with-redefs
     [biff.core/validate-with-ex
      (fn [_documents]
        (throw
         (ex-info
          "invalid document"
          {:error/type
           ::invalid-document})))]

      (is
       (=
        ::invalid-document
        (error-type
         #(tx/prepare
           {}

           {:commands
            [widget-update]

            :changes
            [widget-change]})))))))

(deftest transact-test
  (let [prepared-plan
        {:commands
         [widget-update]

         :guards
         []

         :assertions
         []

         :changes
         [widget-change]

         :emit
         :sync

         :entry
         nil

         :entry-fn
         identity

         :tx-options
         {:timeout
          123}}

        formatted-ops
        [[:formatted
          :assertion]

         [:formatted
          :write]]

        calls
        (atom [])

        polls
        (atom 0)

        returned-ctx
        {:biff.xtdb/snapshot-token
         "consistent-snapshot"}

        ctx
        {:gesso.live/system
         ::live-system

         :biff.xtdb/poll-now
         #(swap!
           polls
           inc)}]

    (with-redefs
     [tx/prepare
      (fn [actual-ctx actual-plan]
        (swap!
         calls
         conj
         [:prepare
          actual-ctx
          actual-plan])

        {:plan
         prepared-plan

         :tx-ops
         formatted-ops})

      live/transact-and-notify!
      (fn [system actual-ctx options]
        (swap!
         calls
         conj
         [:live
          system
          actual-ctx
          options])

        {:tx
         ::submitted-tx

         :ctx
         returned-ctx})]

      (let [input-plan
            {:input
             :plan}

            result
            (tx/transact!
             ctx
             input-plan)]

        (testing "transact! delegates preparation exactly once"
          (is
           (=
            [:prepare
             ctx
             input-plan]
            (first
             @calls))))

        (testing "Gesso Live receives the formatted transaction plus normalized delivery policy"
          (is
           (=
            [:live
             ::live-system
             ctx
             {:tx-ops
              formatted-ops

              :tx-options
              {:timeout
               123}

              :changes
              [widget-change]

              :emit
              :sync

              :entry
              nil

              :entry-fn
              identity}]
            (second
             @calls))))

        (testing "Live's consistency-aware ctx is preserved"
          (is
           (=
            returned-ctx
            (:ctx
             result)))

          (is
           (=
            ::submitted-tx
            (:tx
             result)))

          (is
           (=
            :committed
            (:commit/status
             result))))

        (testing "the optional Biff listener is nudged after a successful commit"
          (is
           (=
            1
            @polls)))))))

(deftest transact-silent-test
  (let [seen-system
        (atom ::unset)]

    (with-redefs
     [tx/prepare
      (fn [_ctx _plan]
        {:plan
         {:commands
          [widget-update]

          :guards
          []

          :assertions
          []

          :changes
          []

          :emit
          false

          :entry
          nil

          :entry-fn
          nil

          :tx-options
          nil}

         :tx-ops
         [[:formatted
           :write]]})

      live/transact-and-notify!
      (fn [system _ctx _options]
        (reset!
         seen-system
         system)
        {:ctx
         :silent-consistent-ctx})]

      (let [result
            (tx/transact!
             {}
             {:ignored
              :because-prepare-is-stubbed})]

        (testing "silent transactions do not require a Live system"
          (is
           (nil?
            @seen-system)))

        (is
         (=
          :committed
          (:commit/status
           result)))))))

(deftest transact-live-system-test
  (testing "publishing requires a Live system"
    (with-redefs
     [tx/prepare
      (fn [_ctx _plan]
        {:plan
         {:commands
          [widget-update]

          :guards
          []

          :assertions
          []

          :changes
          [widget-change]

          :emit
          :async

          :entry
          nil

          :entry-fn
          nil

          :tx-options
          nil}

         :tx-ops
         []})]

      (is
       (=
        ::tx/missing-live-system
        (error-type
         #(tx/transact!
           {}
           {}))))))

  (testing ":live/system remains an accepted application context key"
    (let [seen
          (atom nil)]

      (with-redefs
       [tx/prepare
        (fn [_ctx _plan]
          {:plan
           {:commands
            [widget-update]

            :guards
            []

            :assertions
            []

            :changes
            [widget-change]

            :emit
            :async

            :entry
            nil

            :entry-fn
            nil

            :tx-options
            nil}

           :tx-ops
           []})

        live/transact-and-notify!
        (fn [system _ctx _options]
          (reset!
           seen
           system)
          {})]

        (tx/transact!
         {:live/system
          ::legacy-live-system}
         {})

        (is
         (=
          ::legacy-live-system
          @seen))))))

(deftest transact-post-commit-delivery-failure-test
  (testing "the model transaction boundary preserves Live's committed-delivery classification"
    (let [cause
          (ex-info
           "dispatcher unavailable"
           {:delivery/cause
            :dispatcher-down})

          delivery-error
          (ex-info
           "XTDB transaction committed, but Gesso Live post-commit invalidation delivery failed."
           {:error/type
            live/post-commit-delivery-failure-type

            :failure/stage
            :post-commit-delivery

            :commit/status
            :committed

            :tx-result
            ::committed-tx

            :consistency
            {:biff.xtdb/snapshot-token
             "committed-snapshot"}

            :progression
            {:gesso.live.progression/bases
             ["basis-b"]}

            :delivery/index
            1

            :delivery/change
            account-change

            :delivery/completed-results
            [::widget-delivered]}
           cause)

          polls
          (atom 0)]

      (with-redefs
       [tx/prepare
        (fn [_ctx _plan]
          {:plan
           {:commands
            [widget-update]

            :guards
            []

            :assertions
            []

            :changes
            [widget-change
             account-change]

            :emit
            :async

            :entry
            nil

            :entry-fn
            nil

            :tx-options
            nil}

           :tx-ops
           [[:formatted
             :write]]})

        live/transact-and-notify!
        (fn [_system _ctx _options]
          (throw
           delivery-error))]

        (let [caught
              (try
                (tx/transact!
                 {:gesso.live/system
                  ::live-system

                  :biff.xtdb/poll-now
                  #(swap!
                    polls
                    inc)}
                 {})
                nil
                (catch Throwable error
                  error))]

          (is
           (identical?
            delivery-error
            caught)
           "model.tx must not flatten or reclassify the Live post-commit failure")

          (is
           (live/post-commit-delivery-failure?
            caught))

          (is
           (=
            :committed
            (:commit/status
             (ex-data caught))))

          (is
           (=
            :post-commit-delivery
            (:failure/stage
             (ex-data caught))))

          (is
           (identical?
            cause
            (.getCause
             ^Throwable caught)))

          (is
           (=
            [::widget-delivered]
            (:delivery/completed-results
             (ex-data caught))))

          (is
           (zero?
            @polls)
           "the optional success-path listener nudge does not run after a delivery exception"))))))

(deftest listener-poll-failure-test
  (testing "post-commit listener polling is only a latency optimization"
    (with-redefs
     [tx/prepare
      (fn [_ctx _plan]
        {:plan
         {:commands
          [widget-update]

          :guards
          []

          :assertions
          []

          :changes
          []

          :emit
          false

          :entry
          nil

          :entry-fn
          nil

          :tx-options
          nil}

         :tx-ops
         []})

      live/transact-and-notify!
      (fn [_system _ctx _options]
        {:tx
         ::committed})]

      (is
       (=
        {:tx
         ::committed

         :commit/status
         :committed}
        (tx/transact!
         {:biff.xtdb/poll-now
          #(throw
            (ex-info
             "listener unavailable"
             {}))}
         {}))))))

(deftest module-test
  (testing "the transaction effect is installed exactly as an ordinary Biff FX handler contribution"
    (is
     (=
      {tx/transact-effect
       tx/transact!}
      tx/handlers))

    (is
     (=
      {:biff.fx/handlers
       {tx/transact-effect
        tx/transact!}}
      (tx/module)))))

;; v989 — Physical XTDB2 correspondence for a complete-observation field-count
;; ASSERT. The assertion is a generic Gesso transaction primitive; applications
;; opt in explicitly until a later resolved-family integration revision.
;; Real XTDB executions test a bounded subset of the operational semantics,
;; not a general refinement proof or an authenticated acquisition guarantee.

(def ^:private v989-version
  {:revision-key :fixture/revision
   :created-at-key :fixture/created-at
   :updated-at-key :fixture/updated-at})

(defn- v989-document [id]
  {:xt/id id
   :fixture/revision 0
   :fixture/created-at "t0"
   :fixture/updated-at "t0"
   :fixture/active? true})

(defn- v989-outcome [id]
  {:xt/id id
   :fixture/revision 0
   :fixture/created-at "t0"
   :fixture/updated-at "t0"
   :fixture/accepted? true})

(defn- declare-physical-tables!
  "XTDB 2.2.1 must resolve tables and columns before the first ASSERT.
   Declare empty fixture tables; do not seed rows or bypass the guards."
  [node declarations]
  (xt/execute-tx node (mapv vector declarations)))

(defn- declare-guard-fixtures! [node]
  (declare-physical-tables!
   node ["CREATE TABLE fixture.subject (_id, fixture$revision, fixture$created_at, fixture$updated_at, \"fixture$active?\")"
         "CREATE TABLE fixture.outcome (_id, fixture$revision, fixture$created_at, fixture$updated_at, \"fixture$accepted?\")"
         "CREATE TABLE other.subject (_id, fixture$revision, fixture$created_at, fixture$updated_at, \"fixture$active?\")"]))

(defn- v989-full-guard [observed]
  (command/guard
   :fixture/subject observed
   (assoc v989-version
          :compare-keys (->> (keys observed)
                             (remove #{:xt/id})
                             sort
                             vec))))

(defn- v989-ops
  ([observed outcome-id]
   (v989-ops observed outcome-id true))
  ([observed outcome-id field-count?]
   (:tx-ops
    (tx/prepare
     {}
     {:commands [(command/create :fixture/outcome
                                 (v989-outcome outcome-id)
                                 v989-version)]
      :guards [(v989-full-guard observed)]
      :assertions (if field-count?
                    [(tx/assert-document-field-count
                      :fixture/subject (:xt/id observed) (count observed))]
                    [])
      :emit false}))))

(defn- v989-commit-result [node ops]
  (try
    (xt/execute-tx node ops)
    :committed
    (catch Throwable error
      (if (= :xtdb/assert-failed (:xtdb.error/code (ex-data error)))
        :assert-failed
        (throw error)))))

(defn- v989-row [node entity-type id]
  (let [table (case entity-type
                :fixture/subject "fixture.subject"
                :other/subject "other.subject"
                :fixture/outcome "fixture.outcome")]
    (first (xt/q node [(str "SELECT * FROM " table " WHERE _id = ?") id]))))

(deftest v989-field-count-assertion-sql-and-validation-test
  (let [id "literal-' OR 1=1 --"
        a (tx/assert-document-field-count :fixture/subject id 5)
        prepared (:tx-ops (tx/prepare {}
                                      {:commands [(command/create
                                                   :fixture/outcome
                                                   (v989-outcome "v989-sql-out")
                                                   v989-version)]
                                       :assertions [a]
                                       :emit false}))
        sql (->> prepared
                 (filter #(and (vector? %) (string? (first %))))
                 (map (fn [[statement & params]]
                        [statement params]))
                 (filter (fn [[statement _]]
                           (re-find #"LENGTH\(NEST_ONE\s*\(" statement)))
                 first)]
    (is (some? sql) "A field-count ASSERT must reach the prepared transaction")
    (is (re-find #"FROM fixture\.subject" (first sql)))
    (is (re-find #"WHERE _id = \?" (first sql)))
    (is (not (.contains (first sql) id))
        "The document ID must never be interpolated into assertion SQL")
    (is (some #{id} (second sql))
        "The document ID must travel as a bound argument")
    (is (= ::tx/invalid-document-field-count
           (error-type #(tx/assert-document-field-count :fixture/subject id 0))))
    (is (= ::tx/invalid-document-field-count
           (error-type #(tx/assert-document-field-count :fixture/subject id -1))))
    (is (= ::tx/invalid-document-field-count
           (error-type #(tx/assert-document-field-count :fixture/subject id 8193))))
    (is (= ::tx/invalid-document-field-count
           (error-type #(tx/assert-document-field-count :fixture/subject id 2.5))))
    (is (= ::tx/invalid-entity-type
           (error-type #(tx/assert-document-field-count "fixture/subject" id 5))))
    (is (= ::tx/invalid-document-id
           (error-type #(tx/assert-document-field-count :fixture/subject nil 5))))))

(deftest v989-physical-matching-complete-document-commits-test
  (with-open [node (xtn/start-node {})]
    (declare-guard-fixtures! node)
    (let [id (str "v989-subject-" (random-uuid))
          out-id (str "v989-out-" (random-uuid))
          original (v989-document id)
          ops (v989-ops original out-id)]
      (xt/execute-tx node [[:put-docs :fixture/subject original]])
      (is (= :committed (v989-commit-result node ops)))
      (is (= out-id (:xt/id (v989-row node :fixture/outcome out-id))))
      (is (= 0 (:fixture/revision (v989-row node :fixture/subject id)))))))

(deftest v989-physical-late-field-is-conflict-and-atomic-test
  (with-open [node (xtn/start-node {})]
    (declare-guard-fixtures! node)
    (let [id (str "v989-subject-" (random-uuid))
          original (v989-document id)
          unprotected-id (str "v989-oldguard-" (random-uuid))
          protected-id (str "v989-newguard-" (random-uuid))
          without-count (v989-ops original unprotected-id false)
          with-count (v989-ops original protected-id)]
      (xt/execute-tx node [[:put-docs :fixture/subject original]])
      ;; Prepared plans have captured the old snapshot when another writer
      ;; adds a policy field. All original field values remain unchanged.
      (xt/execute-tx node [[:put-docs :fixture/subject
                            (assoc original :fixture/new-policy "added")]])
      (is (= :committed (v989-commit-result node without-count))
          "An all-observed-fields guard ALONE does not detect an added field")
      (is (= unprotected-id (:xt/id (v989-row node :fixture/outcome unprotected-id))))
      (is (= :assert-failed (v989-commit-result node with-count))
          "The field-count assertion must reject the SAME late addition")
      (is (nil? (v989-row node :fixture/outcome protected-id))
          "Failed ASSERT must abort the canonical application create")
      (is (= "added" (:fixture/new-policy (v989-row node :fixture/subject id)))))))

(deftest v989-physical-observed-field-change-is-conflict-and-atomic-test
  (with-open [node (xtn/start-node {})]
    (declare-guard-fixtures! node)
    (let [id (str "v989-subject-" (random-uuid))
          original (v989-document id)
          protected-id (str "v989-guarded-" (random-uuid))
          count-only-id (str "v989-countonly-" (random-uuid))
          guarded (v989-ops original protected-id)
          count-only (:tx-ops
                      (tx/prepare
                       {}
                       {:commands [(command/create
                                    :fixture/outcome
                                    (v989-outcome count-only-id)
                                    v989-version)]
                        :assertions [(tx/assert-document-field-count
                                      :fixture/subject id (count original))]
                        :emit false}))]
      (xt/execute-tx node [[:put-docs :fixture/subject original]])
      (xt/execute-tx node [[:put-docs :fixture/subject
                            (assoc original :fixture/active? false)]])
      (is (= :committed (v989-commit-result node count-only))
          "A field count ALONE does not detect a changed observed value")
      (is (= count-only-id (:xt/id (v989-row node :fixture/outcome count-only-id))))
      (is (= :assert-failed (v989-commit-result node guarded))
          "The combination of full guard and field count catches the change")
      (is (nil? (v989-row node :fixture/outcome protected-id)))
      (is (false? (:fixture/active? (v989-row node :fixture/subject id)))))))

(deftest v989-physical-assertion-uses-correct-schema-test
  (with-open [node (xtn/start-node {})]
    (declare-guard-fixtures! node)
    (let [id (str "v989-cross-schema-" (random-uuid))
          original (v989-document id)
          other (assoc original :fixture/extra-field true)
          first-id (str "v989-physical-first-" (random-uuid))
          second-id (str "v989-physical-second-" (random-uuid))]
      (xt/execute-tx node
                     [[:put-docs :fixture/subject original]
                      [:put-docs :other/subject other]])
      (is (= :committed (v989-commit-result node (v989-ops original first-id)))
          "Count the document from fixture.subject, not same-ID other.subject")
      (is (= first-id (:xt/id (v989-row node :fixture/outcome first-id))))
      (let [wrong-schema-ops
            (:tx-ops
             (tx/prepare
              {}
              {:commands [(command/create :fixture/outcome
                                          (v989-outcome second-id)
                                          v989-version)]
               :assertions [(tx/assert-document-field-count
                             :other/subject id (count original))]
               :emit false}))]
        (is (= :assert-failed (v989-commit-result node wrong-schema-ops))
            "The same expected count must fail against the other schema")
        (is (nil? (v989-row node :fixture/outcome second-id)))))))

(deftest v989-physical-missing-document-fails-closed-test
  (with-open [node (xtn/start-node {})]
    (declare-guard-fixtures! node)
    (let [id (str "v989-missing-" (random-uuid))
          out-id (str "v989-absent-out-" (random-uuid))
          plan (:tx-ops
                (tx/prepare
                 {}
                 {:commands [(command/create :fixture/outcome
                                             (v989-outcome out-id)
                                             v989-version)]
                  :assertions [(tx/assert-document-field-count
                                :fixture/subject id 5)]
                  :emit false}))]
      (is (= :assert-failed (v989-commit-result node plan)))
      (is (nil? (v989-row node :fixture/outcome out-id))))))


;; v994 — The expected-version values are data. The finite reference model
;; compares their values directly; the physical XTDB adapter must transmit
;; those same values as SQL parameters rather than interpreting maps, vectors,
;; or qualified keywords as HoneySQL query syntax or SQL identifiers.

(defn- v994-guarded-stored-value [original outcome-id]
  (let [guard (v989-full-guard original)]
    (:tx-ops
     (tx/prepare
      {}
      {:commands [(command/create
                   :fixture/outcome
                   (v989-outcome outcome-id)
                   v989-version)]
       :guards [guard]
       :emit false}))))

(deftest v994-expected-version-comparison-values-are-lifted-test
  (let [id "v994-data-shape"
        nested {:eligibility {:group :fixture/helpers
                              :rules [{:resource/id :fixture/target}]}}
        tags [:fixture/first {:policy/allowed? true}]
        original (assoc (v989-document id)
                        :fixture/details nested
                        :fixture/tags tags
                        :fixture/classification :fixture/active)
        guard (v989-full-guard original)
        assertion (tx/assert-document-current
                   :fixture/subject
                   (:model/expected guard))
        conditions (rest (get-in assertion [:assert 2 :where]))]
    (is (some #{[:= :xt/id [:lift id]]} conditions))
    (is (some #{[:= :fixture/details [:lift nested]]} conditions))
    (is (some #{[:= :fixture/tags [:lift tags]]} conditions))
    (is (some #{[:= :fixture/classification [:lift :fixture/active]]}
              conditions))
    (is (some #{[:= :fixture/revision [:lift 0]]} conditions))
    (is (every? (fn [[op field expected]]
                  (and (= := op)
                       (keyword? field)
                       (= :lift (first expected))
                       (= 2 (count expected))))
                conditions)
        "All version values and the document target are lifted data")))

(defn- v994-physical-value-case! [label before after]
  (with-open [node (xtn/start-node {})]
    (declare-guard-fixtures! node)
    (let [id (str "v994-subject-" (random-uuid))
          accepted-id (str "v994-stable-" (random-uuid))
          rejected-id (str "v994-stale-" (random-uuid))
          original (assoc (v989-document id) :fixture/payload before)
          committed-ops (v994-guarded-stored-value original accepted-id)
          rejected-ops (v994-guarded-stored-value original rejected-id)]
      (xt/execute-tx node [[:put-docs :fixture/subject original]])
      (is (= :committed (v989-commit-result node committed-ops))
          (str label ": original nested value must match the physical guard"))
      (is (= accepted-id (:xt/id (v989-row node :fixture/outcome accepted-id)))
          (str label ": matching guard must persist its application write"))
      (xt/execute-tx node
                     [[:put-docs :fixture/subject
                       (assoc original :fixture/payload after)]])
      (is (= :assert-failed (v989-commit-result node rejected-ops))
          (str label ": changed nested value must conflict"))
      (is (nil? (v989-row node :fixture/outcome rejected-id))
          (str label ": failed guard must leave no application write")))))

(deftest v994-physical-nested-map-version-comparison-test
  (v994-physical-value-case!
   "nested map"
   {:eligibility {:active? true
                  :policy {:priority 1
                           :class :fixture/approved}}}
   {:eligibility {:active? false
                  :policy {:priority 1
                           :class :fixture/approved}}}))

(deftest v994-physical-vector-version-comparison-test
  (v994-physical-value-case!
   "nested vector"
   [:fixture/reader {:permissions [:fixture/read :fixture/write]}]
   [:fixture/reader {:permissions [:fixture/read]}]))

(deftest v994-physical-qualified-keyword-version-comparison-test
  (v994-physical-value-case!
   "qualified keyword"
   :fixture/allowed
   :fixture/denied))

(deftest v994-physical-string-version-comparison-test
  (v994-physical-value-case!
   "string"
   "literal unchanged"
   "literal changed"))


(deftest canonical-document-identity-is-literal-data-in-physical-assertions
  (with-open [node (xtn/start-node {})]
    (declare-physical-tables! node ["CREATE TABLE widget (_id, widget$name, widget$revision, widget$created_at, widget$updated_at)"
                                    "CREATE TABLE outcome (_id, widget$name, widget$revision, widget$created_at, widget$updated_at)"])
    (let [id :fixture/keyword-id
          original (assoc widget-new :xt/id id)
          updated (command/bump-version original version :t3)
          creation (command/create :widget original version)
          mutation (command/update-command :widget :rename original updated version)
          outcome (assoc widget-new :xt/id :fixture/outcome)
          plan (fn [commands & [extra]]
                 (tx/prepare {} (merge {:commands commands :emit false} extra)))
          commit! (fn [commands & [extra]]
                    (xt/execute-tx node (:tx-ops (plan commands extra))))
          conflict? (fn [f] (try (f) false (catch Exception e
                                             (= :xtdb/assert-failed (:xtdb.error/code (ex-data e))))))]
      (is (some #{id} (rest (first (:tx-ops (plan [creation]))))))
      (commit! [creation])
      (is (conflict? #(commit! [creation])))
      (commit! [mutation])
      (is (conflict? #(commit! [mutation])))
      (let [check (tx/assert-document-field-count :widget id (count updated))
            guard (command/guard :widget updated version)]
        (commit! [(command/create :outcome outcome version)]
                 {:guards [guard] :assertions [check (tx/assert-document-exists :widget id)]}))
      (is (= [{:xt/id id :revision 1}]
             (xt/q node ["SELECT _id, widget$revision AS revision FROM widget"])))
      (is (= [{:xt/id :fixture/outcome}] (xt/q node ["SELECT _id FROM outcome"])))
      (is (conflict? #(commit! [(command/create :outcome (assoc outcome :xt/id :fixture/missing) version)]
                              {:assertions [(tx/assert-document-exists :widget :fixture/missing)]})))
      (is (= 1 (count (xt/q node ["SELECT _id FROM outcome"])))))))

(deftest canonical-plans-reject-mixed-physical-table-identities
  (let [left :widget-items
        aliases [:widget_items :public/widget-items :public/widget_items :Widget_Items]
        create (fn [entity document] (command/create entity document version))
        guard (fn [entity] (command/guard entity widget-new version))
        plan (fn [commands guards] {:commands commands :guards guards :emit false})
        first-command (create left widget-new)
        other-doc (assoc widget-new :xt/id :other)]
    (doseq [alias aliases]
      ;; Different logical targets can still mutate the same physical row.
      (is (= ::tx/aliased-entity-types
             (error-type #(tx/prepare {} (plan [first-command (create alias widget-new)] [])))))
      (is (= ::tx/aliased-entity-types
             (error-type #(tx/normalize-plan (plan [first-command (create alias other-doc)] [])))))
      (is (= ::tx/aliased-entity-types
             (error-type #(tx/effective-guards [first-command] [(guard alias)]))))
      (is (= ::tx/aliased-entity-types
             (error-type #(tx/normalize-guards [(guard left) (guard alias)])))))
    (with-open [node (xtn/start-node {})]
      (declare-physical-tables! node ["CREATE TABLE widget_items (_id, widget$name, widget$revision, widget$created_at, widget$updated_at)"
                                      "CREATE TABLE other.widget_items (_id, widget$name, widget$revision, widget$created_at, widget$updated_at)"])
      ;; The actual provider maps these two spellings to one table.
      (xt/execute-tx node [[:put-docs left widget-new]
                           [:put-docs :public/widget_items (assoc widget-new :widget/name "Alias")]])
      (is (= [{:widget/name "Alias"}]
             (xt/q node ["SELECT widget$name FROM widget_items"])))
      ;; Distinct schemas and multiple IDs of one logical entity are legal.
      (xt/execute-tx node (:tx-ops (tx/prepare {} (plan [(create left other-doc)
                                                       (create :other/widget_items widget-new)] []))))
      (is (= #{:widget-2 :other} (set (map :xt/id (xt/q node ["SELECT _id FROM widget_items"])))))
      (is (= [{:xt/id :widget-2}] (xt/q node ["SELECT _id FROM other.widget_items"]))))))

(deftest canonical-field-identity-admission-before-compilation
  (let [plan (fn [commands guards] {:commands commands :guards guards :emit false})
        create (fn [doc] (command/create :widget doc version))
        update (fn [b a] (command/update-command :widget :rename b a version))
        alias-error ::tx/aliased-document-fields
        guard (assoc (command/guard :widget widget-before version) :model/expected
                     {:model/id :widget-1 :model/checks [[:_id :widget-1]]})
        duplicate-version {:model/id :widget-1
                           :model/checks [[:widget/updated-at :t1] [:widget/updated_at :t1]]}]
    (doseq [[field value] [[:_id :other] [:widget$revision 99] [:widget/updated_at :other]]]
      (let [bad (create (assoc widget-new field value))]
        (is (= alias-error (error-type #(tx/prepare {} (plan [bad] [])))))
        (is (= alias-error (error-type #(tx/command->tx-op bad))))))
    (is (= ::tx/unsupported-document-field
           (error-type #(tx/normalize-plan (plan [(create (assoc widget-new "name" "other"))] [])))))
    (is (= alias-error (error-type #(tx/prepare {} (plan [(update (assoc widget-before :_id :other) widget-after)] [])))))
    (is (= alias-error (error-type #(tx/normalize-guards [guard]))))
    (is (= alias-error (error-type #(tx/assert-document-current :widget duplicate-version))))
    (is (= alias-error (error-type #(tx/normalize-plan
                                     (plan [(update widget-before (-> widget-after
                                                                      (dissoc :widget/name)
                                                                      (assoc :widget$name "After")))] [])))))
    (with-open [node (xtn/start-node {})]
      (declare-physical-tables! node ["CREATE TABLE widget (_id, widget$name, widget$revision, widget$created_at, widget$updated_at, payload)"])
      (let [good (create (assoc widget-new :payload {:x-y 1 :z 2}))]
        (xt/execute-tx node (:tx-ops (tx/prepare {} (plan [good] []))))
        (is (= [{:xt/id :widget-2}] (xt/q node ["SELECT _id FROM widget"])))))))
