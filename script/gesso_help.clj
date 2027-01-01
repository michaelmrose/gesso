(ns gesso-help
  "Explain public Babashka tasks without evaluating their bodies or dependencies."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]))

(def guides
  {"codex"
   "Develop one Profile O revision at a time from a clean application-assurance checkout.
  bb codex:native                   Native terminal without automatic reading or batches
  bb codex:native --preview | less  Inspect all local reading stages without model calls
  bb codex:native --context full    Require staged reading before native discussion
  bb codex:native --status          Live thread, allowance, reading report and lastArchive
  Native turns are saved privately under ~/proj/gessohistory/.local/ when available.
  Set GESSOHISTORY_ROOT to select a different local Gessohistory checkout.
  bb revisions 1                    Second terminal after full reading. Test and commit locally.
  bb revisions 10 &                 Run in background so this shell can request a pause
  After compaction the next edit includes governing sections and recent direction.
  Managed edits wait for a confirmed usage reset. See bb codex:native --status for the deadline.
  bb revisions pause                Finish this revision. Wait for Paused before discussion.
  bb revisions continue &           Finish remaining commits after discussion on this thread
  bb revisions recover &            Resume a stopped batch on its exact thread after restart
  bb revisions cancel               Drop the saved remainder. Keep files, commits and conversation.
  Check bb codex:native --status for batchCheckpoint. Reopen with --resume THREAD_ID
  without new reading turns. Use recover --accept-edits only after reviewing partial edits.
  bb codex:native --context full --effort medium --max-stages 1
                                    Measure one stage, then pause before the next
Full reading accepts --model ID and --effort LEVEL. --max-bytes caps new
prompt bytes. --token-budget stops after a turn reaches the threshold.
  bb codex:native --resume [ID]     Resume here by saved or explicit native ID

  bb codex --preview | less         Inspect local chat reading without model calls
  bb codex                          Read project context, then discuss it
  bb codex --include PATH           Add a tracked source file to chat reading
  bb codex --wait                   Retry confirmed usage limits on this thread
  bb codex --resume ID --wait       Reopen a thread and enable usage retries
  /next                             Implement, test, commit and push one revision
  /run 3                            Repeat up to three times in this thread
  /pause                            Interrupt a turn and keep unfinished edits
  /stop                             Finish this revision and save the remainder
  /continue                         Resume the saved count after discussion
  /help, /status, /quit             Available at the discussion prompt

Fresh chat reads the entire plan before the first prompt. This can use substantial
allowance. Resume with the same ID and selection to skip acknowledged stages.
Questions use read-only access. /next and /run N authorize workspace edits
and publication. During a batch in a terminal, enter /pause or /stop, then
wait for the prompt. Quick tests and Git publication finish before pausing.
Use /pause during a batch wait to stay paused. After exit use bb codex:status
and bb codex --resume ID --wait to reconnect, then /continue for saved work.
Private transcripts are saved locally when Gessohistory is configured.
For unattended work from the shell:
  bb codex:next --preview | less    Inspect the full local selection privately, offline
  bb codex:next -n 1 --wait         Test, commit and push one revision if checks pass
  bb codex:status                   Inspect the last saved attempt for this checkout
  bb codex:next --resume --wait     Continue the latest saved thread
  bb codex:next --resume ID         Select an earlier controller thread
  bb codex:next -n 10 --wait        Continue for up to ten verified revisions

Live runs require Codex, Python 3, Git access and local Gessoskill, Gessoplan
and Ygg checkouts. Managed revisions also require private Gessohistory. Warm REPLs are optional (bb help repl).
A fresh thread reads the entire plan in stages. Each revision refreshes relevant
sources. Reading consumes allowance. --wait retries usage limits. --fresh starts
over in a new thread. Inspect partial edits before resuming an interruption.

  bb codex:inventory --topics
  bb codex:inventory --context database-ownership --depth 0 --manifest

Use bb codex:next --help or bb codex:inventory --help for flags.
See doc/codex-next.md for setup, limits and private history."

   "repl"
   "Choose a loopback nREPL for the classpath you need.
  bb repl [MODE]                 Run in the foreground (default jvm)
  bb repl:start formal           Start one managed process
  bb repl:all                    Start all missing modes in separate JVMs
  bb repl:status                 Check ports and ownership before connecting
  bb repl:restart [MODE|all]     Reload after classpath or startup changes
  bb repl:stop [MODE|all]        Stop managed processes (default jvm)

Append --edn to managed commands, e.g. bb repl:start formal --edn.
One mode returns a map, all modes a vector. Use :port only on success
with :status :running. Other states return nil for :port.

Preferred ports: jvm 10000, formal 10001, cljs 10002, typed 10003,
ansatz 10004, aleph 10005, browser 10006. Managed modes advance by 100 on
collision. Use the port printed by start or status. See AGENTS.md."

   "test"
   "Start small, then widen coverage as needed.
  bb test:quick                   Run the JVM smoke gate directly
  bb test:jvm -n 6                Distribute JVM tests across six Shard workers
  bb test                         Run the standard suite sequentially
  bb test -n 6 --timeout 15m      Pass trailing timeout options to Shard
  bb test:failed -n 6             Retry unsuccessful jobs from the latest complete run

Distributed gates accept -n N (1 to 256) followed by Shard options.
Typed, outbox and session gates run directly. See README.org for prerequisites."

   "qualify"
   "Run native Profile O qualification from a clean repository root.
Check Java 25, native Ygg/Shard, ZFS and all
required observers available. Review confinement before confirming.
  bb qualify:operational [-n N] [--recovery]    Default 6 workers (1 to 256)

--recovery deliberately interrupts a started attempt, collects evidence,
cleans verified clones, checks the evidence again and reruns all 18 jobs.
Successful execution alone does not admit a release. Inspect retained evidence
before cleanup. See doc/claim-profile-selection.md."

   "assurance"
   "Freeze the selection, bind it on the clean host and collect a stopped run.
Keep each run and its evidence together. Use unused paths under target/ and a tracked request or external input.
  bb assurance:plan request.edn > target/plan.edn
  bb assurance:bind-run target/plan.edn > target/run.edn
  # Run the bound selection and wait for it to stop before collecting.
  bb assurance:collect target/run.edn STOPPED-RUN-DIR > target/attempt.edn
  bb assurance:candidate target/run.edn target/attempt.edn

Collection requires an actual run between binding and collection. For the
native workflow see bb help qualify. For standalone dispatch, ordered retries
and review requirements see doc/claim-profile-selection.md."

   "build"
   "Run from the project root. These tasks overwrite generated assets.
  bb runtime     Compile the Live browser runtime to resources/public/js/gesso-live.js
  bb themes      Build resources/public/gesso/themes.css
Use bb test:advanced and bb test:themes to check the builds."

   "clean"
   "Inspect ygg status --edn and preserve the evidence you need first.
  bb clean       Invoke ygg clean to remove verified worker clones
Run only after workers have stopped. Run history and source snapshots remain."})

(def arguments
  {"plan" "REQUEST.edn" "shard-config" "PLAN.edn" "bind-run" "PLAN.edn"
   "run-config" "RUN.edn" "managed-inventory" "RUN.edn"
   "managed-manifest" "RUN.edn JOBS.edn"
   "run-shard" "RUN.edn INDEPENDENT-CHECKOUT NEW-RUN-DIR"
   "run-narrow-shard" "RUN.edn INDEPENDENT-CHECKOUT NEW-RUN-DIR"
   "collect" "RUN.edn STOPPED-RUN-DIR" "candidate" "RUN.edn ATTEMPT.edn"
   "retry" "ORIGINAL-RUN.edn ATTEMPT.edn [ATTEMPT.edn ...]"
   "compare" "LEFT.edn RIGHT.edn"})

(defn group-name [task]
  (cond
    (= "revisions" task) "codex"
    (#{"themes" "runtime"} task) "build"
    :else (first (str/split task #":"))))

(defn show! [config args]
  (let [tasks (into (sorted-map)
                    (for [[k spec] (:tasks (edn/read-string (slurp config)))
                          :when (and (symbol? k) (:doc spec) (not (:private spec)))]
                      [(str k) (:doc spec)]))
        [topic & more] args
        group (when topic (group-name topic))]
    (cond
      (or more (and topic (not (or (tasks topic) (guides topic)))))
      (do (binding [*out* *err*]
            (println "Unknown help topic:" (str/join " " args))
            (println "Use bb help for topics or bb tasks for exact names."))
          2)

      (or (nil? topic) (= "help" topic))
      (do (println "Usage: bb help [TOPIC|TASK]    or    bb TASK --help")
          (doseq [name (sort (keys guides))]
            (println (format "  bb help %-10s %s" name (first (str/split-lines (guides name))))))
          (println "Try bb help test:browser or bb tasks for the complete task list.")
          0)

      :else
      (do (when-let [guide (guides group)] (println guide))
          (println)
          (doseq [[task doc] tasks
                  :when (or (= task topic) (and (= group topic) (= group (group-name task))))]
            (println (str "bb " task
                          (when (= "assurance" group)
                            (str " " (arguments (second (str/split task #":")))))))
            (println "   " doc))
          0))))
