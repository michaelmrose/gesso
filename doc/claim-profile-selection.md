# Selected Claim profile: freeze and enumerate

Gesso owns the versioned Claim requirements and job selection. From the
checkout root, create an EDN request (the artifact location is a selected
checkout-relative locator, not a build or receipt verification):

```clojure
{:profile-id :claim-profile/selected-qualification-v1
 :artifact-path "target/claim.js"}
```

```sh
bb assurance:plan request.edn > plan.edn
cat plan.edn
bb assurance:shard-config plan.edn > shard-config.edn
shard enumerate shard-config.edn /tmp/new-claim-enumeration
```

Omit `:selected-job-ids` to select every mapped job, or provide a set such
as `#{:claim-job/requirements}`. The plan always retains all 21 original
controls, including missing controls. `:observers` may record the same
caller-reported statuses accepted by `claim-profile-jobs/selection!`;
omission means unobserved. A selected artifact-requiring job needs a
relative path; a path does not establish the artifact's existence or
correspondence. Inspect the plan's application, source and profile
fingerprints, commands, uncovered requirements and blocked observers
before proceeding. The export recomputes the plan from current declarations
and rejects an altered or stale plan, not merely an altered digest.

Shard's version-1 enumeration config uses existing subprocess command
entrypoints, a 30-minute default per job, and a plan fingerprint in each
unit. `shard enumerate` only creates the job manifest. Do not use
`shard run --inventory` in Gesso: the current Shard implementation rejects
that override in favor of Gesso's exactly-once preflight. Managed dispatch
and receipt correlation are separate work. This plan does not bind Git
revision, environment or artifact bytes, does not establish actual observer
availability, and does not grant qualification or permission.
