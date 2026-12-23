# JudgmentLLM compatibility contract

## Ordinary managed setup

Install the reviewed JudgmentLLM build in a trusted local Python environment.
Put its console on PATH, or set the rubricLLM backend option if you use more
than one installation. Use `rubricllm_backend(managed = TRUE)` to verify the
ordinary managed setup without provider credentials. Automatic managed PATH
discovery prefers the current reviewed build and can use the supported
fallback. A console you name explicitly is checked directly so setup errors
point to that selection.

A managed installation can report a vetted runtime through the versioned
compatibility contract. Researchers do not need to approve a Python hash,
runtime profile identifier or model-specific study record. If the ordinary
installation is incompatible, follow the [JudgmentLLM managed setup
guide](https://github.com/shmercer/judgmentLLM/blob/main/docs/managed-authority.md)
to install its supported fallback. Keep the original store and installed
backend required by an existing saved run. With automatic PATH discovery,
rubricLLM can find the reviewed build recorded for that run when multiple
installations are available. A different runtime can open or continue a run
only where JudgmentLLM has verified that compatibility.

Provide normally configured credentials for an explicit execution command.
Planning, exact previews, local discovery, and verified result reopening do
not use provider credentials. Request opt-in caching only through the
typed execution and prompt controls on an installed route that supports it.
Use `progress = TRUE` in a script to see useful phase, count and elapsed time
messages. `FALSE` suppresses progress without changing deadlines, recovery or
what the provider receives.


This records the installed JudgmentLLM console boundary for preflight,
results, and live or managed bulk-live scoring. Scoring acceptance uses the
offline mock route.

## Backend identity

The reference is JudgmentLLM commit [2e1073b](https://github.com/shmercer/judgmentllm/commit/2e1073becde390151d30232e93cce74d58a67822),
built offline as `judgmentllm-0.1.0a3-py3-none-any.whl`. The exact reference
wheel SHA-256 and schema identities are recorded in
[`inst/compatibility.json`](../inst/compatibility.json). The fingerprint
identifies that artifact, not every wheel rebuilt from the same source.
Installation provenance has to establish the reviewed artifact; the plain-text
`judgmentllm --version` output only checks the version string. A version
mismatch or malformed output is an explicit compatibility error. The package
does not install or call the backend as part of loading or ordinary tests.

## Process and data boundary

- Pass arguments as separate tokens. The process exit, stdout and stderr are
  distinct. Except for commands such as `--version`, request `--json` and
  parse the final control envelope when present. Exit 0 means the command
  succeeded, not that the run is complete; 1 is execution/internal failure;
  2 is usage, validation, unsupported capability, or unknown resource; 3
  can carry a partial result and durable run identity; 130 is a handled
  interruption with available state after cleanup. An abrupt stop or process
  timeout can leave stdout empty and progress only on stderr. Preserve the
  known run handle, re-query the same store, and do not infer provider
  cancellation or start a new submission. The observed version 1 keys are
  `schema_version`, `command`, `status`, `run_id`, `run_status`,
  `artifacts`, `data` and `error`. An error object exposes `category`,
  `message` and `retryable`. Do not equate transport errors with missing
  results, or treat versioned stderr events as result rows.
- Preserve run and member IDs as character values, including leading zeros.
  Store handles are paths plus IDs, not embedded databases. Read public JSONL
  and R-compatible CSV exports and their manifest metadata, not backend SQLite.
  Export success can describe an incomplete source; retain `row_count`,
  `incomplete_source`, view and artifact identity. Do not turn missing
  probabilities or scores into zero.
- Match each field's semantics on the pinned backend. Preserve explicit zero,
  `FALSE`, or null where distinct; do not override defaults, change model or
  endpoint, silently fall back, or repeat uncertain submissions.

### Launcher and cleanup limits

The launch path must resolve to a regular executable file. Use trusted,
stable installations of both rubricLLM and JudgmentLLM. The launcher screen
rejects obvious format mismatches before starting a process. On Unix,
processx starts the package-built launch helper after checking its installation
fingerprint and R platform. Every Unix source install builds the helper anew
before recording its fingerprint. The helper uses `execv()` on the absolute
backend path, with the original arguments and child environment. It performs
no PATH search or implicit shell fallback and keeps the same process ID on success.
The helper reports launch rejection separately from the backend's stdout,
stderr and exit status. Reinstall rubricLLM if the helper is missing or its
installation check fails. Windows uses the existing direct `.exe` launch.
The allowlisted child environment sets `PYTHONNOUSERSITE=1` for version
probes and backend commands.
The launcher opens both output pipes in binary mode so byte limits and UTF-8
validation apply to the original stream bytes.

The runner enables `cleanup = TRUE` and `cleanup_tree = TRUE` as garbage
collection fallbacks. On timeout, output failure, or R interruption, it calls
both `kill()` and `kill_tree()` to reach marked descendants after the process
leader exits. The tree lookup uses the processx environment marker. It can reach orphaned
descendants on Linux when the marker remains visible, as exercised by the
offline fixture. On macOS, system restrictions can hide the marker. On Windows,
processx also registers the child in a Job Object that closes when R exits.
Tree cleanup is best effort on all platforms because processes can drop the
marker or be inaccessible. Tree lookup can extend past the subprocess timeout.
Local cleanup establishes no remote run outcome.

## Verified offline public entry points

| Operation | Installed command and confirmed result |
| --- | --- |
| Input and plan | `validate --config … --json` and `plan --config … --json` support V3 and V4 offline. V3 uses the unversioned plan payload. V4 records run-spec version 4 and a plan version of 1 for the base Decisions plan, 2 for TypeSafe Jev, or 3 for Gemini Decisions. |
| Preset authoring | `templates list` supplies the installed catalog as console text. `templates init --preset NAME --output PATH` copies source to a new local file. Both run offline. |
| Exact preview | `templates preview`; revision-2 generative previews expose rendered text and output schema/commitment. V4 preview version 1 exposes shared input and separate named questions. |
| Live and managed bulk-live lifecycle | `run` starts the mode set in the configuration. `runs status` and `runs list` inspect local state. `resume` recovers the specified run, and `runs cancel` stops scheduling an idle run locally. |
| Native Batch | Synthetic `batch prepare`, `batch submit`, `batch collect` and `batch status` succeeded through the installed console. Wait is `batch collect --wait`, not a separate command; remote cancel and retry are route-specific. |
| Export | `results export` and `results provenance` emitted versioned metadata from the synthetic Batch, including two R CSV rubric rows and a version-1 native Batch audit manifest referring to normalized-result schema 1. |
| Errors and credentials | Invalid configuration and missing stores yielded exit 2 and structured errors. `auth status --json` reports offline credential status and logical sources. The R status, separately authorized verification and scoped process handoff are documented in the [credential contract](credentials.md). |

## R API direction

The offline preflight, live lifecycle, and Batch preparation, submission,
status and wait signatures below are implemented. The export accessor
signatures describe planned workflows. `backend`
selects the installed executable. `spec` carries typed input and explicit
provider, endpoint and model. `run` carries the exact character run ID and
store path.

| Signature | Return contract |
| --- | --- |
| `rubricllm_backend(executable = NULL)` | Backend descriptor with explicit executable identity and checked version. |
| `validate_scoring(spec, backend = NULL, exhaustive_rendering = FALSE)` | Version-1 envelope with structured `data$issues` and `data$valid`. Explicit exhaustive validation renders every scheduled request. A validation rejection includes the backend exit status 2. |
| `plan_scoring(spec, backend = NULL)` | Version-1 envelope with `data$logical_tasks`, `data$requests` and available grouping and estimate fields. |
| `preview_scoring(spec, item_id = NULL, trait = NULL, backend = NULL)` | Exact rendered content for the selected item and request. A member trait selects its original request with `--trait`. Omit both selectors to request the redacted explicit-cache report for an explicit-cache spec. |
| `score_responses(spec, run_dir, backend = NULL, api_key = NULL, timeout = 3600, mock_fixture = NULL, recovery_safe = FALSE, progress = NULL)` | Blocking live or managed bulk-live scoring from the typed specification. Returns a durable completed or partial handle. |
| `read_scoring_run(run_dir)` | Read the saved handle in a fresh R session without the backend. |
| `scoring_status(run, backend = NULL)` | Credential-free local status envelope for a saved ID or a read-only candidate with `candidate_run_id` and `candidate_status` after interruption or an unknown outcome. |
| `resume_scoring(run, backend = NULL, api_key = NULL, timeout = 3600, mock_fixture = NULL, retry_task_ids = NULL, retry_id = NULL, allow_completed = FALSE, use_frozen_snapshot = FALSE, progress = NULL)` | Resume envelope for the original run. Explicit controls authorize an exact mock ordinary-live subset retry or verified original full-capture snapshots. |
| `stop_scoring(run, backend = NULL)`, `cancel_scoring(run)` | Local stop envelope from `runs cancel` for the saved ID. Provider cancellation for live handles signals `rubricllm_scoring_cancel_unsupported` before dispatch. |
| `prepare_scoring_batch(spec, run_dir, backend = NULL, mock_fixture = NULL)` | Local preparation receipt for the exact frozen native Batch run. |
| `submit_scoring_batch(run, backend = NULL, api_key = NULL, timeout = 3600, mock_fixture = NULL, deadline_seconds = 30, max_io_steps = 1024L)` | Original Batch handle with the backend acknowledgment and known accepted job identities. The backend bounds are separate from the R subprocess timeout. |
| `collect_scoring_batch(run, backend = NULL, wait_seconds = NULL, poll_interval_seconds = NULL, api_key = NULL, mock_fixture = NULL, openai_study_seal = NULL, deadline_seconds = NULL, max_polls = NULL, max_io_steps = NULL, max_result_rows = NULL, progress = NULL)` | One `batch collect --wait` invocation against the original receipt. Requires the explicit reviewed console. Sealed OpenAI collection also supplies the original store's `scoring.json`. Returns the validated envelope, including pending exit 3, and the original handle. |
| `publish_scoring_results(run, backend = NULL, save_reference = FALSE)`, `scoring_results(run, handoff_sha256, backend = NULL)` | Publish a settled OpenAI Decisions cut explicitly. Reopen the saved result reference or supply an exact historical digest to read normalized results and linked physical usage. |

### Grouped OpenAI Decisions result handoff

The [#199 pin](documentation-release.md#grouped-openai-decisions-results-pin)
adds separate credential-free `results publish-decisions` and
`results open-decisions --handoff-sha256` commands using the original run ID
and store. R requires the recovery-safe handle and saved preparation seal.
The [#200 pin](documentation-release.md#openai-decisions-results-pin) supports
both grouped and explicit single-question runs using the same handoff format.
Publication verifies the original preparation before creating derived
artifacts. Reopening invokes only the backend identity probes and the
read-only open command. R verifies the receipt and manifest digests and the
same result and companion bytes it parses. It checks the original seal and
joins each result to its question and physical submission at the verified
cut. An unbound handle or a same-version wheel with a different installed
payload receives an explicit error.
The reader verifies only the console selected by the ordinary discovery
precedence. A compatible console already configured for R or first on
`PATH` needs no per-call backend path. Supporting one default console for
other scoped workflows requires a single reviewed wheel that also provides
their required public commands and schemas, followed by an exact pin and
installed offline checks for those workflows.
[Public CLI contract](https://github.com/shmercer/judgmentllm/blob/d57a4d902a0f02aa9fa150cbccdb1ae57f4c1294/docs/cli-spec.md#grouped-decisions-result-handoff)

With `save_reference = TRUE`, R atomically saves one verified cut in
`rubricllm-result-reference.json` beside the original run handle. The
reference binds the digest to the saved store, run ID, preparation
identity and source seal. Repeating the save verifies the existing cut.
A competing publication of a different cut cannot replace the reference.
The Linux helper validates bounded reference bytes through a regular-file
descriptor opened without following links. It checks file and store
identity around synchronization and links a new reference from an
unnamed file in the original store.
Omit `handoff_sha256` to use that one reference. A missing, ambiguous or
stale reference stops reopening. An explicit digest selects its exact
historical cut independently of the R reference.

### Live run handle

`spec` already contains the response source and rubric. Set the provider,
endpoint, model and execution mode explicitly. Use `"live"` or `"bulk_live"`.
The package stages typed JSON in a newly created local store. One scoring
process runs `judgmentllm run --config FILE --store STORE --json --scoring-receipt`
after the credential-free version probe. Use the `scoring_receipt_backend`
wheel from the compatibility record. The optional `--mock-fixture FILE` goes
only to `mock/synthetic`. JudgmentLLM assigns the run ID for this default path,
including for explicit V4 auto grouping. The closed v1 receipt carries only
the original ID, typed command outcome and available processing state and
counts. The R handle keeps the caller's original store and route. Older saved
handles remain readable. [JudgmentLLM receipt schema](https://github.com/shmercer/judgmentllm/blob/71d4ce498cf37bad5ec0ec4a7c710549dbb3579f/docs/data-contracts.md#original-scoring-receipt-v1)

#### Ordinary grouped Decisions progress on POSIX

`score_responses(progress = NULL)` requests progress in interactive R.
`FALSE` keeps scoring quiet without probing for progress. `TRUE` also
requests progress in scripts. These controls apply to ordinary V4 grouped
OpenAI Decisions rubric scoring in live and managed bulk-live. Other
configurations, recovery-safe starts, Windows and older backends use the
usual invocation.

The R launcher probes the selected executable with credential-free
`--capabilities`. The probe must exit successfully and return a JSON
array containing `openai-decisions-grouped-rubric-scoring-receipt-progress-v1`.
The launcher then adds `--progress-jsonl` to the original
`run --json --scoring-receipt` invocation. The verified wheel is listed under
[`scoring_receipt_progress_backend`](documentation-release.md#scoring-receipt-progress-pin).

The launcher accepts only bounded, validated v1 `live_progress` records.
It displays verified stages, monotonic elapsed seconds and available
logical and physical counts. Live reports transitions. Managed bulk-live
can also report the first committed result group and later commits
at least ten seconds apart. The backend determines the cadence. Provider
timing, scheduler limits and retries use their existing controls.

Summaries go to the process's standard error via a separate best-effort
display process. R message handlers and `sink(type = "message")` do not
receive them. A full or closed sink can drop progress. The typed stdout
receipt and exit still govern the scored outcome and recovery.
[Backend event contract](https://github.com/shmercer/judgmentllm/blob/99f5b18c68f7c0a7766fa1d50f2691e61814b65b/docs/cli-spec.md#decisions-live-progress)

#### Original outcome and recovery

The ordinary store contains `scoring.json`, version 1 `run-handle.json` and backend
records. The handle records the absolute store and backend version, route,
requested mode, available run ID and state, exit status, outcome and counts. It starts
with `outcome = "unknown"` before launch and is replaced atomically when the
CLI returns a valid receipt. A malformed receipt, signal or timeout can leave the run ID
unknown. Open a saved handle with `read_scoring_run()` for the recorded
outcome. Use `scoring_status()` for current status. If interruption or an
unknown outcome left the handle without an ID, R uses local
`runs list --store STORE --limit 2 --json` and requests status only for a
sole record matching the saved scope. Membership in that store and a matching
route do not prove the record belongs to the original launch. A failed receipt
without an ID is rejected before any CLI lookup.

Candidates remain read-only. The pinned CLI provides no public binding from an
unbound R launch receipt to a discovered record. Without the original ID in
the saved receipt, resume and stop signal `rubricllm_run_identity_error`
before any CLI lookup. Preserve the original store, typed configuration and
source files.

Exit 3 returns a partial handle with the backend's counts and state. A typed
command or process failure includes the handle after staging. Exit 130 and
R interruption signal `rubricllm_scoring_interrupted`. `stop_scoring()` uses
the backend ownership lock. An active foreground call can be interrupted in
its R session. Accepted or unresolved work can remain at the provider. The
live CLI has no operation to request provider cancellation. `batch cancel`
is the separate, route-specific native Batch operation tracked for R in
[#13](https://github.com/shmercer/rubricLLM/issues/13).

The version-1 control response reports the exact run ID, backend state,
executor activity, counts and submission certainty.
`resume_scoring()` ordinarily passes `--run`, `--store` and the original
staged file to the CLI's top-level `resume`. Pass the same `mock_fixture` again if one was
supplied. JudgmentLLM controls recovery, including unfinished work and
authoritative reconciliation. The default retains unresolved submissions and
partial exit 3 as reported. The original handle remains the receipt of
`score_responses()`.

Explicit ordinary-live retry on `mock` / `synthetic` passes one `--retry-task`
per selected task and the stable `--retry-id`. `allow_completed = TRUE`
passes `--allow-completed`. The
backend validates exact membership within one original request, rejects
incompatible reuse of the ID, and retains earlier attempts.
R passes `--use-frozen-snapshot` and omits `--config` whenever
`use_frozen_snapshot = TRUE`. JudgmentLLM restores the sealed configuration
from verified full-capture snapshots even when the staged file still exists.
Minimal capture requires ordinary resume with unchanged sources. Omitted
booleans use the CLI defaults. Explicit `FALSE` uses the corresponding
negative flag.

R rejects explicit production ordinary-live retries before dispatch. OpenAI
Decisions seals the declared `account_scope` and resolves the current key
for a new send. The pin lacks a public check that the credential belongs
to the original account. [JudgmentLLM #144](https://github.com/shmercer/judgmentllm/issues/144)

On this pin, a socket-isolated V4 managed bulk-live mock retry with two
questions per original request and an explicit requests-per-minute limit
committed a retry operation and timed out without a new result. R rejects
explicit managed bulk-live retry before dispatch. Conservative managed
bulk-live recovery remains available. The retry path needs backend
verification under [JudgmentLLM #113](https://github.com/shmercer/judgmentllm/issues/113).

To get the available attempts, run the public offline export separately.
Save the JSON control response and use its `artifacts.export` path with
`read_rubric_results(path, export = control_json)`. Its
`export$data$incomplete_source` reports the backend's completeness flag.

```sh
judgmentllm results export --run RUN_ID --store STORE --json
```

The installed Linux check exercises the V4 mock route with completed,
partial and failed outcomes. It verifies managed bulk-live scheduling with
the same CLI command and handle format. Native Batch remains a separate
workflow. The pinned CLI's V3 generative mock with the
current presentation is rejected at execution with `unsupported_capability`.

### Managed bulk-live and grouped Decisions

`execution_spec(mode = "bulk_live")` selects JudgmentLLM's live scheduler.
Set `bulk_limits = list(requests_per_minute = ...)` to cap request starts.
The backend rejects production `tokens_per_minute` at this pin because it has
no verified input, output and reasoning bound. Validation and execution use
the exact requested route and mode, and an unsupported capability ends the
call without resubmitting in another mode. Authenticated Decisions
qualification is tracked in [JudgmentLLM #113](https://github.com/shmercer/judgmentllm/issues/113).

Omit V4 `request_grouping` for the independent one-question baseline. For
shared-input grouping set `request_grouping = list(mode = "auto",
max_questions_per_request = 2L)`. The backend packs eligible questions for
each response occurrence in rubric order, within the user and endpoint
limits. Different response IDs remain separate even when their text matches.
See [Live and Bulk Scoring](../vignettes/live-and-bulk-scoring.Rmd).

#### Bound V4 auto grouping

Set `score_responses(recovery_safe = TRUE)` with a scoped grouped Decisions
wheel and explicit V4 auto grouping in either live mode. The opt-in selects
the receipt lifecycle for this call, leaving
the serialized scoring specification and ordinary default unchanged.
A failed bound attempt leaves the original store for reconciliation.
[JudgmentLLM #186](https://github.com/shmercer/judgmentllm/pull/186)

1. R stages the original configuration and a version-2 `run-handle.json`
   with a preassigned string run ID and resolved store. It calls
   `runs prepare-identity` and saves the returned identity before the single
   `runs prepare` call. The installed Linux helper synchronizes the
   configuration file, identity file, store directory and its parent before
   that call. R keeps the identity file in place and records the outcome in
   `run-outcome.json`.
2. `runs preparation-proof` must match the saved ID, store and identity.
   R checks the returned seal against the prepare or status response. For
   bound dispatch it records `source_manifest_sha256` in
   `preparation-proof.json`. The
   proof file includes the original address and identity. Atomic hard-link
   publication keeps an existing receipt intact. R reuses it only when the
   original address, identity and seal agree. The same helper synchronizes
   the identity and proof files and directories before bound start. JudgmentLLM
   seals the source files, execution mode, rubric questions and ordered
   grouping. The backend's `planned_requests` reports the scheduled count.
3. For stock `mock/synthetic` or supported OpenAI Decisions on #190, `runs start`
   receives the original run ID, store and expected seal.
   It rechecks the original inputs under executor ownership. On a lost
   prepare or start reply, status or resume verifies the original proof.
   Resume replays only the original bound start. Missing or inconsistent
   proof requires reconciliation. Verified status checks any existing proof
   receipt and leaves the store unchanged, including when sync is unavailable.
   An unresolved acknowledgment stays on the original attempt under backend
   recovery rules.

Bound preparation and start require the installed Linux receipt-sync helper
and a persistent local filesystem admitted by that helper. Installed
verification used Linux ext4. macOS, Windows and filesystems outside the
helper's scope remain unqualified for bound dispatch. A synchronization
failure blocks dispatch. Host-crash persistence depends on the storage
device honoring successful flushes.

Use the `ordinary_grouped_openai_decisions_backend` wheel for bound
OpenAI Decisions execution. R passes the configured OpenAI credential
only to `runs start`, including when resuming. The backend verifies the
committed preparation under executor ownership and requires no separate
approval artifact. A probe of public start help distinguishes the #186
preparation-only contract from the #190 start contract at the same nominal
version. Verify wheel identity independently of the help and version probes.

Grouped Gemini on older preparation-compatible wheels returns
`outcome = "prepared"`, as does OpenAI Decisions on #186. A backend
state of `submitted` for these local
preparations records the seal. Read `submission_certainty` and `decisions`
to distinguish physical sends, unresolved evidence and reported usage.
Keep the original inputs and omit custom fixtures, credential overrides,
snapshot recovery and explicit retry controls for bound recovery.
[Installed verification](documentation-release.md#ordinary-grouped-openai-decisions-pin)

The #200 wheel also admits V4 OpenAI Decisions with explicit
`request_grouping = list(mode = "single")` in either live mode. R verifies
the installed payload before staging and uses the same bound handle and
original preparation proof. Grouping stays committed in the sealed
configuration. The CLI uses one physical request per logical question.
[Independent scoring verification](documentation-release.md#openai-decisions-results-pin)

With the verified Gemini backend entry, the same receipt and proof support
V4 `gemini/decisions` on `gemini-decision-1` with explicit `auto` or `single`
grouping in live and managed bulk-live. Only sealed start receives the selected
session credentials. Resume calls the same start against the original seal.
The settled cut requires V3 handoff, V4 provenance and physical rows, and
agreement on the result, usage and event high-water marks. The R reference
retains the original seal and exact cut digest. Gemini rejection evidence is
read from the physical row through `scoring_usage()`.
[Backend pin and scope](documentation-release.md#bound-gemini-decisions-pin)

The verified Gemini wheel can serve the same OpenAI bound workflow and its
V1 result handoff. For consoles with the current OpenAI bound start command,
R requires a reviewed payload for publication and reopen before dispatch,
including quiet start and recovery. Grouped progress also requires the
advertised bound progress capability. The historical grouped start-only
contract on #190 remains available.

The verified JudgmentLLM #205 `jev_decisions_results_backend` payload also
supports the bound OpenAI and Gemini starts and readers. It adds V4
`typesafe/systemone` on `jev-1.14.0`, with explicit `auto` or `single`
grouping in `live` and `bulk_live`. R requires this exact payload for Jev
before staging, and the original preparation proof before sealed start.
The execution child receives the configured `TYPESAFE_API_KEY`. The Jev
cut uses handoff V4, bound source manifest V10, provenance manifest V3,
question rows V1 and physical rows V3. The original seal and result, usage
and event high-water marks bind the cut. `scoring_usage()` returns one row
per physical submission and includes definitive rejection evidence. The
backend leaves ambiguous sends unresolved and blocks publication for them.
[Installed check](documentation-release.md#bound-jev-decisions-pin) ·
[Jev handoff contract](https://github.com/shmercer/judgmentllm/blob/fdd23880b1c83ae62182e0e377aff1793bb0ee39/docs/data-contracts.md#typesafe-jev-rubric-result-handoff-v4)

The reviewed #201 wheel supports the same grouped and independent result
handoffs and can reopen saved #199 grouped and #200 grouped or independent
cuts using the exact original digest. For bound OpenAI Decisions with V4
auto grouping in `live` or `bulk_live`, the same executable must advertise
`openai-decisions-grouped-rubric-bound-start-progress-v1`. R checks the
installed payload and uses the execution mode and grouping in the manifest
verified by the original preparation proof. R then adds `--progress-jsonl`
to the original `runs start --json` and drains a POSIX stderr pipe using the
ordinary Decisions progress reader. When progress is unavailable or disabled,
R uses the same verified bound start without the flag.

Progress begins when JudgmentLLM reopens the saved preparation for execution.
The earlier preparation and proof calls stay quiet. The existing terminal
envelope controls the outcome. Advisory counts omit unavailable fields, which
can occur while recovering prior sends. Read `pending_tasks` for outstanding
logical work, `unsuccessful_results` for committed unsuccessful result rows,
and `unresolved_submissions` for uncertain physical sends. A failed display
write or a dropped frame leaves the original run receipt and recovery rules
in effect. [Installed verification](documentation-release.md#bound-decisions-progress-pin)

##### Shared console progress acceptance

Include the following stages in the shared R console progress check for
live and managed bulk-live. Use the existing backend stage events where
available, and use the shared event contract when it lands in R.
[JudgmentLLM #103](https://github.com/shmercer/judgmentllm/issues/103)

| Stage | Acceptance |
| --- | --- |
| Prepare | Show reservation of the original run and local preparation before any send. |
| Proof | Show whether the original preparation was verified or blocked. |
| Start | Show execution of the verified original run and its reported counts, including partial or unresolved work. |
| Recovery | Show proof verification and continuation on the same run after an interruption, with prior successful and uncertain requests accounted for. |

Test that stages appear before return in an interactive R subprocess in
both modes. Check
quiet operation, bounded output, no assessment or credential material,
and preservation of the machine envelope and original attempt counts.
The #186 pin has coarse stderr events. Shared console presentation of
these stages remains part of the #103 adoption work.

The handle's `mode` records the request. The pin's run and status envelopes
report route, outcome and counts. Version-1 normalized result rows carry
the executed mode and logical attempt IDs. Use
`judgmentllm results provenance --run RUN_ID --store STORE --json` for
physical accounting. Join Decisions questions to physical submissions by
`identity.submission_id` and use the backend's physical totals and selected
usage. Keep local scheduling reservations separate from reported usage and
cost. The installed synthetic check verifies four logical rows for two
grouped physical requests, with two reservations and usage records. It also
verifies incomplete typed results and fresh-session recovery.

`read_rubric_audit()` reads the synthetic Decisions version-1 manifest.
The pinned CLI also publishes production Decisions and generative bulk-live
provenance with different manifest contracts. Preserve those public bundles
for analysis and separate R import qualification under
[#31](https://github.com/shmercer/rubricLLM/issues/31) and
[JudgmentLLM #115](https://github.com/shmercer/judgmentllm/issues/115).

### Native Batch preparation and submission

The R wrapper stages the original typed configuration, saves a unique run ID
and invokes `batch prepare --run ID --store STORE --config FILE --json`. The
preparation receipt binds that ID, the original store and the preparation manifest
SHA-256. The backend can report `run_status = "submitted"` for a local seal.
Check `data$batch$accepted_jobs` and `data$batch$unresolved_operations` for
submission evidence. The V2 mock configuration is an explicit typed subset
with the built-in prompt and generation controls. Production uses the
existing V3 configuration.

`scoring_status()` dispatches `batch status --run ID --store STORE --json`
with a credential-free environment. After a lost prepare response, an exact-ID
status with a verified seal and zero accepted jobs or unresolved operations can
save the preparation receipt. That receipt has a separate path so an in-flight
prepare or recovery cannot overwrite a submission acknowledgment.
Submit requires the verified receipt and checks this local snapshot.
It then claims the store once and invokes
`batch submit --run ID --store STORE --config FILE --deadline-seconds SECONDS --max-io-steps STEPS --json`.
R validates both backend bounds and requires at least five extra seconds in
the subprocess timeout before claiming the store. The optional mock
fixture is passed to prepare and submit only on the synthetic route. The
handle stays bound to the original run if a submit control response is lost.
The R claim also excludes concurrent R submitters. It survives process loss
even if the launch failed before dispatch. Keep the backend files and the R
receipt together in the dedicated local store.

For mock and OpenAI acknowledgments with accepted jobs, R runs local
`results provenance --run ID --store STORE --json`, checks the export's
run and preparation identity, and verifies the published byte length,
SHA-256 and row count of `jobs.jsonl`. The handle keeps the backend's
`shard_id`, `submission_id` and `remote_id` fields. The accepted jobs reader
uses the shared version-1 job record under the mock audit v1 and OpenAI
audit v2 manifests. Exit 3 preserves partial or unresolved work, including
accepted jobs when present. An export failure leaves the acknowledgment
saved with job ID evidence unavailable through that handle. Inspect the
original provenance with the same public CLI command.

For historical single-member score-only Haiku, R preserves the complete typed
`data.create_receipt` and matches its seal to `data.source_manifest_sha256`.
R asks JudgmentLLM to verify the named v3 cut and checks the public jobs
and operations companions against the accepted instance and remote IDs,
shard, run and exact acknowledgment. Collection verifies that acceptance
before retrieving results, then exposes the verified collection cut
ID through `attr(collected, "bundle_id")`.

After an interrupted R submission, a fresh collector can bind an accepted
receipt from the named v3 audit. When local status shows an unresolved
create and acceptance has yet to be projected, the #192
`batch status --refresh` path verifies the committed acknowledgment
before reconciling it and retrieving the original job with the original
key. R persists the exact receipt from the verified audit before collecting
results. An unresolved create without that acknowledgment stays blocked.

The pinned installed console supports mock Batch and V3 OpenAI Responses
and Chat Completions prepare and submit. The production verification here
ends at offline preparation. Anthropic Messages V14 and Gemini Developer
V15 are local preparation and status scopes on the general pin. The
scoped #192 wheel supports the ordinary single-member Haiku native-schema
route. The [#214 wheel](documentation-release.md#ordinary-messages-batch-pin)
supports direct Haiku 5.5 and Sonnet 5.5 native rubric submission and
receipt-backed collection. R checks the exact installed payload before
enabling direct execution. R calls `batch create-proof` with the original run, store and
preparation seal to verify the original receipt and exact shard, submission
and remote job IDs. When acceptance was committed before interruption, the
proof can recover it before projection. R passes the proof digest as
`--expected-create-proof-sha256` on every collection pass and checks the
echo from the owned job session before attaching the receipt. A v3 bundle
published with that same console can be reopened by explicit bundle ID.
Configured Gemini Developer V16 has its own reviewed native JSON Schema
wheel and uses the configured Developer key. The separate sealed keyring
CLI route requires its keyring module. [Configured Gemini Batch](#saved-gemini-developer-batch-audit-inspection)

#### Ordinary direct OpenAI Responses Batch

The [#212 wheel](documentation-release.md#ordinary-openai-responses-batch-pin)
supports ordinary native rubric Batch for exact GPT-6 Luna and GPT-6.1 Terra.
The V13 preparation binds the original staged configuration. R selects the
proof-required handoff for native Responses output and records that selection
with its permanent submit claim before starting the child. JudgmentLLM owns
route admission, credential continuity and the original upload/create.
If the staged configuration has changed, a verified full-capture copy can
identify a historical text run. The backend still receives the staged file
and checks its binding. Ordinary native output requires the original staged
configuration before R claims the store.

R saves `data.create_receipt` from ordinary submit, then checks
`batch create-proof --manifest-sha256` offline. The proof binds the original
run, manifest, shard, submission and remote job. Saved proof digests are
supplied on subsequent proof reads and must agree. After a committed
acknowledgment is lost, R uses the offline proof to recover the original
receipt. Unresolved or mismatched evidence stops collection before
credentialed dispatch. The collector requires the same digest under
backend ownership and R checks its echo before attaching the receipt.
R reopens an explicitly published v2 bundle by ID and checks its create
operation against the saved receipt. The historical sealed workflow still
uses its explicit seal.

#### Collection pass bounds

On the scoped `batch_wait_backend` pin, `collect_scoring_batch()` maps
`deadline_seconds`, `max_polls`, `max_io_steps`, and `max_result_rows` to the
corresponding hyphenated flags on `batch collect --wait`. Omitted values leave
the flags absent. The wait path rejects a zero deadline and more than 30
polling rounds. An extended wait also rejects a pass deadline above 30 seconds
and uses at most one polling round per pass. JudgmentLLM enforces approval
limits, records partial progress, and owns collection and resumption.
[Pinned native Batch wait contract](https://github.com/shmercer/judgmentllm/blob/22fd18f4b83fba3b29c5043e804644157a0a0ab7/docs/native-batch.md#wait-for-accepted-jobs)

#### Collection progress on POSIX

With a capable console, R adds `--progress-jsonl` to `batch collect --wait
--json` for interactive sessions and when `progress = TRUE`. The
credential-free help probe verifies this flag for the selected console.
`progress = FALSE` uses ordinary quiet collection. Older consoles and
Windows use the ordinary path by default and reject an explicit
`progress = TRUE` request.

The same process launcher drains stdout and stderr. It supplies an explicit
POSIX pipe for stderr in progress mode because the ordinary processx
connection is a socket on POSIX. The stderr reader consumes chunks of up to
8 KiB and holds up to 511 bytes of an unfinished line.
It skips oversized lines through their LF and displays only version-1
progress frames with the exact field set, fixed enums and bounded numbers.
The R message uses local counts and elapsed seconds. Diagnostic text,
unknown events and an unterminated final line are discarded in progress
mode. The transport keeps its separate bounded capture of the terminal
stdout JSON and validates the returned Batch outcome and original receipt
using the existing checks.
[Pinned JudgmentLLM R interoperability contract](https://github.com/shmercer/judgmentllm/blob/87f0057bb5fcbdfc464cd48ac7b09d3944145838/docs/r-interoperability.md#streaming-batch-collection-progress)

#### Saved OpenAI Batch audit inspection

`scoring_batch_provenance(run, bundle_id, backend = NULL)` calls
`results provenance --run ID --store STORE --bundle-id BUNDLE_ID --json`.
Publish the current OpenAI Batch v2 cut with the same explicitly selected
audit console and `results provenance --run ID --store STORE --json`.
Use the returned `data.manifest.bundle_id` and the original R receipt to reopen it.
JudgmentLLM verifies the named cut, its snapshot attestation, and original
member, request, attempt, submission and fact identities in the store.
R binds the response to the original preparation hash, store, run, bundle
ID and any accepted jobs in the receipt. It reads the JSONL companions
against the returned manifest and marks the bundle `"verified"`.
Missing members keep null evidence and empty result ID lists. The envelope
reports the run's current status and the manifest describes the historical cut.
[JudgmentLLM #145](https://github.com/shmercer/judgmentllm/pull/145)

`read_rubric_audit()` reads detached Batch v1 and OpenAI Batch v2 files with
`verification = "not_verified"`. Earlier v2 exports lack the attestation
required for a named reopen. A command failure leaves the error visible.

For [#16](https://github.com/shmercer/rubricLLM/issues/16),
`scoring_batch_usage(run, bundle_id = NULL, backend = NULL)` uses the same
verified audit reader. Omit `bundle_id` for the original store's saved settled
reference, or supply it to select a named historical cut. The data frame keys
the cut with the source manifest SHA-256, run ID and bundle ID. It reports the member receipt's usage
once per prepared attempt, with committed result IDs and their count. It
retains pending members and provider errors, checks member, shard, submission
and observation links, and leaves missing token counts and unreported costs
as `NA`. An explicit `parent_receipt_sha256` is the retry marker. The public
pin disables new OpenAI scientific retry submissions. The table reads the
verified audit companions in memory.
[Pinned OpenAI Batch contract](https://github.com/shmercer/judgmentllm/blob/8596b51567ea76f78876ae1b2ecc0aacc2e4f831/docs/native-batch.md)

The `named_batch_audit_backend` record in
[`inst/compatibility.json`](../inst/compatibility.json) pins the compatible
installed build. Verify the wheel SHA-256 before installation. The R functions
select one console using `rubricllm_backend()` and compare the
`installed-identity --json` package payload fingerprint with the reviewed
value. They also require installed identity v1, named verification protocol v1
and support for the run route's audit schema. Both a discovered and an explicit
console must pass. A mismatch stops at that selection. The fingerprint
describes installed wheel metadata. Wheel source and file verification are
performed separately. [Build and test evidence](documentation-release.md#named-batch-audit-pin)

Historical score-only Haiku supports the #192 console for submission,
collection and internal v3 receipt recovery, with the #193 console for
public named reads. Use the bundle ID returned by collection. The reader
checks the saved Haiku create receipt against the cut's job and operation.
[Historical Haiku workflow](../vignettes/batch-workflows.Rmd#submit-and-collect-one-haiku-job)

#### Saved Anthropic Messages Batch audit inspection

The `named_batch_audit_backend` wheel publishes native `anthropic/messages`
Batch v3 audits and reopens registered cuts with `results provenance --bundle-id`.
The backend checks the cut against the original run seal, verifies the
registered manifest and companion bytes, and checks retained HTTP diagnostic
facts against their source. Before selecting the audit console, R checks
the saved model against the sealed preparation's generation and Batch
context. R binds the cut to the original preparation digest and accepted
job in the R receipt, including cuts without results. `scoring_batch_usage()` reconciles
the schema 1 trait results with the member receipts and keeps unreported
counters and cost missing. `read_rubric_audit()` reads detached v3 bundles
with `verification = "not_verified"`. This workflow covers offline inspection.
[Pinned Anthropic Batch contract](https://github.com/shmercer/judgmentllm/blob/8596b51567ea76f78876ae1b2ecc0aacc2e4f831/docs/native-batch.md#anthropic-messages-batch-m5-pr4)

#### Saved Gemini Developer Batch audit inspection

For configured Gemini Developer V16 submission, use
`gemini_batch_preparation_proof_backend`. R calls the credential-free
`batch verify-gemini-preparation` before claiming the store. It checks the
versioned proof against the original run, store, staged configuration and
seal. JudgmentLLM verifies the preparation again under executor ownership
at submit. Collection checks the original accepted-job receipt and returns
the V4 bundle ID. The earlier `ordinary_gemini_batch_backend` (#246) and
`ordinary_gemini_batch_legacy_backend` (#244) still support collection and
audit of their accepted jobs. [Preparation proof contract](https://github.com/shmercer/judgmentllm/blob/d4384b488010295452b4d872d2d2c8d458d1d2c8/docs/cli-spec.md#verify-the-original-gemini-preparation-before-a-submit-claim)

Historical Gemini Developer V4 audits use `named_batch_audit_backend`.
To reopen either kind of cut without credentials, pass the original store's
R receipt and published V4 bundle ID to `scoring_batch_provenance()` or
`scoring_batch_usage()` with the appropriate console. The backend verifies
the registered source and member observations at that cut. R checks the cut
against the preparation digest and recorded accepted jobs, then reads the
schema 1 logical results and reports usage once per member attempt. Use
`read_rubric_audit()` for detached V4 inspection with `verification = "not_verified"`.
[Historical Gemini audit contract](https://github.com/shmercer/judgmentllm/blob/8596b51567ea76f78876ae1b2ecc0aacc2e4f831/docs/native-batch.md#gemini-developer-batch-synthetic-lifecycle)

#### Planned-versus-admitted Gemini Developer Batch coverage

`scoring_batch_coverage()` uses the exact merged
`gemini_rubric_batch_schedule_backend` pin in `inst/compatibility.json`.
It supports accepted single-job configured native JSON Schema rubric
preparations V16, V18 and V19 for Gemini 3.5 Flash-Lite and Gemini 3.8 Flash.
Use the explicit V4 bundle ID for named zero-result, partial or final cuts.
Streamed V19 can also reopen the saved final reference written by
`collect_scoring_batch(save_reference = TRUE)`. V16 and V18 use named IDs.

One `batch rubric-schedule` call binds the original preparation, configured
create receipt, physical members and exact cut. For a saved V19 reference,
`--require-settled` requires an exhausted source and a receipt for every
original member. R checks the returned V4 manifest against the selected
digest and the create receipt digest against the verified controls for the
saved job. It reads the schedule and audited companions using their byte
identities, then joins normalized results by the original task and attempt
identities. The original store stays read-only. Only complete rows with
primary scores enter the scientific counts. Coverage counts requested and
available explanations separately, retains wholly missing essays, and
reports token evidence and reported charges once per physical attempt.
The coverage pin is scoped to inspection.
[Verified schedule contract](https://github.com/shmercer/judgmentllm/blob/3fe93b31ca6a25a22a44e38c01f4f2ceee880b15/docs/cli-spec.md#verify-an-original-rubric-batch-schedule)

Process discovery and execution are [#4](https://github.com/shmercer/rubricLLM/issues/4).
Typed configuration, feature discovery and drift detection are
[#29](https://github.com/shmercer/rubricLLM/issues/29). The pin lacks a
machine-readable capability inventory. See the template authoring section
for the installed catalog and the metadata export needed by a structured
preset picker. Refresh the pin after focused against-artifact checks.

The preflight functions stage one typed configuration temporarily and preserve
the meaning of relative path references from the R working directory or the
directory of an imported configuration. They use the
same process launcher as discovery with a restricted child environment. R
returns the exact command data, including nested arrays and explicit JSON
nulls, and adds `backend_version` and `exit_status` attributes to the envelope.
Command failures use the public control error rather than raw stderr.
`print_scoring_preflight()` reads a returned envelope locally. It displays
available counts and numeric plan estimates and uses fixed guidance for
recognized validation issue codes. The envelope and preview contracts are
unchanged.

## Offline rubric results (R4-01)

`read_rubric_results()` accepts schema 1 canonical JSONL, canonical CSV and
R-compatible rubric CSV. Canonical CSV uses the fixed union header and the
backend's `\N` null and leading-backslash escape. The R CSV carries the
`response_id` alias and JSON cells for complete mappings and probabilities.
Pass the original `--na-string` value when it differs from `NA`.

Keep the JSON control envelope from `results export --json` with the export to
preserve the export ID, result high-water mark, `incomplete_source` flag and
artifact fingerprint. Pass the saved envelope as `export` and the local copy of
the exported artifact as `path`. A bare export has unknown run completeness.
The source data keeps the backend's score kinds, attempt status and evidence
references. Attempt selection is a separate analysis step.

`read_rubric_audit()` reads the version 1 Decisions and native Batch manifests
listed in `inst/compatibility.json`. It verifies and reads the canonical JSONL
companions using their published paths relative to the run directory. Decisions
usage stays with the physical submission and Batch usage with the member
receipt. A grouped request can have several logical score rows and a single
physical usage record. Other provenance manifest versions require separate
contract qualification. These readers work on local exports without a backend
process, and the export schema version alone does not establish wheel identity.

## Offline analysis views (R4-02)

`as_score_table()` and `as_probability_table()` use the imported schema 1
result rows. A logical task is keyed by `run_id` and `task_id`, and a caller's
choice also specifies `attempt_id`. Attempt IDs and export order provide no
chronology. The views select a task's sole complete attempt when present and
require an explicit choice for multiple complete attempts. Long scores and
ordered level probabilities retain all observed unsuccessful attempts.

Wide scores require an explicit field and a unique logical task per
run/item/trait. Missing values stay missing. All views carry the original
attempt and request identities, audit references, failure counts per task and
any supplied export envelope in data-frame attributes. Counts cover only the
imported rows. Keep the original export and provenance companions for audit
access and physical usage.

## Decisions request usage (R4-03, #16)

`scoring_usage()` flattens the `mock/synthetic` Decisions v1 rubric bundle
from the general JudgmentLLM `0.1.0a3` pin into one row per physical
submission. It uses the backend's selected usage and joins score
slots through the question companion, including slots with no result.
The source manifest digest and run ID scope local identities across stores.
Supply one snapshot per run. A new snapshot replaces the earlier one after
recovery, and distinct retries retain their own submissions. Nullable counters
and reported cost stay missing. Reported cost amounts retain decimal text,
currency and source. Native Batch request reporting remains separate.

Use a stable local archive. `read_rubric_audit()` limits the manifest to
1 MiB. Synthetic Decisions companions must resolve to regular files inside
the resolved run directory. The reader checks the declared and actual sizes
before reading at most the checked size plus one byte and verifies the bytes
it parses. The 16 MiB default per companion bounds the in-memory import.
Set `max_companion_bytes` explicitly for larger trusted archives.

For a usage table, pass `usage_only = TRUE` to `read_rubric_audit()`. The
reader uses the same version 1 JSONL companions. It copies the question
companion to a private temporary directory with a bounded byte read, verifies
its SHA-256, and decodes the verified copy in chunks. The input limit for
that companion is 32 MiB and the record limit is 64 KiB including the line
ending. The projected question rows keep the run, request, attempt and
submission IDs and the question kind, trait and task IDs for the existing
usage join. Usage projection requires v1 question and physical provenance
records and nonempty trait and task IDs. The physical ledger uses the regular
companion budget, with a 16 MiB default. The manifest supplies the run-level totals.

The installed live and bulk-live checks reuse the synthetic V4 CLI exports at
the general pin in `inst/compatibility.json`. They check the four-slot,
two-request grouped report, recovery of the same submissions, and a distinct
subset retry whose repeated operation ID adds no further submission. The
retry check compares the full audit and projected usage reports.

### Grouped study-size audit evidence (#16)

The local Linux check used R 4.6.2, rubricLLM
`56c6fdf7cd8bd28dd186a4d8cff9b7ccb24d013b` and the reviewed JudgmentLLM
`0.1.0a3` wheel at `2e1073becde390151d30232e93cce74d58a67822` with SHA-256
`78396f54dc1e8791e1eea51b269672e779b762c2ab3c1ba3e2bf572214b4e35b`.
The installed runner's socket filter and clean environment covered the mock
workload. See the [installed check setup](documentation-release.md#installed-backend-integration).

The pinned CLI planned 12,000 logical slots and 1,000 physical requests for
1,000 synthetic essays, each with 12 grouped rubric traits. In the published
pre-invocation snapshot, `questions.jsonl` contained 12,000 rows and occupied
17,318,000 bytes. The 1,512,000-byte `physical.jsonl` matched its published
SHA-256 and contained one row per request, with 1,000 distinct submission IDs
and no selected usage. The canonical result export reopened at the snapshot's
result high-water mark with zero rows and `incomplete_source = TRUE`. The
audit totals kept usage and cost
unavailable. Publishing provenance again at the same cut returned the same
manifest and companion counts.

The question companion exceeded the default 16,777,216-byte limit by 540,784
bytes. `read_rubric_audit()` refused it before parsing, so that default import
could not supply a bundle to `scoring_usage()`. With all four published audit
companions temporarily moved aside, a fresh R session reopened and printed
the same handle and obtained the same `scoring_status()` response. The
companions were restored immediately after the check. The foreground mock
run was interrupted after the limit was confirmed, so this snapshot covered
only pre-invocation evidence.

To recreate the fixture, run the following in the isolated temporary working
directory with the installed `rubricLLM` and verified `console` path. Reuse
`block_sockets()` from `scripts/check-installed-backend.py` and the general-pin
`verify_wheel(..., check_console=True)` from `scripts/check-scoring-contract.py`
before starting R, as in the installed check.

```r
library(rubricLLM)
console <- commandArgs(trailingOnly = TRUE)[[1L]]
essays <- sprintf("%04d", seq_len(1000L))
traits <- sprintf("%02d", seq_len(12L))
writeLines(sprintf('{"schema_version":1,"item_id":"%s","text":"Synthetic essay %s."}',
                   essays, essays), "responses.jsonl", useBytes = TRUE)
rubric <- rubric_spec("001", "Synthetic writing", lapply(traits, function(id) {
  rubric_trait(id, paste("Trait", id), "", c(Low = 1, High = 8))
}))
write_rubric(rubric, "rubric.json")
writeLines(paste0('{"fixture_version":1,"members":{"12":{"outcome":"invalid_distribution"}},',
                  '"usage":{"usage_source":"synthetic.reported_usage","input_tokens":10,',
                  '"output_tokens":4}}'), "fixture.json", useBytes = TRUE)
spec <- scoring_spec("mock", "synthetic", "offline-study", "responses.jsonl", "rubric.json", 4L,
  capture = "minimal", execution = execution_spec("bulk_live",
    request_grouping = list(mode = "auto", max_questions_per_request = 12L)))
plan_scoring(spec, backend = console)$data[c("logical_tasks", "requests")]
score_responses(spec, "store", backend = console, mock_fixture = "fixture.json")
```

While the mock call is in progress, inspect the saved run in a fresh R
process under the same filter. Use
`scoring_status("store", backend = console)` for the run ID, under
`candidate_status` while the launch receipt is unbound. Publish with
`results provenance --run RUN_ID --store STORE --json`. Check the published
manifest itself: 12,000 question rows, 1,000 physical rows, a
`result_high_water_mark` of zero, and zero `known_invocations`,
`invocation_unknown`, and `observed_responses`. The run can advance between
the status and provenance calls. If any value differs, the published
snapshot missed the pre-invocation cut; do not report it as this check.
Compare the manifest's `files` row and byte counts with the observed limit. Call
`read_rubric_audit()` on the returned `data$manifest_path` with the defaults.
Use `results export --run RUN_ID --store STORE --format jsonl --json` with
`--high-water-mark` set to the manifest's `result_high_water_mark`. Save the
control response and pass it to `read_rubric_results(..., export = ...)`.
For the status comparison, temporarily move the four companion paths from
the manifest in this disposable fixture and restore them after comparing
the two status responses.

The original focused lifecycle and result suites passed 519 assertions,
including refusal before a byte read and acceptance at the exact budget.

### Usage projection verification (#16)

On Linux with R 4.6.2, the installed R candidate reopened the original
17,318,000-byte pre-invocation question companion from the verified wheel
above. The full import refused the file at its default budget.
`scoring_usage(read_rubric_audit(manifest_path, usage_only = TRUE))` returned
1,000 distinct submissions, each with 12 slots, for 12,000 distinct tasks.
Invocation evidence recorded `not_started`. Usage and cost were unavailable.

A second synthetic run used the same 1,000 essays and 12 traits with a
success fixture reporting 10 input tokens and zero output tokens per
submission. The initial launch stalled before invocation. The verified CLI
completed the original run through `resume` with sockets blocked. The final
snapshot included a 20,728,000-byte question companion and a 4,329,000-byte
physical companion. The full import refused the question companion at its
default budget. The projected report associated 12 complete score rows with
each of 1,000 distinct submissions, using the canonical export at result
high-water mark 12,000. It reconciled 10,000 input tokens and zero output
tokens with the manifest. Total tokens and costs were unreported.

The same candidate reopened five saved cuts from the same pinned CLI.
The completed managed bulk-live cut contained four results across two
submissions, with 20 input tokens, eight output tokens, and a reported cost
of `0.125` USD per submission. Two cuts before and after recovery retained the
same submission IDs and reported zero output tokens. Two cuts from a
failed-subset retry and its replay retained three submissions across the
original two requests, with five slots for four distinct tasks. The full and
projected reports agreed at every cut.

The focused R suites passed 811 assertions across live launch, lifecycle,
native Batch, result import, and analysis. The projection tests covered
companion and record byte limits, a CRLF record spanning chunks, changed
lengths and fingerprints, record counts, path containment, regular-file
checks, and conflicting or duplicate identities. Native Batch usage and live
provider qualification require separate evidence.

The focused rereview passed 246 result and audit assertions, including
rehashed companions with unsupported record versions or empty trait or task
IDs. The installed reader reopened both study-size snapshots and the five
smaller cuts from the saved exports.

## Offline scoring configuration (R1-11)

`scoring_spec()` constructs V3 generative and V4 Decisions rubric
configurations. `read_scoring_spec()` imports the corresponding native JSON
format into the same typed R objects. `scoring_json()` validates the current typed shape and emits
JSON for the pinned CLI. `scoring_coverage()` exposes the versioned mapping and
verification status. Route/feature validation remains in JudgmentLLM.
See the [scoring controls guide](scoring-controls.md) for nullable fields,
installed offline checks, and missing public interfaces.

## Offline prompt template authoring (R1-09)

### Reviewed consoles for the prompt guide

Use the general `backend` entry in
[`inst/compatibility.json`](../inst/compatibility.json) for preset editing,
the OpenAI live/text example and the mock Decisions example. Use the separate
[`prepared_preview_backend` pin](documentation-release.md#prepared-preview-pin)
for rendered Gemini Developer native Batch and exact prepared Decisions.
Exact prepared Responses Batch uses the
[#180 Luna console](documentation-release.md#direct-openai-responses-batch-pin)
or the [Terra console](documentation-release.md#terra-batch-preview-pin).
The guide's examples use JudgmentLLM 0.1.0a3. Verify the wheel against the
specific SHA-256 in the compatibility record and install that exact file
with the locked dependencies in a dedicated environment. Use the
[installed backend procedure](documentation-release.md#installed-backend-integration)
for the general pin, including the locked OpenAI extra for Responses
preflight. Select the installed console in each R session as described in
[Backend Setup](../vignettes/backend-setup.Rmd).

### Draft persistence and installed presets

The registry JSON records the template kind, mode, entry order and a SHA-256
commitment to each source. The R commitment covers the exact source bytes,
including line endings and any byte order mark. JudgmentLLM records separate
commitments for the configured run and rendered request.

`list_prompt_presets()` returns the exact `templates list` stdout for display.
The pinned console emits a tab-separated name and description on each line.
`get_prompt_preset()` uses `templates init --preset NAME --output PATH` in a
temporary directory. It imports the source as a custom draft with an R-side
SHA-256 commitment. `prompt_spec(preset = ...)` delegates preset name and
applicability checks to JudgmentLLM.

The pin has no versioned catalog or placeholder metadata CLI. The help for
`templates list` and `templates init` exposes no JSON option, and
`templates preview --json` requires a run configuration and reports one
rendered request. The public prompt guidance and Decisions lifecycle docs
describe each context's variables. For a structured preset picker or
context-aware authoring diagnostics, the upstream interface needed is a
versioned catalog with task applicability, preset identity and the supported
variables by assessment kind and template mode. The R wrapper displays the
installed listing verbatim and uses configured preflight and preview for
semantic validation. The pin's V4 preview rejects a question containing
`{{ response }}`, an advanced loop in simple mode, or a forbidden Jinja
include with exit 1 and category `internal`. A specific template diagnostic
for these invalid V4 sources requires an upstream change.
Track the authoring work in [rubricLLM #27](https://github.com/shmercer/rubricLLM/issues/27).
See the [pinned CLI templates section](https://github.com/shmercer/judgmentllm/blob/2e1073becde390151d30232e93cce74d58a67822/docs/cli-spec.md#implemented-milestone-1-template-commands)
and [Prompt Templates and Previews](../vignettes/prompt-templates-and-previews.Rmd).

### R1 exact preview evidence

`templates preview --json` returns one control envelope with no run identity
or artifacts. The R wrapper returns the installed `data` object and checks
its shape. A V3 generative preview supplies `renderer_version`, `text`,
`exemplar_ids`, `output_schema` and `output_commitment`. R verifies that the
original UTF-8 schema text matches its SHA-256 and parses to the returned
schema. R checks that the selected trait belongs to the returned request.
The commitment preserves the already-resolved output mechanism and applicable
reasoning, service, capability and projection metadata supplied by the backend.
Its neutral schema and any native projection serve different purposes.
The commitment includes the original schema JSON text, presentation revision
and SHA-256. The output mechanism in the live/text guide example is available
at `preview$output_commitment$selection$mechanism`.

The V4 version 1 preview supplies `text`, `shared_input`, `exemplar_ids`,
and ordered `questions` with `key`, `task_id`, `trait_id` and `instructions`.
The wrapper checks the selected trait against these question records. A trait
identifies an original request in both versions, including every question in
a group. Use `plan_scoring()` for request counts and plan-level information.
The CLI takes one item ID and an optional member trait ID. For V4 rendered
preview, omitting the trait selects the first planned request for the item.
[Pinned CLI preview](https://github.com/shmercer/judgmentllm/blob/2e1073becde390151d30232e93cce74d58a67822/docs/cli-spec.md#implemented-milestone-1-template-commands)

For the explicit-cache candidate, the installed `--help` describes the
redacted report. Omit both selectors to obtain it.
The verified report contains `qualification`, `provider_reference_tokens`,
`physical_requests`, `truncated`, `requests` and `pricing_guidance`. Request
entries include ordinal coordinates and marker hashes and estimates. The
installed CLI rejects the same configuration with item and trait selectors
(exit 2, category `validation`). This surface omits the rendered content.
For explicit-cache validation, planning and selector-free preview, R forwards
`TIKTOKEN_CACHE_DIR` to the child console. Validation and planning return
marker diagnostics in `data$cache_advisory`. The backend reads the already
provisioned local encoding and returns `NULL` estimates when it is unavailable.
Marker estimates are advisory.
Cache activation and usage require provider evidence.
[Pinned tokenizer contract](https://github.com/shmercer/judgmentllm/blob/2e1073becde390151d30232e93cce74d58a67822/docs/prompt-caching.md#advisory-prefix-estimates)
[JudgmentLLM #57](https://github.com/shmercer/judgmentllm/issues/57)

The [installed synthetic check](../scripts/check-scoring-config.R) compares
two selected grouped item prompts with SHA-256 and byte-length-verified
`members.jsonl`, prompt and payload artifacts from `batch prepare` and
`results provenance`. OpenAI Responses (audit v2) covers score-only text.
Anthropic Messages (audit v3) covers explanations. The prepared provider user
message text matches the preview byte for byte. The checks also verify the
prepared model, output token cap and omission of the native schema field in
text mode. Both preparations have zero accepted jobs. A bounded synthetic
V4 mock run matches the shared input, question instructions and combined
display to the hashes in public Decisions provenance using item IDs and
question keys. These commitments are available once the CLI seals the requests.

| Public boundary on this pin | Evidence and upstream work |
| --- | --- |
| Complete redacted provider request, message roles and resolved transport settings | V3 and V4 `templates preview --json` return rendered content and preview metadata. The OpenAI and Anthropic examples obtain the provider request and message roles from full-capture Batch artifacts after separate offline preparation. The versioned redacted request projection and its public preparation commitment are tracked upstream. [JudgmentLLM #141](https://github.com/shmercer/judgmentllm/issues/141) |
| Production Decisions category mappings and request partitions | The installed preview reports one selected request and its ordered questions. Public mock provenance exposes `question.scale_mapping` and shared-input and question hashes after a run. Upstream work tracks production mappings and partitions together with evidence that can be checked after preparation. [JudgmentLLM #141](https://github.com/shmercer/judgmentllm/issues/141) |
| Gemini Developer native Batch preview | A V3 text `batch_native` preview for `gemini/models.generate_content` exits 2 with `unsupported_capability` on the general pin. The scoped wheel supports the rendered prompt described below. [JudgmentLLM #141](https://github.com/shmercer/judgmentllm/issues/141) |
| Native output admission | Ordinary explicit native output for the checked OpenAI Responses model fails validation. The cache candidate exposes diagnostics only. Native output remains subject to exact route and mode admission. [JudgmentLLM #114](https://github.com/shmercer/judgmentllm/issues/114) |

### Scoped exact prepared preview for direct Decisions scoring

`preview_scoring(..., prepared = TRUE)` calls the public
`templates preview --item-id ID [--trait ID] --prepared --json` on a reviewed
console. Ordinary discovery checks the installed build against the shared
or applicable scoped pin. The wrapper checks for the advertised flag
and validates envelope and preview version 1. An exact view includes
the requested route and mode, local wire protocol, ordered physical requests,
task and question membership, exemplar selections, and byte commitments.
The wrapper checks the UTF-8 body, shared input, question instructions and
combined prompt against their byte commitments. It verifies native question
key order and explicit labels against the ordered commitments. Gemini
criteria can contain both a label and its description. R preserves those
strings verbatim and uses the separate scale mapping for the category codes.
It returns the original `payload_text` alongside the decoded `body`.
The reviewed `consolidated_native_batch_backend` build also supplies
`prompt_text`, the retained display of the shared input and ordered
question instructions for a physical request. R verifies its UTF-8 byte
length and SHA-256 against `prompt` and returns the original text. The
exact provider JSON is `payload_text`, verified separately against
`payload`. Exact reports from earlier backends may omit `prompt_text`.
[JudgmentLLM #283](https://github.com/shmercer/judgmentllm/pull/283)
Use the ordered question commitments to match task and trait IDs to native
question keys. OpenAI uses a named question array. Gemini and Jev use keyed
objects. Read the shared input under `body$input` for OpenAI and Gemini or
`body$state` for Jev. The body includes route settings and cache options
where the backend supplies them. Use `scoring_json()` to inspect the requested
configuration and `plan_scoring()` for the route and grouping diagnostics.
The backend compiles the preview in a temporary store and removes it
afterward. A preview budget can require selecting one partition by trait.
For `minimal_capture` and `withheld`, the backend returns
empty requests and null preparation and route metadata. Prepared command
errors expose package guidance and bounded categories without backend text.
[Prepared request preview v1](https://github.com/shmercer/judgmentllm/blob/6565fcb68140da16508becb24691a26999a83929/docs/data-contracts.md#prepared-request-preview-v1)

The [installed R check](../scripts/check-prepared-preview.R) compares all
reported commitments and body bytes with the installed console, verifies
the rendered prompt against the prepared prompt hash, and checks native
schemas, nonuniform codes, scoped exemplars and literal instructions on
synthetic OpenAI, Gemini and Jev configurations. The pinned JudgmentLLM
regression compares the public CLI's report with independently prepared
synthetic artifacts. These checks cover local initial V4 Decisions
preparation.
[JudgmentLLM #149](https://github.com/shmercer/judgmentllm/pull/149)

### Scoped exact prepared preview for Responses native Batch

Use `preview_scoring(prepared = TRUE)` for V3 direct rubric `openai/responses`
in `batch_native` mode on the shared reviewed console. Historical
installations can use the scoped `terra_batch_preview_backend` wheel
for `gpt-6.1-terra` or the scoped `luna_batch_preview_backend` wheel for
`gpt-6-luna`. The scope uses `openai.responses.text.format` with native
structured output, cache off, no requested tier and a built-in or simple
template. R validates the version-1 envelope, request and member shape, UTF-8
prompt and body commitments, the body prompt and strict native schema marker.
It preserves the exact strings and decodes the body for inspection. The
member includes a shard ID, the `custom_id` as `member_key`, a zero-based
position, and the byte length and SHA-256 of the full JSONL row including its
final LF. Encode `prompt_text` and `payload_text` directly as UTF-8 to check the
byte lengths and hashes. To compare with a separate local preparation, use
the same configuration and sources and run ID `preview`.

The CLI limits the whole plan to 64 physical requests, 768 logical tasks,
and 1 MiB of combined source, even when one trait is selected. It screens
the bounded assessment inputs, including unselected responses, for
recognizable credential formats and private paths. Unavailable views use
the same empty-request envelope as Decisions.
[Offline prepared-request preview contract](https://github.com/shmercer/judgmentllm/blob/fb6b08b3eb909b065339c7a8612dae09f5407979/docs/cli-spec.md#offline-prepared-request-preview)
[JudgmentLLM #173](https://github.com/shmercer/judgmentllm/pull/173),
[JudgmentLLM #176](https://github.com/shmercer/judgmentllm/pull/176)

The [installed fixture](../scripts/check-responses-batch-preview.R) compares the
R view to the CLI and to a separately prepared run with ID `preview`. The
public audit locates the captured prompt, body and framed row. The check
verifies the native explanation-first schema and ordered scored exemplars,
including a rationale, while preserving the approved source files. It
checks redaction for private text on an unselected item and rejects a
72-request plan when selecting a single trait. The older Terra wheel refuses
the Luna prepared route with `unsupported_capability`. The evidence covers
initial offline preparation with zero accepted jobs.

### Scoped synthetic direct OpenAI Responses Batch lifecycle

The `openai_direct_batch_backend` wheel extends this offline evidence through
local preparation by installed R, synthetic SDK transfer by the installed CLI,
and credential-free audit verification by installed R. It covers `gpt-6-luna`
grouped with `medium` effort and `gpt-6.1-terra` independent with `high` effort
and `pro` mode. Both use full capture, cache off, two ordered scored exemplars,
strict native Responses JSON Schema, and an explicit 8,192-token cap. The `together`,
`scores_first`, and `explanations_first` orders each produce a distinct sealed
body. The SDK fixture receives the same JSONL bytes committed at preparation.
[JudgmentLLM #180](https://github.com/shmercer/judgmentllm/pull/180)

The installed CLI refuses unsealed study submission. The synthetic fixture
approves the exact seal and interrupts the explicit submit after the create
receipt is retained. The CLI projects that receipt using sealed
`batch status --refresh`. Every cell records one upload and one create. A fresh
R process checks the original handle, compares receipt-backed audit cuts, and
verifies 12 logical scores and reported usage once per physical member. It also
checks the existing R refusal to submit once the original job is visible.

The grouped Luna explanations-first cell runs `collect_scoring_batch()` in
fresh R processes against that job. The #180 console requires the original
`--config` to reconstruct this sealed request at result collection. R supplies
the original store's staged `scoring.json` and the exact seal. JudgmentLLM
verifies the RunSpec, source files and approved credential. The check verifies
exit 3 while the one member is pending and again after 12 trait scores have
been retained while collection remains incomplete. A fresh R process settles
the original job with exit 0. Its verified audit retains the exact original
operation receipts and one physical usage observation. The fixture also
checks that an altered config, a different credential, an incorrect seal and
a copied store receipt fail before provider I/O. The other cells collect
with the sealed CLI.

The fixture exercises sealed controls through the upstream test transport.
`submit_scoring_batch()` supplies no study approval or seal. Public use of this
study submission path follows JudgmentLLM's separate owner-approved CLI
contract. Scientific retry stays gated. Provider serving, billing, and study
qualification require separate evidence. The next step is maintainer review
of the scoped local evidence. [Installed check](documentation-release.md#direct-openai-responses-batch-pin) ·
[JudgmentLLM approval contract](https://github.com/shmercer/judgmentllm/blob/359dcfc496618fccdb1fa192e0d57bbb1ff4a856/docs/cli-spec.md#openai-responses-study-admission)

### Scoped rendered preview for direct Gemini Developer native Batch

The rendered view first reached merged JudgmentLLM main in
`6565fcb68140da16508becb24691a26999a83929` (#149). It is also documented at
`c7b58602db37e7f721441059703507d49bea2444` (#162). Use the existing
`prepared_preview_backend` artifact, JudgmentLLM 0.1.0a3 with wheel SHA-256
`f652e503eed5781d778e91e9ed80a958f082525becff202c6cf81f3b7ea2890a`.
[Earliest merged CLI contract](https://github.com/shmercer/judgmentllm/blob/6565fcb68140da16508becb24691a26999a83929/docs/cli-spec.md#offline-prepared-request-preview)

For a V3 rubric item on `gemini/models.generate_content` in `batch_native`
mode, `preview_scoring()` accepts the version-1 rendered response and
preserves the backend's `text` and `availability` byte for byte. Only
`availability = "exact"` identifies the local prompt. `"withheld"` carries
the backend's `[withheld]` marker. Schema commitments, native request bodies
and resolved transport settings are outside the rendered view. The CLI
rejects `--prepared` with exit 2 and `unsupported_capability`. R rejects
`prepared = TRUE` before launch using the existing unsupported-route condition.

The [installed R fixture](../scripts/check-gemini-batch-preview.R) uses
synthetic direct rubric configurations with native JSON Schema on
`gemini-3.5-flash-lite` and `gemini-3.8-flash`. It compares the R envelope
with the CLI and verifies the prompt bytes against an independent local V16
preparation and hash-checked audit artifacts for each model. It also checks
selection by either grouped trait, backend withholding, the CLI and R
prepared refusals, and zero accepted jobs. This evidence covers local
rendering. Remote execution and broader #28 preview metadata require
separate evidence.
