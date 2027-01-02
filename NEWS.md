# rubricLLM 0.0.0.9001

- Report when JudgmentLLM cannot verify a saved run's original storage or
  executor lock, with guidance to keep and reopen the existing run.

- Add a short R-first scoring guide and update setup, provider Batch, native Score, and the website reference index.

- Managed OpenAI, Anthropic and Gemini Batch can collect accepted originals with `original_only = TRUE`. Collection errors expose safe evidence-check codes without copying provider output.

- Set `prompt_spec(exemplar_projection = "request_traits")` in a cache-off
  native Batch scoring specification to show each request only the exemplar
  scores and rationales for its assigned traits.

## Install and reopen runs

- Reopen named Batch rubric coverage on Windows when the audit manifest is
  stored at a long path.

- Use nonrecursive backend file discovery on Linux and macOS when opening or
  inspecting saved runs, including saved Batch result cuts.

- The POSIX installer creates its private backend folders under a trusted
  data location. If a directory in the selected path is unsafe, setup names
  it and explains how to select a fresh user data location.

- Run `install_backend()` after updating to get the shared launcher that
  keeps the installation verified when you switch between the CLI and R.
  Your earlier installations and saved runs stay in place.
  Use `check_setup()$backend$kit` to confirm the current launcher before
  starting a new managed run. An earlier verified launcher can still read
  the original study.

- In a new run, use an ordinary writable project location with a compatible
  backend. The project holds a reference and the backend keeps the original
  record in private local storage. Earlier direct stores remain available.
- Repeat `prepare_scoring_live()` or `score_responses()` with the same inputs
  to recover an interrupted local live preparation. Use `resume_scoring()`
  when you are ready to continue the saved run.

- Keep package-owned backend files private during installation on Linux and macOS.
- Install and discover a shared verified JudgmentLLM backend with `install_backend()`.
- Keep the installed backend fingerprint stable across scoring and run lookups.
- Install JudgmentLLM 0.1.0a4 for new work. Saved runs can still reopen with
  their verified 0.1.0a3 producer.
- A compatible earlier console can prepare an eligible ordinary run at a fresh
  location. A registered project still uses its original private storage.
- Scoring validates local mode, mock and key settings before preparation.
  Batch collection reports whether a local interruption happened while
  verifying the saved run or after identifying the original.
- Prepare named or private runs, recheck the original in a fresh session, and
  reopen an exact managed live result cut. The researcher scoring guide keeps
  selected cuts by prompt and mode, and exports coverage, scores and usage.
- Batch collection reports whether a named cut covers original work or also
  includes retries. The scoring lesson retains that scope and reports
  verified terminal job failures even when no score row was returned.
- Publish and reopen verified local Batch evidence after a terminal job error
  with `publish_scoring_batch_result_cut()`.
- Verify the Windows launch chain when private Python directories carry an
  Owner Rights rule. Shorter new backend paths leave room for dependency files.


- Managed native Batch can stop local scheduling or explicitly request provider cancellation for verified OpenAI Responses and Anthropic Messages jobs. Original collection can publish a named partial audit after a stop.

* Inspect saved native Decisions eligibility and reopen retry outcomes offline.
  Added managed synthetic retry for complete groups. Production retry remains closed.

- Add managed generative live retry through `retry_scoring_live()`, with local inspection, saved-operation recovery and opt-in automatic pacing retry.

* Retry verified failed members of saved ordinary managed native Batch runs
  through the public R workflow. Automatic retries are off by default.
  Explicit and automatic retries share one extra physical attempt, and
  inspection and outcome retrieval work offline.

* Use the backend's versioned Gemini cache capabilities for public live and
  Batch scoring. Prepared Gemini Batch previews verify the protected prefix
  and show that the final provider body depends on the cache binding.
* Apply one elapsed deadline to saved generative scoring, including local
  discovery and verification before dispatch. Progress display keeps the
  same deadline in interactive and quiet use.

* Use the installed backend's ordinary provider capability contract for native
  live and Batch scoring on compatible routes. Historical seals keep their
  original requirements. Explicit caching remains opt-in. Gemini saved-run
  status reports named-cache usage and identifies unresolved creates.
* Report progress during saved-run preparation, Batch submission and
  continuation, retry, verification and export. Windows Decisions progress
  reaches R as work runs. Quiet operation keeps the same execution controls.
* Managed Decisions publication saves a verified reference and uses an adjacent
  results directory when both are omitted. R reads verified Decisions JSONL
  in bounded chunks when the backend supports larger cuts.

* `scoring_batch_coverage()` now defaults to `inspect_retries = FALSE`.
  Verified results, outcomes and usage remain available on ordinary reads.
  Set `inspect_retries = TRUE` for detailed eligibility and dispatch readiness,
  or use `retry_scoring_batch(inspect = TRUE)` to inspect a retry selection.
  Long reads and optional inspection show progress in interactive R.
  Use `progress = TRUE` in scripts.

* Preserve the backend's local storage advice when managed preparation
  rejects a run directory. The Batch guide shows how to advance an eligible
  original Responses job after a first submission failure.

* Fix `resume_scoring()` with large `max_new_requests` values such as `100000`.

* Managed study preparation reports advisory storage estimates. A forecast
  shortage leaves the ordinary workflow available. Storage write failures
  direct the researcher to the affected volume and original saved run.
  Storage messages use GB or MB when applicable. For a plan or preview
  without a configured output path, check the estimate from saved preparation
  for the chosen study store.

* Managed Batch collection reports durable physical results, local throughput,
  result-source acquisition and verification in interactive R on Linux, macOS
  and Windows. Use `progress = TRUE` in scripts or `progress = FALSE` for quiet
  collection.

* Reduce idle CPU use while waiting for JudgmentLLM to return results or report
  progress.

* Use normal provider credentials with supported public scoring, submission
  and eligible continuation calls. Prepare grouped score-only requests
  for Luna Responses, Haiku Messages and Gemini Flash-Lite GenerateContent
  in live and bulk-live modes using a compatible backend.

* Prepare and inspect original V3 generative live and managed bulk-live runs.
  Resume untouched work from the saved scoring directory and reopen verified
  rubric results and physical usage without provider credentials.

* Use saved-run recovery by default for compatible generative scoring through
  the reviewed installation. Earlier and explicitly selected workflows keep
  their existing execution behavior.

* Verify study-scale generative result cuts in bounded blocks. Reopen the
  complete normalized table or process it in chunks. Check every originally
  planned response and trait, and read physical attribution, usage and
  available charge evidence once per attempt.

* Clarify that timed collection with `advance_waves = TRUE` starts queued
  original jobs for managed native Batch. Plain resume reconciles and
  collects existing managed work.

* Allow an optional provider queue allowance when preparing managed native
  Batch. Job sizing and local operation limits remain separate settings.

* Inspect exact native Batch requests for Anthropic Messages and Gemini
  Developer. Prepare opt-in explicit caching locally for Responses and
  Messages. Retain earlier run recovery and expose observed cache-write
  classes and retained estimates alongside physical request usage.

* Verify the complete rubric membership and native score and explanation
  schema of an exact preview. A grouped trait selector retains its entire
  request. Batch summaries report retained cost estimates and observed
  Anthropic write subdivisions separately.

* Document the shared RStudio install, original-run continuation and detached
  result recovery. Hosted installed tests exercise an interrupted synthetic
  Decisions run and an original Messages Batch workflow.

* Use the shared managed JudgmentLLM installation for new study Decisions and
  ordinary provider Batch stores. Check the installed payload and native runtime
  with `rubricllm_backend(managed = TRUE)`. Save portable Decisions cuts with
  `publish_scoring_results(destination = ...)` and reopen their verified rows
  and physical usage from the saved scoring reference.

* Keep the editable rubric rehearsal separate from the pairwiseLLM example
  in a shared project. Reopening the guide preserves local edits.

* Resolve the Batch terminal diagnostics directory before verifying published
  artifacts, including on systems that use aliased temporary paths.

* Start each backend subprocess timeout after executable and argument resolution.
  This avoids premature timeouts during offline Batch coverage and retry inspection.

* Use the shared JudgmentLLM build from #290 for the direct-scoring and
  comparative study workflows.

* Save the verified original Decisions preparation seal before dispatch.
  Recovery and publication require that seal, and a replacement preparation
  in the same directory cannot take over the saved reference.

* Use the shared reviewed JudgmentLLM build for study execution. Ordinary
  Decisions scoring saves an original run ID before launch and continues
  explicitly under the backend's saved seal. Publish and reopen immutable
  Decisions snapshots with the original planned assessments and separate
  physical usage.
* Preview exact explicit-cache requests offline for supported OpenAI Responses
  and Anthropic Messages Batch routes. Inspect prefix commitments and cohort
  counts in the editable preview. New configurations default to cache OFF.
* Read screened Batch terminal diagnostics on the shared build at the verified
  named cut.

* Read screened member diagnostics in `scoring_batch_coverage()` with the
  reviewed JudgmentLLM #287 console. Original member evidence stays with the
  physical attempt at the named cut. Gemini RPC codes retain their integer
  type, and retry eligibility still comes from the separate inspector.

* Keep saved-run discovery passive even for checkpointed stores. Verify bound
  Decisions preparations, report terminal evidence from saved Batch audits,
  and reserve original-run verification for storage-bound proofs. Portable
  exports only report completeness when the pre-export status and row count
  support it.

* List saved runs locally with `list_scoring_runs()` and reopen a chosen
  original with `read_scoring_run()`. Relocated or incompatible records
  have separate diagnostics. Use the editable synthetic study to rehearse
  ordinary scoring and reopen portable results offline.

* Verify the retained Decisions `prompt_text` and the exact provider JSON
  `payload_text` against their separate UTF-8 byte commitments in
  `preview_scoring(prepared = TRUE)`. Earlier backends can omit `prompt_text`
  from the preview (#28).

* Check current OpenAI wave status before reporting readiness for a new retry.
  Inspect study Responses and Messages eligibility in bounded UID-file pages.
  Keep Gemini V5 job error codes separate from member errors and display the
  sealed original job count on study Messages handles.

* Inspect and export the complete planned Batch assessment schedule with
  verified failure, pending and unresolved outcomes. Report available
  screened codes and retry eligibility from the public backend evidence,
  with separate request counts and physical attempt usage.

* Use the shared consolidated JudgmentLLM wheel for ordinary OpenAI Responses,
  Anthropic Messages and Gemini Developer Batch. Prepare, advance and reopen
  one or several jobs through the same saved R run. Use optional job-size
  targets and inspect effective capacity locally. OpenAI and Anthropic can
  explicitly advance an eligible retry selection. Named original, partial and
  cumulative coverage keeps the original denominator and reports physical
  attempts once.

* Use the reviewed JudgmentLLM #279 wheel to continue a registered Anthropic
  retry that fits one follow-up job on an original wave seal above 4 MiB per
  job. Pass `wait_seconds` and the same explicit essay IDs used to register
  the retry. Reopen original and cumulative cuts from the same store.

* Retry verified expirations on Anthropic Messages rubric waves sealed above
  4 MiB with the reviewed JudgmentLLM #276 wheel. Reopen the original and
  cumulative cuts to reconcile scores and physical usage. The editable Haiku
  study also shows the reviewed one-job workflow.

* An explicit longer collect-only wait can recover slow output from an accepted
  original Responses V2 multi-job run using the reviewed JudgmentLLM #278
  wheel. Reopen the same saved store to continue collecting.

* The Study Workflow guide joins scores from a named original Batch cut to
  the original essay data frame, preserving character IDs, row order, and
  essays with missing results.

* Use the reviewed JudgmentLLM #274 wheel for expanded original OpenAI
  Responses Batch jobs. Collect accepted work, explicitly advance later jobs,
  and reopen verified scores, explanations and physical usage from the saved run.

* In the garden Batch walkthrough, optionally inspect one Luna request's exact
  prepared instructions and native response schema with the reviewed setup.

* The editable garden Batch example saves an explicit retry selection and
  shows how to continue waiting for it after restarting R.

* Use `retry_scoring_batch(wait_seconds = ...)` with the reviewed JudgmentLLM
  #272 wheel to collect and advance a saved multi-job OpenAI Responses retry.
  The timed call reopens the original selection and reports verified collection
  progress.

* Follow the editable Haiku Messages Batch study in R or RStudio, from a
  local prompt preview to verified saved-run coverage and physical usage.

* Use `scoring_batch_coverage()` with the reviewed JudgmentLLM #271 wheel
  to compare planned and admitted scores and explanations for Anthropic
  Messages waves. Named original and cumulative retry cuts share the same
  plan and report each physical attempt once.

* Follow the Study Workflow guide to reopen saved OpenAI Responses waves,
  inspect verified retry eligibility, and export the chosen research cut.

* Export saved OpenAI Responses Batch cuts across jobs with the direct study
  handoff script. The default reads original results. Use `--include-retries`
  to read a combined cut against the original plan, with usage from both scopes.

* Retry large Responses and Messages Batch selections with the reviewed
  JudgmentLLM #265 wheel. `retry_scoring_batch()` passes the saved selection
  automatically, so the same call works after an interruption.

* Lead the README with offline scoring results, the Batch guide with the
  editable garden example, and the live guide with one offline Decisions setup
  and separate examples for grouping and bulk-live limits.

* Use the reviewed JudgmentLLM #264 wheel to retry one verified selection
  across bounded Anthropic Messages follow-up jobs on the original run.
  Collect accepted jobs and repeat the same explicit retry call to advance.
  Original, partial and cumulative named cuts retain grouped trait scores
  and physical-attempt usage.

* Retry verified OpenAI Responses Batch expirations across bounded follow-up
  jobs with the reviewed JudgmentLLM #263 wheel. Collect from the same saved
  run and repeat the same selection to advance one job or recover acceptance.
  The original and combined scores and physical usage remain available.

* Retry verified Anthropic Messages Batch expirations across settled original jobs
  with one bounded selection. The saved run can reopen its original and combined
  score and physical usage cuts. Use the reviewed `anthropic_wave_retry_backend`.

* Walk through one saved native Decisions run in the Live and Bulk Scoring
  guide, from planning through recovery, scientific scores and physical usage.

* Use the reviewed JudgmentLLM #259 wheel for expanded original Anthropic
  Messages Batch jobs, including a single expanded job. Collection defaults
  follow the original seal, and the #258 wave wheel remains supported.

* Prepare and collect ordinary Haiku 5.5 and Sonnet 5.5 Messages Batch across
  original jobs with the shared JudgmentLLM #258 wheel. Submit the first job,
  explicitly advance eligible waves, and reopen named partial and final cuts
  with per-request usage from the same saved run.

* Reopen configured Gemini Developer V16, V18 and V19 rubric Batch cuts with
  `scoring_batch_coverage()` and the reviewed JudgmentLLM #257 build. Compare
  admitted scores and explanations with the original plan and check physical
  token and charge coverage offline.

* Opt in to streamed result Files for configured Gemini Developer native
  rubric Batch using JudgmentLLM #256. Continue an interrupted download from
  the original run after automatic collection pauses, and reopen its saved
  final audit and physical usage offline.

* Inspect and explicitly retry verified expirations in ordinary single-job
  Haiku 5.5 and Sonnet 5.5 Messages Batch using JudgmentLLM #255. Reopen the
  original or combined results and physical usage from the same saved run.

* Add an interactive garden assessment walkthrough for saved OpenAI Batch waves and eligible retries, including original-only reopening.


* Inspect verified expirations in named partial OpenAI Responses wave cuts.
  After all original waves settle, use `retry_scoring_batch()` for an
  explicit all-eligible or essay-selected retry with the reviewed
  JudgmentLLM #251 wheel. Reopen original and combined cuts with preserved
  scores and physical-attempt usage.
* Refresh an all-eligible wave retry selection after a verified
  pre-registration capacity refusal once the current retry has settled.

* Allow `collect_scoring_batch(advance_waves = TRUE)` to start eligible
  original OpenAI Responses jobs during a bounded wait on the reviewed
  JudgmentLLM #248 build. Plain collection and wait collect accepted jobs.

* Inspect and explicitly retry verified expirations from a saved ordinary
  single-job OpenAI Responses Batch run with the reviewed JudgmentLLM #247
  wheel. Reconcile an interrupted retry with the same essay selection and
  reopen verified original and combined cuts with physical-attempt usage.

* Adopt JudgmentLLM #247 for bounded original multi-job OpenAI Responses
  Batch. Submit one wave, collect accepted work, and explicitly resume
  eligible jobs from the original store. Reopen a named partial cut or a
  saved final cut for verified scores and once-per-attempt usage.

* Verify the original one-job Gemini Developer Batch preparation with the
  reviewed JudgmentLLM #249 verifier before claiming submission. If the
  original inputs or proof fail verification, the store stays unclaimed.
  Earlier reviewed Gemini wheels can still collect accepted jobs.

* Use the reviewed JudgmentLLM #246 build for configured Gemini Developer
  Batch thinking levels and all three direct explanation orders. The typed R
  controls preserve omitted thinking and explicit defaults. The earlier
  configured Batch and historical audit builds remain available for their
  original scope. An older configured wheel selected for explicit thinking or
  a separate explanation order now fails before claiming the prepared run.

* Support the one-job configured Gemini Developer V16 Batch lifecycle with
  verified named V4 audit results and physical usage through public R.
  Collection retains the backend original-receipt and credential binding;
  named cuts do not claim the OpenAI/Anthropic settled-reference contract.
  Existing offline Gemini preparation and historical V4 audit verification
  remain available on their original reviewed backends. Missing configured
  Gemini credentials are diagnosed before claiming a prepared submission.

## Authoring

* The Prompt Templates and Previews guide shows how to save an edited preset
  in a project registry, reopen it in a fresh R session, and inspect the
  installed backend's rendered prompt and schema using synthetic writing
  (#27, #28).

## Setup

* Use `check_setup()` for an offline report on the selected JudgmentLLM
  console and its installed build identity, with optional local provider
  key presence and quiet scripted use (#89, #17).

* The Backend Setup guide explains why key presence can differ between an
  RStudio Project and standalone R, and how to recheck it after restarting
  R in the project (#35, #21).

* `check_setup()` lists the selected provider's API-key variable presence in
  its messages and returns `authentication` and `route_access` as `"unknown"`
  in the credential diagnostic (#35).

## Scoring and recovery

* The reviewed rubric Batch schedule backend can also submit and collect
  supported ordinary direct Batch runs, including a saved settled reference,
  so the same installed console supports coverage throughout (#16, #19).

* The Native Batch guide shows how to check local evidence after an
  interrupted or partial wait, continue collecting the original job, and
  reopen verified scores and usage (#13, #19).

* Use `summary()` on the verified audit from `scoring_batch_provenance()`
  to see logical outcomes, score ranges, physical usage coverage and
  reported provider charges offline (#89).

* Use `scoring_batch_coverage()` on ordinary direct OpenAI Responses and
  Anthropic Messages (Haiku 5.5 and Sonnet 5.5) Batch cuts to compare
  planned and admitted scores and explanations and see physical usage from
  the same cut (#16, #19).

* Pass `rubric_responses()` directly to `scoring_spec()` for native Batch
  validation, planning, preview and preparation where the route supports them.
  Preparation saves an ordered ID-and-text JSONL snapshot inside the original
  run directory. CSV and JSONL file inputs remain available (#89, #17).

* Opt in to a saved settled result with
  `collect_scoring_batch(save_reference = TRUE)` using JudgmentLLM #219
  for ordinary proof-bound Responses or Messages rubric Batch.
  Reopen results with `scoring_batch_provenance(run)` or get one usage row per
  physical attempt with `scoring_batch_usage(run)`. Explicit bundle IDs
  select historical cuts (#13, #16, #89).

* Use the verified JudgmentLLM #214 console for grouped and independent
  Claude Haiku 5.5 and Sonnet 5.5 native Messages Batch. Haiku supports its
  Batch reasoning settings and all three explanation orders. Direct Haiku
  collection verifies the original create proof before applying credentials.
  Audit and usage readers verify that proof against the original preparation,
  saved receipt and job before opening an accepted direct Haiku cut.
  Anthropic audit readers bind the saved model to the sealed preparation
  before selecting the audit console, including for cuts without result rows.
  The historical one-member score-only Haiku receipt retains its recovery
  path (#17, #89).

* Submit and collect ordinary strict native Responses Batch for GPT-6 Luna and
  GPT-6.1 Terra using JudgmentLLM #212 and the configured OpenAI key. Fresh R
  verifies the original create proof before provider reads, including after a
  committed acknowledgment is lost. Reopen an explicitly named v2 audit with
  the same console for results and once-per-member usage (#17, #89).
  Submission validates the 30-second and 1,024-I/O-step limits before
  claiming the prepared store.
  Historical full-capture text runs still use the backend's original
  configuration check when the staged file has changed.

* Prepare, submit and collect ordinary Claude Sonnet 5.5 native Messages
  Batch with the verified JudgmentLLM #210 console. Fresh R can recover a
  committed original create receipt and verify its job IDs before a provider
  read. The same console verifies explicitly
  published v3 audits and reports usage once per physical member (#12, #13, #17).

* Add recovery-safe TypeSafe Jev `jev-1.14.0` direct rubric scoring with
  grouped or independent questions in live and managed bulk-live. The
  verified JudgmentLLM #205 console also serves the supported Gemini and
  OpenAI Decisions workflows. Published Jev cuts retain native expected
  indexes, rubric-code expectations, probabilities, supplied confidence and
  definitive rejection evidence, with usage once per physical request (#17, #89).

* Add the public R recovery-safe path for V4 Gemini Developer
  `gemini-decision-1` in live and managed bulk-live with explicit grouped or
  independent scoring. Publish a settled cut and reopen it in fresh R for
  native results, once-per-request usage and definitive transport rejection
  evidence with the verified JudgmentLLM #204 pin (#17, #89).
  The same build supports the OpenAI recovery-safe workflow and earlier
  OpenAI V1 cuts through the same selected console.

* Show progress while starting or resuming recovery-safe grouped OpenAI
  Decisions in live and managed bulk-live on Linux ext4 with JudgmentLLM
  #201. Interactive R displays progress automatically. Use `progress = TRUE`
  in scripts or `progress = FALSE` for a quiet call. The same wheel can reopen
  grouped and independent result cuts (#89, JudgmentLLM #103).

* Use `recovery_safe = TRUE` with explicit `request_grouping = list(mode = "single")`
  for OpenAI Decisions in live and managed bulk-live on Linux with the reviewed
  JudgmentLLM #200 wheel. Recover the original run and reopen its saved result
  cut in fresh R with one usage row per question. The same wheel supports
  grouped runs and their saved cuts (#17, #89).

* Use `summary(cut)` on a verified grouped Decisions cut to review logical
  outcomes, score ranges, native evidence and physical request usage offline.
  Reported charges retain their exact amounts and currency. Cost estimates
  are unavailable (#89).

* Save a fixed result cut with `publish_scoring_results(save_reference = TRUE)`.
  Reopen it in fresh R with `scoring_results(saved)`. Explicit digest selection
  remains available for historical cuts (#89).

* Grouped Decisions result access identifies the required installed wheel
  when the selected console is missing or has an incompatible build (#89, #21).

* Show ordinary grouped OpenAI Decisions progress in interactive POSIX R
  with the receipt-compatible JudgmentLLM #197 wheel. Quiet scripts keep
  their usual behavior. Set `progress = TRUE` to request progress in a
  script or `progress = FALSE` to suppress it (#89, #17).

* Publish settled grouped OpenAI Decisions rubric results with
  `publish_scoring_results()` and reopen the pinned cut with
  `scoring_results()`. The reviewed JudgmentLLM #199 wheel supports both
  live modes on Linux with one usage row per physical request (#89, #17).

* Prepare, submit and collect one independent, score-only native-schema
  Haiku 5.5 Batch request through the public R workflow with JudgmentLLM #192.
  Fresh sessions verify the original create acknowledgment and v3 job identity
  and can read normalized results and per-member usage from the collection cut.
  Collection can recover a committed acknowledgment after interruption or
  a named-receipt publication error while preserving unresolved acceptance.
  Verified with the synthetic #39 case (#89, #13, #17).

* Reopen a registered provider Batch audit with `scoring_batch_provenance()`
  or `scoring_batch_usage()` using the configured JudgmentLLM console. Both
  check its package payload fingerprint and named audit protocol before
  reopening the exact bundle. An explicit compatible console still takes
  precedence (#16, #89).

* Show progress during `collect_scoring_batch()` with the reviewed JudgmentLLM
  #185 console in interactive POSIX R sessions. Use `progress = FALSE` for a
  quiet wait or `progress = TRUE` to enable messages in a POSIX script.
  Collection continues to return the original typed outcome and receipt (#89).

* Start and recover supported auto-grouped OpenAI Decisions rubric runs via
  `score_responses(recovery_safe = TRUE)` and `resume_scoring()` in live and
  managed bulk-live mode. The scoped JudgmentLLM #190 wheel verifies the
  original preparation and uses the configured OpenAI credential in the
  execution child, with no separate approval artifact. Verified with the
  original synthetic rubric on Linux ext4 (#89).

## Package scaffold

* Add an installable R package skeleton with package help and an MIT license.
  Scoring and live provider support are planned.

## Documentation

* The Study Workflow guide uses `scoring_batch_coverage()` to reopen a
  saved ordinary direct OpenAI Responses Batch and review planned scores,
  explanations, and reported usage and charges (#16, #19).

* Start the Study Workflow guide with authored essays, a rubric and optional
  scored exemplars, then check score coverage and reopen verified usage (#19).

* The Study Workflow guide shows how to check planned and admitted essay and
  trait scores before analyzing direct rubric results (#19).

* Document one reviewed backend for the offline Luna preview and mock Batch
  walkthrough, with fresh-session status and the remaining R-only study stops
  (#89).

## Offline checks

* Use `print_scoring_preflight()` to inspect existing validation and plan
  results. The compact view shows capability diagnostics, logical tasks,
  physical requests and available backend token and cost estimates (#89).
  Grouping guidance covers trait coverage, fixed group size and the limit
  required for automatic grouping.

* Use JudgmentLLM's closed v1 receipt for ordinary live and managed bulk-live
  scoring. Preserve original run IDs and partial outcomes and reject incompatible
  replies before updating the saved handle. The installed offline check also
  verifies configured session credentials in the selected execution child (#35).
* Add `score_responses(recovery_safe = TRUE)` for eligible auto-grouped V4
  Decisions in live and managed bulk-live modes. It uses durable preparation
  identity and verified same-run recovery. The ordinary lifecycle remains
  the default. The scoped JudgmentLLM #186 wheel executes stock mock runs
  and prepares production routes offline (#89).
* Verify the scoped OpenAI Responses collection credential in a fresh R
  session using the pinned CLI and a prepared Batch store with zero submissions.
* Add a smoke test that verifies the package loads without a backend, and
  configure R package checks for Linux and macOS.
* Add `rubricllm_backend()` to locate and check an installed JudgmentLLM
  console with a bounded version probe and separate process output streams.
* Require regular executable files, sanitize path diagnostics, and attempt
  cleanup of marked backend descendants after a timeout or interruption.
* Launch the selected backend directly on Unix using the installed POSIX helper.
  Report executable format errors without falling back to a shell.
  Rebuild the helper on every Unix source install.
* Validate and plan typed scoring configurations with `validate_scoring()`
  and `plan_scoring()`. Use `preview_scoring()` for the exact local prompt
  and schema or the Decisions shared input and questions.
* Use `validate_scoring(exhaustive_rendering = TRUE)` to check rendering for
  every scheduled request with the installed backend.
* Check the preview's schema commitment and selected trait against the installed
  backend response. With an explicit-cache specification, call `preview_scoring()`
  without selectors to inspect redacted cache markers and pricing guidance.
  This diagnostic uses `TIKTOKEN_CACHE_DIR` for locally provisioned token estimates.
* Use the same local tokenizer encoding for explicit-cache advisories returned
  by `validate_scoring()` and `plan_scoring()`.
* Use `preview_scoring(prepared = TRUE)` with the scoped JudgmentLLM wheel
  to inspect exact initial V4 rubric requests on OpenAI Decisions, Gemini
  Decisions, and TypeSafe Jev. Select an item or a member trait to inspect
  ordered partitions, native bodies, numeric scale mappings, and commitments.
  Verify the combined prompt and native question order, and accept named
  response IDs while preserving their exact characters.
* Inspect the exact prompt and native JSON Schema body for cache-off V3
  `gpt-6.1-terra` OpenAI Responses Batch with `preview_scoring(prepared = TRUE)`
  and the scoped Terra wheel. The offline view includes the initial member
  and LF-terminated row commitment (#28).
* Inspect the same exact offline V3 Responses Batch preview on `gpt-6-luna`
  with the separate `luna_batch_preview_backend` wheel. The installed fixture
  checks explanations-first schemas, human-scored synthetic exemplars, exact
  UTF-8 prompt and body bytes, and the initial JSONL row commitment (#28).
* Verify synthetic native Responses Batch on GPT-6 Luna and GPT-6.1 Terra
  with reasoning, scored exemplars, and all three explanation orders. The
  installed check recovers the original create receipt and verifies the final
  scores and physical usage in fresh R sessions (#13, #28).
* Pass the original staged configuration to sealed OpenAI Batch collection.
  Verify pending, partial and settled collection through installed R on the
  original grouped GPT-6 Luna synthetic job (#13, #17).
* Use `preview_scoring()` with the scoped Decisions preview wheel to inspect rendered
  Gemini Developer native Batch prompts. The backend reports whether the
  local prompt text is exact or withheld.
* Verify the original #39 rubric and synthetic Gemini Developer Batch prompts
  and prepared native payloads for both study models in an opt-in offline
  installed check (#17).
* Check exact OpenAI Responses Batch study inputs offline for independent
  GPT-6 Luna and all GPT-6.1 Terra conditions using the saved-audit wheel.
  Reuse the existing grouped Luna evidence (#17).
* Check grouped GPT-6 Luna and GPT-6.1 Terra Responses Batch requests offline
  with scored references and explanations-first native output. Verify omitted,
  `medium` and `high` effort for both models, plus `none` for Terra, across
  the requested configuration, preview and sealed request (#17, #28, #30).
* Check exact Anthropic Messages Batch study inputs offline for Haiku 5.5
  and Sonnet 5.5 in all four #39 scoring conditions. Verify the keyed JSON
  inputs and reopen the V3 preparation audits with zero submissions (#17).
* Check the original 12 #39 Decisions questions offline on OpenAI Decisions,
  Gemini Decisions and TypeSafe Jev, grouped or independent. Verify exact
  local request membership, wording and ordinal levels through the installed
  prepared preview in both configured modes (#17).
* Add a standalone Linux CI check that verifies the pinned JudgmentLLM wheel
  and exercises offline preflight through the installed R package and console.
* Precompile the verified JudgmentLLM source inventory into the private Linux
  check cache and verify its contents after the read-only CLI and R checks.
* Add `check_llm_api_keys()` for R-only presence checks and
  `rubricllm_auth_status()` for sanitized offline JudgmentLLM status. Add
  explicitly opted-in `rubricllm_auth_verify()` for the three supported
  providers. An optional per-call key goes only to the backend child.
* Check explicit auth inputs before backend discovery. Withhold process
  output that echoes an explicit key, including JSON-escaped echoes in a
  multiline stdout response or stderr diagnostic record.
  Offline auth status validates and returns the pinned credential codes even
  when a safe status label has the same spelling as a supplied key.
* Disable the Python user site for JudgmentLLM version checks and backend commands.
* Open backend output pipes in binary mode before polling to preserve the
  first bytes of stdout and stderr on Windows.

## Live scoring

* Run an explicit live scoring specification with `score_responses()` and one
  JudgmentLLM scoring process. Retain completed and partial outcomes, and
  attach a run reference to execution failures once the store is staged.
* Reopen saved live run handles with `read_scoring_run()` without a backend
  or credentials. The installed check exercises synthetic scoring and scoped
  child-only credential handoff with sockets blocked.
* Inspect, resume and stop the original live run with `scoring_status()`,
  `resume_scoring()` and `stop_scoring()`. An unknown launch outcome can show
  a read-only candidate. Resume and stop require the original ID in the
  saved receipt, and a failed launch receipt without an ID cannot select a
  run. Preserve backend uncertainty and signal unsupported provider
  cancellation separately.
* Authorize an explicit ordinary-live subset retry on `mock` / `synthetic`
  through `resume_scoring()` with exported task IDs and a stable retry ID.
  JudgmentLLM preserves the original request membership and attempt history.
  Explicit production retries require backend verification of the original
  account ([JudgmentLLM #144](https://github.com/shmercer/judgmentllm/issues/144)).
  Use `use_frozen_snapshot = TRUE` to authorize verified original full-capture
  recovery from the sealed configuration, including when a source referenced
  by the staged configuration is missing.

* Use `score_responses()` with explicit `mode = "bulk_live"` to run
  JudgmentLLM's managed live scheduler. Reopen and recover its original run
  with the same handle API. In V4 Decisions, choose the one-question baseline
  or let JudgmentLLM group eligible questions for each response.
  The installed check verifies physical usage once per grouped request.

## Native Batch

* Freeze supported native Batch configurations with `prepare_scoring_batch()`,
  submit once explicitly with `submit_scoring_batch()`, and inspect the
  original store with `scoring_status()`. Reopen the run handle to see the
  saved acknowledgment and accepted job IDs from public backend provenance.
  Status can recover the verified preparation receipt for the ID saved
  before launch. Submit accepts separate backend deadline and I/O-step
  limits. A lost submit acknowledgment stays unresolved and blocks another
  submission.
* Exercise the OpenAI Batch submit and refresh credential handoff offline.
  The installed fixture confirms a changed account is rejected at submit
  and verifies key-free local status in a fresh R session.
* Use `collect_scoring_batch()` with the verified Batch wait console to
  wait for original accepted jobs. Set an optional total wait up to 24 hours
  and a separate poll interval. Pending and interrupted collection retain
  the original receipt, and the backend enforces any earlier approval expiry.
  Interruptions and timeouts during backend probes also carry the original
  receipt and collection command.
* Set collection-pass bounds with `deadline_seconds`, `max_polls`,
  `max_io_steps`, and `max_result_rows` in `collect_scoring_batch()`. A limited
  pass can return partial progress on the original accepted job.

## Repository guidance

* Document the proposed package scope, development milestones, and release
  checks so contributors can follow the plan.
* Document the pinned JudgmentLLM CLI, export formats, and compatibility limits.
* Add the Model Compatibility guide for scoring routes, available modes,
  and the scope of offline and live evidence.
* Document the R acceptance criteria for study integration and link them from
  the roadmap.

## Offline assessment objects

* Construct and inspect response data, ordinal rubrics with per-trait numeric
  codes, and optional reference examples with explicit trait selections.
* Resolve implicit decimal category codes at double precision, including
  detecting distinct labels that round to the same code.
* Follow the Reference Examples and Exemplars guide to author examples and
  choose which ones appear in each Decisions question.

## Offline README example

* Bundle licensed synthetic responses and a rubric in spreadsheet-ready CSV
  and Markdown. The executable README imports both formats, checks lossless
  round trips, and interprets a saved synthetic score export entirely in R.

## Rubric tables and files

* Convert rubrics to lossless long tables or one-row-per-trait wide tables,
  with explicit order, codes and guidance.
* Read and write CSV, TSV, optional Excel, native JudgmentLLM YAML/JSON,
  and version 1 rubric Markdown entirely in R.
* Match the pinned JudgmentLLM category strings for floating-point labels,
  preserve overlapping Excel escape-like text, and enforce YAML escape and
  syntax restrictions at import.

## Editable rubrics

* Start a blank holistic or analytic rubric with `rubric_template()`, then
  edit it as a table, spreadsheet, or Markdown file.
* Edit and validate a rubric copy with `edit_rubric()` in a script or in R's
  configured file editor. Use `write_rubric()` to save a revision explicitly.
* Add, update, remove, and subset traits by ID while preserving the order
  and category codes of retained traits. Inspect the rubric with `print()`
  and `summary()`.

## Offline result import

* Read JudgmentLLM schema 1 rubric JSONL and CSV exports with
  `read_rubric_results()`. Retain all attempts, ordered category mappings,
  reported scores and probabilities, and optional export completeness metadata.
* Inspect Decisions and native Batch version 1 provenance with
  `read_rubric_audit()`. Usage remains attached to the backend's physical
  submissions or Batch member receipts.
* Use the reviewed audit console to publish the current OpenAI Batch cut.
  Pass that console, the original receipt and the returned v2 bundle ID to
  `scoring_batch_provenance()` to verify the saved cut offline. Read detached or
  older Batch bundles with `read_rubric_audit()` and
  `verification = "not_verified"`. Unresolved members retain null evidence.
* Validate native probability summaries, required audit snapshot metadata,
  and result row counts against the published high-water mark.

## Offline analysis views

* Use `as_score_table()` and `as_probability_table()` to analyze rubric
  exports. Choose a run/task/attempt explicitly when a task has several
  complete attempts. The views retain failure counts and audit links.
* Choose a score field for wide tables. Duplicate run/item/trait cells raise
  an error, and unavailable scores and probabilities stay missing.
* Use `scoring_usage()` to inspect one row per synthetic Decisions v1 rubric submission,
  with logical score slots, reported usage and cost, and snapshot provenance.
  Supply one snapshot per run when combining evidence across stores (#16).
* Use `scoring_batch_usage()` to report usage once per OpenAI Batch v2 rubric
  member attempt at a verified saved cut. Keep pending members, retained
  provider failures and missing counters visible (#16).
* Read and verify saved Gemini Developer Batch v4 cuts and report usage once
  per member attempt. The installed offline check covers grouped successes,
  pending members and provider errors (#16, #17).
* Read and verify saved Anthropic Messages Batch v3 cuts and report usage once
  per member attempt. The offline fixture preserves pending and later error
  evidence, along with unknown token counts and costs (#16, #17).
* The local audit importer requires regular manifest files and checks that
  synthetic Decisions companions resolve inside the run directory. Its size
  limits bound the in-memory reads.
* A synthetic Decisions audit with 1,000 responses and 12 grouped traits
  exceeded the default 16 MiB question companion budget. Local status
  remained available with the published audit companions absent (#16).
* Use `read_rubric_audit(usage_only = TRUE)` to verify and read larger synthetic
  Decisions rubric bundles in chunks for `scoring_usage()`. The usage view
  keeps the question IDs needed to count slots per submission. It requires
  v1 question and physical provenance records and nonempty trait and task IDs
  (#16).
* The first CRAN release defers built-in human–LLM agreement metrics. Use the
  exported analysis views for reproducible comparisons in R (#20).
* Follow the Results and Reproducibility vignette to inspect saved scores,
  account for unsuccessful attempts, and match independent human ratings (#19).
* Follow the Study Workflow vignette to assemble two grouped rubric conditions,
  retain missing scores, and count usage once per physical request (#19).

## Offline scoring configuration

- Author simple or sandboxed advanced prompt drafts from R strings or UTF-8
  text files. Edit copies and save named registries explicitly to versioned
  project JSON with source commitments. The reviewed JudgmentLLM console
  supplies the installed preset listing and editable copies. Use the existing
  V3 generative or V4 Decisions configuration to validate and preview drafts.
* Replace template and registry files atomically at the requested path when
  explicitly overwriting. Directory destinations are refused. A warning or
  error while writing or closing the staging file aborts publication and
  preserves the prior file.

* Use `scoring_spec()` with typed generation, prompt and execution controls to
  write JudgmentLLM V3 generative and V4 Decisions JSON. Preserve explicit
  sampling values, false, nullable settings and ordered groups and selections.
* Read existing V3 and V4 rubric JSON with `read_scoring_spec()`. Keep relative
  references anchored to the original directory when running backend commands
  from R. Inline exemplars can carry their JSON metadata and accept numeric
  score labels using JudgmentLLM's canonical strings. JSON syntax diagnostics
  omit source excerpts.
* Inspect field mappings, offline evidence and missing interfaces with
  `scoring_coverage()`. Development checks detect drift against the pinned
  public RunSpec schemas and CLI help, including the template, result and
  provider groups and the CLI-only model visibility diagnostic.
