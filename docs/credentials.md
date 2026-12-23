# R-facing credentials and secure backend handoff

## Execution intent

Set the provider API key in the R environment and call the documented scoring, submission or continuation function. Supported ordinary API-key runs use that key directly. The backend handles route validation and binds the credential privately for eligible original-run continuation. Preparation, preview, local status and result reopening do not use provider credentials. [JudgmentLLM public execution contract](https://github.com/shmercer/judgmentLLM/blob/main/docs/public-execution.md)

Required R1 feature, [#35](https://github.com/shmercer/rubricLLM/issues/35). Model the user experience on pairwiseLLM's R/api_keys.R. JudgmentLLM remains authoritative for credential resolution, endpoint/account scope, authentication, SDK clients and recovery. No new live-testing or credential-access authorization.

## User-facing setup
Support standard provider environment variables in the R process, whether inherited at launch, loaded from user-controlled .Renviron, set by .Rprofile via Sys.setenv(), or set temporarily with Sys.setenv(). Prefer .Renviron for familiar persistent configuration; explain that it is plaintext, keep it outside repositories, restrict permissions, avoid synchronized/shared files and never commit it. Show user-directed usethis::edit_r_environ() (optional tool) or an ordinary editor; restart R after editing. Never automatically read or modify startup files or persist keys in R options. Do not require a separate Python shell setup. Support existing backend keyring/cloud identity mechanisms without exporting or copying keyring secrets into R.

Candidate public functions (finalize with R1 contract): check_llm_api_keys(verbose=TRUE) provides a no-Python, offline presence-only tibble with familiar backend/service/env_var/has_key fields and explanatory diagnostics; rubricllm_auth_status() calls installed JudgmentLLM auth status --json, preserves safe status/source/diagnostic codes and required-provider semantics; rubricllm_auth_verify() only if public backend implements an explicit suitable authenticated operation, opt-in and separate from ordinary checks. `check_setup(provider = ...)` uses the local presence check for the selected provider's variables. The setup report stays in R and the console receives no credentials. Presence/configured is not validity or entitlement. Offline status must not discover ADC, refresh credentials, call providers or read credential files. Never claim verify works when upstream is unavailable.

## Subprocess transport and precedence
R execution uses processx argument vectors. Ordinary credentials from R environment are available to the backend through the child environment; for explicit optional api_key supplied per operation, construct a scoped child-only environment override for the selected provider/route, without changing parent environment, options, run config or serialized handle. Never use command-line flags, shell interpolation, stdin transcripts, temporary key files, manifests, config, prompts, errors, raw output, hashes or fingerprints to convey secrets. Do not print a secret-bearing environment map or processx error/condition internals. Minimize inherited credentials for operations not requiring them; preserve necessary PATH/platform/SDK/cloud settings. Avoid leaking unrelated provider credentials to selected route where feasible; verify actual processx environment semantics across platforms. Environment variables are not a secure vault: explain same-user process inspection risk and prefer supported keyring/ADC for sensitive deployments.

Use installed backend's actual documented credential identifiers, aliases and precedence, not pairwiseLLM's static resolver as authority. OpenAI Responses/Decisions share OPENAI_API_KEY; Anthropic uses ANTHROPIC_API_KEY; Gemini Developer generative/Decisions share its documented GOOGLE_API_KEY/GEMINI_API_KEY precedence; TypeSafe Jev uses TYPESAFE_API_KEY. Vertex ADC and explicit Vertex API-key mode remain distinct from Developer credentials; Together and Ollama follow current backend support. For an explicit key, choose the backend-supported selected route/source and ensure higher-precedence aliases cannot shadow it; preserve backend rules and fail clearly if no safe supported override exists. Do not strip or transform nonblank keys, silently switch credential modes, or reinterpret missing/unknown status as invalid. Explicit empty/malformed values fail clearly without echoing content. Keep keyring/ADC paths and account identity private; expose only safe logical source identifiers.

Resolve credentials for each authenticated operation, including live, managed bulk-live, supported remote Batch submit/wait/collect/cancel, and recovery in fresh R sessions. Plain `batch status` reads a local snapshot without credentials. Only `batch status --refresh` enters the remote polling path, subject to route support and the backend's credential requirements. No key in saved run handle. Preserve backend original account/project/credential-source commitments and recovery rules; a new credential does not authorize resubmission or account switch. If exact backend cannot express a required safe credential override or diagnostic, link an upstream JudgmentLLM issue rather than add a second resolver. Local validation, prompt previews, result inspection and package builds never require keys or provider calls.

## Acceptance
Use synthetic sentinel credentials only. Test no-Python presence check, environment inheritance, explicit override and alias conflicts, malformed/missing values, route isolation, parent env unchanged after success/failure/interruption, no automatic startup-file edits, no leakage in args/config/objects/logs/errors/stdout/stderr/artifacts, and fresh-process lifecycle using installed backend offline auth status and synthetic CLI fixtures. In a fresh process with no credentials, check that plain Batch status still reads the existing store, and independently exercise the supported remote refresh path with synthetic credentials. Verify credential-free ordinary checks, no network and no billing. Actual live verification remains separately authorized. Include familiar examples in README/getting-started, backend setup and provider controls guides, plus Roxygen help; demonstrate no-secret output and missing-key diagnostics.

## R1 implementation and remaining lifecycle evidence

`check_llm_api_keys()` checks only the documented environment variables.
`rubricllm_auth_status(require, executable, provider, api_key)` returns
the pinned CLI's version-1 envelope and R attributes for the backend version
and exit status. It retains the logical source, diagnostic code and requirement
result. A per-call key can be checked offline by supplying `provider` and
`api_key` together. `rubricllm_auth_verify()` requires per-call
`allow_network = TRUE` for OpenAI, Anthropic or Gemini Developer. Its offline
unit tests check the R dispatch and response handling. The socket-isolated
installed credential check uses `auth status --json`.

Ordinary scoring checks stderr, unrecognized stdout and the validated receipt's
variable run ID for echoes of selected credentials in the execution child.
The complete, validated receipt has fixed keys and protocol labels, and its
only variable text is the original run ID. An unsafe response raises
`rubricllm_backend_output_invalid` without attaching process output.
Authentication verification checks raw text, the complete stdout JSON document,
and each stderr JSONL record for explicit key echoes. Offline authentication
status returns validated labels and replaces free-form error messages with a
package diagnostic.

The [installed check](documentation-release.md#installed-backend-integration)
uses JudgmentLLM 0.1.0a3 at commit
`2e1073becde390151d30232e93cce74d58a67822` and the exact reviewed wheel in
the [compatibility record](../inst/compatibility.json). It tests status with
synthetic credentials and separately reads existing native and submitted mock
Batch stores in a fresh, credential-free R session. The mock CLI fixtures exercise
submit, refresh, collect, cancel and resume. OpenAI Responses
`batch status --refresh` also runs through the scoped handoff with a
synthetic key against a prepared store with zero accepted jobs. The startup
probe checks the selected synthetic key is present only in the refresh
subprocess. An accepted job is needed to observe credential use for
authenticated polling.

`score_responses(spec, run_dir, api_key = key)` uses the selected route's
child-only environment and saves a handle without credentials. Omit `api_key`
to use the permitted variables configured in the current R session. The
[installed scoring receipt check](documentation-release.md#original-scoring-receipt-pin)
confirms both a synthetic explicit OpenAI override and the configured OpenAI
key in the selected execution child. The selected commands stop before
provider access. The startup probe also checks unrelated key exclusion, mock
route isolation and credential-free local commands. The R check verifies
unchanged parent values, scans synthetic artifacts for sentinels, and opens
handles in a fresh credential-free R session.

`scoring_status()` and `stop_scoring()` use the credential-free launch
environment. `resume_scoring(run, api_key = key)` checks the original run
locally and scopes the explicit key to the selected route in the resume
subprocess. Preserve the original account, project and route context.
Explicit production retries are deferred until the backend can verify that
the current credential belongs to the original account.
[JudgmentLLM #144](https://github.com/shmercer/judgmentllm/issues/144)

The installed check uses an absent source to stop recovery before provider
access while verifying the synthetic override and absence of unrelated keys
at CLI startup.

For recovery-safe grouped OpenAI Decisions, configure `OPENAI_API_KEY` in
each scoring or recovery session. `score_responses(recovery_safe = TRUE)`
and `resume_scoring()` use the original sealed start on the reviewed pins. Only
the start subprocess receives the configured key, including during recovery.
Version and help probes, preparation, proof and local status remain
credential-free. An echo of the configured key in captured execution output
raises `rubricllm_backend_output_invalid` before returning a response.
On #201, progress renders only the validated stage and count fields from
the stderr pipe. Other stderr in that stream is discarded.
[Installed synthetic check](documentation-release.md#ordinary-grouped-openai-decisions-pin)

The recovery-safe Gemini Developer Decisions route uses the same scoped
start, with Gemini Developer credential resolution through JudgmentLLM.
Setup, proof, status, publication and reopening stay credential-free. The
original seal binds the declared credential source and any account scope.
Use the original provider account for recovery. The backend cannot verify
account continuity across sessions.
[Gemini backend and scope](documentation-release.md#bound-gemini-decisions-pin)

Recovery-safe TypeSafe Jev uses `TYPESAFE_API_KEY` from the R session only
in the sealed start subprocess, including during recovery. Jev preparation,
proof, local status and result access are credential-free. Keep the original
provider account for recovery. The backend records the declared credential
source and any account scope. Cross-session account continuity is unverified.
[Jev backend and scope](documentation-release.md#bound-jev-decisions-pin)

### Native Batch on the managed study backend

Configure the normal provider credential in R and invoke
`submit_scoring_batch()` for the prepared run. Use the original credential to
collect accepted jobs or explicitly advance eligible originals on the same
store. Preparation, local status and verified result reopening stay
credential-free. Study live qualification has its own authorization scope.
[Native Batch guide](../vignettes/batch-workflows.Rmd)

### Earlier native Batch pins and qualification fixtures

On the earlier OpenAI pin, `submit_scoring_batch(run, api_key = key)` passes the key only to the pinned
OpenAI submit subprocess. Preparation, local status, and the provenance
export used for accepted job IDs use the credential-free environment.
The installed check verifies the child-only key, an execution error (exit 1)
after changing `account_scope` in the staged configuration, and preservation
of the original Batch snapshot. The pinned CLI exposes a generic execution
diagnostic, so this check cannot establish the specific reason for refusal.
It scans the synthetic artifacts for sentinels. The saved Batch handle retains
the original store and acknowledged job IDs.

With the pinned Batch wait console, the installed check also calls
`collect_scoring_batch()` in the fresh recovery session. The startup probe
finds the synthetic key only in the collector, with help and local status
credential-free. Collection returns partial (exit 3) on the prepared OpenAI
Responses run with zero accepted jobs. The original receipt and manifest
remain intact. The proof stops before an accepted native provider receipt or
public native cancellation.

After [#13](https://github.com/shmercer/rubricLLM/issues/13), verify credential
handoff for each supported remote operation against an accepted native job.
Cover submit, refresh, wait/collect, supported cancellation and fresh-session
resume using the original account and receipt. Verify that the backend still
rejects resubmission and unrelated jobs with a replacement credential or
account. The installed public CLI
has mock flags for the mock route. Its OpenAI Responses fixture for an
accepted native job requires a checkout-only synthetic transport seam.
The general wheel has offline Anthropic V14 preparation. For the scoped
historical independent score-only Haiku lifecycle, the verified #192 wheel
supports recovery from the original accepted R receipt. Direct Haiku 5.5
and Sonnet 5.5 use the same verified #214 console. Use the original
workspace-scoped `ANTHROPIC_API_KEY` across submit and collection.
Preparation, local status, create proof and named audit verification stay
credential-free. [Installed Messages Batch check](documentation-release.md#ordinary-messages-batch-pin)

Ordinary native Luna and Terra Responses Batch uses the configured
`OPENAI_API_KEY` with the verified #212 console. Submit and proof-bound
collection receive the selected key through the child environment. Use the
original key across R sessions. Preparation, local status, the original
create proof and named v2 audit verification are credential-free.
[Installed Responses Batch check](documentation-release.md#ordinary-openai-responses-batch-pin)

The archived wheel below supports Gemini V15 offline preparation and local
inspection, and Gemini V16 plain local `batch status`. Remote operations
through that wheel's sealed keyring admission are unavailable because it excludes
`judgmentllm.keyring`, which admission imports even when a grant already
exists. Native offline lifecycle verification needs a supported fixture
boundary or a later pin with suitable public evidence. Live testing requires
separate authorization. See the
[pinned native Batch contract](https://github.com/shmercer/judgmentllm/blob/2e1073becde390151d30232e93cce74d58a67822/docs/native-batch.md),
[wheel build configuration](https://github.com/shmercer/judgmentllm/blob/2e1073becde390151d30232e93cce74d58a67822/pyproject.toml#L80-L83),
and [JudgmentLLM #114](https://github.com/shmercer/judgmentllm/issues/114).
