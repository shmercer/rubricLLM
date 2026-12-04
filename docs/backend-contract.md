# JudgmentLLM compatibility contract

This is the R1 boundary for the installed JudgmentLLM console. It does not
implement scoring, choose a provider, or establish live study readiness.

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
  distinct. Except for commands such as `--version`, use `--json` and parse
  one control envelope on stdout. The observed version 1 keys are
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

## Verified offline public entry points

| Operation | Installed command and confirmed result |
| --- | --- |
| Input and plan | `validate --config … --json` and `plan --config … --json`; a V3 configuration and V4 Decisions validate/plan offline. The V4 plan records plan version 1 and run-spec version 4. |
| Exact preview | `templates preview`; revision-2 generative previews expose rendered text and output schema/commitment. V4 preview version 1 exposes shared input and separate named questions. |
| Run and status | `run`, `runs status` and `runs resume` stay distinct. Incomplete mock live/Decisions attempts yielded inspectable status and export results, not a verified successful resume. |
| Native Batch | Synthetic `batch prepare`, `batch submit`, `batch collect` and `batch status` succeeded through the installed console. Wait is `batch collect --wait`, not a separate command; remote cancel and retry are route-specific. |
| Export | `results export` and `results provenance` emitted versioned metadata from the synthetic Batch, including two R CSV rubric rows and a version-1 native Batch audit manifest referring to normalized-result schema 1. |
| Errors and credentials | Invalid configuration and missing stores yielded exit 2 and structured errors. `auth status --json` reports capability/credential status, not secret values. No provider was contacted. |

## R API direction

The initial wrappers should accept an explicit backend selector, typed
configuration, and a run handle carrying the exact character ID and store
path. Validation and planning return structured diagnostics and summaries;
preview returns the backend's rendered content and schema, with separate
shared input and questions for Decisions. Execution, collection and export
return a handle or a structured result with its provenance and outcome rather
than treating a successful CLI call as a complete run. Final parameter names
will be locked by the corresponding implementation issues.

Process discovery and execution are [#4](https://github.com/shmercer/rubricLLM/issues/4).
Typed configuration, feature discovery and drift detection are
[#29](https://github.com/shmercer/rubricLLM/issues/29). This pin has no
demonstrated machine-readable capability inventory or structured template
listing for the full preview UX; use the verified subset and record a linked
upstream need rather than parsing human output or duplicating the renderer.
Refresh the pin only after focused against-artifact compatibility checks.
