# rubricLLM: product and engineering specification

## Ordinary execution

Use normal provider credentials and an explicitly invoked supported public R function to execute. Preparation, previews, local status and result reopening are offline. Study live acceptance and development-agent spending are governed separately. Supported rubric content, category labels and prompts reuse the corresponding backend capability. [JudgmentLLM public execution contract](https://github.com/shmercer/judgmentLLM/blob/main/docs/public-execution.md)

Status: product direction approved by maintainer, 2026-12-04; implementation API and baseline verification remain R0/R1 gates. The [assessment authoring and feature parity supplement](authoring-and-parity.md) is a required part of this specification. Related backend work: [JudgmentLLM #112](https://github.com/shmercer/judgmentllm/issues/112), [#113](https://github.com/shmercer/judgmentllm/issues/113), [#114](https://github.com/shmercer/judgmentllm/issues/114), [#115](https://github.com/shmercer/judgmentllm/issues/115), [PR #116](https://github.com/shmercer/judgmentllm/pull/116). Reference R project: [pairwiseLLM](https://github.com/shmercer/pairwiseLLM), development version 1.6.0 at inspection.

## 1. Product

Provide a reproducible R interface for direct ordinal scoring of written responses using large language models. Users should be able to define a rubric, supply responses and optional exemplars, preview and validate the planned assessment, collect scores, recover interrupted runs and inspect complete evidence. Researchers should not need Python programming or provider-specific HTTP knowledge. Support individual traits and multi-trait rubrics. Target educational researchers, not automated high-stakes grading without human validation.

Two releases: study-ready 0.1.x development release (all required study modes qualified), then first CRAN release 0.2.0 or 1.0.0 after API review. Versions are provisional. R >= 4.4 initially, matching pairwiseLLM; lower only with evidence and explicit decision. MIT license. Package name `rubricLLM` subject to current and archived CRAN/Bioconductor collision check. Separate public repository is proposed; no study data, secrets or unpublished results belong there. No promise of CRAN acceptance.

### Scope

- Direct ordinal rubric scoring, including holistic single-trait and analytic multi-trait scoring, numeric category codes (including nonuniform mappings), selected categories, available per-category probabilities and expected scores, optional explanations where supported.
- Required rubric import/export (wide/long tables, CSV/TSV, optional Excel, YAML/JSON and versioned Markdown), editable rubric and prompt templates, exact backend previews, and complete supported rubric-scoring feature parity. See [authoring and parity](authoring-and-parity.md).
- R-native authoring and inspection of rubrics, responses, exemplars and run specifications, with normalized scoring data for downstream analysis.
- Stable installed JudgmentLLM CLI integration, live, managed bulk-live and supported native asynchronous Batch, immutable run commitments, reproducible analysis and audit access.
- No first-release Shiny/RStudio add-in, comparative-judgment engine, adaptive pairing, BTL/Elo fitting, rubric calibration from CJ, provider HTTP clients, independent retry scheduler, Python embedding, web service, automatic LLM-generated rubric or continuous score scale in the first release. pairwiseLLM remains the CJ companion. Do not add a hard dependency on it.

## 2. Architecture and compatibility

R owns user-facing objects, input ergonomics, configuration serialization, process invocation, display, analysis views and documentation. JudgmentLLM owns schema authority, prompt rendering, capability validation, credential resolution, provider transport, grouping, execution, persistence, normalized results and retry semantics. R invokes a standalone executable using processx with an argument vector, never shell interpolation. Use canonical JSONL/CSV and the documented versioned control JSON. Do not inspect backend SQLite internals or import private Python modules. Never run a Python process per essay/trait; use one process per run operation or sized batch. No reticulate, resident server or Python package installation on load.

Before locking each public API, inspect current backend `docs/cli-spec.md`, `docs/data-contracts.md`, `docs/r-interoperability.md`, `docs/native-batch.md`, `docs/decisions-lifecycle.md` and installed `--help`; derive actual flags and schema versions from a pinned wheel/commit, not guesses in this proposal. Maintain `inst/compatibility.json` (supported backend versions, control/export schema versions, capabilities, provenance), with tests for both ends of a supported range. During development pin an exact reviewed wheel/version+hash; when contracts stabilize, permit an explicitly tested compatible range rather than arbitrary latest. Version identity and actual selected model/endpoint are included in results. Unrecognized versions fail with a clear diagnostic; an explicitly named experimental bypass cannot authorize submission to unknown contracts by default.

### Backend installation and credentials

1. `install.packages("rubricLLM")` (only after CRAN release) installs R code; offline examples and data inspection work even without Python.
2. `check_setup()` reuses `rubricllm_backend()` discovery. Select an explicit executable first, then the session option, then `RUBRICLLM_BACKEND`, then the first usable executable on PATH. Diagnose the selected console without silently switching installations. Give plain-language guidance and structured quiet diagnostics. Check exact build identity where a reviewed installed fingerprint is available. A matching version alone leaves build compatibility unverified, and a verified build still has workflow-specific support. Keep paths and fingerprints optional. Support Linux, Windows and macOS with spaces/non-ASCII paths and isolated environments.
3. Document `uv`/venv or pip installation of a reviewed JudgmentLLM release or exact source commit and appropriate provider extras, with Windows/macOS/Linux commands. Do not require uv for ordinary R package operation. Do not run installers in `.onLoad`, `.onAttach`, examples, tests, vignettes, or R package installation. If a convenience installer is considered later, require explicit user action, target/versions/destination disclosure, secure pinned download and user approval; separately review CRAN implications.
4. Backend-dependent functions fail gracefully with actionable instructions if unavailable. Offline import, rubric construction and demo results still work. Setup checks are read-only with no installations, updates, configuration writes, credential handoff or network calls. Optional selected-provider presence uses the existing local check and exposes only variable names and presence. Authentication and route permission are separate. Support user-controlled .Renviron, Sys.setenv(), .Rprofile environment setup and ephemeral explicit API keys through child-only environment overrides for supported operations. Never store keys in run objects, configuration, arguments or logs. JudgmentLLM owns resolution and authentication. See the [credential workflow](credentials.md) (#35).

## 3. Scientific data contract

Canonical shape proposals (public names/fields subject to API review and exact backend schema mapping):

- Responses: tibble with unique nonempty character `ID`, `text`, optional researcher metadata kept locally; helper accepts caller-selected column names or files/directories. Preserve Unicode, multiline text, whitespace, leading zeros, order; reject duplicate/NA IDs or missing text. No silent coercion of numeric IDs or trimming essays; report invalid rows. Input from disk has an explicit encoding and stable file order. Metadata never sent unless specifically mapped into a permitted field.
- Rubric: S3 object from typed traits and ordered levels; trait ID, display name, description/instructions, levels with character label, numeric code and descriptor. Explicit order, finite distinct codes consistent with ordinal order, no assumed 1–5 scale. Support shared rubric guidance and per-trait guidance. Validate rubric before submission; endpoint-specific limits delegated to backend. Do not alter text or infer alternative descriptors from line breaks. Reuse same object across providers.
- Exemplars: explicit reference response and known level per trait (or backend-supported equivalent), optional per-trait/level subsets, zero allowed. Preserve author-specified order, exact content and linkage; reject ambiguous IDs, incompatible levels and accidental overlap with scored IDs by default. Do not auto-select or randomize anchors; record any explicit selection seed and original order. Prevent leakage of unnecessary metadata or human target scores to models.
- Run spec: typed provider/endpoint/model, execution mode, rubric, responses, exemplars, output choice, grouping strategy and applicable generation, reasoning, tier, caching, privacy/capture, resource controls. Follow the pinned backend’s field-specific rules for omitted, null, empty and default values. Preserve explicit zero, FALSE, empty and null when the backend gives them distinct meaning. Exclude R-side automatic provider defaults, fallback models, seed conflation and arbitrary raw JSON. Serialize validated data and distinguish requested configuration from observed provider evidence. Support import/export of configuration without credentials.
- Audit: immutable run/item/trait/task/request/attempt IDs, source/input/rendered-prompt and exact request commitments, backend schema/version, requested and returned model, provider endpoint, mode, grouping, repetitions, outcomes, usage and available cost, error classifications, raw evidence references and capture settings. Keep audit access separate from analysis views. Never duplicate physical usage across grouped traits or count provider batch retry as the original attempt.
- Analysis result: one row per logical scored response/trait/attempt, including unsuccessful records. Separate provider-selected category/code, distribution-derived modal category, expected score calculated from mapped codes by backend, categorical vs expected score kind, confidence and explanation only when reported. Probability vectors as ordered named list-column plus optional long table (one level per row, explicit order/code/probability). No fabricated probabilities, rounded-score category inference or conversion of missing score to zero. Import normalized values as authoritative; optional validation checks do not repair them.
- Analysis selection: explicit `attempt_policy` or user-supplied attempt IDs; refuse ambiguous multiple successful attempts without a selection rule. Keep failed/unresolved outcomes visible, expose counts, never silently drop them. Optional wide format has explicit value/attempt choices and stable trait ordering, rejects duplicate cells; never averages by default. Preserve original audit links when reshaping. Support independent repetitions and multiple rubric/provider arms as separate frozen runs.

## 4. Public API design proposal

The [R1 CLI compatibility contract](backend-contract.md) records the pinned wire boundary and public signature direction. The original proposals below provide workflow context. Favor familiar pairwiseLLM conventions (ID/text, explicit provider/endpoint/model, tibble outputs, informative `print` and `summary`) and a small public API.

| Group | Candidate functions | Contract |
|---|---|---|
| Setup | `check_setup()`, `rubricllm_backend()` | Read-only structured diagnostics for discovery, version, build identity and optional provider key presence |
| Credentials | `check_llm_api_keys()`, `rubricllm_auth_status()`, `rubricllm_auth_verify()` (when supported) | Presence-only offline check, backend status, explicitly authorized verification; no secret values |
| Data | `read_responses()`, `rubric_trait()`, `rubric_level()`, `rubric_spec()`, `rubric_exemplars()` | Validate and construct portable inputs; no API calls |
| Configuration | `scoring_spec()`, `validate_scoring()`, `plan_scoring()`, `preview_scoring()` | Backend-validated typed spec, counts, capability messages, exact prompt previews; no paid calls |
| Run | `score_responses()`, `scoring_status()`, `resume_scoring()`, `stop_scoring()`, `cancel_scoring()` | Explicit mode and durable run identity. Status and resume target the original frozen request. Local stop and provider cancellation are distinct operations. |
| Batch | `prepare_scoring_batch()`, `submit_scoring_batch()`, `collect_scoring_batch()` | Freeze locally, submit eligible native Batch explicitly, and wait for original accepted jobs using the same run handle. |
| Results | `scoring_results()`, `scoring_audit()`, `scoring_usage()`, `as_score_table()`, `as_probability_table()` | Read normalized outputs, explicit score/attempt selection, distinct failure/usage summaries and lazy/file-based access where appropriate |

The first CRAN release defers package-level human–LLM agreement metrics
([R6-02, #20](https://github.com/shmercer/rubricLLM/issues/20)). The exported
analysis views support reproducible comparisons in users' R scripts and supply
the explicit attempt selection and provenance required by the
[study acceptance criteria](study-integration.md). Comparative-judgment
calibration remains with pairwiseLLM.

`score_responses()` should provide a one-call path for small scoring tasks while returning a durable run handle with a straightforward results accessor. Do not implement a separate sync execution engine. Long operations use backend's documented modes; no unsupported claim of nonblocking execution. Expose progress from backend diagnostics without leaking essays or secrets; preserve stdout machine JSON, stderr diagnostics and exit codes separately. Support user interrupts with safe process cleanup and reopenable handles; never assert provider cancellation from killing R/Python. Distinguish local stop, remote cancel and collect-after-stop. Map backend error classes to meaningful R conditions, with run handle/artifact reference for partial success; no generic `tryCatch` that turns an error into apparent completion.

### Live scoring workflow

```r
spec <- scoring_spec("mock", "synthetic", "offline-demo", response_file, rubric,
                     schema_version = 4L, execution = execution_spec(mode = "live"))
run <- score_responses(spec, run_dir = chosen_directory)
run$outcome
read_scoring_run(chosen_directory)
```

The offline README must contain actual executable code using bundled synthetic outputs, not this placeholder. Add a genuine installed-backend mock tutorial when backend is available. All billable snippets remain non-evaluated in builds and have clear consent/cost/privacy annotations.

## 5. Provider and execution contract

| Route | Live | Managed bulk-live | Native Batch |
|---|---|---|---|
| OpenAI Responses | study required | required | required when qualified |
| OpenAI Decisions | required | required; grouped score questions | unsupported currently |
| Anthropic Messages | required | required | required when qualified |
| Gemini Developer generateContent | required | required | required when qualified |
| Gemini Developer Decisions | required | required; grouped score questions | unsupported currently |
| TypeSafe Jev System One | required | required; grouped score questions | unsupported/unestablished |

Vertex Gemini, OpenAI Chat, Together and Ollama may be exposed only after corresponding backend support and R contract tests; not study prerequisites. Cache OFF default; expose explicit caching and semantic breakpoints when supported by the backend; upstream unavailable/ unqualified caching does not block the study unless selected as an experimental condition. Generative structured outputs must be qualified for current backend presentation revision and exact endpoint/model, not assumed from historical evidence. Managed bulk-live is standard live pricing and scheduling, not a discounted asynchronous provider service. Group questions only over the same essay and eligible shared context; no cross-essay mixing. Expose one-question baseline and user limits. Unsupported parameters or modes fail before sending data. R does not curate an exhaustive model allowlist or pricing table; use dated backend evidence and capability diagnostics.

## 6. Reproducibility, privacy and resources

User explicitly chooses a persistent run location outside cloud-synchronized/networked stores where backend requires it. Temporary examples use tempdir and clean up; no unsolicited home writes, hidden run creation, automatic network access, telemetry, or provider calls. Ensure private captures are excluded from Git and CRAN tarball. Explain provider retention is governed by provider terms/settings, not guaranteed by local capture policy. Never log raw writing by default in R diagnostic messages. Preview and audit methods may expose sensitive data only by explicit action; document redaction and retention. Do not rely on process environment sanitization alone: never echo secret values; tests remove provider credentials and verify no network. Warn that scoring results need human validation; avoid claims of objectivity or fairness without evidence.

Support streamed files and backend-side bounded execution for large studies. R must not materialize all raw prompts or provider responses automatically, nor read complete audit files merely to display status. Offer chunked/file-backed access where evidence shows need; avoid premature complex abstractions. Measure a study-shaped synthetic workload (e.g., thousands of essays × multiple traits); verify stable counts, no duplicate billing and restart behavior rather than imposing arbitrary timing gates.

## 7. Tests and acceptance

- Ordinary `testthat` tests: pure R schemas, Unicode/leading zeros, omitted controls, subprocess args, version checks, status/envelope parsing, failure classes, attempt selection, probabilities and usage once. Deterministic fixtures and scoped mocks; no order dependencies or real credentials. Numeric prefixes per subsystem; never rely on execution order.
- Real installed Python integration: pin exact backend artifact, launch actual CLI from R in separate processes, offline synthetic scoring and batch fixture, partial/error/recovery cases, current control/export schema and compatibility. Test Windows paths, Linux and macOS, no secrets. CRAN checks must pass without Python. Do not let optional backend checks silently disappear in required integration CI.
- Live qualification: explicitly authorized, limited-budget synthetic tests for exact six-route study matrix, native Batch where supported, managed bulk-live for Decisions/Jev, exact prompt and output capability, study-shaped grouped traits/exemplars. Keep approved evidence dated; no student data in CI or live test fixtures. Reuse existing JudgmentLLM qualification where scope matches. Backend defects go to JudgmentLLM issues, not duplicated R workarounds.
- Scientific contract: nonuniform code map, selected vs modal vs expected score, malformed/missing probability, missing/partial attempts, reversed ordering of output rows, repeated scoring and grouped usage. Validate full distributions without imputation. Cross-provider comparison is empirical, not an equality test for stochastic scores.
- Each PR: focused tests, docs and changelog, one independent review, required standard CI, affected integration tests, no broad repeated campaigns. Coverage guidance 85% initial floor or reviewable baseline once enough code exists, aspirational >=90%; no per-line/per-file ratchet. Report `covr` results, not an incentive to manufacture tests. No direct merges/bypasses by Dot unless separately authorized.

## 8. Documentation and CRAN

See [documentation-release.md](documentation-release.md) for exact documentation, check and release deliverables. See [roadmap.md](roadmap.md) for milestone dependency gates and board procedure. All public names in this document remain provisional until API review in R1. Changes to accepted scientific contracts, release scope or live authorization require explicit maintainer decision recorded in an issue/PR.
