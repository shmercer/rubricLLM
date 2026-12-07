# Offline scoring controls

Construct a typed rubric RunSpec with `scoring_spec()` or load a JudgmentLLM
JSON file with `read_scoring_spec()`. Use `scoring_json()` to export it.
All three functions work in R without Python or credentials.
The accepted JudgmentLLM pin is 0.1.0a3, commit `2e1073becde3`. The exact wheel
fingerprint is recorded in the [compatibility manifest](../inst/compatibility.json).

```r
library(rubricLLM)
spec <- scoring_spec(
  "openai", "responses", "gpt-6-luna",
  input = "responses.jsonl", rubric = "rubric.json",
  generation = generation_spec(effort = "none", temperature = 0L),
  execution = execution_spec(explanations = FALSE),
  prompt = prompt_spec(structured_output = "text")
)
cat(scoring_json(spec))
```

When exporting JSON for direct CLI use, write the file in the directory against
which relative input, rubric, template, exemplar and output paths should resolve.
Use an existing native rubric document or pass a `rubric_spec()` object to
inline it.

The reader accepts UTF-8 JSON with an explicit rubric RunSpec version of 3
or 4. It rejects duplicate and unknown keys and checks the same typed controls
as the constructors. Backend operations on imported specs resolve relative
references against the original JSON directory, even when R is working
elsewhere. The exported JSON keeps the path strings for use in that directory.
The reader opens only the configuration itself. Use `validate_scoring()` for
file contents and route, model and mode admission.

The round trip preserves assessment data and request intent. JSON formatting,
canonical backend defaults and sparse fields can change. An inline exemplar
can include scores, rationales and a JSON metadata object. Numeric score labels
use JudgmentLLM's canonical strings, so `0` becomes `"0"` and `0.0` becomes
`"0.0"`. Existing string labels are preserved and rationales require strings.
JSON syntax errors report the parser's byte offset when available and omit
source excerpts.

Credentials are configured separately from the RunSpec. Use
`check_llm_api_keys()` for environment presence and
`rubricllm_auth_status()` for the backend's offline source selection. See the
[generation and provider controls guide](../vignettes/generation-and-provider-controls.Rmd)
for route-specific settings and per-operation credentials.

## Validate, plan, and preview with the installed backend

Use the pinned backend to check your local sources, route, model and controls.
When you construct a spec in R, relative paths refer to your working directory.
For an imported spec they refer to the source file's directory.
The commands operate locally without credentials and create
no run. The returned results preserve the backend's versioned envelope, with
command-specific fields under `data`.

```r
checked <- validate_scoring(spec)
checked$data$issues
if (checked$data$valid) {
  counts <- plan_scoring(spec)$data
  print(counts[c("logical_tasks", "requests")])
  # Use an ID present in responses.jsonl. Supply the trait ID if needed.
  rendered <- preview_scoring(spec, item_id = "001", trait = "evidence")$data
  cat(rendered$text)
}
```

Validation may return warnings with `data$valid = TRUE`. Rejected configurations
return `data$valid = FALSE` with structured issues, while failed plan or preview
commands raise an error. Keep capability warnings with the plan evidence.
Set `exhaustive_rendering = TRUE` in `validate_scoring()` to render every
scheduled request offline. This can catch problems that depend on a specific
response or group, such as rendered output exceeding a template limit.
The exact route and mode still determine validation and preview availability.
At this pin, the V3 grouped fixture's render-limit failure returns an
`execution` diagnostic with exit status 1. R surfaces it as a command error.
Unknown estimates appear as `NULL`. The optional `backend` argument can be a
verified backend descriptor or an executable path.
At this pin a missing V4 response file produces a backend `execution` error
with exit status 1, during both validation and planning. Check the source path
when the backend reports a storage error for an offline configuration.

A trait selects the entire request that contains it. A generative preview
includes the rendered text and output schema. When an item has multiple
generative requests, specify a trait. For Decisions the pin previews the first
request if you omit the trait. Use `shared_input` and the ordered `questions`
for the separate parts of that request. `text` is a combined display in a
Decisions result. Preview output can include the original
response and exemplar text. Exact provider request bodies and consistent
requested/resolved settings are tracked in [#28](https://github.com/shmercer/rubricLLM/issues/28).
The pin limits previews for some modes, including Gemini Developer native Batch.
For explicit-cache diagnostics, omit both preview selectors. Validation and
planning can also return marker diagnostics in `data$cache_advisory`. All three
commands use a locally provisioned encoding from `TIKTOKEN_CACHE_DIR` for the
explicit-cache candidate when available.

## V3 generative scoring and V4 Decisions

- V3 uses generative trait grouping. Give `groups` as an ordered list of trait
  ID vectors with `grouping = "grouped"`. JudgmentLLM checks partition and
  request limits. `prompt_spec(structured_output = "text")` requests text.
  Auto and native output require a `native_mechanism`. The backend determines
  admission and the selected transport.
- Set `schema_version = 4` for Decisions. An omitted `request_grouping`
  selects one question per request. Use
  `execution_spec(mode = "bulk_live", request_grouping = list(mode = "auto", max_questions_per_request = 2L))`
  to request up to two eligible questions per request. Decisions accepts no
  nonempty generation controls and uses its own question prompt. When using
  exemplars, provide ordered IDs for every trait through `prompt_spec()` or
  `rubric_exemplars()`. A trait with zero examples uses `character()`.
  Supply `output_instructions` as literal replacement text.

Omitted fields use backend defaults. Explicit `FALSE` and zero are preserved.
For sampling use `0L` to write JSON integer zero or `0` to write float zero.
Whole-number limits serialize as JSON integers. Nullable fields such as
`execution.tier` can retain an explicit null. Unset generation members,
`account_scope`, cache breakpoints, bulk limits and V4 replacement instructions
use the pin's sparse serialization. New configurations default to cache off.
Historical auto caching is a backend reopen behavior. Batch invocation bounds
and wait/retry controls belong to the CLI operation. Set collection pass limits
with `deadline_seconds`, `max_polls`, `max_io_steps`, or `max_result_rows` in
`collect_scoring_batch()`. Omitted arguments leave the corresponding CLI
defaults in effect. The extended wait caps each pass deadline at 30 seconds.

`score_responses()` takes either explicit `live` or explicit `bulk_live`. For
managed bulk-live, `execution_spec()` accepts concurrency and a request-rate
limit via `bulk_limits = list(requests_per_minute = ...)`. This pin rejects
production token limits. JudgmentLLM applies capabilities for the exact
route, model and mode without switching execution modes. See the
[live and bulk scoring guide](../vignettes/live-and-bulk-scoring.Rmd).

For an explicit ordinary-live retry on `mock` / `synthetic`, pass exported
task IDs from one original request to
`resume_scoring(retry_task_ids = ..., retry_id = ...)`.
Reuse the same retry ID and selection to recover the same operation.
`allow_completed = TRUE` authorizes selected tasks that already completed.
JudgmentLLM checks eligibility and retains the earlier attempts. These
arguments apply to the invocation and are absent from RunSpec JSON.
`resume_scoring(use_frozen_snapshot = TRUE)` authorizes the backend to
restore the sealed configuration from verified full-capture snapshots,
including when a source referenced by the staged file is missing. Minimal
capture requires ordinary resume with unchanged original sources.

R rejects explicit production ordinary-live retries, including OpenAI
Decisions, before dispatch until the backend can verify the original account.
Use ordinary resume for recovery of the original work. [JudgmentLLM #144](https://github.com/shmercer/judgmentllm/issues/144)

Managed bulk-live explicit retry is unavailable through R at this pin. The
installed synthetic retry can commit an operation and stall before recording
a result. [JudgmentLLM managed bulk-live](https://github.com/shmercer/judgmentllm/issues/113)

## Coverage and remaining contracts

`scoring_coverage()` exposes field and operation status, the R mapping, the
verified pin, and the scope of the offline evidence. A supported row means R
can express the field. Route eligibility, provider acceptance and study
qualification require their own evidence. Native Batch operation support varies
by manifest and route. The accepted native Batch lifecycle witness uses V2 mock.

The pinned `judgmentllm providers models` command is a CLI-only network
diagnostic for model visibility on OpenAI, Anthropic and Gemini Developer.
Its bounded read reports which models are visible. Scoring capability requires
separate evidence. The offline drift check fingerprints the command's help and
the `providers`, `templates` and `results` group help pages.

- A versioned CLI export for schemas and capabilities, including
  omission/default rules and route/model/mode admission with qualification
  provenance, is unavailable. The public library model schemas provide field
  and enum drift evidence. [JudgmentLLM study readiness](https://github.com/shmercer/judgmentllm/issues/112)
- Machine-readable template listings and general preview metadata for requested
  and resolved settings, transport and group membership. `templates list` has
  no JSON option.
  [rubricLLM #28](https://github.com/shmercer/rubricLLM/issues/28)
- Route- and manifest-specific Batch readiness and reasons for each lifecycle
  operation, with an explicit distinction between local intent and observed
  remote acceptance, are unavailable. [JudgmentLLM #114](https://github.com/shmercer/judgmentllm/issues/114)

Use `preview_scoring(prepared = TRUE)` with the scoped prepared-preview wheel
for exact initial native requests of V4 rubric items on OpenAI Decisions,
Gemini Decisions and TypeSafe Jev. The body supplies the settings that
JudgmentLLM actually serialized, including any native cache options.
[Exact prepared Decisions requests](../vignettes/prompt-templates-and-previews.Rmd#exact-prepared-decisions-requests)

Use `preview_scoring()` with the same scoped wheel for the V3 Gemini
Developer native Batch rendered prompt. The backend gives the exact local
prompt or a withholding marker. Prepared preview is unsupported for this route.
[Gemini Developer native Batch preview](../vignettes/prompt-templates-and-previews.Rmd#gemini-developer-native-batch)

Use `collect_scoring_batch()` with the scoped Batch wait wheel for collection
from original accepted jobs. See the [Batch workflows guide](../vignettes/batch-workflows.Rmd).
Explicit retry remains tracked in [rubricLLM #13](https://github.com/shmercer/rubricLLM/issues/13).
Offline R preflight covers V3 and V4 rubric configurations.
Batch preparation also accepts the explicit V2 mock fixture subset. See the
[Batch workflows guide](../vignettes/batch-workflows.Rmd).

## Recheck a backend pin

In a credential-free, network-isolated development environment, use the
reviewed wheel installation and the local wheel file. The Responses fixture
requires the OpenAI SDK version from the backend lockfile even for offline
preflight. Install the local rubricLLM candidate with `R CMD INSTALL` before
running the R script so that it uses the packaged launcher. On Linux, run both
checks with the [installed-backend test launcher](../tests/testthat/README.md#typed-scoring-configuration).

```sh
/path/to/venv/bin/python -IB scripts/check-scoring-contract.py /path/to/reviewed.whl
Rscript --vanilla scripts/check-scoring-config.R /path/to/venv/bin/judgmentllm
```

The first command checks the wheel SHA-256 and compares installed package
files with the artifact before loading its public models and CLI entry point.
It compares field paths with the coverage map and checks schema and CLI help
fingerprints for drift. The CLI check uses fixed rendering settings regardless
of the caller's terminal width. Review changes to fields, enum values and
defaults before updating the snapshots. The second command checks synthetic R
configurations with offline validation, planning, and preview. It compares
generative and Decisions renderings with the installed console, exercises fixed
and automatic grouping and per-trait exemplar selection, distinguishes explicit
zero from omitted sampling, and checks imported configurations and their
diagnostics through the installed console.
