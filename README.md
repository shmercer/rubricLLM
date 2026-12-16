
<!-- Generated from README.Rmd. See docs/documentation-release.md for the render command. -->

# rubricLLM: Score written responses with LLMs

**Development package. Live and native Batch workflows have been tested
offline with the mock provider.**

`rubricLLM` is a companion to pairwiseLLM for direct ordinal rubric
scoring. It uses the standalone JudgmentLLM backend for scoring and
durable run storage. See
[pairwiseLLM](https://github.com/shmercer/pairwiseLLM) and
[JudgmentLLM](https://github.com/shmercer/judgmentllm).

## Try the offline example

With the development package installed in R 4.4 or later, try the
bundled schoolyard writing example. It uses synthetic responses, a
two-trait rubric, and a saved synthetic result export. See the [example
data sources and licenses](inst/extdata/README.md).

``` r
library(rubricLLM)

example_file <- function(name) {
  system.file("extdata", name, package = "rubricLLM", mustWork = TRUE)
}
responses <- rubric_responses(read.csv(
  example_file("example-responses.csv"), colClasses = "character",
  fileEncoding = "UTF-8"
))
responses$ID
```

    ## [1] "001" "002"

``` r
from_csv <- read_rubric(example_file("example-rubric.csv"))
from_md <- read_rubric(example_file("example-rubric.md"))
summary(from_csv)
```

    ##       trait_id      label numeric_value coding_kind
    ## 1 organization  Beginning             0    explicit
    ## 2 organization Developing             1    explicit
    ## 3 organization Proficient             2    explicit
    ## 4 organization   Advanced             3    explicit
    ## 5     evidence          1             1    explicit
    ## 6     evidence          2             3    explicit
    ## 7     evidence          3             8    explicit

The response IDs are `001` and `002`. Reading the CSV columns as
character keeps their leading zeros. The rubric summary lists the
ordered Organization and Evidence levels. For Evidence, the labels `1`,
`2`, and `3` map to the explicitly supplied codes `1`, `3`, and `8`.

``` r
csv <- tempfile(fileext = ".csv")
markdown <- tempfile(fileext = ".md")
write_rubric(from_csv, markdown)
write_rubric(from_md, csv)
round_trips <- c(
  bundled_inputs_agree = identical(from_csv, from_md),
  csv_to_markdown = identical(read_rubric(markdown), from_csv),
  markdown_to_csv = identical(read_rubric(csv), from_md)
)
unlink(c(csv, markdown))
data.frame(check = names(round_trips), identical = unname(round_trips))
```

    ##                  check identical
    ## 1 bundled_inputs_agree      TRUE
    ## 2      csv_to_markdown      TRUE
    ## 3      markdown_to_csv      TRUE

All three checks return `TRUE`. Both file formats preserve the complete
rubric, including category order, numeric codes, and multiline
descriptors. Open the CSV in a spreadsheet application or edit the
Markdown in a text editor, then import the revised file with
`read_rubric()`. See [Creating and Editing
Rubrics](vignettes/creating-and-editing-rubrics.Rmd) for spreadsheet
editing, optional Excel support, and the Markdown format.

## Inspect scoring results offline

``` r
results <- read_rubric_results(example_file("rubric-results-r.csv"))
choice <- data.frame(run_id = "synthetic-run", task_id = "rubric-task-002",
                     attempt_id = "attempt-1")
scores <- as_score_table(results, attempt_ids = choice)
scores[c("item_id", "trait_id", "attempt_id", "category_label",
         "modal_category_label", "expected_value")]
```

    ##   item_id     trait_id attempt_id category_label modal_category_label
    ## 1     001 organization  attempt-1     Proficient                 <NA>
    ## 2     001     evidence  attempt-1              2                    3
    ##   expected_value
    ## 1             NA
    ## 2           6.05

``` r
as_score_table(results, "wide", "expected_value", attempt_ids = choice)
```

    ##          run_id item_id trait_organization trait_evidence
    ## 1 synthetic-run     001                 NA           6.05

``` r
probabilities <- as_probability_table(results, attempt_ids = choice)
probabilities[probabilities$trait_id == "evidence",
              c("level_order", "label", "numeric_value", "probability")]
```

    ##   level_order label numeric_value probability
    ## 5           1     1             1        0.10
    ## 6           2     2             3        0.25
    ## 7           3     3             8        0.65

The saved JudgmentLLM fixture illustrates three synthetic attempts for
response ID `001`. The example reads these precomputed records without
submitting either sample response for scoring. The Evidence task has two
complete attempts, so the analysis needs an explicit choice. The chosen
attempt selected category `2` (code `3`). Category `3` has the highest
probability, and the weighted mean of codes `1`, `3`, and `8` is `6.05`.
Organization has a categorical score, so its expected score is `NA`. Use
`attr(scores, "attempts")` for every imported attempt’s audit links and
selection flag, and `attr(scores, "attempt_counts")` for counts per
task. Unsuccessful attempts remain visible in the long tables.

For your own export, supply the JSONL or CSV path to
`read_rubric_results()`. Pass a saved
`judgmentllm results export --json` envelope as `export` to verify the
artifact and retain the backend’s completeness flag. Use
`read_rubric_audit()` to inspect a synthetic Decisions v1 or native
Batch provenance manifest and its physical request evidence. For
`mock/synthetic` Decisions v1 bundles from the general JudgmentLLM
`0.1.0a3` pin, `scoring_usage()` reports usage once per submission and
retains the logical score slots and missing counters. Use
`read_rubric_audit(..., usage_only = TRUE)` to keep only the question
fields the report needs when opening a larger grouped audit.

Use <span class="pkgdown-hide">[Study
Workflow](vignettes/study-workflow.Rmd) or open the guide in R with
</span>`vignette("study-workflow", package = "rubricLLM")` to prepare
essays, a rubric, and optional scored exemplars, then check score
coverage offline and learn how to reopen verified usage.

## Author prompt templates

Create a draft with `prompt_template()` and revise a copy with
`edit_prompt_template()`. Use `prompt_template_registry()` to manage
named drafts and `save_prompt_templates()` to keep them in a project
file. With the reviewed backend installed, use `get_prompt_preset()` to
copy a preset for editing. The guide walks through saving the edited
copy, reopening it in a new R session with `load_prompt_templates()`,
and previewing its rendering with alternate synthetic writing. It also
covers sandboxed advanced templates and Decisions question and output
controls. [Prompt Templates and
Previews](vignettes/prompt-templates-and-previews.Rmd)

## Prepare scoring controls offline

Use `scoring_spec()` to construct a JudgmentLLM V3 generative or V4
Decisions configuration, or `read_scoring_spec()` to import one from
JSON. Export the typed configuration with `scoring_json()`.
`scoring_coverage()` shows the pinned field mapping and verification
status. See the [scoring controls guide](docs/scoring-controls.md) for
examples and offline backend validation.

With the reviewed JudgmentLLM installed, check the configuration and
local files with `validate_scoring(spec)`. Set
`exhaustive_rendering = TRUE` to render every scheduled request during
validation. Use `print_scoring_preflight(validate_scoring(spec))` for
concise diagnostics and `print_scoring_preflight(plan_scoring(spec))`
for task counts, physical requests and any backend token or cost
estimates. Missing estimates display as unavailable. Use
`preview_scoring(spec, "001")$data` to inspect the rendered prompt and
schema or the Decisions shared input and questions for response `001`.
Pass a trait ID to select the entire request containing that trait. With
an explicit-cache specification, `preview_scoring(spec)` returns
redacted diagnostics. Validation and planning can include marker
diagnostics in `data$cache_advisory`. These commands use no credentials
and make no provider calls. A rendered preview can contain the original
response and exemplar text. [Prompt Templates and
Previews](vignettes/prompt-templates-and-previews.Rmd)

Use `preview_scoring(spec, "001", backend = console, prepared = TRUE)`
for the initial native requests of a V4 rubric item on OpenAI Decisions,
Gemini Decisions, or TypeSafe Jev. Select `console` from the separately
pinned prepared-preview wheel. [Exact prepared Decisions
requests](vignettes/prompt-templates-and-previews.Rmd#exact-prepared-decisions-requests)

Use the model’s scoped wheel to inspect the prompt, native schema and
initial Batch member commitment for cache-off OpenAI Responses native
Batch on `gpt-6.1-terra` or `gpt-6-luna`. [Exact prepared Responses
Batch
requests](vignettes/prompt-templates-and-previews.Rmd#exact-prepared-responses-batch-requests)

## Try live scoring with the mock provider

With the [reviewed scoring receipt
backend](docs/documentation-release.md#original-scoring-receipt-pin)
installed, this runs the bundled synthetic responses locally. `live`
selects a foreground operation. `mock` selects JudgmentLLM’s offline
synthetic service. A real provider can receive the assessment text and
incur charges.

``` r
input <- tempfile(fileext = ".csv")
write.csv(data.frame(item_id = responses$ID, text = responses$text),
          input, row.names = FALSE, fileEncoding = "UTF-8")
spec <- scoring_spec("mock", "synthetic", "offline-demo", input, from_md,
                     schema_version = 4L, execution = execution_spec(mode = "live"))
run_dir <- tempfile("rubric-run-") # Choose a new persistent local directory for your own run.
run <- score_responses(spec, run_dir)
run$outcome
run$counts

# In a later R session, use the original persistent run directory.
saved <- read_scoring_run(run_dir)
state <- scoring_status(saved)
state$run_id
state$data$submission_certainty
resumed <- resume_scoring(saved)
resumed$run_status
```

The saved handle identifies the exact run and store for a later session.
Check `outcome` and the counts before interpreting an export. A partial
outcome retains unsuccessful or unresolved work. Backend failures carry
a `run` field once the store is staged. Preserve the original
configuration and source files for ordinary resume. Use
`use_frozen_snapshot = TRUE` to restore the sealed configuration from
verified full-capture snapshots. Interrupt an active foreground call in
its R session, or use `stop_scoring(saved)` to stop scheduling an idle
run. Provider cancellation is unavailable for live and managed bulk-live
runs on this backend pin. If interruption left the run ID unknown,
status can show a read-only candidate. Resume and stop require the
original ID in the saved launch receipt. See the [live run
contract](docs/backend-contract.md#live-run-handle).

Use `execution_spec(mode = "bulk_live")` for backend-managed scheduling
of ordinary live requests. V4 Decisions defaults to one question per
request. For eligible same-response groups, set
`request_grouping = list(mode = "auto", max_questions_per_request = 2L)`
and inspect the request count with `plan_scoring()` before starting.
Ordinary grouped OpenAI Decisions scoring shows progress in interactive
POSIX R with the receipt-compatible JudgmentLLM wheel. Use
`progress = FALSE` for quiet scoring or `progress = TRUE` to request
progress in a script. [Scoring progress
backend](docs/documentation-release.md#scoring-receipt-progress-pin)

Use `recovery_safe = TRUE` with the reviewed JudgmentLLM \#205 wheel on
Linux for OpenAI Decisions, Gemini Developer `gemini-decision-1` and
TypeSafe Jev `jev-1.14.0` in `live` and `bulk_live`. Set
`request_grouping = list(mode = "single")` for one question per request
or use explicit `"auto"` grouping. Starts and recovery use the selected
provider credential configured in R. Grouped OpenAI starts and recovery
use the same `progress` control as ordinary scoring. Progress may omit
counts JudgmentLLM has yet to observe. Gemini and Jev use quiet starts.
Check the run or status for pending logical tasks and unresolved
physical submissions. Use the original run directory and inputs to
resume. [Common Decisions
wheel](docs/documentation-release.md#bound-jev-decisions-pin) · [Live
and bulk scoring guide](vignettes/live-and-bulk-scoring.Rmd)

For a settled Decisions rubric run, publish the result cut once. Save a
reference alongside the original handle. Reopening in fresh R is
credential-free and reads the exact saved cut from that reference. If
the reviewed console is the first `judgmentllm` on your existing `PATH`,
`scoring_results()` discovers it automatically. You can also select it
once with the `rubricllm.backend` option or `RUBRICLLM_BACKEND`. The
reader checks the installed build even when the version matches.

``` r
publish_scoring_results(read_scoring_run(run_dir), save_reference = TRUE)

# In a fresh R session that can discover the reviewed console.
cut <- scoring_results(read_scoring_run(run_dir))
summary(cut)
as_score_table(cut)[c("item_id", "trait_id", "category_label", "provider_expected_index",
                     "expected_value", "modal_category_label", "confidence")]
as_probability_table(cut)
scoring_usage(cut)
```

The summary counts each physical request once for usage. It shows
coverage for native probabilities, reported confidence and reported
category selections. Unreported counters and charges stay missing.
Decisions cost estimates are unavailable.

## Prepare and submit a native Batch

Use `prepare_scoring_batch()` to freeze a typed native Batch
configuration locally. Then call `submit_scoring_batch()` explicitly.
With a real provider, that step can send assessment data and incur
charges. Reopen the original store with `read_scoring_run()` and read
local counts with `scoring_status()`. The handle preserves accepted
remote job IDs from backend provenance. If preparation is interrupted,
status can recover the verified seal for the recorded run ID. If a
submit acknowledgment is lost, inspect the original store and keep any
unresolved operations. Set `deadline_seconds` and `max_io_steps` for the
backend submission, and leave at least five extra seconds in the R
`timeout` for startup and reporting. Use `collect_scoring_batch()` with
the verified Batch wait console to wait for the original accepted jobs,
optionally for up to 24 hours. Set per-pass bounds such as
`max_result_rows` to limit collection. A partial collection keeps the
original receipt available for another wait. With the verified Batch
progress console, interactive POSIX R sessions show collection updates
while waiting. Use `progress = FALSE` to suppress messages or
`progress = TRUE` to enable them in a POSIX script. See the [Batch
workflows guide](vignettes/batch-workflows.Rmd) for a synthetic example
and the pinned route matrix.

For existing R data, pass
`input = rubric_responses(data, id = "student_id", text = "answer")` to
`scoring_spec()`. Plan and preview use a disposable local snapshot.
Preparation saves the original IDs and text inside the new run
directory. Keep that directory for recovery. Additional columns stay in
R. CSV and JSONL paths still work.

For ordinary GPT-6 Luna and GPT-6.1 Terra with strict native Responses
Batch, use the verified `ordinary_openai_batch_backend` console and the
configured `OPENAI_API_KEY`. Submit once, then collect from the original
store. R verifies the original create proof before using the key,
including after a committed acknowledgment was lost. Pass an explicitly
published v2 bundle ID to the audit and usage readers. [Ordinary
Responses
workflow](vignettes/batch-workflows.Rmd#submit-and-collect-an-ordinary-responses-job)

With the reviewed JudgmentLLM \#247 wheel, `retry_scoring_batch()` can
inspect and explicitly retry verified expired requests from the saved
original single-job Responses run. Use the same store and essay
selection to recover an interrupted retry. For OpenAI Responses wave
runs, the reviewed JudgmentLLM \#263 wheel supports larger selections
across bounded follow-up jobs. Collect accepted jobs and repeat the same
explicit retry call to advance. [Saved-run retry
workflow](vignettes/batch-workflows.Rmd#retry-verified-expired-responses)

For a full-capture ordinary native Responses run that spans several
jobs, use the verified `openai_original_wave_wait_backend` wheel. Submit
starts the first wave. Use `collect_scoring_batch(advance_waves = TRUE)`
from the original store and account to authorize eligible original jobs
during the wait. Plain collection waits on accepted jobs. Collection
returns a named bundle ID for partial results. A complete collection
with `save_reference = TRUE` saves the final named cut for offline
reopening. [Multi-job Responses
workflow](vignettes/batch-workflows.Rmd#collect-original-responses-waves)

For Claude Haiku 5.5 and Sonnet 5.5 Messages Batch, use the same
verified `ordinary_anthropic_batch_backend` console (JudgmentLLM \#214).
Choose independent or grouped native-schema scoring with cache off.
Haiku supports its applicable Batch reasoning settings and all three
explanation orders. Direct collection checks the original create proof
before using the Anthropic key. Publish the v3 bundle you want to read.
[Direct Messages
workflow](vignettes/batch-workflows.Rmd#submit-and-collect-a-sonnet-job)

Use the reviewed `anthropic_wave_retry_backend` for a direct Messages
run with original waves or `anthropic_batch_retry_backend` for a single
original job. After the original jobs settle, use
`retry_scoring_batch(saved, inspect = TRUE)` to review eligibility
offline. One follow-up job can include verified expirations from
different original jobs. Collect the retry and reopen either cut from
the same store. See [Retry verified expired Messages
requests](vignettes/batch-workflows.Rmd#retry-verified-expired-messages-requests).

For the historical one-member independent score-only Haiku workflow,
reopen the original store and use the bundle ID returned by collection.
[Historical Haiku
workflow](vignettes/batch-workflows.Rmd#submit-and-collect-one-haiku-job)

With the reviewed `settled_direct_batch_backend`, collect an ordinary
proof-bound Responses or Messages rubric Batch with
`collect_scoring_batch(saved, save_reference = TRUE)`. In fresh R
without credentials, reopen the cut with
`audit <- scoring_batch_provenance(saved)`. Use
`scoring_batch_usage(saved)` for one row per physical attempt, even when
a grouped request produced several trait scores. Use `summary(audit)`
for logical outcomes, score ranges and usage coverage, and
`audit$results` for the exact result rows. Keep the original store in
place. [Saved settled cut
workflow](vignettes/batch-workflows.Rmd#reopen-a-saved-settled-cut)

For configured Gemini Developer Flash-Lite and Flash Batch, select the
reviewed `gemini_batch_stream_backend` and prepare with
`gemini_stream_result_file = TRUE`. Collect with
`save_reference = TRUE`. If automatic downloads pause, call
`collect_scoring_batch()` on the same store with
`gemini_retry_download = TRUE` for one bounded download. Reopen the
saved final cut offline with `scoring_batch_provenance(saved)`.
[Streamed Gemini Batch
workflow](vignettes/batch-workflows.Rmd#collect-a-streamed-gemini-result-file)

For explicit historical selection, configure the compatible audit
console with `options(rubricllm.backend = audit_console)` and use
`scoring_batch_provenance(saved, bundle_id)` to verify an existing
OpenAI Batch v2, Anthropic Messages Batch v3 or Gemini Developer Batch
v4 cut in its original store. The named offline command uses the exact
saved cut, including unresolved members and their missing evidence. Use
`scoring_batch_usage(saved, bundle_id = bundle_id)` for usage at that
historical cut. `read_rubric_audit()` can inspect detached Batch files
with `verification = "not_verified"`. See the [saved audit
workflow](vignettes/batch-workflows.Rmd#inspect-a-saved-batch-audit) for
the audit wheel and original receipt requirements.

## Check a local backend

Use a separate virtual environment with the reviewed JudgmentLLM 0.1.0a3
wheel. Verify the SHA-256 in the [bundled compatibility
record](inst/compatibility.json) before installing it. For an offline
install, run pip with `--no-index` in the virtual environment and use a
local wheelhouse containing the reviewed wheel and its dependencies.

``` r
rubricLLM::check_setup()  # Show diagnostics in an interactive R session.
setup <- rubricLLM::check_setup(provider = "openai", quiet = TRUE)
setup$build$status
```

Discovery uses an explicit `executable` first, then the R option
`rubricllm.backend`, the environment variable `RUBRICLLM_BACKEND`, and
the first executable JudgmentLLM on `PATH`. The report explains problems
with the selected console. Build verification uses the installed package
fingerprint when available. Select the reviewed build for your workflow
using the [backend setup guide](vignettes/backend-setup.Rmd). The
optional provider check reports local API-key variable presence only.

On Unix, a source installation of rubricLLM uses R’s C toolchain to
build the helper that launches the selected console directly. Reinstall
rubricLLM if it reports a missing or incompatible helper.

## Check credentials from R

Keep provider keys in your R environment. You can edit your personal
`.Renviron` with a text editor or `usethis::edit_r_environ()`, then
restart R. The file is plaintext, so keep it private and outside
repositories and shared or synchronized directories. For a temporary
setting, use `Sys.setenv()` in the current R session with a key obtained
privately. A personal `.Rprofile` can also set the same environment
variable from your own credential source.

``` r
check_llm_api_keys()  # Variable names and presence only. No backend required.
rubricllm_auth_status(require = "openai")$data  # Offline backend report.
```

A configured source indicates presence. See the [backend setup
guide](vignettes/backend-setup.Rmd) for Gemini aliases, Vertex ADC and
key mode, child-only overrides, and separately authorized verification.
Start with the [offline workflow](vignettes/getting-started.Rmd) for
your first rubric and response file.

## Development plan

- [Package specification](docs/specification.md)
- [JudgmentLLM CLI compatibility contract](docs/backend-contract.md)
- [R-facing credential contract](docs/credentials.md)
- [Milestones and project board](docs/roadmap.md)
- [Documentation and CRAN plan](docs/documentation-release.md)
- [Assessment authoring and backend feature
  parity](docs/authoring-and-parity.md)
- [Cross-repository orchestration](docs/orchestration.md)
- [Issue seed](docs/backlog.tsv)

Package loading and the offline R authoring and results examples work
without provider calls, credentials, or Python. The optional backend
check requires an installed JudgmentLLM environment.
