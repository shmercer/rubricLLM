# Direct scoring for the study

Use the approved private RStudio bundle and the installed example for current
managed scoring. Open the bundle's project, finish setup, and source the
editable script. Sourcing defines the practice inputs and workflow. Run one
section at a time. The script includes offline exact preview, deliberate
submission, status and collection, saved original and cumulative reports,
eligibility inspection, and scientific and usage exports.

If you do not already have the editable script, copy it from the installed
package into your RStudio project:

```r
script <- "direct-rubric-study.R"
if (!file.exists(script)) {
  stopifnot(file.copy(system.file("examples", "native-batch-walkthrough.R",
                                package = "rubricLLM", mustWork = TRUE), script))
}
file.edit(script)
```

For the offline Decisions rehearsal, copy and edit the installed
`synthetic-study.R` example. It also demonstrates credential-free reopening
of the portable results. For a previously saved Batch run, keep the original
run folder and saved original and cumulative cut references. Reopen each cut
separately before exporting. Join using character essay and trait IDs. Keep
unscored observations in the coverage report.

Use `summary(scoring_batch_provenance(run))` for physical usage and cost
coverage. Reported provider charges and retained cost estimates appear
separately. The summary preserves observed zeros and unavailable values.
When reported, the five-minute and one-hour Messages cache-write counters
describe parts of the aggregate cache-write count.

## Historical exact witnesses

The sections below preserve earlier pins, artifactual outputs and command-line
instructions solely for reproducing their retained results. Start new work
with the installed RStudio scripts above.

The offline walkthrough prepares a local Batch store with invented essays and,
in a separate R session, exports a previously saved synthetic run. The Sonnet
example used for export was collected earlier with explanations. It has its
own essay, condition and run ID. Submission and collection are a separate,
optional continuation for an authorized run.

For an R analysis that attaches verified scores for one condition and original
cut to your essay data frame, see
[Attach scores to your original essays][essay-join].

[essay-join]: ../../vignettes/study-workflow.Rmd#attach-scores-to-your-original-essays

## Set up

Use installed [rubricLLM from merged #129][r129] and [JudgmentLLM from merged
#239][j239]. This walkthrough uses the `rubric_batch_schedule_backend` entry
in [rubricLLM's compatibility manifest][manifest]. Follow [Backend Setup][setup]
to install the reviewed console and make it discoverable on `PATH`. Match the
wheel SHA-256 in that entry. In R, `rubricLLM::check_setup(details = TRUE)`
should show that entry and payload
`955eb048639649e97fe0cc1b47182bcc456a8642158cb12127989364a965537f`.
Use the local [#39 study materials][materials] from that backend source.
The preparation and export scripts run offline without credentials. Run
them from this folder with `Rscript --vanilla`. Set `TMPDIR` to a private
local directory outside any original run store if your default temporary
directory is unsuitable.

## 1. Preview and prepare locally

```sh
Rscript --vanilla prepare-direct.R essays-invented.csv /path/to/examples/study-native prepared-sonnet
```

The CSV uses `essay_id` and `essay`. The script maps those columns with
`rubric_responses()`, retaining IDs such as `001` and multiline text. To
change the mapping, edit the `id` and `text` arguments. Use invented text
for this walkthrough. The script reads the original 12-trait rubric and
grouped score-only template, and checks the exact archived source bytes.
It uses Sonnet 5.5 Messages native Batch, native JSON Schema, cache off and
a 4,096-token output cap. Optional reasoning, temperature and top-p are
omitted. Local validation can pass with a grouping capability advisory.
The preview shows the rendered prompt and schema commitment for inspection.

Expect two planned requests carrying 24 planned trait assessments, one local
Batch job and zero accepted jobs. These fixture counts describe the
demonstration. Inspect `prepared-sonnet/preview.txt` for the first essay's
rendered prompt and `preparation.rds` for the order, source identities and
plan. Planning estimates, when available, are for planning. This fixture
reports unavailable estimates. Keep the preview and `batch-store` in your
private workspace. They contain essay text.

### Optional continuation after approval

The preparation script ends after local status. The next calls can send
essay text and incur charges. Run them only after separate approval for the
data and cost. Keep the original inputs and `prepared-sonnet/batch-store` in
place. In each R session, use the same verified #239 console and start with
the setup below. Configure the approved Anthropic credential in the submit
and collect sessions using [Backend Setup][setup], and use the same credential
for both operations.

```r
library(rubricLLM)
run_dir <- "prepared-sonnet/batch-store"
backend <- rubricllm_backend()
setup <- check_setup(executable = backend$executable, details = TRUE)
stopifnot(identical(setup$build$package_payload_sha256,
                    "955eb048639649e97fe0cc1b47182bcc456a8642158cb12127989364a965537f"))
```

Run this block once, for the first submission only.

```r
prepared <- read_scoring_run(run_dir)
local <- scoring_status(prepared, backend = backend)$data$batch
stopifnot(identical(prepared$outcome, "prepared"), local$jobs == 1L,
          local$accepted_jobs == 0L, local$unresolved_operations == 0L)
submitted <- submit_scoring_batch(prepared, backend = backend)
```

To collect, reopen that same store. After a pending pass or interrupted wait,
run the collection block again on the original store. After uncertain
submission, inspect the same store with `scoring_status()` and continue
from its original receipt or recovered proof. Leave unresolved acceptance
for diagnosis and skip the submission block. See the [#127 recovery
notes][batch] for interpreting local status.

```r
saved <- read_scoring_run(run_dir)
collected <- collect_scoring_batch(
  saved, backend = backend, wait_seconds = 60, poll_interval_seconds = 30,
  deadline_seconds = 15, progress = FALSE, save_reference = TRUE
)
collected$status
if (identical(collected$status, "ok") && !is.null(collected$data$settled_cut)) {
  collected$data$settled_cut$bundle_id
} else {
  collected$data$batch
}
```

Successful settlement returns `"ok"` with `data$settled_cut` and saves
`rubricllm-batch-result-reference.json` in the original store. A partial
pass saves no settled reference. Once settlement succeeds, run this command
with the same #239 console discoverable on `PATH`. Omitting a bundle ID tells
the export to verify and read the registered settled reference in the store.
This export needs no credential and reads the original settled cut.

```sh
Rscript --vanilla export-direct.R prepared-sonnet/batch-store all_12_score_only sonnet-study-export
```

## 2. Export a verified saved cut

The ZIP's `examples/settled-sonnet/`, `examples/partial-luna/` and
`examples/empty-luna/` contain CSV and RDS exports ready to inspect. To
rerun the export, use an original synthetic store at its original location.
The ZIP supplies the exports and the preparation preview. The original
store is a separate prerequisite for running the command below.

```sh
Rscript --vanilla export-direct.R /path/to/original-synthetic-store all_12_score_explanation sonnet-export
```

Use the original store at its original location and choose a new output
directory outside it. Give the condition ID from your study records. The
script adds this label to the verified identities. It reads the saved cut
without credentials, submission, collection or changes to the store. The
retained Sonnet fixture has 12 admitted scores, 12 available explanations
and one physical receipt.

### OpenAI Responses runs split across jobs

Use rubricLLM with [#152][r152] and the reviewed [JudgmentLLM #268][j268]
console on `PATH`. Match the `openai_wave_rubric_schedule_backend` entry in
the [compatibility manifest](../../inst/compatibility.json). Use the same
store and condition for each command below, and supply bundle IDs from
the saved cut you want to inspect.

```sh
store=/path/to/original-openai-store
condition=my_condition
# Saved settled original cut
Rscript --vanilla export-direct.R "$store" "$condition" original-export
# Earlier original cut. Replace the placeholder with its exact bundle ID.
Rscript --vanilla export-direct.R "$store" "$condition" partial-export ORIGINAL_BUNDLE_ID
# Saved settled original-and-retry cut
Rscript --vanilla export-direct.R "$store" "$condition" combined-export --include-retries
# Specific original-and-retry cut. Replace the placeholder with its exact bundle ID.
Rscript --vanilla export-direct.R "$store" "$condition" named-combined-export COMBINED_BUNDLE_ID --include-retries
```

An earlier partial cut keeps its gaps after the run settles. If the export
reports that the cut has the wrong kind, check its bundle ID. Use
`--include-retries` with a combined cut and omit it for an original cut.
If a settled reference is unavailable, supply the exact ID of an available
cut for that scope. See the [garden walkthrough][garden] for obtaining and
keeping the IDs.

| Saved run | Task-level export |
| --- | --- |
| OpenAI Responses across jobs | Original and combined cuts, using the explicit flag for combined |
| Previously supported direct single-job OpenAI Responses or ordinary Anthropic Messages | Original cuts with the route's reviewed coverage console |
| Previously supported single-job configured Gemini Developer Batch | Original cuts with the Gemini coverage console. Use the exact bundle ID for V16 or V18. |
| Other multi-job routes or live and bulk runs | See the route-specific readers in the [Study Workflow guide][workflow]. |

### Read the export

- `scores.csv` has one row per admitted assessment in schedule order.
  Join by condition, model, run, essay and trait, retaining the bundle ID.
  Use `primary_score_kind` to interpret `primary_score`. The category
  label, rubric code, modal category and separately reported native values
  keep their own columns. Read identity and category columns as character
  to retain leading zeros.
- `assessments.csv`, `coverage.csv` and the per-essay and per-trait tables
  include planned slots with no result rows, including wholly missing
  essays. Original and combined cuts keep the same planned denominator.
  Check admitted scores and available explanations separately. An
  explanation can be missing even when a score is admitted. A missing
  score gives no retry eligibility information.
- `usage-by-member.csv` tracks planned requests and their physical attempts.
  Count receipts using `attempts_with_receipts` in `coverage.csv`. Grouped
  traits share an attempt. Read `known_total` in `usage-tokens.csv` with
  `n_attempts_reporting`. A blank full total means evidence is incomplete.
  A reported zero stays zero. `usage-reported-charges.csv` groups reported
  amounts by currency and source. Its header alone means no charge was
  reported. Keep estimates and charges in separate reports.
- `verified-cut.rds` preserves the exact cut identity plus the full typed
  tables, including failed result rows and nested fields omitted from CSV.
  Combined usage already includes original attempts once. Use one cut per
  run for usage totals.

See the [Study Workflow guide][workflow] for authoring, other routes and
score interpretation. Safe retry is tracked in [JudgmentLLM #134][retry].
Gemini Batch lifecycle and exact prepared-preview coverage are tracked in
[JudgmentLLM #114][gemini] and [#141][preview]. The
[coordinated researcher handoff][handoff] tracks the remaining freeze and
go/no-go.

[r129]: https://github.com/shmercer/rubricLLM/pull/129
[j239]: https://github.com/shmercer/judgmentllm/pull/239
[manifest]: https://github.com/shmercer/rubricLLM/blob/b8aaf1d13f3bbffd36040b3b95cb39f2e1674764/inst/compatibility.json
[materials]: https://github.com/shmercer/judgmentllm/tree/f7dd46e9a9d65262f76261a226faffe5d98c1e49/examples/study-native
[setup]: https://github.com/shmercer/rubricLLM/blob/b8aaf1d13f3bbffd36040b3b95cb39f2e1674764/vignettes/backend-setup.Rmd
[batch]: https://github.com/shmercer/rubricLLM/blob/cda6fafd41de569291e37de1035d0dc50b258b78/vignettes/batch-workflows.Rmd#continue-an-interrupted-or-partial-wait
[workflow]: https://github.com/shmercer/rubricLLM/blob/b8aaf1d13f3bbffd36040b3b95cb39f2e1674764/vignettes/study-workflow.Rmd
[r152]: https://github.com/shmercer/rubricLLM/pull/152
[j268]: https://github.com/shmercer/judgmentllm/pull/268
[garden]: ../../vignettes/batch-workflows.Rmd#try-an-invented-garden-assessment
[retry]: https://github.com/shmercer/judgmentllm/issues/134
[gemini]: https://github.com/shmercer/judgmentllm/issues/114
[preview]: https://github.com/shmercer/judgmentllm/issues/141
[handoff]: https://github.com/shmercer/judgmentllm/issues/222

For generative scoring, prepare the V3 spec with `prepare_scoring_live()`,
keep its original directory, and call `resume_scoring()` explicitly in R
with your normal provider credentials. Use `scoring_status()` and
`read_scoring_live_results()` to inspect the original run offline.
[Shared public R workflow](https://github.com/shmercer/judgmentLLM/blob/main/docs/study-handoff/public-r-execution.md)

### Stop and collect an original run

In a second R session, call `stop_scoring(run)` to stop local scheduling for
a saved managed run. The stop is permanent and needs no provider credential
or traffic. Work admitted before the stop can still settle. Ctrl+C or a
timeout interrupts a call without itself recording a durable stop. Use
`scoring_status(run)` with the original run to see what committed.

On managed OpenAI Responses and Anthropic Messages native Batch,
`cancel_scoring(run)` uses the original credential to request cancellation
of a checked set of accepted jobs. Saving a valid cancellation snapshot
also stops local scheduling. A busy executor or unsupported route refuses
the request without queuing it. Stop a busy run locally and let the executor
drain before requesting provider cancellation. The cancellation reply
describes the selected jobs and whether any remain to address. Its
acknowledgments can precede late successful results. See `?cancel_scoring`
for the pass report and when to request another explicit cancellation.
Gemini Developer Batch supports local stop and original collection. Remote
cancellation is unavailable on that route.

For a stopped Batch prepared on the current managed backend, use its original
store as `run_dir`. The collect-only call can read accepted jobs with the
original configured credential. Even a stop before any verified job
acceptance can return a named cut.

```r
run <- read_scoring_run(run_dir)
collected <- collect_scoring_batch(run, advance_waves = FALSE)
early_cut <- attr(collected, "bundle_id")
saveRDS(early_cut, "batch-stopped-cut.rds")
```

Reopen the cut offline with the same run. Coverage retains every planned
assessment. Its usage table counts each physical attempt once, even when
that attempt scores several traits. Use one cut per run for usage totals.

```r
early_cut <- readRDS("batch-stopped-cut.rds")
early <- scoring_batch_coverage(run, bundle_id = early_cut)
early$results
early$overall
early$usage
```

When accepted jobs may have settled, collect again with the original
credential and keep the later cut separately. The earlier cut still opens
with its original evidence.

```r
later <- collect_scoring_batch(run, advance_waves = FALSE, wait_seconds = 15)
later_cut <- attr(later, "bundle_id")
saveRDS(later_cut, "batch-later-cut.rds")
earlier <- scoring_batch_coverage(run, bundle_id = early_cut)
latest <- scoring_batch_coverage(run, bundle_id = later_cut)
```
