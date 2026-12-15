# Direct scoring for the study

The offline walkthrough prepares a local Batch store with invented essays and,
in a separate R session, exports a previously saved synthetic run. The Sonnet
example used for export was collected earlier with explanations. It has its
own essay, condition and run ID. Submission and collection are a separate,
optional continuation for an authorized run.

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
This export needs no credential. `export-direct.R` uses task-level
`scoring_batch_coverage()`, currently supported for a single original job;
it reports the original settled cut and does not reconcile retries or provide
multi-job coverage. For the separately verified Responses
wave workflow and its member-level audit summaries, see the installed garden
example linked from the [Batch guide](../../vignettes/batch-workflows.Rmd#try-an-invented-garden-assessment).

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

Use the original store at its original location, with its accepted receipt
and a saved settled reference. Give the condition ID from that run's study
records. The script adds this label to the backend-verified identities.
For a previously published cut with a verified accepted receipt, pass its
exact bundle ID as the fourth argument. That snapshot can have gaps even
after the original run settles. This export reads the original store without collecting or
submitting anything. The retained Sonnet fixture used in the walkthrough
has 12 admitted scores, 12 available explanations and one physical receipt.

- `scores.csv` has one row per admitted assessment in schedule order.
  Join by condition, model, run, essay and trait, retaining the bundle ID.
  Use `primary_score_kind` to interpret `primary_score`. The category
  label, rubric code, modal category and separately reported native values
  keep their own columns. Read identity and category columns as character
  to retain leading zeros.
- `assessments.csv`, `coverage.csv` and the per-essay and per-trait tables
  include planned slots with no result rows. Check coverage before fitting
  a model or joining ratings. A missing score gives no retry eligibility
  information.
- `usage-by-member.csv` tracks planned requests and their physical attempts.
  Count receipts using `attempts_with_receipts` in `coverage.csv`. Grouped
  traits share an attempt. Read `known_total` in `usage-tokens.csv` with
  `n_attempts_reporting`. A blank full total means evidence is incomplete.
  A reported zero stays zero. `usage-reported-charges.csv` groups reported
  amounts by currency and source. Its header alone means no charge was
  reported. Keep estimates and charges in separate reports.
- `verified-cut.rds` preserves the exact cut identity plus the full typed
  tables, including failed result rows and nested fields omitted from CSV.
  Select one cut per run for usage totals.

See the [Study Workflow guide][workflow] for authoring, other routes and
score interpretation. This handoff exercises one prepared configuration and
existing verified result cuts. Multi-job adoption and safe retry depend on
[rubricLLM #115][multi] and [JudgmentLLM #134][retry]. Gemini Batch lifecycle
and exact prepared-preview coverage are tracked in [JudgmentLLM #114][gemini]
and [#141][preview]. The
[coordinated researcher handoff][handoff] tracks the remaining freeze and
go/no-go.

[r129]: https://github.com/shmercer/rubricLLM/pull/129
[j239]: https://github.com/shmercer/judgmentllm/pull/239
[manifest]: https://github.com/shmercer/rubricLLM/blob/b8aaf1d13f3bbffd36040b3b95cb39f2e1674764/inst/compatibility.json
[materials]: https://github.com/shmercer/judgmentllm/tree/f7dd46e9a9d65262f76261a226faffe5d98c1e49/examples/study-native
[setup]: https://github.com/shmercer/rubricLLM/blob/b8aaf1d13f3bbffd36040b3b95cb39f2e1674764/vignettes/backend-setup.Rmd
[batch]: https://github.com/shmercer/rubricLLM/blob/cda6fafd41de569291e37de1035d0dc50b258b78/vignettes/batch-workflows.Rmd#continue-an-interrupted-or-partial-wait
[workflow]: https://github.com/shmercer/rubricLLM/blob/b8aaf1d13f3bbffd36040b3b95cb39f2e1674764/vignettes/study-workflow.Rmd
[multi]: https://github.com/shmercer/rubricLLM/issues/115
[retry]: https://github.com/shmercer/judgmentllm/issues/134
[gemini]: https://github.com/shmercer/judgmentllm/issues/114
[preview]: https://github.com/shmercer/judgmentllm/issues/141
[handoff]: https://github.com/shmercer/judgmentllm/issues/222
