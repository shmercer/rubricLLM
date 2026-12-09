# Test conventions

Use unique four-digit prefixes: 0000–0999 pure objects and setup; 1000–1999 CLI and capability contracts; 2000–2999 live/bulk-live; 3000–3999 native Batch and recovery; 4000–4999 results and scientific contracts; 9000–9999 installed-backend integration. Prefixes are organizational, not execution dependencies. Reserve new ranges in PRs. All ordinary tests are offline, deterministic, isolated, no provider keys; use scoped mocks, temporary paths and explicit seeds. Required installed-backend integration tests run separately against pinned synthetic fixtures. Do not skip a required CI lane merely because the backend is absent. No paid calls in CI.

## Rubric I/O fixture provenance

`test-0107-rubric-io.R` constructs synthetic, package-authored test data for
R1-07. The fixture uses invented labels, codes, IDs and text and includes
no study data. The original JudgmentLLM #39 rubric was checked separately
using the supplied read-only copy of
`examples/study-native/sources/rubric/rubric_12_traits.yaml` from JudgmentLLM
commit `80c89603884483b10935047c26aec6d685d1c01c`. The supplied file matched
Git blob `958dfb343f1d5219eae642ecee7c567635843e41` and SHA-256
`ba14a2fbdf515fbba806ed484cbb0c7295f93cc656da3c78706b023ccc4b4d63`.
Ordinary tests do not require that file.

## Rubric result and audit fixtures

All files used by `test-4001-rubric-results.R` contain synthetic backend
evidence. The pin is JudgmentLLM 0.1.0a3, commit
`2e1073becde390151d30232e93cce74d58a67822`, wheel SHA-256
`78396f54dc1e8791e1eea51b269672e779b762c2ab3c1ba3e2bf572214b4e35b`.

- `inst/extdata/rubric-results-r.csv` and `assessment-contract-r.csv` come
  from the backend's `examples/export_r.py`. `rubric-results.jsonl` contains the
  three rubric records from its mixed `normalized_results.jsonl` verbatim.
- `batch-*` files come from the installed CLI using the R1 mock Batch input
  `007` and a mock scenario with probabilities and 7 input and 3 output
  tokens. The partial cut was exported after prepare. The grouped final cut
  has one receipt and two trait results. CLI result envelopes and audit
  manifests are preserved verbatim. Their original local paths are metadata.
- `decisions-*` files come from the pinned installed CLI's R1 synthetic
  Decisions provenance export before an observation was available. Two
  questions share one prepared submission with unavailable usage.
- `openai-batch-*` files reuse the synthetic v2 audit from parked rubricLLM
  commit `a01260c`. The cut records a local stop and two unresolved members.
  The detached audit remains `"not_verified"`. The named-verification
  integration uses the separate
  [saved Batch audit pin](../../docs/documentation-release.md#saved-batch-audit-pin).

The tests restore only the referenced JSONL companions in temporary
directories, verify the original hashes, and call the public R readers.
Additional malformed inputs are made locally by the tests.

## Typed scoring configuration

`test-0111-scoring-spec.R` exercises public typed constructors, strict JSON
wire shapes and the installed coverage map in pure R. The separate
`scripts/check-scoring-config.R` integration check generates synthetic sources
in a temporary directory. The installed R package calls the console for version
discovery, validation, planning and exact V3 and V4 previews. The check covers
UTF-8 text, relative paths, leading-zero IDs, group order, exemplar selection,
validation errors and an explicit missing executable. The expected controls
follow the accepted #34 CLI evidence.

Run the [Linux installed-backend check](../../docs/documentation-release.md#installed-backend-integration)
from the repository root after installing the R candidate and reviewed wheel.
Use the R library containing the installed candidate and a virtual environment
containing the installed console and locked dependencies, including the
`openai` and `anthropic` extras for offline Batch preparation.

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/venv
```

The launcher verifies the wheel and its installed files, including the uv
console script's installed record, interpreter path and declared entry point.
Use the workflow's uv install with a direct Python shebang for this Linux
check. The R integration runs with a cleared environment and an inherited
Linux socket filter provided by `libseccomp.so.2`. A test-only startup probe
confirms the temporary home and verified installation inside every console
process R starts. The production subprocess environment allowlist is
independent of the test settings.

Run `python -IB scripts/test-installed-backend.py` for the focused launcher
and startup checks with synthetic metadata.

## Prompt authoring

`test-0114-prompt-templates.R` checks draft editing, exact UTF-8 source
commitments, registry round trips and preset dispatch with scoped mocks. The
installed scoring configuration check verifies preset listing and copying,
simple and sandboxed advanced source, protected-block and sandbox rejections,
and Decisions questions with ordered exemplar selection and a literal
output-instruction override.

The same installed check compares selected V3 text and schemas with public
OpenAI Responses and Anthropic Messages Batch prompt and payload artifacts.
No Batch is submitted. It compares V4 shared-input, question and display
hashes against a local mock run's public provenance, checks the explicit-cache
report's redaction, and verifies the general pin's Gemini Batch preview refusal.
[Exact preview evidence](../../docs/backend-contract.md#r1-exact-preview-evidence)

The existing `--prepared-preview` integration lane also runs the Gemini
Developer native Batch rendered fixture with its hash-verified scoped wheel.
It checks both study models against the console and independently sealed prompt
bytes, the withholding marker, and the prepared refusal.
[Scoped preview check](../../docs/documentation-release.md#prepared-preview-pin)

The opt-in `--terra-batch-preview BACKEND_CHECKOUT` and
`--luna-batch-preview BACKEND_CHECKOUT` lanes use their scoped wheels to verify
exact prompt, payload and LF-terminated Batch row bytes against a local
preparation with run ID `preview`. They cover withheld and minimal capture
responses and the whole-plan physical request bound. The Terra lane also
checks that its older console refuses Luna.
[Terra Batch preview check](../../docs/documentation-release.md#terra-batch-preview-pin),
[Luna Batch preview check](../../docs/documentation-release.md#luna-batch-preview-pin)

## Credentials and handoff

`test-0113-credentials.R` exercises presence, route isolation, malformed
input, subprocess cleanup and safe auth report handling using R fixtures.
The same Linux installed-backend entry point runs
`scripts/check-credentials.R` under the verified console probe and socket
filter. A fresh R process reopens the prepared OpenAI Responses and
submitted mock Batch runs without credentials. The fixture exercises
OpenAI refresh before any remote job exists and checks that OpenAI submit
rejects a changed account. The console startup probe checks both child
environments. The mock CLI fixture exercises submission, inspection,
collection, cancellation and resume.
It checks the public R auth status against the real installed CLI and
scans returned output and synthetic artifacts for sentinel values. See the
[credential contract](../../docs/credentials.md#r1-implementation-and-remaining-lifecycle-evidence)
for the remaining accepted-job verification.

## Live scoring

`test-2000-live-scoring.R` exercises the public R entry point with scoped
process fixtures, including one-command dispatch, typed outcomes, directory
reuse rejection, pending handles on local interruption, and secret-free
diagnostics. The [scoped Linux scoring receipt check](../../docs/documentation-release.md#original-scoring-receipt-pin)
runs `scripts/check-live-scoring.R` with the reviewed `scoring_receipt_backend`.
It verifies V4 mock scoring for two synthetic responses and two traits, reads
completed and partial exports, checks a failure with a durable backend ID and
rejects a malformed reply after the original run has committed. It verifies
configured credential isolation on a route that stops before provider access
and reopens handles in a fresh R session. `test-2001-scoring-lifecycle.R`
checks same-run targeting, rejected and unbound receipts, local versus
remote stop, resume interruption and credential scope. The installed check
discards an R-side launch receipt after an ambiguous synthetic submission,
then inspects the candidate in a fresh process and checks that resume and stop
launch no CLI command. A separate fixture with a saved ID verifies that local
stop preserves the unresolved submission and attempt counts. The startup probe checks a
synthetic key reaches the real resume command before an absent source rejects
recovery. The Linux socket filter stays active for the entire check.

## Native Batch

`test-3001-native-batch.R` verifies typed preparation, exact command tokens,
scoped credentials, seal validation, durable submission claims and the
acknowledgment retained when the job export fails. The installed Linux check
runs `scripts/check-batch-scoring.R` in separate R processes for prepare,
submit and reopen. It verifies provider eligibility offline and matches the
original accepted mock job to the installed CLI's provenance export. A
synthetic lost create acknowledgment stays unresolved, and a new session
cannot repeat the submission.

The separate [`--openai-direct-batch` installed check](../../docs/documentation-release.md#direct-openai-responses-batch-pin)
uses JudgmentLLM #180 and the upstream synthetic SDK fixture for direct Luna
and Terra scoring. It compares the exact prepared preview, sealed JSONL and
uploaded bytes for all three explanation orders. Fresh processes recover the
retained create receipt and verify normalized results and physical usage.
The synthetic ledger checks one upload and one create for every case.
The `--openai-direct-batch-collect` option runs just the grouped Luna
explanations-first cell. It follows one accepted job through pending,
partial and settled collection in fresh R sessions and checks the original
RunSpec, seal, configuration, handle and receipt. A fixture startup delay
exercises the R subprocess headroom beyond the requested wait. The ordinary
native Batch tests check the exact timeout arithmetic and CLI arguments.

### Original study ledger diagnostic (#17)

The [saved OpenAI Batch audit lane](../../docs/documentation-release.md#saved-batch-audit-pin)
also checks `grouped_scores` and `grouped_explanations` for `gpt-6-luna` on
`openai/responses` in `batch_native` mode. It uses the original #39 rubric,
essay, templates and native preview archive, byte-identical at the existing
audit pin. The installed R package plans and previews both conditions. The
existing upstream SDK fixture drives the installed CLI's sealed Batch
lifecycle, and R imports the resulting audit JSONL and R-compatible CSV.

The fixture uses run ID `001` in each isolated store. The ledger keeps both
original IDs and uses the preparation manifest SHA-256 to distinguish the runs.
Both plans contribute 12 slots. The cut with one uncollected request has 12
missing scores and unknown usage for that request. Both completed cuts yield
24 scores and 60 synthetic tokens across two physical requests. Cost and
probabilities stay unknown. This diagnostic covers one model and two conditions
with synthetic responses. Study qualification and Gate B remain open.
