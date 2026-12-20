# Documentation, verification and CRAN release plan

Reference: pairwiseLLM 1.6.0 development source, its README.Rmd, README.md, _pkgdown.yml, four workflows and cran-comments.md. Use the same reader-oriented visual style and navigation, not its unrelated statistical/provider implementation or heavy Stan/Python optional-dependency setup.

## Documentation deliverables

README.Rmd is authoritative. Commit the generated README.md. Lead with the
package's purpose and an executable offline example. Show character IDs,
rubric codes and editable formats, then guide readers through their own
study from inputs and settings to preview, execution, recovery and analysis.
Link setup, compatibility and task guides. Add CRAN installation and status
only after acceptance.

### Essential installed study guides

[#19](https://github.com/shmercer/rubricLLM/issues/19) requires an accessible,
reviewed documentation set on the frozen study artifacts. Verify installed
package help, offline examples, setup and supported provider/mode guidance.
Cover study-essential authoring and import/export, templates and previews,
scored exemplars, applicable controls, execution modes, progress and safe
recovery, results, physical usage, analysis, privacy and troubleshooting.
Use the fresh researcher walkthrough (#89) and the R pilot (#17) to verify
the path from setup to analysis. The shared installation and freeze are
tracked in [JudgmentLLM #222](https://github.com/shmercer/judgmentllm/issues/222).

Guide code should use documented public R entry points and synthetic inputs.
Keep backend roles, protocol details, fixture construction and historical
artifact identities in the technical references or exact study handoff.
Keep provider calls explicit and unevaluated during rendering and checks.
Use Roxygen2 Markdown and generated NAMESPACE and Rd files for installed help.

### Guide catalog and public-release documentation

The catalog below includes work beyond the essential study guides. Broader
controls (#30) and general parity (#31) have their own acceptance criteria.
Use local pkgdown builds when useful to check navigation and links. Public
publication follows separate approval and does not gate the study guides or
study release.

Maintain `NEWS.md`, license files, verified citation metadata, categorized
reference and articles, and the release archive and check notes. Include
compact, licensed synthetic data with documented provenance. Use short
executable offline vignette chunks and leave paid snippets unevaluated.

1. `getting-started.Rmd`: bundled synthetic rubric/results, score interpretation, first own-data workflow and setup.
2. `creating-and-editing-rubrics.Rmd`: holistic/analytic rubrics, wide/long tables, spreadsheet templates, CSV/TSV, optional Excel, YAML/JSON, required Markdown dialect and round trips, explicit codes and trait IDs.
3. `prompt-templates-and-previews.Rmd`: immutable built-ins, editable registered templates, simple/advanced syntax, protected blocks, actual complete generative and Decisions previews.
4. `reference-examples-and-exemplars.Rmd`: optional exemplar text, scores/rationales, ordering and Decisions per-trait selection.
5. `backend-setup.Rmd`: Windows/macOS/Linux standalone backend installation, version pin, virtual environment/executable discovery, optional provider extras, key handling and actionable errors.
6. `model-compatibility.Rmd`: dated provider route/mode/feature matrix; separate implemented/mock-tested/live-qualified; native structured outputs versus native Decisions. Explain unsupported modes, unknown cost, explicit cache policy.
7. `generation-and-provider-controls.Rmd`: typed configuration, reasoning, sampling, structured output, tiers, caching, grouping, unsupported settings and exact provenance.
8. `live-and-bulk-scoring.Rmd`: single and grouped rubric questions, execution controls, real cost/privacy warning, partial failure and interruption.
9. `batch-workflows.Rmd`: prepare, submit, status, wait/collect, partial and cancellation, fresh R session recovery; distinguish native Batch from managed bulk-live.
10. `results-and-reproducibility.Rmd`: selected/expected/modal score, probability tables, long/wide formats, repetitions, explicit attempt selection, audit/usage exports, pinning, and downstream human-score comparison and limitations.
11. `study-workflow.Rmd`: practical end-to-end synthetic cross-provider rubric study; describe real calls as optional, retain provenance and show reproducible analysis. Optional design article on rubric measurement/validation after first release.

The [exact direct-scoring handoff](study-handoff/README.md) exercises local
study preparation and independent saved-cut analysis using the reviewed
JudgmentLLM build and archived study materials.

For human-score agreement in a reproducible R script, use the long
`as_score_table()` view and retain explicit `attempt_ids` choices for tasks with
multiple complete attempts. Form pairs only from rows with `selected_attempt`
equal to `TRUE` and `status` equal to `"complete"`, where both the chosen score
field and the matched human score are available. Match by `item_id` and
`trait_id` within `run_id`, and verify that each intended run/item/trait
combination contributes at most one pair. Report the number analyzed and
count missing comparisons against the full intended set of run/item/trait
combinations.
Report failed attempts separately using `n_failed` in
`attr(scores, "attempt_counts")`, which counts all imported non-complete attempts
per `run_id` and `task_id`. Use `as_probability_table()` only for per-level
evidence within an attempt (`level_order`, `label`, `numeric_value`,
`probability`). Keep the rubric's category order and distinguish selected
categories, modal categories and expected scores. Ordinal order alone does
not imply equal spacing. Record any weighting or missingness rules in the
analysis. The views leave unavailable values missing and preserve attempts
without averaging or imputation.

Group the reference by researcher task and check that readers can find
setup, execution and interpretation guidance. Check README and vignette
links, render reproducibly, and review any local site build on desktop and
narrow screens. For a separately approved public Pages release, deploy
only through a trusted main job with minimal Pages permissions.

## Verification policy (modeled on pairwiseLLM, intentionally lighter)

- Standard: Run R-release R CMD check on Linux, macOS and Windows for non-draft PRs. Linux and macOS are required throughout the rollout. Make Windows a required check only after the Windows R-release lane passes on `main`. Test R-only mode with no Python or credentials. Linux real offline backend integration job required when integration contracts change (initially required once established). Install dependency versions from DESCRIPTION and explicit pinned Python artifact; no runtime installer in tests. Use read-only workflow permissions, cancel superseded PR runs, pin Actions to reviewed SHAs before release. No privileged pull_request_target execution.
- Extended: manual, scheduled weekly and release-tag candidate checks on Linux release/oldrel-1/devel, Windows release, macOS release; include actual minimum R 4.4 (not necessarily oldrel-1), real backend integration on all three OSes and relevant Python min/current versions before release. R-devel may be advisory on routine PRs but release findings must be resolved. Isolate long scale/paid tests. Do not add pairwiseLLM's Stan repository or macOS workaround unless it is needed and reproduced.
- Coverage: manual/weekly covr report, optionally Codecov (no token on untrusted PR). Report real aggregate line coverage; use one modest floor only when meaningful, no changed-line gating. Tests of error paths and public behavior matter more than arbitrary 100%.
- Docs: verify deterministic README/Rd/vignette rendering, installed help and links. Use a local pkgdown build for site review where applicable. Publication is separately authorized.
- Release: R-hub and Winbuilder with current R-devel, `R CMD build` (build vignettes), `R CMD check --as-cran` on exact tarball, `R CMD INSTALL` outside checkout and a fresh R session. Test with Python absent, and separately with supported backend installed. All tests/examples/vignettes offline and no credentials. Check minimum R, Windows/macOS/Linux. No unresolved errors, warnings or significant notes. Explain justified environmental notes. Check archive includes only intended files; no build caches, project data, credentials, executable backend or Git metadata.

### Installed backend integration

The read-only `check_setup()` uses the existing local version and installed
identity contracts and the local API-key presence check. Exact build identity
is available only on consoles with a compatible public identity report and
package payload fingerprints recorded for the reviewed builds. A shared
durable installation for ordinary rubric and comparative workflows still
depends on JudgmentLLM publishing a commonly supported build with
machine-readable identity and action compatibility for both packages.
Use the same `check_setup(provider, executable, quiet, details)` interface and
`backend`, `build` and `credentials` status fields for later pairwiseLLM
adoption, with each package retaining its own discovery settings.
User-run Linux, macOS and Windows setup still needs reviewed distribution
artifacts, pinned dependency sets (including applicable SDK extras),
stable console locations, and verified platform-specific installation and
discovery instructions. Keep distribution and updates outside R.
[Shared study and setup work](https://github.com/shmercer/judgmentllm/issues/112) ·
[pairwiseLLM adoption](https://github.com/shmercer/pairwiseLLM/issues/352)

`Linux installed backend` runs as a standalone check on PRs to `main` and by
manual dispatch. It is advisory during rollout. The three Standard R CMD check
requirements remain in place.

Setup checks out the public JudgmentLLM source at the exact
[`inst/compatibility.json`](../inst/compatibility.json) commit. It uses uv
0.13.6, managed CPython 3.11.18 and hash-checked build constraints exported
from the backend's committed lockfile. This follows JudgmentLLM's
[lock-pinned distribution build](https://github.com/shmercer/judgmentllm/blob/2e1073becde390151d30232e93cce74d58a67822/docs/distribution-policy.md).
The rebuilt wheel must match the recorded SHA-256 before installation. Setup
installs that wheel, the locked core dependencies, and the OpenAI and
Anthropic extras into a fresh virtual environment. The pinned backend checks
SDK versions during offline provider preflight. Build and dependency
acquisition occur before the offline check.

The check verifies installed wheel contents and the public V3/V4 contract, then
runs the installed rubricLLM package against the actual console. On Ubuntu 24.04
the launcher verifies that a Linux seccomp filter blocks network sockets and
uses a clean environment and home. After verifying the general wheel and console,
the contract check compiles Python sources from the verified wheel inventory
into the temporary startup probe cache. It checks each source's canonical
package path. The CLI fingerprint checks and R console launches read that
hash-checked bytecode with bytecode writes disabled. The installed check
then verifies the exact cache inventory. The current fixtures cover discovery,
validation, planning, preset listing and copying, simple and sandboxed custom
prompt previews, offline authentication status, V4 mock live and managed bulk-live
scoring and Batch CLI handoff boundaries. Exhaustive validation exercises V3
grouped rendering and V4 Decisions. The live check uses the public R
entry point for multiple responses with completed, partial and failed outcomes,
checks the command count and child credential scope, and reopens the saved
handles in a fresh R session. It checks same-run recovery and local stop
with saved IDs, read-only candidate inspection, retained ambiguous
submission evidence and the scoped environment for a resume rejected before
provider access. It verifies exact subset retry and operation-ID reuse on a
grouped mock run, rejects explicit OpenAI Decisions retry before any CLI
launch, and verifies full-capture recovery with the staged configuration
present and its referenced rubric missing. It verifies V4 one-question and
shared-input plans, production token-limit rejection, and grouped logical rows joined to a single physical
usage record per backend request. The check also opens prepared native and
submitted mock Batch stores in a fresh R session and tests refresh separately.
The R Batch check prepares eligible production routes offline, refuses
unsupported route and output combinations, and submits a synthetic run.
It verifies the accepted job against the backend's provenance and checks
that an unresolved synthetic create prevents repeat submission in fresh R.
Use the same [test entry point](../tests/testthat/README.md#typed-scoring-configuration)
on Linux with an already prepared environment. The original scoring checks
use the separate receipt pin below.

For Extended verification (R6-03), run the same R fixtures on macOS and Windows
with the same verified wheel, fresh credential-free environments and each
runner's network isolation verified before executing tests. Include paths with
spaces and non-ASCII characters and exercise minimum and current supported
Python versions alongside the documented R matrix. Expand installed coverage
to scoring and Batch as their R lifecycle APIs land.

#### Original scoring receipt pin

Use `scoring_receipt_backend` for ordinary `score_responses()` in either live
mode. It pins JudgmentLLM [#189](https://github.com/shmercer/judgmentllm/pull/189)
at `71d4ce498cf37bad5ec0ec4a7c710549dbb3579f`. Two offline PEP 517 builds from
that source with uv 0.13.6 and CPython 3.11.18 produced SHA-256
`3393e51129fa3a9ea45330cb130ef0658f28ca5703509d1b1fa1996f0dd517ba`.
Use the hash-checked build and install procedure below with this commit and
the OpenAI and Google extras, then run the focused check with installed R.

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/scoring-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/scoring-venv \
  --scoring-receipt
```

The socket-denied check uses R 4.6.2, OpenAI 3.42.1 and google-genai 3.5.0
in the local qualification. It verifies the installed wheel and console, exercises
closed receipts in both live modes, and reopens successful, partial and
uncertain synthetic runs. It checks that recovery keeps the original
attempts and that a malformed reply leaves a read-only candidate. Synthetic
configured OpenAI credentials reach only the selected execution child.
Production-route checks stop before provider invocation. The grouped
recovery opt-in and native Batch have their own compatibility records.

#### Scoring receipt progress pin

The `scoring_receipt_progress_backend` wheel is JudgmentLLM 0.1.0a3 from
merged [#197](https://github.com/shmercer/judgmentllm/pull/197) at
`99f5b18c68f7c0a7766fa1d50f2691e61814b65b`, tree
`cd5633fecbb3ff373cbaae5ddfb0a1619dfaf748`. The offline lock-pinned build
used uv 0.13.6, CPython 3.11.18 and `SOURCE_DATE_EPOCH=1580601600`.
Wheel SHA-256 is
`dc4d31ec60ccf101ef16b0178ef7c1829bc37810ce66cd59df426a7ad4b04b4d`.
Install the locked OpenAI extra in the same environment.

```sh
TMPDIR=/path/to/local-scratch R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/venv \
  --scoring-progress /path/to/JudgmentLLM
```

The Linux check verifies the wheel and launcher's installed files, then
uses the pinned SDK interception and synthetic #39 inputs with sockets
blocked. It gates responses to verify progress before R returns in both
modes, including a committed managed bulk-live result group while another
response is pending. It checks the typed receipt and exit for completed
and partial scoring, quiet calls, malformed frames, stalled and closed
outputs, and original-store inspection after SIGINT. It verifies that
the display preserves caller stderr flags and releases a stopped relay
promptly on return and interruption. Set
`RUBRICLLM_TEST_SCORING_LEGACY_CONSOLE` to an earlier same-version console
to exercise its actual capability fallback. The focused R tests also
exercise the Windows gate without requiring a Windows backend.
[Ordinary progress contract](backend-contract.md#ordinary-grouped-decisions-progress-on-posix)

#### Grouped Decisions pin

The scoped `grouped_decisions_backend` wheel comes from merged JudgmentLLM
[#186](https://github.com/shmercer/judgmentllm/pull/186) at
`489a413bb97933efb0db8a07c668397cf16f3f5b`. Two offline PEP 517 builds from
the committed source with uv 0.13.6 and CPython 3.11.18 produced the same
SHA-256 `686d58a8e80517500a98d12d69225d5b4d43554f1e01d9f8fb35d2253e934723`.
Use the hash-checked build and install procedure below with an archive of this
commit and a dedicated virtual environment. The local check used R 4.6.2,
OpenAI 3.42.1 and google-genai 3.5.0.

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/grouped-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/grouped-venv \
  --grouped-decisions
```

The launcher verifies the installed wheel, clears startup state and blocks
socket creation. The installed R check uses `recovery_safe = TRUE` and
withholds replies after the actual console commits preparation or execution
to exercise interruption and timeout. A fresh R process verifies the
original proofs and counts and recovers
both modes. Repeated starts retain four results and two physical invocations
on the original two attempts. A missing preparation blocks status and
recovery. Verified status remains read-only with or without receipt sync.
The check runs on Linux ext4 and verifies that a failed receipt
sync blocks prepare and that a competing fresh session's receipt is kept
intact. Only an exact match can be reused for start. Production bound
dispatch in #186 stops at the backend's local
preparation boundary. [Study scope](study-integration.md#offline-bound-grouped-decisions)

#### Ordinary grouped OpenAI Decisions pin

The `ordinary_grouped_openai_decisions_backend` wheel pins merged JudgmentLLM
[#190](https://github.com/shmercer/judgmentllm/pull/190) at
`0139a3d86f006cdeb6b3c257311f114b32da1af6`, tree
`a5f5d6626f6c85671ca812d17c6de7d2d4d4c820`. Two offline PEP 517 builds from
separate archives produced SHA-256
`bbdf3cf4f03d2795721e9a815402c043ec4b4cae6b5f88c107dca9e2e9cb8e8d`.
Use the hash-checked build and install procedure below with `SOURCE_DATE_EPOCH=1580601600`
and the locked OpenAI extra. Verification used uv 0.13.6, CPython 3.11.18,
OpenAI 3.42.1, HTTPX2 2.16.0 and R 4.6.2 on Linux ext4.

```sh
TMPDIR=/path/to/ext4-scratch R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/venv \
  --ordinary-grouped-openai-decisions /path/to/JudgmentLLM
```

The focused check verifies the installed console and wheel, then extracts
the original #39 synthetic rubric, response and prompt context and the
installed SDK interception and crash fixtures from the pinned tree.
[Upstream synthetic fixture](https://github.com/shmercer/judgmentllm/blob/0139a3d86f006cdeb6b3c257311f114b32da1af6/tests/fixtures/openai_decisions/sitecustomize.py)

With sockets blocked and stdin closed, `score_responses(recovery_safe = TRUE)`
starts one request of 12 ordered rubric traits in each live mode. The fresh
R session uses `resume_scoring()` on the original stores and checks that no
completed or uncertain send is repeated. It checks the configured synthetic
key is scoped to starts and scans outputs and saved artifacts for echoes.
Usage is 120 input and 4 output tokens for one settled physical request.
The uncertain send retains unknown usage and exit 3. The fixture's offline
export step feeds the existing R result reader for score and probability
assertions. The [#199 pin](#grouped-openai-decisions-results-pin) adds public
result publication and reopening.

This is Linux synthetic evidence for the grouped OpenAI Decisions workflow.
For the backend's admission and recovery evidence, see the [merged CLI
contract](https://github.com/shmercer/judgmentllm/blob/0139a3d86f006cdeb6b3c257311f114b32da1af6/docs/cli-spec.md#grouped-decisions-rubric-preparation)
and [public execution policy](https://github.com/shmercer/judgmentllm/blob/0139a3d86f006cdeb6b3c257311f114b32da1af6/docs/public-execution.md).

Run the same command with the verified [#197 wheel and environment](#scoring-receipt-progress-pin)
to check distinct probability vectors for the same essay and 12 traits. The
fixture keys vectors by the named questions from the prepared preview. The
installed OpenAI route accepts the ordered replies in both modes. Rotating
the reply array produces 12 `invalid_output` rows and an `answer_order` finding.
The uncertain-send case is inspected through `scoring_status()` in a fresh
R process. The forwarding log must retain one request per case.
[Ordered-array contract](https://github.com/shmercer/judgmentllm/blob/99f5b18c68f7c0a7766fa1d50f2691e61814b65b/docs/decisions-lifecycle.md)

The #197 test uses the CLI to publish schema-1 results and production
Decisions v2 provenance. Its physical companion carries one usage row
with 120 input tokens, four output tokens and a null reported cost.
`read_rubric_results()` imports those published results. The #197 check
preserves export evidence from before the #199 result handoff.
[Production Decisions provenance contract](https://github.com/shmercer/judgmentllm/blob/99f5b18c68f7c0a7766fa1d50f2691e61814b65b/docs/openai-decisions.md#production-evidence-and-privacy-filtered-recovery)

#### Grouped OpenAI Decisions results pin

The `grouped_decisions_results_backend` pin uses JudgmentLLM 0.1.0a3 from
merged [#199](https://github.com/shmercer/judgmentllm/pull/199), commit
`7caab7163f51c7709179101c3e1daa5959645027` and tree
`d86cd5ba0d873aac110c21fe01f9bcfd6c77feb2`. Build from that commit with
`SOURCE_DATE_EPOCH=1580601600`, the lockfile's build dependencies and
CPython 3.11.18. The wheel SHA-256 is
`80f94ea137fe29dd746105e5cbf514ac2f7aa29128de365a24ee0a8b7a1eddf0`.
Install the locked OpenAI extra.

Run the ordinary grouped check above with this single backend installation
and the installed R package. The same checkout may supply the exact tree in
an offline run. The launcher verifies the wheel, console and installed
package files and blocks socket creation. Separate R sessions score, publish
and reopen the original #39 runs. The checks cover trait-to-vector binding
and expected scores, original item and run IDs, one linked usage record,
an invalid permuted reply, a wrong cut digest and an unresolved send.

The public R workflow uses a recovery-safe OpenAI Decisions grouped handle
and its saved preparation proof on stable local Linux storage. The
credential-free reopen reads the exact pin without querying the registry or
writing artifacts. It checks the bounded 16 KiB receipt, 1 MiB metadata and
16 MiB per JSONL file. Provider qualification remains separate.
[Handoff contract](https://github.com/shmercer/judgmentllm/blob/7caab7163f51c7709179101c3e1daa5959645027/docs/data-contracts.md#grouped-decisions-result-handoff-v1)

#### OpenAI Decisions results pin

The `openai_decisions_results_backend` wheel pins JudgmentLLM 0.1.0a3 from
merged [#200](https://github.com/shmercer/judgmentllm/pull/200), commit
`d57a4d902a0f02aa9fa150cbccdb1ae57f4c1294` and tree
`bf6aaae23b6de6dd9a11aca3296f405cab87fce8`. Use the same reproducible build
procedure and locked OpenAI extra as for #199. The reviewed wheel SHA-256 is
`d04fd69a29612715394a92e08081699973d204bb7e5925846b4c9952144db630`.
An already verified installation of this wheel can run the check directly.

```sh
TMPDIR=/path/to/ext4-scratch R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/venv \
  --ordinary-grouped-openai-decisions /path/to/JudgmentLLM
```

With #200, the check uses the accepted #39 synthetic sources and distributions
for explicit single-question scoring in both live modes, plus a grouped control.
Fresh R sessions recover the original run after a synthetic ambiguous send,
publish settled cuts, and reopen saved references and their usage without
credentials. The Linux helper and existing handoff size limits still apply.
Recovery-safe independent scoring has no streaming progress. Provider
qualification remains separate.
[Study scope](study-integration.md#offline-independent-openai-decisions)

#### Bound Gemini Decisions pin

The `gemini_decisions_results_backend` role pins JudgmentLLM 0.1.0a3 from
merged [#204](https://github.com/shmercer/judgmentllm/pull/204), commit
`cef14225e0fb8cc5edeb3ad447641cc62907aafa` and tree
`8c3d683263855d04949f4181c2c2c08456934e05`. The accepted tree matches the
independently reviewed tree. Its wheel SHA-256 is
`b2a2d3dcb776d22623bd1fea62aa3b08a42815fe099c7653ae34a7d59d8bc7dc`.
The installed payload SHA-256 is
`2c79def30e69be6c51cdab634daa37186ba1e9795838bd77c53e828aba961896`.
Reuse the verified installation or follow the [#199 wheel procedure](#grouped-openai-decisions-results-pin)
with the accepted tree and its locked OpenAI and Google extras.

Run the installed public R acceptance from the package root. Use a new
scratch path on ext4 and the accepted backend checkout.

```sh
/path/to/venv/bin/python -IB scripts/check-bound-gemini-decisions.py \
  /path/to/venv/bin/judgmentllm /path/to/judgmentllm-0.1.0a3-py3-none-any.whl \
  /path/to/JudgmentLLM /path/to/r-library /path/to/new-local-scratch
```

The launcher blocks network sockets and uses the existing SDK fixtures and #39
synthetic assessment. Separate R sessions start, recover, publish and reopen
the original runs. The scope is Linux local storage and Gemini Developer
`gemini-decision-1` direct rubric scoring with V4 explicit `auto` or
`single` grouping in live and managed bulk-live. Gemini sealed start runs
quietly. Provider qualification and cross-session account verification remain
outside this acceptance.
[Sealed start contract](https://github.com/shmercer/judgmentllm/blob/cef14225e0fb8cc5edeb3ad447641cc62907aafa/docs/cli-spec.md#gemini-decisions-bound-rubric-start-and-recovery)
[V3 cut contract](https://github.com/shmercer/judgmentllm/blob/cef14225e0fb8cc5edeb3ad447641cc62907aafa/docs/data-contracts.md#gemini-decisions-rubric-result-handoff-v3)

This exact build also supports recovery-safe OpenAI Decisions with both
groupings in both live modes. It serves grouped progress when advertised and
reopens new and earlier OpenAI rubric V1 cuts. One discovered console serves
both routes. The existing installed-CI step for bound OpenAI Decisions
progress selects this merged pin and uses the same #103/#104 cases. The
offline review also reopened a V1 cut produced on #201.

#### Bound Jev Decisions pin

The `jev_decisions_results_backend` role pins merged JudgmentLLM
[#205](https://github.com/shmercer/judgmentllm/pull/205) at
`fdd23880b1c83ae62182e0e377aff1793bb0ee39`, tree
`0c0f935d7bfbce41d39f8771dc16d8dd986dfcc1`. It reports JudgmentLLM `0.1.0a3`.
The reviewed wheel SHA-256 is
`3ea679903c1966eb9bcf1c5e17e47aae081a7de533d2b592667a973c678e4995`.
The installed payload SHA-256 is
`17fa6c4102c2ccfe7a1a0cf59949b3f499bc8da16f0670468b57f8b7f1e5f890`.
Reuse a verified installation or use the [#199 wheel procedure](#grouped-openai-decisions-results-pin)
with the accepted #205 source and the locked `typesafe`, `openai` and `google`
extras for the three Decisions workflows. The installed check used CPython
3.11.18, typesafe-sdk 0.7.5, OpenAI 3.42.1, google-genai 3.5.0, HTTPX2 2.16.0
and R 4.6.2 on Linux ext4.

Run the focused check from the package root with the candidate installed in
the given R library. The JudgmentLLM checkout must have the exact accepted
tree. Supply a new local scratch directory with an existing ext4 parent.
The runner uses an empty home and denies network socket creation while
allowing local subprocess IPC.

```sh
/path/to/venv/bin/python -IB scripts/check-bound-jev-decisions.py \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl \
  /path/to/JudgmentLLM /path/to/r-library /path/to/new-local-scratch
```

The check matches all packaged files to Git and the installed console to the
wheel. It reuses the original #39 synthetic assessment, Jev prepared preview
assertions, and exact #205 SDK fixtures. Fresh R sessions start, recover,
publish and reopen through public R. The same discovered console serves Jev,
a Gemini independent live run, and grouped OpenAI runs with quiet and
streamed start. These are focused compatibility checks for the shared wheel.
Fresh R also reopened existing OpenAI V1 and Gemini V3 cuts from #204 and
returned identical results and usage on both consoles.
Earlier compatibility pins remain available for their documented workflows.
Provider serving, account continuity, production deployment and native macOS
or Windows are outside this Linux synthetic evidence.
[Study scope](study-integration.md#offline-bound-typesafe-jev-decisions) ·
[Jev sealed start contract](https://github.com/shmercer/judgmentllm/blob/fdd23880b1c83ae62182e0e377aff1793bb0ee39/docs/cli-spec.md#typesafe-jev-bound-rubric-start-and-recovery)

#### Bound Decisions progress pin

The `bound_decisions_progress_backend` wheel installs JudgmentLLM 0.1.0a3
from merged [#201](https://github.com/shmercer/judgmentllm/pull/201), commit
`3ae932547a383ef1ce0479b07eb9da96b7c94960` and tree
`667a7446aababd96d4f6b67aa28dd3618d2d71c7`. Its wheel SHA-256 is
`7845ac261ada1a68a535dc94a13e4ecc908b5045bbc6bf7c50df6dddc9539041`.
The installed package files and console were verified against the wheel,
and all 209 packaged JudgmentLLM files matched the accepted Git tree.
Reuse this verified installation or follow the [#199 wheel procedure](#grouped-openai-decisions-results-pin)
with the accepted tree and its locked OpenAI extra. The focused check verifies
the selected installation and accepts a fixture checkout with the same Git tree.

```sh
TMPDIR=/path/to/ext4-scratch R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/venv \
  --bound-decisions-progress /path/to/JudgmentLLM
```

On Linux ext4, the check blocks socket creation and disables R startup files.
Installed public R observes progress before releasing the synthetic response
and before process exit in both live modes. It checks quiet interactive and
scripted calls, unchanged preparation proof and launch receipt, original
credential-free result cuts in fresh R, a closed console pipe, and recovery
after a lost start acknowledgment and a failing display handler. The partial
run keeps its original uncertain send and does not resend it. An independent
control uses the same wheel with a quiet start and read-only result reopening.
The installed #201 console also reopened a saved #199 grouped cut and a #200
independent cut with identical R results, usage and receipt bytes.

#### Ordinary Haiku Batch pin

The `ordinary_haiku_batch_backend` wheel installs JudgmentLLM 0.1.0a3 from
merged [#192](https://github.com/shmercer/judgmentllm/pull/192), commit
`fffba6813df4c4b164c13ea862981c1517d77a92`, tree
`3aba45a5efdb9d5b78c93a586d32a17b13c5f5e7`. The committed source produced
the reviewed wheel byte-for-byte, SHA-256
`52218159f5837687ca03f91882c56457d1cd5f289277432e3cd95dbce936d258`.
Use CPython 3.11.18, the locked Anthropic extra (Anthropic SDK 2.3.0 and
HTTPX2 2.16.0), and an installed rubricLLM in the R library path. Also install
the [named audit wheel](#named-batch-audit-pin) for the public saved-cut checks.

```sh
RUBRICLLM_TEST_NAMED_AUDIT_CONSOLE=/path/to/named-audit-venv/bin/judgmentllm \
  bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/haiku-venv \
  --ordinary-haiku-batch /path/to/JudgmentLLM
```

The independent `Linux installed Haiku Batch` job verifies the wheel,
installed launcher and fixture tree. It uses the upstream guarded synthetic
transport with socket creation blocked.
Installed public R prepares and submits the exact single-trait #39 request.
A fresh R session collects the original job with #192, then selects #193 to
read the verified v3 cut and reconcile one category score and one member
usage row. It checks that public named reads reject #192 and reject altered
original receipt and job identities even with the reviewed audit console.
The test checks one create, the archived request bytes, an unchanged R acknowledgment and
receipt bytes, and refusal of unsupported requests and replacement keys.
It also interrupts the installed backend before and after projecting
committed acceptance, and fails named receipt publication after commit
to exercise a typed submit error. Fresh R binds the same receipt in
each case, with one create per run. A lost
acknowledgment stays unresolved without further transport.
Account-specific provider serving and billing await separate qualification.

#### Ordinary Messages Batch pin

The `ordinary_anthropic_batch_backend` wheel covers direct Haiku 5.5 and
Sonnet 5.5 on JudgmentLLM 0.1.0a3 from merged
[#214](https://github.com/shmercer/judgmentllm/pull/214),
`dd445560030a24ece005873789a60b130691491e`, tree
`1dc063fe3e6e8dc3c0653e13b0ab7e936af8756d`. The reviewed SHA-256 is
`52384654a204e84109dfc9b245f582073b2b5a83b3d448de268dcd36a7c6a2f9`.
The installed payload fingerprint is
`e948ad94d7abad26ce1ee99fccd71ac0538cf714a5530620c26b68a20ccefcca`.
Build with `SOURCE_DATE_EPOCH=1580601600` and install with the locked Anthropic
extra. Use CPython 3.11.18, the merged checkout (or its exact tree) and the
installed R package.

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/messages-venv \
  --ordinary-anthropic-batch /path/to/JudgmentLLM
```

The socket-isolated installed check reuses the Sonnet lifecycle cases and
exercises Haiku Markdown and CSV rubric authoring, prompt file round-tripping,
and exact grouped and independent prompt and schema previews against the
sealed requests. It checks both omitted and explicit controls and all three
explanation orders. One Haiku grouped request is submitted to the synthetic
transport and collected in a fresh R process. Haiku checks a wrong saved
proof before the credentialed subprocess and an injected wrong collection
proof before backend credential lookup. The audit and usage regression
reopens the zero-job cut, refuses an unbound accepted cut, then reopens it
against the bound receipt. Edited preparation, proof, receipt and job
identities are rejected. The grouped results have one physical usage
observation. Sonnet exercises the interrupted create, lost acknowledgment,
and owned-session receipt drift cases. Provider serving, response property
order and billing still require separate qualification.

#### Ordinary Sonnet Batch pin

The compatible Sonnet-only `ordinary_sonnet_batch_backend` role uses JudgmentLLM 0.1.0a3 at merged
[#210](https://github.com/shmercer/judgmentllm/pull/210),
`ecaca402e46bc52d34c8428247e45896231a4f46`. Its tree is
`30d4b405ec5670337c76c8158ed451c2c6b2106c`. The reviewed wheel SHA-256 is
`335b84d04498aabc040899bc2d372429e0563027d47a956680bc64ae25f25905`.
The installed package payload fingerprint is
`e5af5b4aca4c6ff8c1468d747f689363553776ddb4fb44d75a06579a0b167001`.
Reuse the verified installation or rebuild with `SOURCE_DATE_EPOCH=1580601600`
and install with the locked Anthropic extra. Provide a fixture checkout with
the same tree and the installed rubricLLM package on the R library path.

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/sonnet-venv \
  --ordinary-sonnet-batch /path/to/JudgmentLLM
```

The Linux check compares the wheel to the installed files and checkout tree,
verifies the console, and uses the upstream synthetic transport under socket
isolation. The same installed console prepares, submits, recovers, collects
and verifies the explicitly named v3 audit. Fresh R sessions check the #39
grouped 12-trait explanations-first condition with explicit high/adaptive
reasoning, two scored exemplars and a human rationale, and an independent
score-only member with omitted reasoning and a 2,048-token cap. The check
compares the prepared and forwarded bytes, verifies ordered scores and
explanations, and accounts once per physical member. It also checks a
committed acknowledgment interruption before projection, receipt and job ID
mismatches before credentialed dispatch, and an owned-session mismatch before
provider reads. It also checks unresolved lost acceptance, one create per
store, and same-version payload refusal. See the
[Sonnet study evidence](study-integration.md#ordinary-direct-haiku-and-sonnet-messages-batch)

#### Ordinary OpenAI Responses Batch pin

The `ordinary_openai_batch_backend` role uses JudgmentLLM 0.1.0a3 at merged
[#212](https://github.com/shmercer/judgmentllm/pull/212),
`33ccbbdc81b3c9bd90de99bf7c2ab91c3b5c7577`, tree
`b78dc6eda925d2e3126418223224f6abf25f5582`. The wheel SHA-256 is
`94931abda08dcc418b035223165836944e13238be857639e267da652cb7474ee`.
The installed package payload fingerprint is
`1a8fb61ba6d1337c0b4f6762b7c7a80d156d0fd55c9ce06256b837cefc8ab3e6`.
Reuse the verified CPython 3.11.18 installation with the locked OpenAI
extra (OpenAI SDK 3.42.1), or rebuild with `SOURCE_DATE_EPOCH=1580601600`.
Use the reviewed fixture tree and an installed rubricLLM on the R library path.

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/responses-venv \
  --ordinary-openai-batch /path/to/JudgmentLLM
```

The Linux check verifies the checkout tree, wheel, installed console and
package payload. Under socket isolation, fresh public R sessions prepare,
submit, collect and read deliberate v2 cuts with the same console. Luna
recovers its committed create after an interruption before projection.
Terra retains its original R acknowledgment through collection. A mismatched
same-store receipt and a lost provider acknowledgment without durable
acceptance stop before credentialed collection or provider reads. It checks
one upload and one create per store and compares the uploaded bytes to the
prepared shard. [Study evidence](study-integration.md#ordinary-openai-responses-batch)
for the remaining qualification scope.

#### Ordinary OpenAI Responses Batch retry

The `ordinary_openai_multi_job_backend` compatibility entry is also the
exact build for single-job Responses retry. The shared JudgmentLLM #247
wheel at `b3cbfeb1aa9d9833f7acfe7ccf79ed4872740619` contains the public
retry contract from [#245](https://github.com/shmercer/judgmentllm/pull/245).
Use the locked OpenAI extra and the fixture from that same source tree.

```sh
R_LIBS=/path/to/installed-r-library bash scripts/check-installed-backend.sh \
  /path/to/reviewed-wheel /path/to/j247-venv --openai-batch-retry /path/to/JudgmentLLM-checkout
```

The existing required Linux R release job runs this check after the package
check. It rebuilds the reviewed wheel from the pinned archive with
`SOURCE_DATE_EPOCH=1760000000` and verifies its hash before installing it.
The installed check uses synthetic grouped Luna requests. Separate R
sessions inspect eligibility, submit all or selected verified failures, and
recover interruption or lost create acknowledgment from the original store.
The credential-refusal case collects the original settled cut, retries a
selected essay, then uses the default selection for the remaining eligible
essay.
The provider fixture checks the exact uploaded requests and counts POSTs.
Fresh R verifies both the original settled cut and the combined cut, with
preserved scientific inputs, failed attempts and missing usage.

#### OpenAI Responses wave retry pin

Use `openai_wave_retry_backend` in
[compatibility.json](../inst/compatibility.json) for ordinary wave retry. It
pins merged JudgmentLLM [#251](https://github.com/shmercer/judgmentllm/pull/251)
and requires the `openai-responses-wave-retry-v1` CLI capability. Build from
that exact tree using the offline wheel procedure below, with
`SOURCE_DATE_EPOCH=1580601600`, CPython 3.11.18, uv 0.13.6 and the locked
OpenAI extra.

```sh
R_LIBS=/path/to/installed-r-library bash scripts/check-installed-backend.sh \
  /path/to/reviewed-wheel /path/to/venv --openai-batch-wave-retry /path/to/JudgmentLLM
```

The Linux check verifies the wheel, console, installed payload and fixture
tree. In fresh installed R sessions it performs two original waves, reads
an eligible expiration in a partial cut, and verifies the original-account
guard and the sealed limit for one retry job. It interrupts a selected
retry, simulates a lost acknowledgment, and checks that collection and
recovery do not repeat the POSTs. An explicit all-eligible retry then selects
the remaining failures across both original jobs. It reopens the original
and combined cuts without credentials and reconciles scores, historical
member coverage and usage once per physical attempt.

#### OpenAI Responses partitioned retry pin

The `openai_partitioned_retry_backend` role pins merged JudgmentLLM
[#263](https://github.com/shmercer/judgmentllm/pull/263). The pin records the
source commit and tree, wheel hash, and installed payload fingerprint. Use
the exact wheel and the locked OpenAI extra.

```sh
R_LIBS=/path/to/installed-r-library bash scripts/check-installed-backend.sh \
  /path/to/reviewed-wheel /path/to/venv --openai-partitioned-retry /path/to/JudgmentLLM
```

The Linux check blocks IP sockets and verifies the installed wheel and fixture
tree. Fresh installed R sessions use the public saved-run API for three
original jobs and three follow-up jobs. The synthetic ledger checks one
explicit advancement at a time, a lost later acknowledgment, a retained
acknowledgment after interruption, and the absence of replayed sends. Offline
reopening checks scores and physical usage on both the original and combined
cuts. Use the historical wave check above for the #251 pin.

#### OpenAI Responses retry wait pin

The `openai_retry_wait_backend` pin records merged JudgmentLLM
[#272](https://github.com/shmercer/judgmentLLM/pull/272). Archive the pinned
commit, build with CPython 3.11.18, Hatchling 1.33.0 and
`SOURCE_DATE_EPOCH=1767225600`, and install with the locked OpenAI extra.
The wheel hash and installed payload digest are in
[compatibility.json](../inst/compatibility.json).

```sh
R_LIBS=/path/to/installed-r-library bash scripts/check-installed-backend.sh \
  /path/to/reviewed-wheel /path/to/venv --openai-retry-wait /path/to/JudgmentLLM
```

The socket-isolated check uses fresh installed R sessions and the fixture
from the pinned commit. It verifies a pending job, lost and retained
acknowledgments, exact selection recovery, and credential-free reopening
of the original and cumulative cuts.

#### Ordinary Anthropic Messages Batch retry

The `anthropic_batch_retry_backend` pin uses merged JudgmentLLM
[#255](https://github.com/shmercer/judgmentllm/pull/255) at
`70337832be66c9b489e0235db0eeb7652ddc4c92` and tree
`0055903a72247120c029f63d8eb2a45d3440461d`. Build from the exact clean
tree using the [offline wheel procedure](#saved-batch-audit-pin),
`SOURCE_DATE_EPOCH=1580601600`, uv 0.13.6 and CPython 3.11.18. Use the
locked Anthropic 2.3.0 extra. Verify the wheel SHA-256 and payload
fingerprint from `inst/compatibility.json`.

```sh
R_LIBS=/path/to/installed-r-library bash scripts/check-installed-backend.sh \
  /path/to/reviewed-wheel /path/to/venv --anthropic-batch-retry /path/to/JudgmentLLM
```

The check verifies the installed console and wheel files against Git. Fresh R
processes author, submit and settle synthetic jobs, inspect original
eligibility, reject an unrelated key, and exercise selected Haiku and
all-eligible Sonnet retry. The transport ledger checks the sealed request
parameters and exactly one follow-up POST. Interrupted registration, retained
acknowledgment recovery, uncertain acceptance and missing results use the
same saved run. Offline reopening checks original and combined score identity
and physical usage, including reported zero and unavailable counts.

#### Ordinary Anthropic Messages Batch wave retry

The `anthropic_wave_retry_backend` role in
[compatibility.json](../inst/compatibility.json) pins merged JudgmentLLM
[#262](https://github.com/shmercer/judgmentllm/pull/262) at
`2c817a01ca4b1c4a615fb25bd9e3ba794b55b0af` and tree
`cec17fcfc84b88b8f216905c7fb9a93c6a51e3f3`. Build from that exact source with
CPython 3.11.18 and Hatchling 1.33.0.

```sh
SOURCE_DATE_EPOCH=1767225600 python -m hatchling build -t wheel -d /path/to/dist
uv --no-cache pip install --offline --no-deps --target /path/to/installed-python-target /path/to/wheel
R CMD INSTALL -l /path/to/installed-r-library .
TMPDIR=/path/to/local-scratch /path/to/python -B scripts/check-anthropic-wave-retry.py \
  /path/to/exact/judgmentllm-source /path/to/wheel \
  /path/to/installed-python-target /path/to/installed-r-library
```

Run the smoke with the installed Anthropic 2.3.0 dependencies available to
Python. Supply the R dependency libraries via `R_LIBS_SITE` when they are
outside the default site libraries. The launcher verifies the wheel and
installed payload and uses JudgmentLLM's synthetic transport. The fresh R
processes check the original account and receipts, retry eligibility and
job size, retained acknowledgment recovery, uncertain acceptance, original
and combined scores, and physical usage. Retry is bounded to one follow-up
job within the saved request and encoded byte limits.

#### Anthropic Messages Batch partitioned retry

The `anthropic_partitioned_retry_backend` entry pins merged JudgmentLLM
#264. Use the reviewed wheel with its locked Anthropic dependencies and
source exported from the pinned commit. Install rubricLLM in a fresh R
library, then run the existing Messages harness with the partitioned cases.

```bash
TMPDIR=/path/to/local-scratch /path/to/python -B scripts/check-anthropic-wave-retry.py \
  /path/to/merged-source /path/to/reviewed-wheel /path/to/installed-package-root \
  /path/to/r-library partitioned-retained partitioned-uncertain
```

The harness checks installed R calls in fresh sessions with a socket-isolated
synthetic provider. It covers one selection across three original jobs,
bounded advancement, a later retained or unresolved acknowledgment, and
credential-free reopening with grouped scores and physical usage.

The capacity check uses the installed #264 serializer with synthetic audit
rows and records dispatch arguments without contacting a provider.

```bash
/path/to/python -B scripts/check-anthropic-retry-capacity.py \
  /path/to/installed-package-root /path/to/r-library
```

#### OpenAI original wave wait pin

The `openai_original_wave_wait_backend` entry in
[compatibility.json](../inst/compatibility.json) records the merged JudgmentLLM
source, tree, wheel checksum and installed payload fingerprint. The v1 CLI
capability `openai-responses-original-wave-wait-v1` and
`batch collect --wait --advance-waves` are required for automatic advancement.
The earlier `ordinary_openai_multi_job_backend` remains available for
collecting accepted jobs and advancing one original job at a time.

Run the existing synthetic transport with the reviewed wheel installed in
an isolated Python environment with the locked OpenAI extra and with
rubricLLM installed in a separate R library.

```sh
/path/to/python scripts/check-openai-original-waves.py \
  /path/to/exact/judgmentllm-source /path/to/r-library /path/to/batch-cases.R
```

`batch-cases.R` is the shared synthetic R acceptance input. Set
`R_LIBS_SITE` if the dependencies are installed outside the system R library.
Each phase runs in fresh R, with synthetic credentials, a local forwarding
ledger and IP sockets blocked. The harness checks collect-only waiting,
opt-in advancement, original account binding, interrupted and uncertain
submissions, slot retention when result evidence is incomplete, and exact
physical usage across the partial and final named cuts.

#### Anthropic original wave wait pin

The `anthropic_large_input_original_wave_backend` role in
[compatibility.json](../inst/compatibility.json) uses the shared JudgmentLLM
[#276](https://github.com/shmercer/judgmentLLM/pull/276) wheel for ordinary direct
Messages original waves. The backend seals up to 512 physical requests and
32 MiB of exact encoded create input per job. Use the ordinary prepare, submit,
collect and resume functions. Fresh R sessions can reopen named partial or
settled original cuts with `scoring_batch_coverage()` and
`scoring_batch_usage()` without provider credentials. The earlier retry pins
apply to their reviewed seals. The installed harness below defaults to the
large-input original-run case when given the #276 wheel.

The `anthropic_large_input_retry_backend` role uses the same #276 wheel
for explicit verified expiration retry and cumulative cuts on seals above
4 MiB. Save the settled original reference with
`collect_scoring_batch(save_reference = TRUE)` and inspect eligibility with
`retry_scoring_batch(inspect = TRUE)`. Call `retry_scoring_batch()` with the
original credential and the intended essay IDs. After interruption, repeat
the same call with the same IDs. Use ordinary collection to recover accepted
work and save the cumulative reference. Use the cumulative bundle ID and
`include_retries = TRUE` for task coverage.

After #276 registers an explicit selection that fits one follow-up job,
select the `anthropic_large_input_retry_wait_backend` role for JudgmentLLM
[#279](https://github.com/shmercer/judgmentLLM/pull/279). Repeat the same
`retry_scoring_batch()` call with the #279 console, the original key,
the same explicit `item_ids` and `wait_seconds`. Use that console for
collect-only and to reopen the original and cumulative cuts. For older
seals use the separately reviewed timed retry role. The installed
continuation regression uses the two pinned artifacts and fresh R
processes across registration, interruption, a bounded wait and reopening.

```sh
/path/to/python -B scripts/check-anthropic-wave-retry.py \
  /path/to/judgmentllm-276-source /path/to/276-wheel /path/to/276-installed /path/to/r-library \
  large-wait-retained large-wait-uncertain large-wait-deadline \
  --continuation /path/to/judgmentllm-279-source /path/to/279-wheel /path/to/279-installed
```

Each Python installation path is the directory holding the installed
`judgmentllm` package. Use the interpreter that supplies the existing
offline dependencies.

```sh
/path/to/python -B scripts/check-anthropic-wave-retry.py \
  /path/to/exact/judgmentllm-source /path/to/reviewed-wheel \
  /path/to/installed-python-target /path/to/r-library large-retained large-uncertain
```

The `anthropic_expanded_original_wave_backend` role in
[compatibility.json](../inst/compatibility.json) uses the shared JudgmentLLM
[#259](https://github.com/shmercer/judgmentLLM/pull/259) wheel. Verify the wheel
and installed payload against that role. Expanded seals can contain one
original job. Each job supports up to 512 physical requests and 4 MiB of
encoded create input. The result stream is bounded by 64 KiB per record and
32 MiB per source. Leave the I/O and row controls unset during collection to
use the defaults derived by JudgmentLLM from that seal.

The `anthropic_original_wave_wait_backend` role in
[compatibility.json](../inst/compatibility.json) uses the shared JudgmentLLM #258
wheel. Verify the wheel and installed payload against that role. Reuse an
isolated installation with the locked Anthropic dependencies. The CLI must
advertise `anthropic-messages-original-wave-wait-v1` and provide named V3
audit verification.

```sh
/path/to/python -B scripts/check-anthropic-original-waves.py \
  /path/to/exact/judgmentllm-source /path/to/reviewed-wheel \
  /path/to/installed-python-target /path/to/installed-r-library
```

The launcher uses the existing synthetic Messages transport with a reduced
per-job request target. Each phase opens the installed package in a fresh R
session. The fixture checks the creation ledger, original account binding,
read-only waiting, receipt recovery after interruption, refusal to repeat an
uncertain create, and logical scores and physical usage across named cuts.
It also exercises ordinary single-job submission and collection on the
shared wheel. Use a task-specific `TMPDIR`.

#### Settled direct rubric Batch pin

The `settled_direct_batch_backend` role uses JudgmentLLM 0.1.0a3 at merged
[#219](https://github.com/shmercer/judgmentllm/pull/219),
`80ce18eb0b4deb0f572505c7619157d8748740b1`, tree
`020a4586257b79c4dd2cf1dc362630aae873c7b9`. Build a wheel from the
committed source with the lock-pinned offline procedure below, uv 0.13.6,
CPython 3.11.18 and `SOURCE_DATE_EPOCH=1580601600`. The wheel SHA-256 is
`4e20479500994592345daff7c7fc1fa4165ff0ffee9defe6504ae569972e818b`.
The installed payload fingerprint is
`86b402935dcdc39c0680a01749ef87a1d65fb6d51de5c30d67ba270e420d6e6b`.
Install with the locked OpenAI and Anthropic extras for both checks.

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/settled-venv \
  --settled-openai-batch /path/to/JudgmentLLM
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/settled-venv \
  --settled-anthropic-batch /path/to/JudgmentLLM
```

Both Linux fixtures verify the wheel, installed console and pinned source
tree. The Responses fixture exercises ordinary default collection on Luna
and settled references on Terra. The Messages fixture exercises grouped
Haiku and recovery of the original grouped Sonnet job. A partial pass
already has result rows and leaves the saved reference absent. Fresh R
reads the same registered settled cut and usage without credentials, then
rejects substitutions with valid partial or later cuts and confirms that
explicit historical reads still succeed. The store files and synthetic
transport ledger are checked around the fresh reads.

#### Saved Batch audit pin

The scoped `saved_batch_audit_backend` pin uses merged JudgmentLLM commit
`8596b51567ea76f78876ae1b2ecc0aacc2e4f831`. Two offline PEP 517 builds from
that committed source produced identical wheels with SHA-256
`917cd22a03bffcf8e5278c186771fd22b6a0b81a308b443d304986398bdefa8c`.
Build in a clean checkout or Git archive of that commit. Use uv 0.13.6 and
CPython 3.11.18 with cached locked artifacts.

```sh
uv export --offline --locked --only-group dev --no-emit-project -o /tmp/audit-build-requirements.txt
uv build --offline --wheel --force-pep517 --build-constraints /tmp/audit-build-requirements.txt \
  --require-hashes --out-dir /tmp/audit-wheel
printf '%s  %s\n' \
  917cd22a03bffcf8e5278c186771fd22b6a0b81a308b443d304986398bdefa8c \
  /tmp/audit-wheel/judgmentllm-0.1.0a3-py3-none-any.whl | sha256sum --check --strict
UV_PROJECT_ENVIRONMENT=/tmp/audit-venv uv sync --offline --locked --no-default-groups \
  --no-install-project --no-build --extra openai --extra anthropic --extra google
uv pip install --offline --no-index --no-deps --python /tmp/audit-venv/bin/python \
  /tmp/audit-wheel/judgmentllm-0.1.0a3-py3-none-any.whl
uv pip check --python /tmp/audit-venv/bin/python
```

This historical wheel is used for scoped study input and preview checks. Use
the [named Batch audit pin](#named-batch-audit-pin) for current named reads.

#### Named Batch audit pin

The `named_batch_audit_backend` wheel uses JudgmentLLM
[#193](https://github.com/shmercer/judgmentllm/pull/193) at
`3903c6c737f035c3f8d5c5f80d59c6536e5e1ab6`, tree
`d6c613c5feab4dc243921b8471abd3cc0b3e4541`. Use the wheel build and
installation procedure above from this tree with `SOURCE_DATE_EPOCH=1580601600`
and the locked OpenAI, Anthropic and Google extras. The wheel SHA-256 is
`cce6759a4c453616818de7936e769443b1e4856b29735aae10dd6e6cdc8b30d9`.
The separate installed package payload fingerprint reported by the console is
`47b8dbbf77ce34f53ebd889bb3891fc207135de4baa990813a39bcb401551b6b`.

The Linux launcher checks the wheel hash, installed files and console before
extracting the fixtures from the exact reviewed tree. Fresh installed R
sessions discover the console, reopen partial and final OpenAI cuts, compare
explicit and discovered usage, and check the original receipt and manifest
bytes. They refuse an unregistered copy of the earlier cut and a duplicated
companion. A second fixture retains a provider error with unknown counters
and a successful response with an explicitly zero cached-token counter.
An optional `RUBRICLLM_TEST_OTHER_AUDIT_CONSOLE` selects an incompatible
same-version console for the refusal check.

The same check obtains the pinned Gemini fixture and uses its synthetic service
to prepare, submit and collect a two-member native rubric run. The ordinary
installed console publishes the partial and later v4 cuts. Installed R reopens
them by bundle ID and reconciles four logical outcomes with two physical
attempts, with usage reported once. [Study evidence](study-integration.md#offline-saved-gemini-developer-batch-usage)

The same lane uses the pinned Anthropic Messages fixture's grouped rubric
case and its existing provider-error setting. The ordinary console prepares
the run, and the installed console fixture submits one job to the synthetic
service. The ordinary console publishes the earlier and later v3 cuts.
Installed R reopens both by bundle ID with sockets blocked and checks that
the later error leaves the earlier cut intact. [Study evidence](study-integration.md#offline-saved-anthropic-messages-batch-usage)

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/named-audit-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/named-audit-venv \
  /path/to/JudgmentLLM-at-reviewed-audit-tree
```

The Linux installed backend job keeps the general-pin suite and installs the
named audit wheel in a separate environment. The installed identity command
uses wheel metadata. The launcher's wheel and installed-file checks establish
artifact provenance separately from the runtime identity comparison.

#### Batch wait pin

The scoped `batch_wait_backend` pin uses merged JudgmentLLM commit
`22fd18f4b83fba3b29c5043e804644157a0a0ab7`. Two offline PEP 517 builds
using uv 0.13.6 and managed CPython 3.11.18 produced SHA-256
`826d8c2af4ce39601170b6cce7f76c6aac5a7c836b0071d9e5c5dad3e4bdeb27`.
Use the hash-checked build and install procedure above with a Git archive of
this commit and a separate wait environment. Local verification used
OpenAI 3.42.1, Anthropic 2.3.0, google-genai 3.5.0 and HTTPX2 2.16.0.

The existing Batch integration reuses its original synthetic job across
timed collection, interruption and fresh-session recovery. The CLI must
accept 86,400 seconds on a settled run and reject larger waits. It checks
receipt bytes, the original submission and job IDs, and refusal to submit
again. The installed launcher checks the scoped artifact before giving its
console to R.

The socket-isolated check also compares invalid R bounds with the pinned
console's rejection of those values. A one-step I/O limit leaves two mock
members pending. A one-row pass then settles one member, and a later wait
finishes against the same accepted job and receipt. The check covers a short
pass deadline above 30 seconds and the extended wait's 30-second pass ceiling.

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/baseline-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/baseline-venv \
  /tmp/wait-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/wait-venv
```

#### Streamed Gemini Batch pin

The `gemini_batch_stream_backend` wheel in `compatibility.json` pins
JudgmentLLM #256, commit `e628ca279eff69a99ec1e6107bfb108884ba16ba`,
tree `acb64854c2cbdf4faab6f8391845263426225d4e`. The installed console must
match the reviewed payload and advertise named audit verification V1 with
audit V4. The prepared manifest seals the configured V19 result File
envelope. The admission limits are one job, 16 physical members and 16 MiB
of input. Collection allows an 8 MiB result File and 512 KiB per record.

On Linux, run the pinned synthetic transport check using the installed
console's Python and an installed R package library. Supply additional
dependency libraries as needed.

```sh
/path/to/venv/bin/python -IB scripts/check-streamed-gemini-batch.py \
  /path/to/JudgmentLLM /path/to/judgmentllm-0.1.0a3-py3-none-any.whl \
  /path/to/installed-r-library
```

The check verifies the wheel, console and exact fixture source, blocks IP
sockets and exercises the installed researcher entry points on both
supported Gemini Developer models. It checks recovery after four synthetic
stream interruptions, original and final audit reopening without credentials,
local stop, deadline budget admission, original account continuity, and
once-only physical usage. Provider order adherence, real elapsed download
times and billed costs require separate evidence.

#### Batch progress pin

The `batch_progress_backend` wheel is JudgmentLLM 0.1.0a3 at the verified
[#185 merge](https://github.com/shmercer/judgmentllm/pull/185)
`87f0057bb5fcbdfc464cd48ac7b09d3944145838`, tree
`b7ce750a75ebdde6f88b3662ddc252fc33454436`. The passing offline wheel
built from the identical reviewed tree (`f3d4cea71e59f47550853219f740b41399ee56d2`)
has SHA-256 `5bbe6f0873e7a83eca86a9d8ececc39bea046af8f2cb31bb95edcd80ba30cfd6`.
Install the verified wheel in a dedicated environment. Keep the other
Batch pins for their original workflows.

```sh
TMPDIR=/path/to/local-scratch R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /path/to/judgmentllm-0.1.0a3-py3-none-any.whl /path/to/venv --batch-progress
```

The focused check verifies the installed wheel and console and blocks
socket creation. It uses an original synthetic accepted job with delayed,
partial and settled collection. It checks progress before the collector
exits, a backend heartbeat, explicit and scripted suppression, one
terminal JSON envelope, validation error and interruption handling, and
the original receipt bytes and accepted IDs after recovery. The R-only
tests also exercise malformed frames and stderr traffic above the terminal
capture limit. The local installed check targets Linux. See the
[POSIX progress contract](backend-contract.md#collection-progress-on-posix).

#### Prepared preview pin

The `prepared_preview_backend` pin is merged JudgmentLLM commit
`6565fcb68140da16508becb24691a26999a83929`. Two offline PEP 517 builds from
separate archives used uv 0.13.6, managed CPython 3.11.18, and the committed
lockfile's hash-checked constraints. Both produced SHA-256
`f652e503eed5781d778e91e9ed80a958f082525becff202c6cf81f3b7ea2890a`.
Follow the hash-checked build and install procedure above for this commit.
Use a dedicated environment with the locked `openai`, `typesafe`, and
`google` extras. The Linux check verifies the wheel, installed package
files and console launcher, then runs the installed R fixtures for prepared
Decisions and rendered Gemini Developer native Batch under socket isolation.
The rendered fixture covers both exact study model IDs with CPython 3.11.18
and `google-genai` 3.5.0. See the
[rendered preview evidence and limits](backend-contract.md#scoped-rendered-preview-for-direct-gemini-developer-native-batch).

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/preview-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/preview-venv --prepared-preview
```

#### Terra Batch preview pin

The scoped `terra_batch_preview_backend` pin records merged JudgmentLLM
commit `a27a1b8eb27a0f29de15e12b31c7bbe4db570821` and tree
`301ac32660e2dd87e0a24649d9a500a2be86ed0f`. Two offline PEP 517 builds from
separate archives produced SHA-256
`993f0fa71b099a65ead341d0e5bc936c48e880b0981f731b4bd62e5144ececcd`.
Verification used uv 0.13.6, CPython 3.11.18, and Hatchling 1.33.0.
For the offline build, populate a dedicated build environment from the
committed lockfile with `uv sync --offline --locked --only-group dev
--no-install-project --no-build` and `UV_PROJECT_ENVIRONMENT` set to that
environment. Run `uv build --offline --wheel --force-pep517
--no-build-isolation --python /path/to/build-venv/bin/python`. Check the wheel
hash before installing it into a different environment with the locked
`openai` extra. The tested SDK is OpenAI 3.42.1.

The Linux launcher checks the wheel, the installed files and the console,
then extracts the approved synthetic inputs from the pinned commit. It
compares the prepared preview with a separate local preparation under
socket isolation. The remaining compatibility wheels use their existing
checks.

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/terra-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/terra-venv \
  --terra-batch-preview /path/to/JudgmentLLM
```

#### Luna Batch preview pin

The scoped `luna_batch_preview_backend` pin records merged JudgmentLLM #176
at commit `fb6b08b3eb909b065339c7a8612dae09f5407979` and tree
`a8c5ea232dd64ddef2d4251bb22ebb6cbd4e67cc`. Two offline builds from separate
archives produced SHA-256
`d53f6990f2de70eab5649807491f08670175f790311796deb5619c8e414eeb07`.
Use the same offline wheel procedure as for Terra, with uv 0.13.6, CPython
3.11.18, Hatchling 1.33.0 and OpenAI SDK 3.42.1. Both consoles report
JudgmentLLM 0.1.0a3. The launcher verifies the wheel, installed files and
console, and runs the shared fixture under Linux socket isolation.

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/luna-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/luna-venv \
  --luna-batch-preview /path/to/JudgmentLLM
```

#### Direct OpenAI Responses Batch pin

The scoped `openai_direct_batch_backend` pin uses merged JudgmentLLM #180 at
`359dcfc496618fccdb1fa192e0d57bbb1ff4a856`, tree
`b30b2b62a643b00b47c6aa4116c41865c821b306`. Two offline builds with uv 0.13.6,
CPython 3.11.18, Hatchling 1.33.0 and `SOURCE_DATE_EPOCH=1580601600` produced
SHA-256 `dcfd07534dc14f32543d6c1f41829a98780cdcacb6571726c0e69e45ced60b70`.
Use the Terra wheel procedure with this source commit and the locked OpenAI
extra. Verification used OpenAI SDK 3.42.1 and HTTPX2 2.16.0.

```sh
R_LIBS=/path/to/r-library \
  RUBRICLLM_TEST_NAMED_AUDIT_CONSOLE=/path/to/named-audit-venv/bin/judgmentllm \
  bash scripts/check-installed-backend.sh \
  /tmp/direct-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/direct-venv \
  --openai-direct-batch /path/to/JudgmentLLM
```

The hosted Linux job runs this check in a separate step before the general
installed CLI and Batch wait suite. It verifies the installed wheel and console,
then checks the pinned Git tree and extracts the synthetic rubric, prompts, and
SDK fixture with Git replacement objects disabled. The launcher uses an isolated
home and blocks network sockets. The matrix crosses both exact models with all
three explanation orders. It uses the original installed R preparation receipt
and the pinned fixture's one accepted create. The CLI projects the receipt and
fresh R processes verify the audit, scores and usage through the reviewed
named audit console. The grouped Luna
explanations-first cell exercises the public R collector in fresh processes on
that same job. To run just this cell, use `--openai-direct-batch-collect` in the
command above.
[Direct Batch contract and scope](backend-contract.md#scoped-synthetic-direct-openai-responses-batch-lifecycle)

## CRAN-specific design

CRAN policies and checklist: https://cran.r-project.org/web/packages/policies.html and https://cran.r-project.org/web/packages/submission_checklist.html. Review again immediately before submission. R strong dependencies must come from CRAN/Bioconductor; JudgmentLLM is external software documented in SystemRequirements, not an R Imports entry. Use CRAN-hosted processx, jsonlite, cli and tibble as initial candidate Imports; add only demonstrated dependencies. testthat, withr, knitr, rmarkdown as Suggests; covr/pkgdown/roxygen2 are development tooling, not runtime imports. Keep R-only functions useful without external backend. No software installation, downloads, provider calls or writes outside permitted locations in load/build/check; use tempdir for tests; explicit user-directed persistent paths for actual scoring. No compulsory external service, key or Python installation during checks. Excel import/export uses optional CRAN Suggests; ordinary checks and authoring examples work without Excel dependencies. Markdown import/export is required and offline. Test complete supported field inventory on each backend pin change. Bound CRAN examples to seconds, check processes to reasonable duration and at most two cores where applicable. Use `\dontrun`/`\donttest` judiciously; demonstrate offline functionality and test live examples separately with approved synthetic fixtures. Network failures during optional execution provide clear diagnostics, not fabricated success.

### Release gates

Research release: backend exact compatible artifact accessible to intended study users; #112/#113/#114 study acceptance and R pilot; tagged R development version; install instructions and archived manifests. No requirement for PyPI or CRAN publication at this gate, provided installation from a reviewed artifact is reliable.

CRAN candidate: meaningful R functionality beyond a shell passthrough (typed rubrics/data, validation, safe lifecycle, robust analysis import and reporting); complete doc and examples; version-compatible public JudgmentLLM distribution or stable reproducible installation route available to ordinary users (prefer PyPI stable alpha/release, but review availability explicitly); name collision checks against active/archived CRAN and Bioconductor; author/maintainer/copyright confirmation; DESCRIPTION title/description clear and nonredundant, URL/BugReports, system requirements, R >= 4.4 justified; `cran-comments.md` records exact tarball/hash, R and OS versions, notes, offline/no-key behavior and external software setup. No new package submission until maintainer reviews exact tarball and authorizes. Submit via CRAN form, maintainer confirms email; respond to feedback before resubmitting; update website and README badges after actual acceptance. No invented CRAN dates.

Credential documentation is required in getting-started, backend-setup and generation-and-provider-controls guides and Roxygen: .Renviron/session setup shared with pairwiseLLM, safe explicit per-operation key override, presence versus verification, backend keyring/ADC, fresh-session Batch recovery, no secrets in outputs. See [credentials](credentials.md). All examples use placeholders or synthetic sentinels; no actual credentials or authenticated network calls during checks.

## Rebuild the offline example

Run from the repository root with the package's R dependencies, testthat
(which supplies the `pkgload` dependency), knitr, rmarkdown, and Pandoc
already available.

```sh
Rscript --vanilla -e 'pkgload::load_all(); source("data-raw/offline-example.R")'
Rscript --vanilla -e 'pkgload::load_all(); rmarkdown::render("README.Rmd")'
```

The first command regenerates the sample responses and both rubric files
from fixed R literals. The second executes the README examples and their
assertions, then writes `README.md`. Rerunning both should leave no diff in
the generated files once those files are committed. The preserved results
CSV has its own upstream provenance and is read as input to the example.
See the [data licenses](../inst/extdata/README.md) and the
[rubric file contract issue](https://github.com/shmercer/rubricLLM/issues/25).

### Consolidated native Batch pin

The `consolidated_native_batch_backend` entry in
[`inst/compatibility.json`](../inst/compatibility.json) identifies the shared
JudgmentLLM build from commit `2443a4c76c98ef2a4fec605feb51afc4cf9d1e0e`
and tree `2ca380f004dec671b2b6b996acf76ff031b3cba4`.
Use the matching wheel and installed package fingerprint. OpenAI Responses,
Anthropic Messages and Gemini Developer study preparations use this role.
Use the updated wheel to reopen studies from the previous shared build at
their original locations. Earlier route-specific compatibility entries
remain available.

The installed Linux verification runs the editable synthetic study against
this wheel, interrupts a sealed synthetic scoring call before R returns,
and reopens its original run in a fresh R session. It also checks that a
copied or moved run cannot authorize execution and that copied result
exports retain IDs and missing scores. It verifies exact Decisions previews
through ordinary console discovery. Run the same check with an already
reviewed installation and a temporary directory on local ext4 storage.

```sh
bash scripts/check-installed-backend.sh /path/to/reviewed.whl /path/to/venv --synthetic-study
python3 scripts/check-common-decisions-recovery.py /path/to/venv/bin/judgmentllm /path/to/R-library /new/local/project
```

The installed identity command advertises named audit schemas through V4.
This exact build also verifies V5 Gemini Developer snapshots through
`results provenance --bundle-id` and `batch rubric-schedule`. The R integration
uses those public commands for V5 evidence. It leaves Gemini production retry
gated by the provider qualification and preserves the independent cancellation
scope. Use the [consolidated Batch walkthrough](../vignettes/batch-workflows.Rmd#prepare-and-recover-a-study-batch)
for the public sequence.

The ordinary Decisions check interrupts the installed public R call after
the backend seals the preparation. A fresh session reopens the original
receipt, publishes a historical cut, and explicitly continues the same run.
It verifies the planned denominator, prior cut and once-only physical usage.
Decisions scoring prepares offline and saves the verified original seal
before its first start. Recovery checks that seal and the original
preparation identity. The backend rechecks both under executor ownership.
A receipt interrupted before the seal is saved is available for local
reconciliation. Start again in a new directory only after confirming the
work was unsent. Legacy ordinary receipts without an original seal cannot
authorize continuation or publication. Existing portable exports remain
readable in R.
Run session and platform acceptance separately in an installed RStudio
session. Use the editable synthetic study and check exports with R alone in
a directory that contains only portable research files.
