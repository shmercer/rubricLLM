# Study integration in R

The [JudgmentLLM study qualification specification](https://github.com/shmercer/judgmentllm/blob/a4cef7bfd240debb5460bfe4df8a485ac556fe0d/docs/study-qualification.md)
is authoritative for the exact models, modes, study conditions, caching
dispositions and Gate B criteria. This page tracks study acceptance for
[R5-01 (#17)](https://github.com/shmercer/rubricLLM/issues/17) and
[R5-02 (#18)](https://github.com/shmercer/rubricLLM/issues/18) in the
[roadmap](roadmap.md). `rubricLLM` covers direct rubric scoring. The
comparative-judgment work is implemented separately in `pairwiseLLM`. PyPI and
CRAN publication are outside the study gate.

## Status and sequencing

- **Implemented offline authoring.** R can construct, inspect and edit rubrics,
  and read and write versioned Markdown, YAML/JSON, CSV/TSV and optional Excel.
- **Pending installed study acceptance and qualification (#17).** Verify the
  study-relevant controls and installed R acceptance criteria below. Complete
  exact previews and applicable parity checks before the bounded synthetic
  pilot. Use the same frozen artifacts for the pilot and exact-mode live
  qualification. Reuse prior evidence where its scope matches.
- **Pending Gate B decision (#18).** Record the evidence and remaining cells for
  the maintainer's explicit go/no-go on those artifacts. Required open cells hold
  the gate, and student data collection requires written Gate B approval.

- **Broader package parity.** Continue [R5-03 (#31)](https://github.com/shmercer/rubricLLM/issues/31)
  alongside study work, with timely acceptance of the full
  [authoring and supported feature parity](authoring-and-parity.md) scope for
  general package and release readiness. Track backend gaps upstream. The
  study-relevant subset of this work is required for #17 and #18.

### Software study-readiness and scale

The existing large synthetic import, export and replay evidence is sufficient
for the current study. Preserve implemented bounded behavior and existing
tests, and defer additional workload-specific scale qualification, maximum
benchmarking and optimization unless a concrete limitation emerges in ordinary
execution. Actual allocation, workload sizes, provider quotas, Batch
submission waves and cost estimates belong to study preparation, not software
readiness.

Focus the freeze on representative authorized live and complementary installed
offline evidence for the required ordinary native Batch and Decisions workflows
and study settings, not a paid factorial grid. Verify public R usability:
compatible backend discovery, configured credentials, informative progress,
original-run recovery, and scientific and physical usage reporting. Preserve
the separate explicit production-data go/no-go. See the [current shared study
matrix](https://github.com/shmercer/judgmentLLM/issues/112).

## Installed R acceptance

Use interactive R or RStudio as the primary researcher walkthrough. Begin
with a durable, discoverable JudgmentLLM installation and `check_setup()`.
Distinguish console availability, verified build identity and local provider
key presence from route support and authentication. Keep paths and hashes
optional in ordinary R scripts. External installation remains user-run.

In the general-purpose walkthrough, use researcher-authored synthetic tasks,
editable rubrics with alternative trait IDs and nonconsecutive codes, and
varied exemplar sets. Use ordinary R inputs to prepare and execute through
synthetic transport. Check progress, reopen and recover by the original
reference in fresh installed R, summarize results and usage, and join
scientific results by original ID. Keep direct CLI staging for advanced use.
The #39 case below remains the exact study qualification and regression
fixture. [Researcher walkthrough (#89)](https://github.com/shmercer/rubricLLM/issues/89)

1. **Import and preview the original rubric.** Use the committed
   [JudgmentLLM Issue #39 package](https://github.com/shmercer/judgmentllm/tree/80c89603884483b10935047c26aec6d685d1c01c/examples/study-native)
   and its synthetic essay. Verify canonical round trips through the supported
   formats, preserving all 12 traits in order, original descriptors including
   score-1 OR alternatives, and ordered string labels `"0"`, `"1"`, `"2"`
   with separate numeric codes `0`, `1`, `2`. Check editable prompt templates
   and exact backend-rendered previews for all four generative conditions. Check
   the original role, task and applicable explanation instruction against the
   archived evidence. Verify the native schema and provider projection against
   the ordered labels, check the numeric mapping in the bound rubric, and retain
   original and native prompt/schema commitments.
2. **Pin and exercise the public CLI.** Record the installed R artifact, reviewed
   merged backend source commit, wheel SHA-256, SDK versions and CLI/export
   schema versions. The [R1 CLI contract](backend-contract.md) records the
   development pin. Invoke the study pin with `processx` per run operation or
   task group. Use JudgmentLLM's public CLI and exports for rendering,
   validation, planning, submission, status, collection, recovery and export.
   Use installed synthetic fixtures for keyed out-of-order, partial, malformed,
   conflicting and missing results, fresh-process reopening of the original job,
   and duplicate-safe recovery of uncertain submissions. Check file and job
   identity, bounded collection, supported stop/cancel/retry behavior, and
   deterministic Decisions grouping and splitting. Verify omission of the
   generation controls specified for the study. Reject ineligible requests
   before submission and preserve the requested mode without fallback.
3. **Verify research and audit exports in R.** Read canonical JSONL and
   R-compatible exports. Preserve character IDs and leading zeros, original and
   presented order, run/item/trait/task/request/attempt linkage, repetitions,
   grouping, condition, model, endpoint, mode, logical and physical request
   counts, outcomes and errors. Keep selected and modal categories, expected
   scores and score kinds, and explanations, with unavailable values missing.
   In imported R results, assert that category labels are character values and
   category codes are separate numeric values. Preserve complete native
   probability distributions when available and verify that both level and
   probability maps follow rubric order. Keep manifests and prompt and response
   provenance under the capture policy and retain all attempts with explicit
   analysis selection. Join usage, cache and cost once per physical observation.
   Keep unknown usage counters and costs missing and record the source of any
   usage or cost estimate.

### Offline grouped Luna collection

The focused installed check reuses the #87 grouped `gpt-6-luna`
`openai/responses` Batch fixture at the JudgmentLLM #180 pin. Its sealed
request includes medium reasoning, two scored exemplars and explanations
first. Fresh R processes collect the same accepted job through pending,
partial and settled states. The terminal audit verifies the original create
receipt, 12 category codes and explanations, and one physical usage record.
Provider serving and Gate B are separate acceptance steps.
[Reproduce the installed check](documentation-release.md#direct-openai-responses-batch-pin)

### Offline bound grouped Decisions

On the JudgmentLLM #186 pin, the installed check exercises public R
creation with `score_responses(recovery_safe = TRUE)` and same-run recovery
in both live modes. The Linux ext4 check denies sockets and uses two synthetic
responses and two ordered rubric traits with numeric codes `1`, `2`, `7`.
The stock mock run has four logical results, two physical invocations and
zero retries in both modes, including after fresh-session recovery from
lost prepare and start replies. The cap of nine questions per request
is recorded separately from the two scheduled physical requests.

OpenAI Decisions, Gemini Decisions and TypeSafe Jev reach verified local
preparation with zero invocations on #186.
[Reproduce the #186 installed check](documentation-release.md#grouped-decisions-pin)

On the scoped #190 pin, the original #39 synthetic essay and all 12 traits
complete through `score_responses(recovery_safe = TRUE)` in live and managed
bulk-live, one physical request per run. Fresh R sessions recover a saved
response and preserve an uncertain send on the original attempts. The check
uses the configured synthetic OpenAI credential with the pinned SDK fixture
on Linux ext4. Provider serving and Gate B remain separate acceptance steps.
[Reproduce the #190 installed check](documentation-release.md#ordinary-grouped-openai-decisions-pin)

On #199, separate installed R sessions score, publish and reopen the
original one-essay cut for each live mode. Ordered replies retain all 12
labeled distributions and expectations with one physical usage record
reporting 120 input tokens, four output tokens and no charge amount.
The rotated array retains 12 invalid outcomes. An uncertain send blocks
publication and remains inspectable without dispatch.
[Reproduce the #199 installed check](documentation-release.md#grouped-openai-decisions-results-pin)

### Offline independent OpenAI Decisions

On Pop!_OS with Linux ext4, installed R and the reviewed JudgmentLLM #200
wheel, the original #39 synthetic essay and 12-trait rubric run with
`gpt-6-luna`, V4 scores-only, explicit `single` grouping, cache off and
concurrency 1. Both `live` and `bulk_live` produce 12 distinct physical
requests, 12 expected scores and 36 supplied probability rows in rubric
order. The linked usage totals 1,440 input and 48 output tokens per run.
The grouped control produces the same logical evidence with one physical
usage record. The fixture supplies no reported charge.

Fresh R reopens the original immutable cuts from their saved references
without credentials. A separate managed bulk-live fixture leaves one
ambiguous send unresolved and resumes the 11 untouched questions once
each. Explicit retry and publication of the unresolved cut are refused.
This is socket-blocked synthetic evidence for the installed workflow.
[Reproduce the #200 installed check](documentation-release.md#openai-decisions-results-pin)

### Offline bound Gemini Developer Decisions

The candidate uses the original #39 synthetic essay and 12-trait rubric with
`gemini-decision-1` and the same public R calls for both scoring modes. Explicit
`auto` grouping produces 12 logical results, one physical submission and
120 reported input tokens. Explicit `single` grouping produces 12 logical
results, 12 physical submissions and 1,440 reported input tokens. The fixture
reports zero output tokens and supplies no charge.

Fresh R reopens the exact settled cut from its saved reference after the
synthetic sources are removed. The test also retains an invalid result, a
definitive rejection and an uncertain send. Recovery checks the original
identity, preserves successful and uncertain sends, and leaves the uncertain
run ineligible for publication.
[Pinned backend verification](documentation-release.md#bound-gemini-decisions-pin)

### Offline bound TypeSafe Jev Decisions

Installed public R on Linux ext4 with JudgmentLLM #205 uses the original #39
synthetic essay and all 12 traits with `typesafe/systemone`, `jev-1.14.0`, V4
scores-only, cache off and concurrency 1. Both `live` and `bulk_live` with
explicit `auto` grouping yield 12 scored rows and one physical submission.
Explicit `single` grouping yields the same logical count and 12 physical
submissions. All four synthetic cases retain the 36 ordered probability rows
and the separate string labels and numeric codes. For a rounded fixture
answer, the native index is 1.95, its code-weighted expectation is 1.96, its
modal label and value are `"2"` and `2`, and supplied confidence is 0.8.
Reported input tokens sum to 120 per grouped run and 1,440 per independent
run. Output tokens and reported charges are unavailable.

On the original stores, recovery retains a partial grouped response and a
definitive transport rejection. A separate case loses the prepare response
before any send. Fresh R proves the original preparation, then handles an
uncertain send and finishes the 11 untouched questions once each. The
uncertain original blocks publication. Settled cuts reopen by saved digest
without credentials or source files. The same installation covers narrow
OpenAI and Gemini controls through result and usage access. This evidence
advances the installed R portion of #17 and #89. Provider qualification,
study authorization and public package release have separate gates.
[Reproduce the #205 check](documentation-release.md#bound-jev-decisions-pin)

### Offline native Decisions study inputs

Run from the rubricLLM root on Linux with the installed R package, the verified
`prepared_preview_backend` wheel and environment, and a local JudgmentLLM
repository containing the original #39 commit.
[Prepared preview pin setup](documentation-release.md#prepared-preview-pin)

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/preview-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/preview-venv \
  --decisions-study /path/to/JudgmentLLM
```

The check imports the original rubric and synthetic essay at
`80c89603884483b10935047c26aec6d685d1c01c`. It uses the same template adaptation
as JudgmentLLM #156. The original role, writing task and scoring guidance go in
each question. The native request carries the essay as shared input and uses
the score-only Decisions output instructions. For each configuration, the
public CLI plan and prepared preview v1 agree on 12 logical questions and the
physical request counts below.

| Route and model | Configured modes | Grouped requests per mode | Independent requests per mode |
| --- | --- | ---: | ---: |
| `openai/decisions`, `gpt-6-luna` | `live`, `bulk_live` | 1 | 12 |
| `gemini/decisions`, `gemini-decision-1` | `live`, `bulk_live` | 1 | 12 |
| `typesafe/systemone`, `jev-1.14.0` | `live`, `bulk_live` | 1 | 12 |

Across all 12 configurations, the preview preserves rubric trait order,
verbatim descriptors and the ordered labels `"0"`, `"1"`, `"2"` with separate
numeric codes `0`, `1`, `2`. Within each route the full native questions and
keys agree across both grouping forms and configured modes. The question
instructions also agree across routes. The Linux launcher clears inherited
credentials and blocks socket creation for the installed checks. The check
uses JudgmentLLM 0.1.0a3 at `6565fcb68140da16508becb24691a26999a83929`, wheel
SHA-256 `f652e503eed5781d778e91e9ed80a958f082525becff202c6cf81f3b7ea2890a`.
[Prepared preview contract](backend-contract.md#scoped-exact-prepared-preview-for-direct-decisions-scoring)

The preview evidence covers initial local preparation. The existing
`scoring_usage()` regression covers synthetic Decisions v1 usage accounting.
JudgmentLLM #156 supplies separate exact-route evidence from synthetic SDK
fixtures and CLI exports, including normalized score fields and usage once per
physical request. Provider serving, billing, experimental grouping allocation
and Gate B remain open. [R usage contract](backend-contract.md#decisions-request-usage-r4-03-16) ·
[JudgmentLLM #156](https://github.com/shmercer/judgmentllm/pull/156) ·
[JudgmentLLM #113](https://github.com/shmercer/judgmentllm/issues/113)

### Offline OpenAI Responses Batch inputs and previews

Run from the rubricLLM root on Linux with the installed R package, the verified
`saved_batch_audit_backend` wheel and environment, and a local JudgmentLLM
checkout containing the original #39 commit.
[Saved audit pin setup](documentation-release.md#saved-batch-audit-pin)

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/audit-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/audit-venv \
  --openai-study /path/to/JudgmentLLM
```

The opt-in check uses the original rubric, synthetic essay, four templates and
native preview archive at commit `80c89603884483b10935047c26aec6d685d1c01c`.
It prepares 50 physical requests across these six cells with zero accepted jobs
and zero remote operations. Each cell plans 12 logical trait assessments.

| Model | Grouped scores | Grouped explanations | Independent scores | Independent explanations |
| --- | ---: | ---: | ---: | ---: |
| `gpt-6-luna` | Existing ledger (1) | Existing ledger (1) | 12 | 12 |
| `gpt-6.1-terra` | 1 | 1 | 12 | 12 |

The [existing grouped Luna ledger](https://github.com/shmercer/rubricLLM/pull/69)
uses the same archive inputs, native mechanism, Batch mode and controls for its
two grouped cells. It supplies their exact-input evidence and the scoped
synthetic ledger evidence. The original rubric leaves codes implicit. The V13
seal binds numeric codes 0, 1 and 2 in rubric order, and the strict native
`text.format` schema binds the separate ordered string labels `"0"`, `"1"`,
and `"2"`. Prompt bytes and canonical schema bytes match the archive,
including trait order, score-1 alternatives and the one-sentence explanation
instruction in the two explanation conditions.

The V2 provenance export binds each prompt and Responses body to its
preparation. The keyed JSONL is sealed for `POST /v1/responses`. Each body
matches the archived default-tier preview bytes with the single addition
`"prompt_cache_options":{"mode":"explicit"}`, the documented cache-OFF control
without breakpoints. The R spec omits requested tier and account scope. The
body carries `service_tier: "default"`, `stream: false`, `store: false` and
`truncation: "disabled"`. Reasoning, temperature and top-p are absent.
The token caps are 4,096 and 8,192 for grouped scores and explanations, and
2,048 and 4,096 for independent scores and explanations.
[OpenAI Batch body contract](https://github.com/shmercer/judgmentllm/blob/8596b51567ea76f78876ae1b2ecc0aacc2e4f831/docs/native-batch.md#exact-requests-and-usage) ·
[Cache-OFF wire control](https://github.com/shmercer/judgmentllm/blob/8596b51567ea76f78876ae1b2ecc0aacc2e4f831/docs/prompt-caching.md)

Verified with rubricLLM 0.0.0.9000, R 4.6.2, CPython 3.11.18, OpenAI SDK
3.42.1 and HTTPX2 2.16.0 on the saved-audit pin
`8596b51567ea76f78876ae1b2ecc0aacc2e4f831` and wheel SHA-256
`917cd22a03bffcf8e5278c186771fd22b6a0b81a308b443d304986398bdefa8c`.
This is local preparation evidence on the scoped pin. Exact-mode serving,
cache disposition and qualification remain open on the eventual frozen study
artifacts.

#### Combined reasoning preparation and preview

Run the opt-in comparison with the same saved-audit wheel and installed R
package. The check reads the original #39 rubric and response, adds the
protected reference block to a temporary copy of the #39 template, and
supplies the two scored synthetic exemplars from #82, one with a trait
rationale.

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/audit-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/audit-venv \
  --openai-combined-study /path/to/JudgmentLLM
```

For each of `gpt-6-luna` and `gpt-6.1-terra`, the script prepares one local
`POST /v1/responses` Batch row per effort condition with all 12 traits in a
single group. Omission leaves reasoning absent from the requested settings,
preview policy and wire body. Explicit `medium`, the documented default for
both models, and explicit `high` each retain their exact effort through the
preview and seal. Each condition has a distinct requested-generation digest,
request ID and row hash within its model. The remaining body fields,
prompt bytes and native `text.format` bytes agree within each model. The schema
puts `explanations` before `scores` in both its serialized properties and
required list. The v2 audits show zero accepted jobs, remote operations or
result rows across the seven preparations.

The check also runs the Terra `none` preparation introduced in
[rubricLLM #82](https://github.com/shmercer/rubricLLM/pull/82).
JudgmentLLM #171 verifies all six efforts and omission at its merged source
commit. The R comparison uses the existing saved-audit pin listed above,
which supports these direct preparations.
[JudgmentLLM #171](https://github.com/shmercer/judgmentllm/pull/171)

This derived fixture is outside the four original study conditions. V3
generative scoring supplies the full configured exemplar list to this group.
V4 Decisions can assign an ordered list of exemplar IDs to each trait,
including an empty list.
Read the exact Responses body from the local Batch provenance export. The
standalone `--prepared` preview is scoped to Decisions. Provider serving and
explicit-control submission admission remain open.
[JudgmentLLM prepared preview #141](https://github.com/shmercer/judgmentllm/issues/141)

### Offline Gemini Developer Batch inputs and previews

Run the opt-in study case from the rubricLLM root on Linux. Use the installed
R package, the verified `prepared_preview_backend` wheel and environment, and
a local JudgmentLLM repository with the archived #39 commit.
[Installed preview check setup](documentation-release.md#prepared-preview-pin)

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/preview-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/preview-venv \
  --prepared-preview /path/to/JudgmentLLM
```

The check reads the original rubric, synthetic essay, four templates and
native preview archive directly from commit
`80c89603884483b10935047c26aec6d685d1c01c`. It checks rubric round trips
through Markdown, YAML, JSON, CSV, TSV and Excel when `openxlsx2` is installed.
For each of `gemini-3.5-flash-lite` and `gemini-3.8-flash`, it checks the
two grouped conditions (one request each) and the two independent conditions
(12 requests each), with scores alone or scores with explanations. Prompt
bytes must match the archive, including the
original role, writing task, descriptors and condition-specific explanation
instruction. The plan and V16 seal preserve rubric order. The seal records
numeric codes 0, 1 and 2, and the native schema requires the ordered character
labels `"0"`, `"1"`, and `"2"`.

The check verifies separate prompt and payload artifacts in the V4 provenance
export and confirms zero accepted jobs. The archived Standard live payload
defines the expected Batch payload bytes after removal of its explicit
`serviceTier: "standard"`. Grouped output caps are 4,096 tokens for scores
and 8,192 for explanations. Independent output caps are 2,048 and 4,096.
The exported payload must contain the archived native JSON Schema projection.
The canonical local schema and its hash remain available in the #39 archive.
The verified Batch configuration omits tier, account scope, reasoning,
temperature and top-p.
[Accepted Batch specification](https://github.com/shmercer/judgmentllm/blob/6565fcb68140da16508becb24691a26999a83929/docs/native-batch.md#explicit-native-rubric-output)

### Installed Gemini Developer Batch study controls

Use the `gemini_batch_preparation_proof_backend` build with the installed R
package. It contains merged JudgmentLLM #249. The [provider controls guide](../vignettes/generation-and-provider-controls.Rmd#gemini-developer-native-batch)
gives the typed thinking levels and explanation orders. Preparation and
collection use the same PATH-discovered console. Keep the original run
directory and input sources, and keep the bundle ID returned by collection
for credential-free access to that V4 cut.

On Linux, run the installed acceptance with the verified proof wheel
installed in its Python environment. Supply a #246 configured console, the
historical `named_batch_audit_backend` console, the pre-verifier R library
for creating earlier receipts, and the candidate R library. Append a separate
R dependency library if needed. To exercise #244 receipts, supply the #244
console and pass `--previous-role ordinary_gemini_batch_legacy_backend`.

```sh
/path/to/proof-venv/bin/python -IB scripts/check-ordinary-gemini-batch.py \
  /path/to/d4384b4-source /path/to/proof-wheel/judgmentllm-0.1.0a3-py3-none-any.whl \
  /path/to/j246-venv/bin/judgmentllm /path/to/historical-venv/bin/judgmentllm \
  /path/to/base-r-library /path/to/candidate-r-library /path/to/r-dependencies
```

The synthetic service checks the exact bytes uploaded from the prepared
native JSON Schema requests. Public R verifies the scores, explanations,
member usage and the original named cut in fresh sessions. The test also
covers refusal before submit for changed inputs and mismatched proofs,
verification again under ownership, and collection with earlier receipts.
The route stays within one V16 job, 16 members, 16 MiB of input and a
64 KiB aggregate result File. Live provider adherence to the requested
field order, throughput and costs at study scale remain unverified.
Multi-job execution, scientific retry and remote cancellation are unavailable.
[JudgmentLLM preparation proof contract](https://github.com/shmercer/judgmentllm/blob/d4384b488010295452b4d872d2d2c8d458d1d2c8/docs/cli-spec.md#verify-the-original-gemini-preparation-before-a-submit-claim)

### Offline saved Gemini Developer Batch usage

The [saved audit check](documentation-release.md#named-batch-audit-pin) uses
the pinned JudgmentLLM synthetic service with two responses, two grouped
traits and native rubric output for `gemini-3.8-flash`. The installed CLI
publishes Batch audit v4 with normalized result schema 1. In a fresh R
process, `scoring_batch_usage()` reopens both registered cuts through the
ordinary CLI and the original accepted-job receipt.

| Saved cut | Logical results | Physical member attempts | Reported usage |
| --- | ---: | ---: | --- |
| One-row collection pass | 2 | 2 (one pending) | 7 input and 3 output tokens on the one observed member |
| After collecting the remaining row | 4 (two errored) | 2 (one provider error) | The same 7 input and 3 output tokens on the original successful member |

Trait IDs `"01"`, `"02"` stay ordered within each grouped response. The
successful rows preserve category labels `"top"` and `"001"` with numeric
codes 7 and 1. Unreported totals, cache counts and costs remain missing, as
does usage on the failed member. The fixture uses rubricLLM 0.0.0.9000,
R 4.6.2, CPython 3.11.18, google-genai 3.5.0 and HTTPX2 2.16.0 with
JudgmentLLM 0.1.0a3 at `8596b51567ea76f78876ae1b2ecc0aacc2e4f831`.
This grouped accounting check complements the original #39 preparation
evidence above. Live serving and billing qualification remain tracked in
[JudgmentLLM #114](https://github.com/shmercer/judgmentllm/issues/114).

### Offline saved Anthropic Messages Batch usage

The [saved audit check](documentation-release.md#named-batch-audit-pin) uses
the pinned JudgmentLLM fixture with two synthetic responses, two grouped
traits and the fixture model `claude-sonnet-4-6`. The installed CLI publishes
Batch audit v3 with normalized result schema 1. A fresh installed R process
reopens both cuts through the ordinary console using the original accepted
job and the published bundle IDs.

| Saved cut | Logical trait results | Physical member attempts | Usage evidence |
| --- | ---: | ---: | --- |
| One-row collection pass | 2 complete | 2, one pending | One observation with 7 input and 3 output tokens |
| After collecting the remaining row | 2 complete, 2 errored | 2, one provider error | Two observations, with counters only on the original success |

The later cut retains the original successful observation and adds a
provider error. Both reopen envelopes report the current run as partial.
The earlier cut keeps the unresolved member and its missing observation.
Neither cut duplicates token counts on grouped trait rows. Token totals,
cache counters, reasoning tokens and costs remain missing. The successful
results preserve ordered traits `"01"`, `"02"` and the category label
`"middle"` with numeric code 2. Modal categories, probabilities and expected
values remain missing.

Verified with rubricLLM 0.0.0.9000, R 4.6.2, CPython 3.11.18, Anthropic SDK
2.3.0, HTTPX2 2.16.0 and JudgmentLLM 0.1.0a3 at
`8596b51567ea76f78876ae1b2ecc0aacc2e4f831`. The saved V3 usage evidence is
limited to offline accounting from the synthetic Sonnet 4.6 text-mode
fixture. This historical audit wheel does not expose ordinary Haiku dispatch.
The scoped [#192 lifecycle](documentation-release.md#ordinary-haiku-batch-pin)
adds installed public R submit and fresh-session collection for the single-row,
one-criterion #39 Haiku score-only case with native schema, cache off,
omitted reasoning and a 2,048-token cap. Exact-model
native structured-output serving for Haiku 5.5 (`claude-haiku-5-5`) and
Sonnet 5.5 (`claude-sonnet-5-5`) still requires live qualification.
[JudgmentLLM #114](https://github.com/shmercer/judgmentllm/issues/114) tracks
that qualification.

### Ordinary OpenAI Responses Batch

The [#212 installed R check](documentation-release.md#ordinary-openai-responses-batch-pin)
covers public R prepare, ordinary submit, fresh-session collection and
named v2 audit reads for #17 and #89. Grouped GPT-6 Luna uses 12 traits,
medium reasoning and explanations first. Independent GPT-6.1 Terra uses one
trait, high/pro reasoning and scores first. Both conditions use two scored
exemplars, strict native JSON Schema, cache off and an 8,192-token cap.

The synthetic cases verify one exact upload and one create per store,
original receipt and proof-digest continuity, 12 Luna or one Terra
categorical rows, explanations, missing probabilities and one physical
usage record (20 input, 10 output and 30 total tokens). A committed create
survives a lost R acknowledgment. An unresolved provider acknowledgment
or a mismatched original receipt prevents provider reads. The result cut
is explicitly published and selected. Provider serving, returned field
order, pricing and an automatic result-cut handoff remain open.

### Ordinary direct Haiku and Sonnet Messages Batch

The [#214 installed check](documentation-release.md#ordinary-messages-batch-pin)
uses the same console for both models. It compares R's exact Haiku prompt
and native schema previews to grouped and independent sealed requests
across scores-only and all three explanation orders. The offline cases cover
omitted reasoning, all five Haiku effort labels and explicit adaptive mode.
A fresh R process collects one synthetic grouped Haiku job from the original
verified receipt and reconciles 12 ordered category scores and explanations
with one usage row. Altered proofs or receipt identities fail before the
relevant credential or provider access. The prior single-member score-only
qualification remains a separate scope.

The [#210 installed R check](documentation-release.md#ordinary-sonnet-batch-pin)
covers the ordinary direct Anthropic Messages route under #12, #13 and #17.
Each case uses a separate original V14 store and a single native Messages
member on `claude-sonnet-5-5`. The grouped case keeps the original rubric order,
explanations-first schema and prompt, two scored exemplars with a human rationale,
and explicit high/adaptive reasoning with an 8,192-token cap. The independent
case matches the original #39 score-only payload with omitted reasoning and a
2,048-token cap.

Fresh R sessions verify the grouped acknowledgment with the offline create
proof before projection, then read the original job with its proof digest.
Edited saved receipts and job IDs fail before credentialed dispatch. The
backend's owned-session check also refuses a job mismatch before
credential lookup. Each synthetic case sends one
create with the exact sealed body. A separate lost-acknowledgment case stays
unresolved with one create and zero reads. Explicitly published v3 bundles
retain 12 grouped or one independent categorical score, the original
explanations and order, and one usage observation per member (7 input and
3 output tokens in the fixture). Unreported probabilities, totals and costs
remain missing.

Provider serving, returned field-order qualification and pricing require
separate evidence. Automatic result acceptance under #89 still needs a
backend contract linking the original receipt and seal to one immutable cut.
[Result acceptance dependency](https://github.com/shmercer/rubricLLM/issues/89)

### Offline Anthropic Messages Batch inputs and previews

Run from the rubricLLM root on Linux with the installed R package, the verified
`saved_batch_audit_backend` wheel and environment with the locked Anthropic
extra, and a local JudgmentLLM checkout containing the original #39 commit.
[Saved audit pin setup](documentation-release.md#saved-batch-audit-pin)

```sh
R_LIBS=/path/to/r-library bash scripts/check-installed-backend.sh \
  /tmp/audit-wheel/judgmentllm-0.1.0a3-py3-none-any.whl /tmp/audit-venv \
  --anthropic-study /path/to/JudgmentLLM
```

The socket-isolated check uses the original rubric, synthetic essay, four
templates and native preview archive at
`80c89603884483b10935047c26aec6d685d1c01c`. Each of `claude-haiku-5-5` and
`claude-sonnet-5-5` prepares one request in each grouped condition and 12 in
each independent condition, for 52 physical requests across eight cells.
Each cell plans 12 logical trait assessments. The V14 seal preserves trait
order and numeric codes 0, 1 and 2. The preview and the sealed
`output_config.format` projection preserve ordered string labels `"0"`,
`"1"` and `"2"`. Exact prompt, canonical schema, projected schema and
Messages body bytes match the archive, including the score-1 alternatives
and the one-sentence instruction for the explanation conditions.

The R configuration requests cache OFF and omits tier, account scope,
reasoning, temperature and top-p. The Messages body carries
`service_tier: "standard_only"` and `stream: false`. Grouped `max_tokens`
caps are 4,096 for scores and 8,192 for explanations. Independent caps are
2,048 and 4,096. The check verifies the exact single JSON object with an
ordered `requests` array of `custom_id` and `params` entries, plus each
member's byte length and SHA-256. The public V3 provenance export reopens
by bundle ID for every preparation and shows zero accepted jobs, remote
operations, member receipts and results.
[Anthropic Batch preparation contract](https://github.com/shmercer/judgmentllm/blob/8596b51567ea76f78876ae1b2ecc0aacc2e4f831/docs/anthropic.md#native-message-batches)

The Anthropic projection leaves array cardinality, trait uniqueness and
completeness, unique JSON keys and nonblank explanations to local validation.
The public wheel gates remote Batch controls. This evidence covers local
preparation. Cache qualification and exact-mode serving remain open on the
frozen study artifacts.
[Anthropic Batch limits](https://github.com/shmercer/judgmentllm/blob/8596b51567ea76f78876ae1b2ecc0aacc2e4f831/docs/native-batch.md#anthropic-messages-batch-m5-pr4)

Verified with rubricLLM 0.0.0.9000, R 4.6.2, CPython 3.11.18, Anthropic SDK
2.3.0 and HTTPX2 2.16.0 on the saved-audit pin
`8596b51567ea76f78876ae1b2ecc0aacc2e4f831` and wheel SHA-256
`917cd22a03bffcf8e5278c186771fd22b6a0b81a308b443d304986398bdefa8c`.
