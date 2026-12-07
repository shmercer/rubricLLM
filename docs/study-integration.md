# Study integration in R

The [JudgmentLLM study qualification specification](https://github.com/shmercer/judgmentllm/blob/a4cef7bfd240debb5460bfe4df8a485ac556fe0d/docs/study-qualification.md)
is authoritative for the exact models, modes, study conditions, caching
dispositions and Gate B criteria. This page tracks study acceptance for
[R5-01 (#17)](https://github.com/shmercer/rubricLLM/issues/17) and
[R5-02 (#18)](https://github.com/shmercer/rubricLLM/issues/18) in the
[roadmap](roadmap.md). `rubricLLM` covers direct rubric scoring. The
comparative-judgment work uses `pairwiseLLM` separately as a read-only dependency
for this workstream. PyPI and CRAN publication are outside the study gate.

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

## Installed R acceptance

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
