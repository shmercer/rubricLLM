# Study integration in R

The [JudgmentLLM study qualification specification](https://github.com/shmercer/judgmentllm/blob/a4cef7bfd240debb5460bfe4df8a485ac556fe0d/docs/study-qualification.md)
is authoritative for the exact models, modes, study conditions, caching
dispositions and Gate B criteria. This page tracks the R acceptance work for
[R5-03 (#31)](https://github.com/shmercer/rubricLLM/issues/31) and
[R5-01 (#17)](https://github.com/shmercer/rubricLLM/issues/17) in the
[roadmap](roadmap.md). `rubricLLM` covers direct rubric scoring. The
comparative-judgment work uses `pairwiseLLM` separately as a read-only dependency
for this workstream. PyPI and CRAN publication are outside the study gate.

## Status and sequencing

- **Implemented offline authoring.** R can construct, inspect and edit rubrics,
  and read and write versioned Markdown, YAML/JSON, CSV/TSV and optional Excel.
- **Pending installed R acceptance (#31).** Verify the original study rubric
  and exact previews, lifecycle and exports through both installed packages.
  Accept the full [authoring and supported feature parity](authoring-and-parity.md)
  scope, including supported routes, controls and modes beyond the study matrix.
  Track gaps in backend support upstream.
- **Pending study qualification (#17).** Use the same frozen artifacts accepted
  under #31 for the bounded synthetic pilot and exact-mode live qualification.
  Reuse prior evidence where its scope matches. Record the remaining cells and
  evidence for the explicit Gate B go/no-go (R5-02). Required open cells hold the
  gate, and student data collection requires written Gate B approval.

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
