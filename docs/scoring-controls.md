# Offline scoring controls

Construct a typed rubric RunSpec with `scoring_spec()` and export JudgmentLLM
JSON with `scoring_json()`. Both work in R without Python or credentials.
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

Write the JSON in the directory against which relative input, rubric, template,
exemplar and output paths should resolve. Use an existing native rubric document
or pass a `rubric_spec()` object to inline it. For the pinned installed CLI,
`judgmentllm validate --config scoring.json --json` checks the local sources and
the selected route, model and controls. `plan` reports logical tasks and physical
requests. Keep any backend capability warnings with the evidence for the plan.

## V3 generative scoring and V4 Decisions

- V3 uses generative trait grouping. Give `groups` as an ordered list of trait
  ID vectors with `grouping = "grouped"`. JudgmentLLM checks partition and
  request limits. `prompt_spec(structured_output = "text")` requests text.
  Auto and native output require a `native_mechanism`. The backend determines
  admission and the selected transport.
- Set `schema_version = 4` for Decisions. An omitted `request_grouping`
  selects one question per request. Use
  `execution_spec(request_grouping = list(mode = "auto", max_questions_per_request = 2))`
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
and wait/retry controls belong to the CLI operation.

## Coverage and remaining contracts

`scoring_coverage()` exposes field and operation status, the R mapping, the
verified pin, and the scope of the offline evidence. A supported row means R
can express the field. Route eligibility, provider acceptance and study
qualification require their own evidence. Native Batch operation support varies
by manifest and route. The accepted native Batch lifecycle witness uses V2 mock.

The [#29 work item](https://github.com/shmercer/rubricLLM/issues/29) tracks
these missing public interfaces for follow-up in JudgmentLLM:

- A versioned CLI export for schemas and capabilities, including
  omission/default rules and route/model/mode admission with qualification
  provenance. The installed CLI has no schema command. The public library
  model schemas provide field and enum drift evidence.
- Machine-readable template listings and preview metadata for requested and
  resolved settings, transport and group membership. `templates list` has
  no JSON option, and Gemini Batch preview is unavailable at the pin.
- Route- and manifest-specific Batch readiness and reasons for each lifecycle
  operation, with an explicit distinction between local intent and observed
  remote acceptance.

Typed config import, R preview/execution and lifecycle wrappers remain follow-up
work. This slice covers new V3 and V4 rubric configurations.

## Recheck a backend pin

In a credential-free, network-isolated development environment, use the
reviewed wheel installation and the local wheel file.
```sh
/path/to/venv/bin/python -IB scripts/check-scoring-contract.py /path/to/reviewed.whl
Rscript --vanilla scripts/check-scoring-config.R /path/to/venv/bin/judgmentllm
```

The first command checks the wheel SHA-256 and compares installed package
files with the artifact before loading its public models and CLI entry point.
It compares field paths with the coverage map and checks schema and CLI help
fingerprints for drift. The CLI check uses fixed rendering settings regardless
of the caller's terminal width. Review changes to fields, enum values and
defaults before updating the snapshots. The second
command checks R-generated synthetic configurations through offline CLI
validation and planning. It exercises V3 fixed group order, V4 packed
questions with explicit exemplar selections, and a backend admission error.
