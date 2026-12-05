# rubricLLM 0.0.0.9000

## Package scaffold

* Add an installable R package skeleton with package help and an MIT license.
  Scoring, live provider support, and integration with the JudgmentLLM backend
  are not implemented.

## Offline checks

* Add a smoke test that verifies the package loads without a backend, and
  configure R package checks for Linux and macOS.

## Repository guidance

* Document the proposed package scope, development milestones, and release
  checks so contributors can follow the plan.
* Document the pinned JudgmentLLM CLI, export formats, and compatibility limits.
* Document the R acceptance criteria for study integration and link them from
  the roadmap.

## Offline assessment objects

* Construct and inspect response data, ordinal rubrics with per-trait numeric
  codes, and optional reference examples with explicit trait selections.
* Resolve implicit decimal category codes at double precision, including
  detecting distinct labels that round to the same code.

## Rubric tables and files

* Convert rubrics to lossless long tables or one-row-per-trait wide tables,
  with explicit order, codes and guidance.
* Read and write CSV, TSV, optional Excel, native JudgmentLLM YAML/JSON,
  and version 1 rubric Markdown entirely in R.
* Match the pinned JudgmentLLM category strings for floating-point labels,
  preserve overlapping Excel escape-like text, and enforce YAML escape and
  syntax restrictions at import.

## Editable rubrics

* Start a blank holistic or analytic rubric with `rubric_template()`, then
  edit it as a table, spreadsheet, or Markdown file.
* Edit and validate a rubric copy with `edit_rubric()` in a script or in R's
  configured file editor. Use `write_rubric()` to save a revision explicitly.
* Add, update, remove, and subset traits by ID while preserving the order
  and category codes of retained traits. Inspect the rubric with `print()`
  and `summary()`.
