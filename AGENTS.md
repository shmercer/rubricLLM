# Contributor and Codex instructions

Read docs/specification.md, docs/roadmap.md, docs/documentation-release.md and the assigned issue before implementation. Also read docs/authoring-and-parity.md, docs/credentials.md and docs/orchestration.md. Product direction is approved; finalize concrete public names and serialization in R1. Inspect exact JudgmentLLM public CLI/data contracts and pinned installed backend; no guessed flags, private Python/SQLite interfaces or parallel provider implementations. Preserve scientific data and evidence semantics; no silent fallback or fabricated probabilities.

Use small independently reviewable PRs, focused local checks, testthat edition 3, Roxygen2, deterministic offline fixtures, generated README and Rd files, and user-facing documentation with every feature. Ordinary tests and docs never need Python, network, credentials, study data or paid calls; real installed backend integration is separately required for affected contracts, using synthetic offline fixtures. Use scoped mocks and temporary files; no test order reliance. Do not copy pairwiseLLM's heavy dependencies or legacy workflows unnecessarily. Use standard and extended CI as documented, not elaborate per-file coverage gates.

Work from ready project-board issues. Respect dependencies; parallelize independent slices without overlapping edits. One independent review, only material issues blocking. Record evidence, backend/version pin, limits and next action. Do not bypass branch protections, publish packages, or submit student data without appropriate separate authorization. Development agents need separate authorization for paid tests and secret access. Update NEWS and relevant docs; any material change to scope, data contracts or public API needs maintainer review. Backend defects belong in linked JudgmentLLM issues. Keep package API small and intuitive; required authoring and full supported rubric-scoring parity are not optional. Never implement a parallel Jinja renderer or provider registry. Markdown import/export is required. Coordinate backend gaps through linked JudgmentLLM issues and independently reviewed Python PRs.

R-facing credential setup follows docs/credentials.md; secrets travel only through scoped child environment or supported backend credential sources, never CLI arguments or persisted config. No actual keys in tests or review evidence.

Adopt [JudgmentLLM's public execution contract](https://github.com/shmercer/judgmentLLM/blob/main/docs/public-execution.md).
Explicit calls to supported public scoring, launch, submit and eligible
continuation functions express researcher intent using normal credentials.
Use backend capabilities across valid scientific configurations. Keep study
qualification and agent expenditure approval separate from public runtime.
Complete each supported workflow in public R and use installed public R calls
for researcher-facing live acceptance. Preserve offline inspection, scientific
validation, optional enforced limits, request identity and safe recovery.
Expose admitted experimental features through ordinary public configuration.
Pass optional native Batch queue capacity to the backend and preserve the
distinction between collect-only and operations that advance saved work.
