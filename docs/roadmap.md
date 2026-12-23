# Delivery roadmap and GitHub Projects operating model

## Public execution acceptance

Verify supported live, managed bulk-live, Batch and Decisions from the installed R package. A private backend candidate can establish functional readiness. Scientific study acceptance requires reviewed provider evidence through the installed public functions. [JudgmentLLM public execution contract](https://github.com/shmercer/judgmentLLM/blob/main/docs/public-execution.md)

Planning baseline: 2026-12-04. Estimates are conditional; acceptance gates override dates. Parent backend issue [JudgmentLLM #112](https://github.com/shmercer/judgmentllm/issues/112). This repo owns R implementation; backend issues remain on JudgmentLLM. Do not duplicate them.

| Milestone | Outcome | Dependencies | Indicative target |
|---|---|---|---|
| R0 — Repository and contract | Reviewed spec, board, package skeleton, CI and conventions | Maintainer approves spec; repository creation | Dec 4–8 |
| R1 — Offline MVP | Typed inputs, complete rubric/template authoring, Markdown/table import/export, typed controls, R credential setup, full offline preview and example data | R0, installed backend mock contract | Dec 11–18 |
| R2 — Live lifecycle | Live and bulk-live scoring, supported control parity, durable handle, status/resume/cancel, errors | R1, backend managed live contract | Dec 14–23 |
| R3 — Batch lifecycle | Native Batch submit/wait/collect/recovery, distinct mode semantics | R1/R2, backend offline fixtures; paid gate separately | Dec 18–Jan 8+ |
| R4 — Research outputs | Lossless audit, explicit analysis selection, score and probability tables, reproducible exports | R1 schemas; R2/R3 for integration | Dec 18–Jan 8+ |
| R5 — Research release | Actual installed R/CLI study pilot, backend qualification matrix, pinned release | Study-relevant authoring and controls, essential installed guides (#19), exact study qualification, installed R acceptance and maintainer Gate B approval | Jan 2027, conditional |
| R6 — CRAN candidate | Public-release documentation, portability, release archive and checks | R5-02 study acceptance, R5-03 broader parity, stable backend distribution | Jan–Feb 2027, conditional |
| R7 — CRAN submission | Maintainer-approved upload and response to review | R6 | External review; no guaranteed date |

R4 core output parsing can run concurrently with R2/R3 if frozen schema fixtures exist. Documentation and tests accompany every PR. Do not delay R1 for native Batch live activation; do not claim study readiness if any required route lacks evidence. The 32-item backlog includes seven approved authoring additions (#25–#31) and credential workflow (#35); the R1 authoring additions may extend the original prototype estimate, so dates are indicative only. R5 dates may move because native Batch/provider qualification and holiday capacity are uncertain. Study data collection begins only after explicit Gate B decision. CRAN release is not on the study critical path. A narrower CRAN path requires a separate maintainer decision recorded in an issue or PR that updates both the approved release scope and the tracked dependencies before that path is used.

## Study guides and public release work

[#19](https://github.com/shmercer/rubricLLM/issues/19) covers the essential
guides and help that researchers can open from the frozen R package. Verify
their offline examples, setup and compatibility guidance, saved run recovery
and analysis with the applicable installed backend. The fresh researcher
walkthrough (#89) and the R pilot (#17) inform acceptance for the study release
(#18). Coordinate the shared installation and artifact freeze with
[JudgmentLLM #222](https://github.com/shmercer/judgmentllm/issues/222).

Broader controls (#30) and general authoring and feature parity (#31) retain
their public-release scope. Local pkgdown builds can reuse the study guides
for navigation and link checks. Public site publication is tracked separately
from the study freeze and requires its own authorization. The CRAN path
retains its broader parity, archive and verification requirements. See the
[documentation and release plan](documentation-release.md).

## Project board

One GitHub Projects v2 board, proposed name **rubricLLM — Study and CRAN roadmap**, linked to the R repository. Include existing JudgmentLLM #112–#115 and #103 as cross-repo dependencies. Repo issues are authoritative work units; board is a view, not a second spec. Use milestone, Status (Backlog / Ready / In progress / In review / Blocked / Done), Priority (P0 / P1 / P2), Track (Foundation / R API / Execution / Results / Docs / Release / Backend), target date (optional; indicative), linked PRs and dependency issue references. Default board columns group by Status. Views: study critical path (P0, R0–R5), CRAN readiness (R6–R7), blocked dependencies, all items by milestone. Use labels for priority/track if custom fields are not yet created; avoid maintaining duplicate metadata manually.

Each issue has stable backlog key, deliverable, dependencies, acceptance tests, docs/CI impact and explicit exclusions. Work begins only when issue is Ready and dependencies accepted, except independent slices explicitly marked parallel. Dot records PR link and backend version, moves to review only with relevant tests and independent review, marks Done after merge and acceptance. Provider capability gaps go to JudgmentLLM and link back. Update blockers with owner/next action; no needless recurring planning. Do not close issue merely because a PR exists. No automatic publication, paid calls or protection bypass. One independent review per bounded PR and targeted remediation; use current JudgmentLLM standard/extended philosophy.

`backlog.tsv` is the issue seed, with stable IDs, milestones, tracks and dependency IDs. `setup-github.sh` (distributed outside repo) creates or populates issues/milestones and links them to a Project if authorized. For current scope and dependencies, use the live issues, including the updated #19 scope above. Script does not create implementation PRs or authorize merges. Configure views/status options and field values in Projects UI; verify permissions and exact created URLs before handoff.

## Definitions of done

- R0: package identity, spec/roadmap and actual repo/board, initial check workflow, maintainer-approved API direction. No claim of implemented scoring.
- R1: required rubric authoring including Markdown import/export, reusable editable prompt templates and exact backend previews; typed configuration inventory and drift detection; safe R credential configuration and child-process handoff (#35); ordinary R installation and offline functions without backend; pinned actual CLI mock round trip; clear diagnostics for missing executable/version; README first example real and tested.
- R2: supported provider control parity; score/status/resume/stop via versioned CLI, no duplicated provider execution, fresh processes and correct failures; synthetic installed integration with no key.
- R3: native Batch and managed bulk-live distinct; accepted original job, partial collection, explicit retry/cancel/recovery; all applicable synthetic fixtures; backend live acceptance separately tracked.
- R4: audit and analysis outputs preserve exact IDs/categories/codes/probabilities/attempts/provenance and once-per-physical usage; no implied success or silent attempt selection.
- R5: Follow the [R study integration acceptance criteria](study-integration.md) for R5-01 (#17) and R5-02 (#18). The pilot and Gate B require the applicable study controls and installed R acceptance on the frozen rubricLLM and JudgmentLLM artifacts. Early offline diagnostics can inform the pilot during dependency-ready work. R5-02 records the maintainer's explicit study go/no-go. Advance broader authoring and supported feature parity (R5-03, #31) alongside the study work for general package and release readiness.
- R6: public-release docs, help, local site review and archive complete; all ordinary checks pass without backend; supported backend tested separately; release checklist and reviewer evidence ready.
- R7: maintainer authorizes exact artifact and confirms submission; feedback handled; CRAN availability only claimed after acceptance.

## Cross-repository orchestration

Keep one Dot supervisor and two separately tracked development workstreams (JudgmentLLM Python; rubricLLM R), with independent worktrees, sessions, test environments, queues and issue ownership. See [orchestration](orchestration.md). Add #25–#31 and #35 to the existing project board and reconcile dependencies; no duplicate board or issues.
