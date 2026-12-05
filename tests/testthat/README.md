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
