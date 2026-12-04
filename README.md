# rubricLLM: Score written responses with LLMs

**Development planning skeleton — scoring is not implemented. Not on CRAN.**

`rubricLLM` is a planned companion to [pairwiseLLM](https://github.com/shmercer/pairwiseLLM) for direct ordinal rubric scoring. It will use the standalone [JudgmentLLM](https://github.com/shmercer/judgmentllm) backend for provider execution and durable recovery.

## Development plan

- [Package specification](docs/specification.md)
- [JudgmentLLM CLI compatibility contract](docs/backend-contract.md)
- [Milestones and project board](docs/roadmap.md)
- [Documentation and CRAN plan](docs/documentation-release.md)
- [Assessment authoring and backend feature parity](docs/authoring-and-parity.md)
- [Cross-repository orchestration](docs/orchestration.md)
- [Issue seed](docs/backlog.tsv)

No provider calls, credentials or installation of Python occur when loading this skeleton. Do not use it to score research data yet.
