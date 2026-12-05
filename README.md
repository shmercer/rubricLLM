
# rubricLLM: Score written responses with LLMs

**Development planning skeleton — scoring is not implemented. Not on
CRAN.**

`rubricLLM` is a planned companion to
[pairwiseLLM](https://github.com/shmercer/pairwiseLLM) for direct
ordinal rubric scoring. It will use the standalone
[JudgmentLLM](https://github.com/shmercer/judgmentllm) backend for
provider execution and durable recovery.

## Author a rubric offline

``` r
library(rubricLLM)

trait <- rubric_trait("01", "Evidence", "", c(Absent = 0, Present = 3))
rubric <- rubric_spec("001", "Writing", list(trait), "Read the whole response.")
csv <- tempfile(fileext = ".csv")
markdown <- tempfile(fileext = ".md")
write_rubric(rubric, csv)
write_rubric(read_rubric(csv), markdown)
summary(read_rubric(markdown))
```

    ##   trait_id   label numeric_value coding_kind
    ## 1       01  Absent             0    explicit
    ## 2       01 Present             3    explicit

``` r
unlink(c(csv, markdown))
```

The summary shows ordered categories, codes, and the rule used to assign
codes. See [Creating and Editing
Rubrics](vignettes/creating-and-editing-rubrics.Rmd) for spreadsheet
layouts, native YAML/JSON and the Markdown grammar.

## Development plan

- [Package specification](docs/specification.md)
- [JudgmentLLM CLI compatibility contract](docs/backend-contract.md)
- [Milestones and project board](docs/roadmap.md)
- [Documentation and CRAN plan](docs/documentation-release.md)
- [Assessment authoring and backend feature
  parity](docs/authoring-and-parity.md)
- [Cross-repository orchestration](docs/orchestration.md)
- [Issue seed](docs/backlog.tsv)

No provider calls, credentials or installation of Python occur when
loading this skeleton. Do not use it to score research data yet.
