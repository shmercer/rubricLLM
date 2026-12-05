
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

draft <- rubric_template()
rubric <- edit_rubric(draft, function(table) {
  table$rubric_name <- "Writing"
  table$trait_name <- "Evidence"
  table$label <- c("Absent", "Present")
  table$numeric_value <- c(0, 3)
  table$descriptor <- c("No example is given.", "An example supports the claim.")
  table
})
csv <- tempfile(fileext = ".csv")
markdown <- tempfile(fileext = ".md")
write_rubric(rubric, csv)
write_rubric(read_rubric(csv), markdown)
summary(read_rubric(markdown))
```

    ##   trait_id   label numeric_value coding_kind
    ## 1  trait-1  Absent             0    explicit
    ## 2  trait-1 Present             3    explicit

``` r
unlink(c(csv, markdown))
```

The summary shows ordered categories, codes, and the rule used to assign
codes. Write a blank draft to CSV for spreadsheet editing or to Markdown
for a text editor, then use `read_rubric()` to validate the revision.
See [Creating and Editing
Rubrics](vignettes/creating-and-editing-rubrics.Rmd).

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
