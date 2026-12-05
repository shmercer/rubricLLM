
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

## Inspect scoring results offline

``` r
path <- system.file("extdata", "rubric-results-r.csv", package = "rubricLLM")
scores <- read_rubric_results(path)$results
scores[c("item_id", "trait_id", "attempt_id", "category_label",
         "modal_category_label", "primary_score", "primary_score_kind")]
```

    ##   item_id     trait_id attempt_id category_label modal_category_label
    ## 1     001 organization  attempt-1     Proficient                 <NA>
    ## 2     001     evidence  attempt-1              2                    3
    ## 3     001     evidence  attempt-2              3                 <NA>
    ##   primary_score primary_score_kind
    ## 1          2.00      category_code
    ## 2          6.05           expected
    ## 3          8.00      category_code

``` r
p <- scores$probabilities[[2L]]
data.frame(category = names(p), probability = unname(p))
```

    ##   category probability
    ## 1        1        0.10
    ## 2        2        0.25
    ## 3        3        0.65

The bundled JudgmentLLM fixture contains three synthetic attempts for
response `001`. One Evidence attempt selected category `2`, had modal
category `3`, and reported a mapped expected score of `6.05` on codes
`1`, `3`, and `8`. Its provider-reported index expectation is `1.55`.
Both categorical attempts have `NULL` probability vectors.

For your own export, supply the JSONL or CSV path to
`read_rubric_results()`. Pass a saved
`judgmentllm results export --json` envelope as `export` to verify the
artifact and retain the backend’s completeness flag. Use
`read_rubric_audit()` to inspect a version 1 Decisions or native Batch
provenance manifest and its physical request evidence.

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
