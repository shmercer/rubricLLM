
# rubricLLM: Score written responses with LLMs

**Development package. Provider execution is planned.**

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

## Prepare scoring controls offline

Use `scoring_spec()` and `scoring_json()` to prepare a JudgmentLLM V3
generative or V4 Decisions configuration. `scoring_coverage()` shows the
pinned field mapping and verification status. See the [scoring controls
guide](docs/scoring-controls.md) for examples and offline backend
validation.

## Inspect scoring results offline

``` r
path <- system.file("extdata", "rubric-results-r.csv", package = "rubricLLM")
results <- read_rubric_results(path)
choice <- data.frame(run_id = "synthetic-run", task_id = "rubric-task-002",
                     attempt_id = "attempt-1")
scores <- as_score_table(results, attempt_ids = choice)
scores[c("item_id", "trait_id", "attempt_id", "category_label",
         "modal_category_label", "expected_value")]
```

    ##   item_id     trait_id attempt_id category_label modal_category_label
    ## 1     001 organization  attempt-1     Proficient                 <NA>
    ## 2     001     evidence  attempt-1              2                    3
    ##   expected_value
    ## 1             NA
    ## 2           6.05

``` r
as_score_table(results, "wide", "expected_value", attempt_ids = choice)
```

    ##          run_id item_id trait_organization trait_evidence
    ## 1 synthetic-run     001                 NA           6.05

``` r
probabilities <- as_probability_table(results, attempt_ids = choice)
probabilities[probabilities$trait_id == "evidence",
              c("level_order", "label", "numeric_value", "probability")]
```

    ##   level_order label numeric_value probability
    ## 5           1     1             1        0.10
    ## 6           2     2             3        0.25
    ## 7           3     3             8        0.65

The bundled JudgmentLLM fixture contains three synthetic attempts for
response `001`. The Evidence task has two complete attempts, so the
analysis needs an explicit choice. The chosen attempt selected category
`2`, had modal category `3`, and reported an expected score of `6.05` on
codes `1`, `3`, and `8`. Organization has a categorical score, so its
expected score is `NA`. Use `attr(scores, "attempts")` for every
imported attempt’s audit links and selection flag, and
`attr(scores, "attempt_counts")` for counts per task. Unsuccessful
attempts remain visible in the long tables.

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

Package loading and the examples above work without provider calls,
credentials, or a Python installation.
