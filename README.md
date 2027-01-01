
<!-- Generated from README.Rmd. See docs/documentation-release.md for the render command. -->

# rubricLLM: Score written responses with LLMs

Use `rubricLLM` to score written responses against your rubric, check
which scores came back, and prepare the results for analysis. The
package is in development.

## Install and get started

Use R 4.4 or later. The matching R packages and platform downloads will
be specified with the coordinated release candidate. If you have a
compatible package build, follow [Backend
Setup](vignettes/backend-setup.Rmd) to install the shared JudgmentLLM
backend. The standalone example below works with the R package alone.

## Try the offline example

With the development package installed in R 4.4 or later, try the
bundled schoolyard writing example. It uses synthetic responses, a
two-trait rubric, and saved synthetic scores. It runs without Python, a
provider key or a network connection. See the [example data sources and
licenses](https://github.com/shmercer/rubricLLM/blob/main/inst/extdata/README.md).

``` r
library(rubricLLM)

example_file <- function(name) {
  system.file("extdata", name, package = "rubricLLM", mustWork = TRUE)
}
responses <- rubric_responses(read.csv(
  example_file("example-responses.csv"), colClasses = "character",
  fileEncoding = "UTF-8"
))
responses$ID
```

    ## [1] "001" "002"

``` r
from_csv <- read_rubric(example_file("example-rubric.csv"))
from_md <- read_rubric(example_file("example-rubric.md"))
summary(from_csv)
```

    ##       trait_id      label numeric_value coding_kind
    ## 1 organization  Beginning             0    explicit
    ## 2 organization Developing             1    explicit
    ## 3 organization Proficient             2    explicit
    ## 4 organization   Advanced             3    explicit
    ## 5     evidence          1             1    explicit
    ## 6     evidence          2             3    explicit
    ## 7     evidence          3             8    explicit

The response IDs are `001` and `002`. Reading the CSV columns as
character keeps their leading zeros. The rubric summary lists the
ordered Organization and Evidence levels. For Evidence, the labels `1`,
`2`, and `3` map to the explicitly supplied codes `1`, `3`, and `8`.

``` r
csv <- tempfile(fileext = ".csv")
markdown <- tempfile(fileext = ".md")
write_rubric(from_csv, markdown)
write_rubric(from_md, csv)
round_trips <- c(
  bundled_inputs_agree = identical(from_csv, from_md),
  csv_to_markdown = identical(read_rubric(markdown), from_csv),
  markdown_to_csv = identical(read_rubric(csv), from_md)
)
unlink(c(csv, markdown))
data.frame(check = names(round_trips), identical = unname(round_trips))
```

    ##                  check identical
    ## 1 bundled_inputs_agree      TRUE
    ## 2      csv_to_markdown      TRUE
    ## 3      markdown_to_csv      TRUE

All three checks return `TRUE`. Both file formats preserve the complete
rubric, including category order, numeric codes, and multiline
descriptors. Open the CSV in a spreadsheet application or edit the
Markdown in a text editor, then import the revised file with
`read_rubric()`. See [Creating and Editing
Rubrics](https://github.com/shmercer/rubricLLM/blob/main/vignettes/creating-and-editing-rubrics.Rmd)
for spreadsheet editing, optional Excel support, and the Markdown
format.

## Inspect scoring results offline

``` r
results <- read_rubric_results(example_file("rubric-results-r.csv"))
rows <- results$results
# Use the bundled Evidence attempt that includes probabilities.
choice <- rows[rows$trait_id == "evidence" & !is.na(rows$expected_value),
               c("run_id", "task_id", "attempt_id")]
scores <- as_score_table(results, attempt_ids = choice)
scores[c("item_id", "trait_id", "category_label",
         "modal_category_label", "expected_value")]
```

    ##   item_id     trait_id category_label modal_category_label expected_value
    ## 1     001 organization     Proficient                 <NA>             NA
    ## 2     001     evidence              2                    3           6.05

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

The saved JudgmentLLM fixture illustrates three synthetic attempts for
response ID `001`. The example reads these precomputed records without
submitting either sample response for scoring. The Evidence task has two
complete attempts, so the example chooses the one with probabilities to
show how expected scores work. For your study, record the attempt
choices specified by your analysis plan. The chosen synthetic attempt
selected category `2` (code `3`). Category `3` has the highest
probability, and the weighted mean of codes `1`, `3`, and `8` is `6.05`.
Organization has a categorical score, so its expected score is `NA`. Use
`attr(scores, "attempts")` for every imported attempt’s audit links and
selection flag, and `attr(scores, "attempt_counts")` for counts per
task. Unsuccessful attempts remain visible in the long tables.

## Score your own responses

Follow [Score your own responses](vignettes/researcher-scoring.Rmd) for
one pilot. Prepare a rubric, preview the actual request, then save and
reopen the run. Open [Results and
reproducibility](vignettes/results-and-reproducibility.Rmd) to interpret
scores and report coverage.

| I want to                                        | Guide                                                                                                                |
|--------------------------------------------------|----------------------------------------------------------------------------------------------------------------------|
| Prepare editable rubrics and reference responses | [Rubrics](vignettes/creating-and-editing-rubrics.Rmd) · [Exemplars](vignettes/reference-examples-and-exemplars.Rmd)  |
| Set a model and preview a prompt                 | [Providers](vignettes/model-compatibility.Rmd) · [Prompts and previews](vignettes/prompt-templates-and-previews.Rmd) |
| Send a larger set of responses                   | [Live and bulk-live](vignettes/live-and-bulk-scoring.Rmd) · [Provider Batch](vignettes/batch-workflows.Rmd)          |
| Use a typed score question                       | [Native Score](vignettes/native-decisions.Rmd)                                                                       |

Before sending writing or exemplars, check that your provider may
receive them. Starting or submitting a run can incur charges. Keep run
folders private and reopen the same saved run after interruption.

The shared backend also serves
[pairwiseLLM](https://github.com/shmercer/pairwiseLLM). In R, use
`vignette(package = "rubricLLM")` for installed guides and
`help(package = "rubricLLM")` for functions. See the [developer
documentation](docs/researcher-documentation.md) for compatibility.
