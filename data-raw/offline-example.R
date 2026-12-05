library(rubricLLM)

# Generate the README inputs using the public R API. Run from the repo root.
extdata <- file.path("inst", "extdata")

organization <- rubric_trait("organization", "Organization",
  "Consider how the explanation is ordered.",
  list(
    rubric_level("Beginning", "Lists ideas without a clear order.", 0),
    rubric_level("Developing", "Presents a claim and some related ideas.", 1),
    rubric_level("Proficient", "Connects the claim and reasons in a logical order.", 2),
    rubric_level("Advanced", "Uses transitions to clarify how each reason supports the claim.", 3)
  )
)
evidence <- rubric_trait("evidence", "Evidence",
  "Consider how observations support the explanation.",
  list(
    rubric_level("1", "Makes a claim without an observation.", 1),
    rubric_level("2", "Gives a relevant observation.\nThe link to the claim is implicit.", 3),
    rubric_level("3", "Explains how relevant observations support the claim.", 8)
  )
)
rubric <- rubric_spec("001", "Explaining a schoolyard observation",
  list(organization, evidence), "Read the whole response before applying either trait."
)
write_rubric(rubric, file.path(extdata, "example-rubric.csv"), overwrite = TRUE)
write_rubric(rubric, file.path(extdata, "example-rubric.md"), overwrite = TRUE)

responses <- data.frame(
  ID = c("001", "002"),
  text = c(
    "The shaded part of the schoolyard dried more slowly.\nAt lunch the puddle under the tree was still there.",
    "More plants grew along the fence. The ground there stayed damp."
  )
)
csv <- file(file.path(extdata, "example-responses.csv"), open = "wb")
tryCatch(utils::write.csv(responses, csv, row.names = FALSE),
         finally = close(csv))
