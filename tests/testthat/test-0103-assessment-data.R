test_that("response objects preserve exact IDs, writing, and local columns", {
  writing <- c("  caf\u00e9\r\n  second line\t", "", " \t\n")
  source <- data.frame(note = 3:1, entry = c("007", "7", "A B"), writing = writing)
  responses <- rubricLLM::rubric_responses(source, id = "entry", text = "writing")

  expect_s3_class(responses, "rubric_responses")
  expect_identical(names(responses), c("ID", "text", "note"))
  expect_identical(responses$ID, source$entry)
  expect_identical(responses$text, writing)
  expect_identical(responses$note, source$note)
  expect_identical(summary(responses),
                   c(responses = 3L, empty_text = 1L, metadata_columns = 1L))
  expect_output(print(responses), "<rubric_responses>")
  expect_false(any(grepl("second line", capture.output(print(responses)))))
})

test_that("invalid response data is rejected without coercion or trimming", {
  responses <- rubricLLM::rubric_responses
  expect_error(responses(data.frame(ID = 7L, text = "x")), "character vector")
  expect_error(responses(data.frame(ID = factor("007"), text = "x")), "character vector")
  expect_error(responses(data.frame(ID = "1", text = NA_character_)), "text.*position 1")

  for (id in c(NA_character_, "", "x ", "\u00a0x", "x\u2028", "x\ty")) {
    expect_error(responses(data.frame(ID = c("1", id), text = "x")), "ID.*position 2")
  }
  expect_error(responses(data.frame(ID = c("007", "007"), text = "x")),
               "ID.*unique.*position 2")
  expect_error(responses(data.frame(ID = "007", text = "x"), id = "text"),
               "distinct columns")
  expect_error(responses(data.frame(key = "007", ID = "7", text = "x"), id = "key"),
               "collide")
})

test_that("rubrics preserve traits, exact category labels, and nonuniform codes", {
  descriptor <- "  caf\u00e9\r\n\tEvidence.  "
  quality <- rubricLLM::rubric_trait("02", " Qualit\u00e9 ", " trait guidance\n", list(
    rubricLLM::rubric_level("  D\u00e9but  ", descriptor, numeric_value = 0),
    rubricLLM::rubric_level("Developing", numeric_value = 2),
    rubricLLM::rubric_level("Advanced", numeric_value = 7)
  ))
  organization <- rubricLLM::rubric_trait("01", "Organization", "", c(Loose = -1, Clear = 4))
  rubric <- rubricLLM::rubric_spec("001", "Writing", list(quality, organization),
                                  description = " Shared guidance\n")

  expect_s3_class(rubric, "rubric_spec")
  expect_identical(rubric$rubric_id, "001")
  expect_identical(rubric$description, " Shared guidance\n")
  expect_identical(rubric$traits[[1]]$name, " Qualit\u00e9 ")
  expect_identical(rubric$traits[[1]]$description, " trait guidance\n")
  expect_identical(rubric$traits[[1]]$levels[[1]]$description, descriptor)
  mapping <- summary(rubric)
  expect_identical(mapping$trait_id, c("02", "02", "02", "01", "01"))
  expect_identical(mapping$label, c("  D\u00e9but  ", "Developing", "Advanced", "Loose", "Clear"))
  expect_identical(mapping$numeric_value, c(0, 2, 7, -1, 4))
  expect_identical(mapping$coding_kind, rep("explicit", 5))
  expect_output(print(rubric), "<rubric_spec 001>")
})

test_that("implicit coding follows numeric labels or zero-based indices", {
  level <- rubricLLM::rubric_level
  trait <- rubricLLM::rubric_trait
  expect_identical(level("01"), level("01", description = "", numeric_value = NULL))
  expect_false(identical(level("01"), level("01", numeric_value = 0)))
  expect_error(level("01", description = NULL), "character string")
  expect_error(level("01", numeric_value = FALSE), "finite number")
  expect_error(level("01", numeric_value = Inf), "finite number")
  expect_error(level("\u00a0\t"), "nonblank")

  numeric <- trait("01", "", "", list(level("01"), level(" \u0663.5\t"), level("1_0e0")))
  textual <- trait("02", "", "", list(level("Low"), level("High")))
  expect_warning(mixed <- trait("03", "", "", list(level("05"), level("High"))),
                 "zero-based indices")
  expect_silent(aligned <- trait("04", "", "", list(level("00"), level("High"))))
  rubric <- rubricLLM::rubric_spec("001", "", list(numeric, textual, mixed, aligned))
  expect_identical(summary(rubric)$numeric_value, c(1, 3.5, 10, 0, 1, 0, 1, 0, 1))
  expect_identical(summary(rubric)$coding_kind, c(rep("numeric", 3), rep("indices", 6)))
  expect_identical(summary(rubric)$label[1:3], c("01", " \u0663.5\t", "1_0e0"))

  expect_error(trait("1", "", "", list(level("A"))), "at least 2")
  expect_error(trait("1", "", "", list(level("A"), level("A"))), "label.*unique")
  expect_error(trait("1", "", "", list(level("A", numeric_value = 0), level("B"))),
               "every level or for none")
  expect_error(trait("1", "", "", c(A = 4, B = -1)), "strictly increasing")
  expect_error(trait("1", "", "", list(level("1"), level("1.0"))), "strictly increasing")
  expect_error(trait("1", "", "", list(level("2"), level("1"))), "strictly increasing")
  expect_error(trait("1", "", "", list(level("1e999"), level("B"))), "must be finite")
  expect_error(trait("1", "", "", list(level("-Infinity"), level("B"))), "must be finite")
  expect_error(rubricLLM::rubric_spec("001", "", list(numeric, numeric)),
               "trait_id.*unique")
  expect_error(rubricLLM::rubric_spec(1, "", list(numeric)), "character string")
})

test_that("implicit decimal codes distinguish adjacent doubles and reject duplicates", {
  make_trait <- function(labels) {
    rubricLLM::rubric_trait("01", "", "", lapply(labels, rubricLLM::rubric_level))
  }
  expect_error(make_trait(c("1.56885437872382838", "1.5688543787238285")),
               "strictly increasing")

  labels <- c(" \t+00\u0661.5_688543787238282e+00\u00a0", "1.56885437872382838")
  rubric <- rubricLLM::rubric_spec("001", "", list(make_trait(labels)))
  mapping <- summary(rubric)
  expect_identical(mapping$numeric_value, c(0x1.91a070c8ce244p0, 0x1.91a070c8ce245p0))
  expect_identical(mapping$label, labels)
})

test_that("exemplars preserve independent annotations and explicit selection order", {
  rubric <- rubricLLM::rubric_spec("001", "Writing", list(
    rubricLLM::rubric_trait("01", "Clarity", "", c(Low = 0, "  Haut  " = 7)),
    rubricLLM::rubric_trait("02", "Organization", "", c(Loose = 0, Clear = 3))
  ))
  score <- rubricLLM::rubric_exemplar("007", "  Anchor\r\n\t",
                                     scores = c("01" = "  Haut  "))
  rationale <- rubricLLM::rubric_exemplar("7", "Another", rationales = c("01" = " \u00e9\n "))
  text <- rubricLLM::rubric_exemplar("008", "")
  selection <- list("02" = character(), "01" = c("008", "7", "007"))
  examples <- rubricLLM::rubric_exemplars(list(score, rationale, text), rubric,
                                        exemplar_ids_by_trait = selection)
  expect_s3_class(examples, "rubric_exemplars")
  expect_identical(examples$exemplars, list(score, rationale, text))
  expect_identical(examples$exemplar_ids_by_trait, selection)
  expect_identical(examples$exemplars[[1]]$text, "  Anchor\r\n\t")
  expect_identical(summary(examples)$scores, c(1L, 0L, 0L))
  expect_identical(summary(examples)$rationales, c(0L, 1L, 0L))
  expect_false(any(grepl("Anchor", capture.output(print(examples)))))

  expect_identical(rubricLLM::rubric_exemplars(rubric = rubric)$exemplars, list())
  expect_identical(rubricLLM::rubric_exemplars(rubric = rubric),
                   rubricLLM::rubric_exemplars(rubric = rubric, exemplar_ids_by_trait = list()))
  unscoped <- rubricLLM::rubric_exemplars(list(score), rubric)
  scoped <- rubricLLM::rubric_exemplars(list(score), rubric,
                                         exemplar_ids_by_trait = list("01" = character(),
                                                                      "02" = character()))
  expect_identical(unscoped$exemplar_ids_by_trait, list())
  expect_length(scoped$exemplar_ids_by_trait, 2)
  expect_identical(rubricLLM::rubric_exemplar("008", "", scores = character()), text)
})

test_that("exemplar validation rejects ambiguous or incompatible records and scope", {
  exemplar <- rubricLLM::rubric_exemplar
  exemplars <- rubricLLM::rubric_exemplars
  trait <- rubricLLM::rubric_trait
  rubric <- rubricLLM::rubric_spec("001", "", list(
    trait("01", "", "", c(Low = 0, High = 7)), trait("02", "", "", c(Low = 0, High = 7))
  ))
  example <- exemplar("007", "A", rationales = c("01" = ""))
  target <- rubricLLM::rubric_responses(data.frame(ID = "007", text = "A"))
  expect_error(exemplars(list(example, example), rubric), "exemplar_id.*unique")
  expect_error(exemplars(list(example), rubric, target), "overlap")
  expect_error(exemplar("7", "A", scores = NULL), "character vector")
  expect_error(exemplar("7", "A", scores = c("01" = "High", "01" = "Low")), "unique")
  expect_error(exemplars(list(exemplar("7", "A", scores = c("01" = "7"))), rubric),
               "unknown category label")
  expect_error(exemplars(list(exemplar("7", "A", rationales = c("1" = "B"))), rubric),
               "unknown trait ID")

  select <- function(x) exemplars(list(example), rubric, exemplar_ids_by_trait = x)
  expect_error(select(NULL), "named list")
  expect_error(select(list("01" = "007")), "cover")
  expect_error(select(list("01" = "7", "02" = character())), "unknown exemplar ID")
  expect_error(select(list("01" = c("007", "007"), "02" = character())), "unique")
  expect_error(select(list("01" = character(), "02" = "007")), "only for another trait")
  expect_error(select(list("01" = "007", "02" = NULL)), "character vector")
})
