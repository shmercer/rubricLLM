test_that("blank templates work as rubrics, tables and editable files", {
  blank <- rubric_template()
  expect_s3_class(blank, "rubric_spec")
  expect_output(print(blank), '"Rubric name" \\(1 trait, 2 categories\\)')
  capture.output(printed <- withVisible(print(blank)))
  expect_identical(printed, list(value = blank, visible = FALSE))
  blank <- rubric_template(3, c(3, 2, 4))
  wide <- as_rubric_table(blank, "wide")
  long <- as_rubric_table(blank)
  expect_identical(wide$trait_id, paste0("trait-", 1:3))
  expect_identical(long$level_order, c(1:3, 1:2, 1:4))
  expect_true(all(long$rubric_description == "" & long$trait_description == "" &
                    long$descriptor == "" & is.na(long$numeric_value)))
  expect_identical(summary(blank), data.frame(
    trait_id = rep(wide$trait_id, c(3, 2, 4)), label = long$label,
    numeric_value = c(0, 1, 2, 0, 1, 0, 1, 2, 3), coding_kind = "indices"
  ))
  expect_identical(rubric_from_data_frame(wide, "wide"), blank)
  expect_identical(rubric_from_data_frame(long), blank)
  for (ext in c(".csv", ".tsv", ".md")) {
    path <- withr::local_tempfile(fileext = ext)
    expect_false(file.exists(path))
    write_rubric(blank, path)
    expect_identical(read_rubric(path), blank)
  }
  expect_equal(nrow(as_rubric_table(rubric_template(2, 3))), 6)
  expect_error(rubric_template(0), "n_traits.*positive whole number")
  expect_error(rubric_template(NA_real_), "n_traits.*positive whole number")
  expect_error(rubric_template(2, 1), "n_levels.*at least two")
  expect_error(rubric_template(2, c(2, 2, 2)), "n_levels.*per trait")
  expect_error(rubric_template(2, c(3, 2.5)), "n_levels.*whole number")
})

test_that("scripted edits validate a returned table and persist only on explicit write", {
  original <- rubric_template(2, c(3, 2))
  source <- withr::local_tempfile(fileext = ".tsv")
  revised <- withr::local_tempfile(fileext = ".md")
  write_rubric(original, source)
  original_bytes <- readBin(source, "raw", file.size(source))
  result <- edit_rubric(read_rubric(source), function(table) {
    table$rubric_id <- "001"
    table$rubric_description <- " Réviser\n\tla réponse.\n"
    table$trait_name[1] <- "Evidence"
    table$numeric_value_1[1] <- -3
    table$numeric_value_2[1] <- 0
    table$numeric_value_3[1] <- 7
    table$descriptor_2[1] <- "  An example.\n~~~\n# Note\n"
    table[2:1, ]
  }, layout = "wide")
  expect_identical(summary(result)$numeric_value, c(-3, 0, 7, 0, 1))
  expect_identical(result$rubric_id, "001")
  expect_identical(result$traits[[1]]$levels[[2]]$description, "  An example.\n~~~\n# Note\n")
  expect_identical(result$traits[[2]], original$traits[[2]])
  expect_identical(edit_rubric(result, identity), result)
  expect_identical(edit_rubric(result, function(table) NULL), result)
  expect_error(edit_rubric(result, function(table) table[-1, ]), "consecutive")
  expect_error(edit_rubric(result, function(table) "invalid"), "rubric table")
  expect_error(edit_rubric(result, "invalid"), "edit.*function or NULL")
  expect_error(edit_rubric(result, layout = "wide"), "layout.*table edit function")
  expect_false(file.exists(revised))
  expect_error(write_rubric(result, source), "overwrite = TRUE")
  expect_identical(readBin(source, "raw", file.size(source)), original_bytes)
  write_rubric(result, revised)
  expect_identical(read_rubric(revised), result)
  write_rubric(original, revised, overwrite = TRUE)
  expect_identical(read_rubric(revised), original)
})

test_that("noninteractive editing never opens an editor", {
  local_mocked_bindings(rubric_interactive = function() FALSE)
  withr::local_options(list(editor = function(...) stop("Unexpected editor launch")))
  expect_error(edit_rubric(rubric_template()), "requires an interactive R session")
  expect_s3_class(edit_rubric(rubric_template(), identity), "rubric_spec")
})

test_that("file editor validates the edited copy and cleans up temporary files", {
  local_mocked_bindings(rubric_interactive = function() TRUE)
  original <- rubric_template()
  expected <- edit_rubric(original, function(table) {
    table$trait_description <- "Read every word.\n"
    table
  })
  edited_file <- NULL
  withr::local_options(list(editor = function(file, title) {
    edited_file <<- file
    expect_identical(read_rubric(file), original)
    write_rubric(expected, file, overwrite = TRUE)
    file.create(paste0(file, "~"))
    invisible(NULL)
  }))
  expect_identical(edit_rubric(original), expected)
  expect_false(dir.exists(dirname(edited_file)))

  withr::local_options(list(editor = function(file, title) {
    edited_file <<- file
    writeLines("invalid Markdown", file)
  }))
  expect_error(edit_rubric(original), "Markdown line")
  expect_false(dir.exists(dirname(edited_file)))
})

test_that("closing or canceling the file editor returns the original rubric", {
  local_mocked_bindings(rubric_interactive = function() TRUE)
  rubric <- rubric_template()
  for (editor in list(
    function(file, title) NULL,
    function(file, title) unlink(file),
    function(file, title) {
      writeLines("discarded changes", file)
      FALSE
    }
  )) {
    withr::with_options(list(editor = editor), expect_identical(edit_rubric(rubric), rubric))
  }
})

test_that("trait operations preserve order, codes and exact guidance on a study-shaped rubric", {
  # A synthetic 12-trait analytic rubric with both shared and distinct scales.
  rubric <- edit_rubric(rubric_template(12, c(rep(4, 10), 3, 2)), function(table) {
    table$rubric_description <- "  Read all.\n\n"
    table$trait_id <- sprintf("%02d", 13L - table$trait_order)
    table$trait_description <- paste0("Trait ", table$trait_id, "\n  Guidance")
    table$descriptor <- paste0("Détail ", table$level_order, "\n")
    common <- table$trait_order <= 10
    table$numeric_value[common] <- c(-2, 0, 2, 7)[table$level_order[common]]
    numeric <- table$trait_order == 11
    table$label[numeric] <- c("-2", "0.0", "9")[table$level_order[numeric]]
    table$source_label[numeric] <- table$label[numeric]
    table
  })
  mapping <- summary(rubric)
  expect_identical(mapping$numeric_value, c(rep(c(-2, 0, 2, 7), 10), -2, 0, 9, 0, 1))
  expect_identical(mapping$coding_kind, c(rep("explicit", 40), rep("numeric", 3), rep("indices", 2)))
  expect_output(print(rubric), "12 traits, 45 categories")
  expect_identical(unique(mapping$trait_id), sprintf("%02d", 12:1))

  replacement <- rubric_trait("10", "Updated", " Revised.\n", c(Low = 0, High = 9))
  added <- rubric_trait("extra", "Extra", "", c(Low = 1, Mid = 2, High = 5))
  updated <- update_rubric_trait(rubric, replacement)
  extended <- add_rubric_trait(updated, added)
  expect_identical(extended$traits, append(replace(rubric$traits, 3, list(replacement)), list(added)))
  selected <- subset_rubric_traits(extended, c("extra", "01", "02", "10", "12"))
  expect_identical(selected$traits, extended$traits[c(1, 3, 11, 12, 13)])
  expect_identical(selected, remove_rubric_traits(extended, sprintf("%02d", c(3:9, 11))))
  expect_identical(selected$description, rubric$description)
  expect_identical(selected$rubric_id, rubric$rubric_id)
  expect_identical(summary(selected)$numeric_value, c(-2, 0, 2, 7, 0, 9, -2, 0, 9, 0, 1, 1, 2, 5))
  expect_identical(summary(rubric), mapping)
  for (ext in c(".csv", ".md", ".json")) {
    path <- withr::local_tempfile(fileext = ext)
    write_rubric(selected, path)
    expect_identical(read_rubric(path), selected)
  }
})

test_that("trait operations reject malformed objects and selections", {
  rubric <- rubric_template()
  expect_error(add_rubric_trait(rubric, rubric$traits[[1]]), "trait_id.*unique")
  expect_error(add_rubric_trait(rubric, list()), "rubric_trait")
  expect_error(update_rubric_trait(rubric, list()), "rubric_trait")
  expect_error(update_rubric_trait(rubric, rubric_trait("missing", "", "", c(A = 0, B = 1))),
               "unknown trait IDs")
  invalid <- rubric$traits[[1]]
  invalid$levels[[2]]$label <- invalid$levels[[1]]$label
  expect_error(update_rubric_trait(rubric, invalid), "label.*unique")
  expect_error(remove_rubric_traits(rubric, "trait-1"), "empty rubric")
  expect_error(remove_rubric_traits(rubric, c("trait-1", "unknown")), "unknown trait IDs")
  expect_error(subset_rubric_traits(rubric, c("trait-1", "trait-1")), "trait_ids.*unique")
  expect_error(subset_rubric_traits(rubric, 1), "trait_ids.*character")
  expect_error(subset_rubric_traits(rubric, NA_character_), "nonmissing text")
  expect_error(subset_rubric_traits(rubric, character()), "select at least one")
})
