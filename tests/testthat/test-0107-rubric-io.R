# Synthetic authoring fixture constructed for R1-07. See tests/testthat/README.md.
io_rubric <- function() {
  first <- rubric_trait("02", " Qualit\u00e9 ", "  Guide\r\n\t", list(
    rubric_level("01", "  First\n# Within the descriptor\n~~~\n\n", -3),
    rubric_level("NA", 'Comma, tab\t and "quotes"\r\n', 0.12345678901234568),
    rubric_level("  Fin  ", "  ", 7)
  ))
  second <- rubric_trait("01", "Order", "\n", list(
    rubric_level("1.0", "_x000D_\r\n\U0001f600", source_label = "1.0"),
    rubric_level("2", "#N/A", source_label = "2")
  ))
  rubric_spec("001", "Writing", list(first, second), "Read it all.\n\n")
}

io_test_path <- function(ext) {
  withr::local_tempfile(fileext = paste0(".", ext), .local_envir = parent.frame())
}

test_that("table conversions preserve order, exact text, source labels and coding", {
  rubric <- io_rubric()
  for (layout in c("long", "wide")) {
    data <- as_rubric_table(rubric, layout)
    expect_equal(nrow(data), if (layout == "long") 5 else 2)
    expect_identical(rubric_from_data_frame(data, layout), rubric)
    expect_identical(rubric_from_data_frame(data[rev(seq_len(nrow(data))),
                                                rev(names(data))], layout), rubric)
  }
  table <- as_rubric_table(rubric, "long")
  expect_identical(table$trait_id, c("02", "02", "02", "01", "01"))
  expect_identical(table$level_order, c(1L, 2L, 3L, 1L, 2L))
  expect_identical(table$numeric_value, c(-3, 0.12345678901234568, 7, NA_real_, NA_real_))
  expect_identical(table$source_label, c("", "", "", "1.0", "2"))
  expect_identical(summary(rubric)$numeric_value, c(-3, 0.12345678901234568, 7, 1, 2))
})

test_that("tables reject conflicting metadata, ambiguous slots and wrong types", {
  long <- as_rubric_table(io_rubric())
  bad <- long
  bad$rubric_name[2] <- "Other"
  expect_error(rubric_from_data_frame(bad), "Conflicting.*rubric_name")
  bad <- long
  bad$trait_name[2] <- "Other"
  expect_error(rubric_from_data_frame(bad), "Conflicting.*trait_name")
  bad <- long
  bad$level_order[2] <- 1L
  expect_error(rubric_from_data_frame(bad), "unique consecutive.*level_order")
  bad <- long
  bad$trait_id <- as.integer(bad$trait_id)
  expect_error(rubric_from_data_frame(bad), "trait_id.*character")
  bad <- long
  bad$numeric_value[2] <- NA_real_
  expect_error(rubric_from_data_frame(bad), "every level or for none")
  bad$numeric_value[2] <- NaN
  expect_error(rubric_from_data_frame(bad), "invalid numbers")
  bad <- long
  bad$descriptor <- as.factor(bad$descriptor)
  expect_error(rubric_from_data_frame(bad), "descriptor.*character")
  bad <- long
  bad$ignored <- ""
  expect_error(rubric_from_data_frame(bad), "Unexpected: ignored")

  wide <- as_rubric_table(io_rubric(), "wide")
  bad <- wide
  bad$descriptor_3[2] <- "Unassigned text"
  expect_error(rubric_from_data_frame(bad, "wide"), "empty slots")
  bad <- wide
  bad$label_2[1] <- ""
  expect_error(rubric_from_data_frame(bad, "wide"), "consecutive categories")
  bad <- wide
  bad$trait_order[2] <- 1L
  expect_error(rubric_from_data_frame(bad, "wide"), "trait_order.*unique")
  expect_error(rubric_from_data_frame(wide[-ncol(wide)], "wide"), "complete category columns")
})

test_that("CSV and TSV keep literal text and reject ragged or malformed records", {
  rubric <- io_rubric()
  for (ext in c("csv", "tsv")) {
    for (layout in c("long", "wide")) {
      file <- io_test_path(ext)
      expect_identical(write_rubric(rubric, file, layout), file)
      expect_identical(read_rubric(file), rubric)
      expect_identical(read_rubric(file, layout), rubric)
    }
  }
  file <- io_test_path("csv")
  writeLines(c('a,b', '"x"y,z'), file)
  expect_error(read_rubric(file), "Malformed delimited")
  writeLines(c('a,b', 'x,y,z'), file)
  expect_error(read_rubric(file), "same number of fields")
  writeLines(c('a,b', '"unclosed,z'), file)
  expect_error(read_rubric(file), "Malformed delimited")
  writeLines(c('a,a', 'x,z'), file)
  expect_error(read_rubric(file), "unique column names")

  # Ordinary unquoted cells, an empty final field, a BOM and CRLF framing.
  file <- io_test_path("tsv")
  text <- paste(
    c(paste(names(as_rubric_table(rubric)), collapse = "\t"),
      "001\tRubric\t\t01\tTrait\t\t1\t1\t01\t\tNA\t",
      "001\tRubric\t\t01\tTrait\t\t1\t2\t02\t\t\t"),
    collapse = "\r\n"
  )
  writeBin(charToRaw(enc2utf8(paste0("\ufeff", text, "\r\n"))), file)
  imported <- read_rubric(file)
  expect_identical(imported$rubric_id, "001")
  expect_identical(summary(imported)$label, c("01", "02"))
  expect_identical(imported$traits[[1]]$levels[[1]]$description, "NA")
  expect_identical(imported$traits[[1]]$levels[[2]]$description, "")
})

test_that("Markdown and native files round-trip exact descriptors and code doubles", {
  rubric <- io_rubric()
  # Also exercise the finest subnormal and the largest finite explicit code.
  extremes <- rubric_trait("03", "", "", list(
    rubric_level("Low", "\t", 5e-324),
    rubric_level("High", "\u0085\u2028\u2029", .Machine$double.xmax)
  ))
  rubric <- rubric_spec(rubric$rubric_id, rubric$name, c(rubric$traits, list(extremes)),
                        rubric$description)
  for (ext in c("yaml", "json", "md", "csv", "tsv")) {
    file <- io_test_path(ext)
    write_rubric(rubric, file)
    expect_identical(read_rubric(file), rubric)
  }

  file <- io_test_path("markdown")
  write_rubric(rubric, file)
  lines <- readLines(file, encoding = "UTF-8")
  # CRLF framing does not introduce carriage returns into the literal blocks.
  writeBin(charToRaw(enc2utf8(paste0(paste(lines, collapse = "\r\n"), "\r\n"))), file)
  expect_identical(read_rubric(file), rubric)
  writeLines(c(lines, "Unrecognized trailing prose"), file, useBytes = TRUE)
  expect_error(read_rubric(file), "Markdown line.*Expected a trait heading")
  writeLines(utils::head(lines, -2L), file, useBytes = TRUE)
  expect_error(read_rubric(file), "Markdown line.*Unclosed fence")
})

test_that("native inputs enforce the pinned schema and preserve numeric label scalars", {
  file <- io_test_path("json")
  document <- paste0('{"schema_version":1,"rubric_id":"001","name":"Writing","traits":',
                     '[{"trait_id":"a","name":"A","description":"","levels":',
                     '[{"label":-0.0},{"label":0.000005},{"label":1.0},',
                     '{"label":9007199254740993}]}]}')
  writeLines(document, file)
  rubric <- read_rubric(file)
  expect_identical(summary(rubric)$label, c("-0.0", "5e-06", "1.0", "9007199254740993"))
  expect_identical(as_rubric_table(rubric)$source_label, summary(rubric)$label)
  for (ext in c("yaml", "json", "md", "tsv")) {
    output <- io_test_path(ext)
    write_rubric(rubric, output)
    expect_identical(read_rubric(output), rubric)
  }
  errors <- list(
    c('"schema_version":1', '"schema_version":1.0', "integer 1"),
    c('"schema_version":1', '"schema_version":"1"', "integer 1"),
    c('"rubric_id":"001"', '"rubric_id":1', "rubric_id.*character"),
    c('"name":"Writing"', '"name":"Writing","name":"Other"', "unique keys"),
    c('"name":"Writing"', '"name":"Writing","unknown":0', "Unknown fields"),
    c('"label":1.0', '"label":1.0,"source_label":1', "same category"),
    c('"label":1.0', '"label":true', "label.*character"),
    c('"label":1.0', '"label":null', "label.*character"),
    c('"label":1.0', '"label":"Mid","numeric_value":"1"', "finite number or null"),
    c('"label":1.0', '"label":"\\u0000"', "NUL character"),
    c('"label":1.0', '"label":"\\ud800"', "unpaired surrogate")
  )
  for (error in errors) {
    writeLines(sub(error[[1]], error[[2]], document, fixed = TRUE), file)
    expect_error(read_rubric(file), error[[3]])
  }

  file <- io_test_path("yaml")
  yaml <- c("schema_version: 1", "rubric_id: '001'", "name: Quality",
            "description: |", "  Read *carefully*.", "  !Plain literal", "traits:",
            "- trait_id: '01'", "  name: Evidence", "  description: ''", "  levels:",
            "  - label: 1.0", "  - label: 2")
  writeLines(yaml, file)
  expect_identical(read_rubric(file)$description, "Read *carefully*.\n!Plain literal\n")
  expect_identical(summary(read_rubric(file))$label, c("1.0", "2"))
  writeLines(c("---", yaml, "..."), file)
  expect_identical(summary(read_rubric(file))$label, c("1.0", "2"))
  writeLines(c(yaml, "name: Duplicate"), file)
  expect_error(read_rubric(file), "Duplicate map key")
  writeLines(c(yaml, "---", "name: Second document"), file)
  expect_error(read_rubric(file), "single document")
  writeBin(charToRaw(paste(c(yaml, "---", "name: Second document"), collapse = "\r")), file)
  expect_error(read_rubric(file), "single document")
  yaml[3] <- "name: !expr stop('must never evaluate')"
  writeLines(yaml, file)
  expect_error(read_rubric(file), "tags")
  yaml[3] <- "name: &anchor Quality"
  writeLines(yaml, file)
  expect_error(read_rubric(file), "anchors")
})

test_that("existing files are preserved until overwrite is explicit", {
  rubric <- io_rubric()
  file <- io_test_path("yaml")
  writeLines("Original", file)
  expect_error(write_rubric(rubric, file), "already exists")
  expect_identical(readLines(file), "Original")
  write_rubric(rubric, file, overwrite = TRUE)
  expect_identical(read_rubric(file), rubric)
  expect_error(read_rubric(file, "wide"), "layout.*only")
  expect_error(write_rubric(rubric, io_test_path("rds")), "file extension")
})

test_that("Excel round-trips literal cells and refuses coerced identities or formulas", {
  skip_if_not_installed("openxlsx2", minimum_version = "1.30")
  rubric <- io_rubric()
  for (layout in c("long", "wide")) {
    file <- io_test_path("xlsx")
    write_rubric(rubric, file, layout)
    expect_identical(read_rubric(file), rubric)
  }
  file <- io_test_path("xlsx")
  # Replace R's absent codes with empty strings so the workbook contains an
  # invalid identifier cell but no Excel error cells.
  workbook_data <- as_rubric_table(rubric, "wide")
  workbook_data[] <- lapply(workbook_data, function(column) {
    if (is.numeric(column) && anyNA(column)) ifelse(is.na(column), "", column) else column
  })
  data <- workbook_data
  data$rubric_id <- 1
  openxlsx2::write_xlsx(data, file)
  expect_error(read_rubric(file), "rubric_id.*unsupported Excel cell types")
  book <- openxlsx2::wb_workbook()$add_worksheet("Rubric")
  book$add_data(x = workbook_data)
  book$add_formula(dims = "D2", x = "1+1")
  book$save(file, overwrite = TRUE)
  expect_error(read_rubric(file), "trait_id.*unsupported Excel cell types")
  book$add_worksheet("Second")
  book$save(file, overwrite = TRUE)
  expect_error(read_rubric(file), "exactly one worksheet")

  book <- openxlsx2::wb_workbook()$add_worksheet("Rubric")
  book$add_data(x = workbook_data)$merge_cells(dims = "D2:E2")
  book$save(file, overwrite = TRUE)
  expect_error(read_rubric(file), "merged value")

  workbook_data$rubric_description[[1L]] <- NA_character_
  openxlsx2::write_xlsx(workbook_data, file)
  expect_error(read_rubric(file), "error cell at C2")
})

test_that("native float labels use JudgmentLLM's shortest category strings", {
  file <- io_test_path("json")
  writeLines(paste0(
    '{"rubric_id":"01","name":"Boundary","traits":[{"trait_id":"01","name":"Scale",',
    '"description":"","levels":[{"label":-5.9604644775390625e-08},',
    '{"label":-0.0},{"label":5.9604644775390625e-08},{"label":0.0001},{"label":1.0},',
    '{"label":1e16},{"label":900719925474099300},{"label":1.7976931348623157e308}]}]}'
  ), file)
  expected <- c("-5.960464477539063e-08", "-0.0", "5.960464477539063e-08",
                "0.0001", "1.0", "1e+16", "900719925474099300", "1.7976931348623157e+308")
  rubric <- read_rubric(file)
  expect_identical(summary(rubric)$label, expected)
  expect_identical(as_rubric_table(rubric)$source_label, expected)
  for (ext in c("json", "yaml", "md")) {
    output <- io_test_path(ext)
    write_rubric(rubric, output)
    expect_identical(read_rubric(output), rubric)
  }
})

test_that("YAML escapes nonprintable scalars and rejects them in raw input", {
  file <- io_test_path("yaml")
  controls <- c(1:8, 11:12, 14:31, 0x7f:0x9f, 0x2028, 0x2029, 0xfeff, 0xfffe, 0xffff)
  descriptor <- paste0("Before ", intToUtf8(controls), " after")
  trait <- rubric_trait("01", "Test", "", list(
    rubric_level("Early", descriptor), rubric_level("Later")
  ))
  rubric <- rubric_spec("01", "Rubric", list(trait))
  write_rubric(rubric, file)
  expect_identical(read_rubric(file), rubric)
  lines <- readLines(file, encoding = "UTF-8")
  expect_true(any(grepl("\\u007f\\u0080", lines, fixed = TRUE)))
  for (code in c(0x01, 0x7f, 0x80, 0x9f, 0xfeff, 0xfffe, 0xffff)) {
    raw <- sub(paste0("\\u", sprintf("%04x", code)), intToUtf8(code), lines, fixed = TRUE)
    writeLines(raw, file, useBytes = TRUE)
    expect_error(read_rubric(file), "code point.*escaped")
  }
})

test_that("YAML guards structural properties and leaves literal indicators intact", {
  file <- io_test_path("yaml")
  good <- c("rubric_id: '01'", "name: Synthetic", "description: ''", "traits:",
            "- trait_id: '01'", "  name: Evidence", "  description: ''", "  levels:",
            "  - label: Low", "  - label: High")
  hidden <- c(
    "name:\t&anchor Synthetic",
    "name:\t*anchor",
    "name:\t!!str Synthetic",
    "name:\t! Synthetic",
    "? &anchor name\n: Synthetic",
    "'name': !expr 'stop(1)'",
    "name: {field: &anchor value}",
    "name: {\"field\":!custom value}"
  )
  for (line in hidden) {
    writeLines(replace(good, 2L, line), file)
    expect_error(read_rubric(file), "YAML tags, anchors, aliases")
  }
  for (marker in c("--- &root", "---\t!!map")) {
    writeLines(c(marker, good), file)
    expect_error(read_rubric(file), "unsupported \\(line 1\\)")
  }
  writeLines(c("# comment with '", replace(good, 2L, "name: &anchor Synthetic"),
               "# closing ' in a comment"), file)
  expect_error(read_rubric(file), "unsupported")
  writeLines(c(good[-(2:3)], "description:", "  plain", "  'text",
               "name: &anchor Synthetic", "# closing ' in a comment"), file)
  expect_error(read_rubric(file), "YAML tags, anchors, aliases")
  writeLines(replace(good, 2L, "name: {a: plain\n  'text\n  , b: &anchor value, c: also'}"),
             file)
  expect_error(read_rubric(file), "YAML tags, anchors, aliases")
  writeLines(replace(good, 2L, "name:\n\ufeff  &anchor Synthetic"), file, useBytes = TRUE)
  expect_error(read_rubric(file), "code point.*escaped")
  writeLines(replace(good, 3L, "description: \"before\\0after\""), file)
  expect_error(read_rubric(file), "NUL character")

  literal <- c("description:", "  |2-", "  &literal", "  *literal", "  !!str text")
  good <- c(good[1L], "name: 'Quoted", "  ! and & and *'", literal, good[-(1:3)])
  writeLines(good, file)
  rubric <- read_rubric(file)
  expect_identical(rubric$name, "Quoted ! and & and *")
  expect_identical(rubric$description, "&literal\n*literal\n!!str text")
  writeLines(c("name: plain", "  &literal", good[-(2:3)]), file)
  expect_identical(read_rubric(file)$name, "plain &literal")
})

test_that("Excel preserves overlapping literal OOXML escapes in both layouts", {
  skip_if_not_installed("openxlsx2", minimum_version = "1.30")
  trait <- rubric_trait("01", "Test", "", list(
    rubric_level("Early", "_x000D_x000A_\r\n_x0000_xD800_xDC00_"),
    rubric_level("Later", "_X000D_x005F__x000D_\n  ")
  ))
  rubric <- rubric_spec("01", "Rubric", list(trait), "_x000D_x000A_")
  for (layout in c("long", "wide")) {
    file <- io_test_path("xlsx")
    write_rubric(rubric, file, layout)
    expect_identical(read_rubric(file), rubric)
  }
})
