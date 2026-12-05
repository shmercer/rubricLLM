rubric_xlsx_package <- function() {
  if (!requireNamespace("openxlsx2", quietly = TRUE) ||
      utils::packageVersion("openxlsx2") < "1.30") {
    stop("Excel rubric files require the optional 'openxlsx2' package (1.30 or later). Install it or use CSV/TSV.",
         call. = FALSE)
  }
}

rubric_xlsx_read <- function(path) {
  rubric_xlsx_package()
  path <- normalizePath(path, mustWork = TRUE)
  rubric_xlsx_check_cells(path)
  workbook <- openxlsx2::wb_load(path)
  if (length(openxlsx2::wb_get_sheet_names(workbook)) != 1L) {
    stop("An Excel rubric workbook must contain exactly one worksheet.", call. = FALSE)
  }
  cells <- openxlsx2::wb_to_df(workbook, sheet = 1, col_names = FALSE,
                              convert = FALSE, show_formula = TRUE,
                              keep_attributes = TRUE, na = character())
  if (is.null(cells) || nrow(cells) < 2L || !ncol(cells)) {
    stop("The Excel rubric worksheet needs a header and data rows.", call. = FALSE)
  }
  types <- attr(cells, "tt", exact = TRUE)
  header <- unlist(cells[1L, ], use.names = FALSE)
  header_types <- unlist(types[1L, ], use.names = FALSE)
  if (anyNA(header) || anyNA(header_types) || any(header_types != 0L)) {
    stop("Excel rubric headers must be text cells.", call. = FALSE)
  }
  data <- cells[-1L, , drop = FALSE]
  for (i in seq_along(data)) {
    field <- header[[i]]
    allowed <- if (grepl("^(?:trait_order|level_order|numeric_value(?:_[0-9]+)?)$",
                         field, perl = TRUE)) c(0L, 1L) else 0L
    kind <- types[[i]][-1L]
    invalid <- (!is.na(kind) & !kind %in% allowed) |
      (is.na(kind) & !is.na(data[[i]]))
    if (any(invalid)) {
      assessment_invalid(field, "contains unsupported Excel cell types; use literal text or permitted numbers",
                         invalid)
    }
    value <- data[[i]]
    value[is.na(value)] <- ""
    data[[i]] <- rubric_xlsx_decode(value)
  }
  names(data) <- header
  data
}

rubric_xlsx_check_cells <- function(path) {
  # The table reader reports Excel error cells as text. Inspect the worksheet
  # cell types so a genuine error differs from a literal string such as #N/A.
  index <- utils::unzip(path, list = TRUE)
  read_part <- function(name) {
    part <- which(index$Name == name)
    if (length(part) != 1L) {
      stop("Excel rubric has a missing or duplicate workbook part.", call. = FALSE)
    }
    connection <- unz(path, name, open = "rb")
    on.exit(close(connection))
    openxlsx2::read_xml(rawToChar(readBin(connection, "raw", n = index$Length[[part]])))
  }
  parts <- openxlsx2::xml_attr(read_part("[Content_Types].xml"), "Types", "Override")
  worksheet_type <- "application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"
  worksheets <- Filter(function(part) isTRUE(part["ContentType"] == worksheet_type), parts)
  if (length(worksheets) != 1L) {
    stop("An Excel rubric workbook must contain exactly one worksheet.", call. = FALSE)
  }
  xml <- read_part(sub("^/", "", worksheets[[1L]][["PartName"]]))
  if (!length(openxlsx2::xml_node(xml, "worksheet"))) {
    stop("Unsupported Excel worksheet XML.", call. = FALSE)
  }
  if (length(openxlsx2::xml_attr(xml, c("worksheet", "mergeCells", "mergeCell")))) {
    stop("Excel rubric cells must not share a merged value.", call. = FALSE)
  }
  cells <- openxlsx2::xml_attr(xml, c("worksheet", "sheetData", "row", "c"))
  errors <- Filter(function(cell) isTRUE(cell["t"] == "e"), cells)
  if (length(errors)) {
    stop(sprintf("Excel rubric contains an error cell at %s.", errors[[1L]][["r"]]),
         call. = FALSE)
  }
}

rubric_xlsx_write <- function(data, path) {
  rubric_xlsx_package()
  if (ncol(data) > 16384L || nrow(data) >= 1048576L) {
    stop("Rubric exceeds Excel's worksheet dimensions. Use CSV/TSV instead.", call. = FALSE)
  }

  data[] <- lapply(data, function(column) {
    # Escape each initiating underscore, including ones shared by two escapes.
    result <- gsub("_(?=[xX][0-9a-fA-F]{4}_)", "_x005F_", column, perl = TRUE)
    pattern <- "[\u0001-\u0008\u000b-\u001f\ufffe\uffff]"
    locations <- gregexpr(pattern, result, perl = TRUE)
    matched <- regmatches(result, locations)
    regmatches(result, locations) <- lapply(matched, function(chars) {
      vapply(chars, function(char) sprintf("_x%04X_", utf8ToInt(char)), character(1))
    })
    if (any(nchar(result, type = "chars") +
            lengths(regmatches(result, gregexpr("[\U00010000-\U0010ffff]", result, perl = TRUE))) >
            32767L)) {
      stop("Rubric contains a cell exceeding Excel's text limit. Use CSV/TSV instead.",
           call. = FALSE)
    }
    result
  })
  openxlsx2::write_xlsx(list(Rubric = data), file = path)
}

rubric_xlsx_decode <- function(x) {
  # Decode a single pass. An escaped underscore protects a following literal
  # xHHHH_ from being treated as another escape.
  escapes <- gregexpr("_x[dD][89a-bA-B][0-9a-fA-F]{2}__x[dD][c-fC-F][0-9a-fA-F]{2}_|_x[0-9a-fA-F]{4}_",
                      x, perl = TRUE)
  matches <- regmatches(x, escapes)
  regmatches(x, escapes) <- lapply(matches, function(tokens) {
    vapply(tokens, function(token) {
      code <- strtoi(substr(token, 3L, 6L), base = 16L)
      if (nchar(token) == 14L) {
        low <- strtoi(substr(token, 10L, 13L), base = 16L)
        code <- 0x10000 + (code - 0xd800) * 1024 + low - 0xdc00
      }
      if (code == 0L || (code >= 0xd800 && code <= 0xdfff)) {
        stop("Excel contains a NUL character or invalid Unicode escape.", call. = FALSE)
      }
      intToUtf8(code)
    }, character(1))
  })
  x
}
