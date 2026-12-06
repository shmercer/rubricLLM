#' Read and write rubric files
#'
#' @param path A local file path with extension `.yaml`, `.yml`, `.json`,
#'   `.md`, `.markdown`, `.csv`, `.tsv`, or `.xlsx`.
#' @param rubric A [rubric_spec()] object.
#' @param layout Table layout for CSV, TSV, or Excel. Reads infer the layout
#'   from the header by default. Writes default to `"wide"`.
#' @param overwrite Whether to replace an existing output file.
#' @return `read_rubric()` returns a validated `rubric_spec`.
#'   `write_rubric()` invisibly returns `path`.
#' @details YAML and JSON use the native JudgmentLLM version 1 rubric schema.
#'   Markdown uses the rubricLLM version 1 dialect of ordered headings,
#'   fenced JSON metadata and fenced descriptions. See the Creating and
#'   Editing Rubrics guide for the grammar and editable examples.
#'
#'   Tabular files use the columns documented in [as_rubric_table()].
#'   CSV and TSV are UTF-8, with doubled quotes and LF or CRLF record endings.
#'   Blank codes request implicit coding. Literal `NA` is text in text columns.
#'   Excel requires the optional `openxlsx2` package and one worksheet.
#'   Identifiers, labels and guidance must be text cells. Codes and order can
#'   be text or numeric cells. Blank guidance cells are empty strings.
#' @export
#' @examples
#' quality <- rubric_trait("01", "Quality", "", c(Early = 0, Ready = 3))
#' rubric <- rubric_spec("001", "Writing", list(quality), "Read the whole response.")
#' path <- tempfile(fileext = ".md")
#' write_rubric(rubric, path)
#' identical(read_rubric(path), rubric)
#' unlink(path)
read_rubric <- function(path, layout = NULL) {
  file <- rubric_file_format(path)
  if (!is.null(layout)) {
    layout <- match.arg(layout, c("long", "wide"))
    if (!file$table) {
      stop("`layout` applies only to CSV, TSV and Excel files.", call. = FALSE)
    }
  }
  if (!file.exists(path) || dir.exists(path)) {
    stop("Rubric path must refer to an existing local file.", call. = FALSE)
  }
  if (file$format == "xlsx") {
    return(rubric_table_file(rubric_xlsx_read(path), layout))
  }

  text <- rubric_read_text(path)
  switch(file$format,
         json = rubric_from_wire(rubric_json_read(text)),
         yaml = rubric_from_wire(rubric_yaml_read(text)),
         md = rubric_markdown_read(text),
         csv = rubric_table_file(rubric_delimited_read(text, ","), layout),
         tsv = rubric_table_file(rubric_delimited_read(text, "\t"), layout))
}

#' @rdname read_rubric
#' @export
write_rubric <- function(rubric, path, layout = NULL, overwrite = FALSE) {
  file <- rubric_file_format(path)
  if (!is.null(layout) || file$table) {
    if (!file$table) {
      stop("`layout` applies only to CSV, TSV and Excel files.", call. = FALSE)
    }
    layout <- if (is.null(layout)) "wide" else match.arg(layout, c("long", "wide"))
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    stop("`overwrite` must be TRUE or FALSE.", call. = FALSE)
  }
  link <- Sys.readlink(path)
  exists <- file.exists(path) || (!is.na(link) && nzchar(link))
  if (dir.exists(path) || (exists && !overwrite)) {
    stop("Rubric output path already exists. Use `overwrite = TRUE` to replace a file.",
         call. = FALSE)
  }
  rubric <- validate_rubric_object(rubric)
  temporary <- tempfile(".rubric-", tmpdir = dirname(path), fileext = paste0(".", file$format))
  on.exit(unlink(temporary))
  if (file$table) {
    cells <- rubric_file_cells(as_rubric_table(rubric, layout))
    switch(file$format,
           xlsx = rubric_xlsx_write(cells, temporary),
           csv = rubric_write_text(rubric_delimited_write(cells, ","), temporary),
           tsv = rubric_write_text(rubric_delimited_write(cells, "\t"), temporary))
  } else {
    lines <- switch(file$format,
                    json = rubric_encode_json(rubric_to_wire(rubric)),
                    yaml = rubric_encode_yaml(rubric_to_wire(rubric)),
                    md = rubric_markdown_write(rubric))
    rubric_write_text(lines, temporary)
  }
  installed <- if (overwrite) file.rename(temporary, path) else file.copy(temporary, path)
  if (!installed) {
    stop("Could not write rubric to the requested path.", call. = FALSE)
  }
  invisible(path)
}

rubric_file_format <- function(path) {
  path <- assessment_text(path, "path", 1L)
  extension <- tolower(tools::file_ext(path))
  if (extension %in% c("yml", "markdown")) {
    extension <- c(yml = "yaml", markdown = "md")[[extension]]
  }
  if (!extension %in% c("yaml", "json", "md", "csv", "tsv", "xlsx")) {
    stop("Use a YAML, JSON, Markdown, CSV, TSV or .xlsx file extension.", call. = FALSE)
  }
  list(format = extension, table = extension %in% c("csv", "tsv", "xlsx"))
}

rubric_read_text <- function(path, subject = "Rubric", strip_bom = TRUE) {
  connection <- file(path, open = "rb")
  on.exit(close(connection))
  bytes <- readBin(connection, "raw", n = file.size(path))
  rubric_decode_text(bytes, subject, strip_bom)
}

rubric_decode_text <- function(bytes, subject, strip_bom = TRUE) {
  if (any(bytes == as.raw(0))) {
    stop(subject, " text cannot contain a NUL byte.", call. = FALSE)
  }
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  if (!validUTF8(text)) {
    stop(subject, " files must be valid UTF-8.", call. = FALSE)
  }
  if (strip_bom) sub("^\ufeff", "", text) else text
}

rubric_write_text <- function(lines, path) {
  connection <- file(path, open = "wb")
  on.exit(close(connection))
  writeLines(enc2utf8(lines), connection, useBytes = TRUE)
}

rubric_file_cells <- function(data) {
  for (field in names(data)) {
    values <- data[[field]]
    if (is.numeric(values)) {
      present <- !is.na(values)
      text <- rep("", length(values))
      text[present] <- if (endsWith(field, "_order")) {
        as.character(values[present])
      } else {
        rubric_number_text(values[present])
      }
      data[[field]] <- text
    }
  }
  data
}

rubric_table_file <- function(data, layout) {
  if (is.null(layout)) {
    layout <- if ("level_order" %in% names(data)) "long" else "wide"
  }
  rubric_from_table(data, layout, file_cells = TRUE)
}

rubric_delimited_write <- function(data, delimiter) {
  quote_cell <- function(x) paste0('"', gsub('"', '""', x, fixed = TRUE), '"')
  c(paste(quote_cell(names(data)), collapse = delimiter),
    do.call(paste, c(lapply(data, quote_cell), list(sep = delimiter))))
}

rubric_delimited_read <- function(text, delimiter, subject = "rubric") {
  # A field is either entirely quoted with doubled quotes, or contains no quote,
  # separator or line break. Match the terminator with the field to retain rows.
  pattern <- paste0('\\G(?:"(?:[^"]++|"")*+"|[^"\r\n', delimiter,
                    ']*+)(?:', delimiter, '|\r?\n|\\z)')
  ranges <- gregexpr(pattern, text, perl = TRUE)[[1L]]
  lengths <- attr(ranges, "match.length")
  lengths <- lengths[lengths > 0L]
  consumed <- sum(lengths)
  if (!length(lengths) || consumed != nchar(text)) {
    stop(sprintf("Malformed delimited %s near character %d.", subject, consumed + 1L),
         call. = FALSE)
  }
  tokens <- regmatches(text, list(ranges))[[1L]]
  tokens <- tokens[nzchar(tokens)]
  if (endsWith(tokens[[length(tokens)]], delimiter)) {
    tokens <- c(tokens, "")
  }
  continues <- endsWith(tokens, delimiter)
  rows <- cumsum(c(1L, utils::head(!continues, -1L)))
  values <- sub(paste0("(?:", delimiter, "|\r?\n)\\z"), "", tokens, perl = TRUE)
  quoted <- startsWith(values, '"')
  values[quoted] <- gsub('""', '"', substring(values[quoted], 2L, nchar(values[quoted]) - 1L),
                         fixed = TRUE)
  rows <- split(values, rows)
  header <- rows[[1L]]
  sizes <- lengths(rows)
  if (any(sizes != length(header))) {
    assessment_invalid("rows", "must have the same number of fields as the header",
                       sizes != length(header))
  }
  data <- as.data.frame(matrix(as.character(unlist(rows[-1L], use.names = FALSE)),
                               ncol = length(header), byrow = TRUE))
  names(data) <- header
  data
}
