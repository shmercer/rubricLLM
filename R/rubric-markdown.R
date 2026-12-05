rubric_markdown_write <- function(rubric) {
  document <- rubric_to_wire(rubric)
  section <- function(heading, metadata, text) {
    c(heading, "", "~~~json", rubric_encode_json(metadata), "~~~", "",
      rubric_markdown_text(text), "")
  }
  lines <- section("# Rubric", document[c("schema_version", "rubric_id", "name")],
                   document$description)
  for (trait in document$traits) {
    lines <- c(lines, section("## Trait", trait[c("trait_id", "name")], trait$description))
    for (level in trait$levels) {
      lines <- c(lines, section("### Level", level[setdiff(names(level), "description")],
                                level$description))
    }
  }
  lines
}

rubric_markdown_text <- function(text) {
  if (grepl("\r|[\x01-\x08\x0B\x0C\x0E-\x1F]", text, perl = TRUE)) {
    return(c("~~~json", rubric_encode_scalar(text), "~~~"))
  }
  lines <- strsplit(paste0(text, "\n"), "\n", fixed = TRUE)[[1L]]
  runs <- attr(regexpr("^ {0,3}~+", lines), "match.length")
  fence <- strrep("~", max(3L, runs + 1L))
  c(paste0(fence, "text"), lines, fence)
}

rubric_markdown_read <- function(text) {
  text <- gsub("\r\n", "\n", text, fixed = TRUE)
  if (grepl("\r", text, fixed = TRUE)) {
    stop("Markdown requires LF or CRLF line endings. Use a JSON string for literal CR.",
         call. = FALSE)
  }
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  index <- 1L
  fail <- function(message) {
    stop(sprintf("Markdown line %d: %s", index, message), call. = FALSE)
  }
  skip_blank <- function() {
    while (index <= length(lines) && grepl("^[ \t]*$", lines[[index]])) {
      index <<- index + 1L
    }
  }
  peek <- function() {
    skip_blank()
    if (index <= length(lines)) lines[[index]] else ""
  }
  block <- function(info) {
    opening <- peek()
    if (!grepl(paste0("^~{3,}(?:", info, ")$"), opening, perl = TRUE)) {
      fail(paste("Expected a fenced", info, "block."))
    }
    first <- index + 1L
    fence <- sub("[a-z]+$", "", opening)
    remaining <- which(seq_along(lines) >= first & lines == fence)
    if (!length(remaining)) {
      fail("Unclosed fence.")
    }
    end <- remaining[[1L]]
    body <- if (end == first) "" else paste(lines[seq.int(first, end - 1L)], collapse = "\n")
    index <<- end + 1L
    if (endsWith(opening, "json")) {
      tryCatch(rubric_json_read(body), error = function(e) {
        stop(sprintf("Markdown line %d: %s", first, conditionMessage(e)), call. = FALSE)
      })
    } else {
      body
    }
  }
  section <- function(heading, required, optional = character()) {
    if (peek() != heading) {
      fail(paste("Expected", heading))
    }
    where <- sprintf("Markdown line %d (%s)", index, heading)
    index <<- index + 1L
    meta <- block("json")
    rubric_fields(meta, required, optional, where)
    description <- block("text|json")
    if (!is.character(description) || is.object(description) || length(description) != 1L) {
      fail("Expected a text block or a JSON string for the description.")
    }
    c(meta, list(description = description))
  }

  document <- section("# Rubric", c("schema_version", "rubric_id", "name"))
  document$traits <- list()
  while (peek() == "## Trait") {
    trait <- section("## Trait", c("trait_id", "name"))
    trait$levels <- list()
    while (peek() == "### Level") {
      trait$levels <- c(trait$levels, list(section("### Level", "label",
                                                   c("numeric_value", "source_label"))))
    }
    document$traits <- c(document$traits, list(trait))
  }
  if (index <= length(lines)) {
    fail("Expected a trait heading or the end of the document.")
  }
  rubric_from_wire(document)
}
