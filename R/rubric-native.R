rubric_decimal_pattern <- "\\A-?(?:0|[1-9][0-9]*)(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?\\z"

rubric_number_text <- function(x) {
  text <- formatC(x, digits = 17L, format = "g", decimal.mark = ".", flag = "#")
  # Keep an explicit decimal point: YAML 1.1 expects one before an exponent.
  sub("\\.(e|$)", ".0\\1", text)
}

rubric_source_label <- function(token) {
  token <- assessment_text(token, "source_label", 1L)
  if (!grepl(rubric_decimal_pattern, token, perl = TRUE)) {
    stop("`source_label` must be a JSON number token.", call. = FALSE)
  }
  if (!grepl("[.eE]", token)) {
    return(if (token == "-0") "0" else token)
  }

  value <- parse_decimal_labels(token)
  if (!is.finite(value)) {
    stop("`source_label` must be finite.", call. = FALSE)
  }
  if (value == 0) {
    return(if (startsWith(token, "-")) "-0.0" else "0.0")
  }

  # JudgmentLLM uses Python's shortest round-tripping float label, with fixed
  # notation for exponents -4 through 15 and a decimal point for whole floats.
  for (digits in 0:16) {
    scientific <- formatC(value, digits = digits, format = "e", decimal.mark = ".")
    if (parse_decimal_labels(scientific) == value) {
      break
    }
  }
  exponent <- as.integer(sub("^.*e", "", scientific))
  if (exponent >= -4L && exponent < 16L) {
    return(formatC(value, digits = max(1L, digits - exponent), format = "f",
                   decimal.mark = "."))
  }
  scientific
}

rubric_token <- function(text) {
  structure(text, class = "rubric_number_token")
}

rubric_json_read <- function(text) {
  if (!isTRUE(jsonlite::validate(text))) {
    # The parser provides location details for syntax errors.
    jsonlite::parse_json(text)
    stop("Expected exactly one valid JSON value.", call. = FALSE)
  }

  # Preserve integer vs floating-point label scalars and integers larger than
  # R's exact numeric range. Prefix quoted tokens so no user's string can be
  # mistaken for a number marker. jsonlite still parses the full structure.
  pattern <- '"(?:[^"\\\\]++|\\\\.)*+"|-?[0-9]+(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?'
  loc <- gregexpr(pattern, text, perl = TRUE)
  tokens <- regmatches(text, loc)[[1L]]
  quoted <- startsWith(tokens, '"')
  escapes <- '\\\\(?:u[dD][89a-bA-B][0-9a-fA-F]{2}\\\\u[dD][c-fC-F][0-9a-fA-F]{2}|u[0-9a-fA-F]{4}|.)'
  strings <- tokens[quoted]
  special <- unlist(regmatches(strings, gregexpr(escapes, strings, perl = TRUE)),
                    use.names = FALSE)
  if (any(grepl('^\\\\u(?:0000|[dD][89a-fA-F][0-9a-fA-F]{2})$', special, perl = TRUE))) {
    stop("JSON text contains a NUL character or an unpaired surrogate escape.", call. = FALSE)
  }
  tokens[quoted] <- sub('^"', '"s', tokens[quoted])
  tokens[!quoted] <- paste0('"n', tokens[!quoted], '"')
  regmatches(text, loc) <- list(tokens)
  rubric_json_decode(jsonlite::parse_json(text))
}

rubric_json_decode <- function(x) {
  if (is.list(x)) {
    decoded <- lapply(x, rubric_json_decode)
    if (!is.null(names(x))) {
      names(decoded) <- substring(names(x), 2L)
    }
    return(decoded)
  }
  if (is.character(x)) {
    return(if (startsWith(x, "n")) rubric_token(substring(x, 2L)) else substring(x, 2L))
  }
  x
}

rubric_yaml_read <- function(text) {
  # Keep libyaml on the single-document data subset used by rubrics.
  lines <- strsplit(text, "\r\n|[\r\n\u0085\u2028\u2029]", perl = TRUE)[[1L]]
  markers <- grepl("^(?:---|\\.\\.\\.)(?:[[:blank:]]|\\r?$)|^%", lines, perl = TRUE)
  content <- which(!grepl("^[[:blank:]]*(?:#|\\r?$)", lines, perl = TRUE))
  start <- seq_along(lines) %in% utils::head(content, 1L) &
    grepl("^---(?:[[:blank:]]|$)", lines, perl = TRUE)
  end <- seq_along(lines) %in% utils::tail(content, 1L) &
    grepl("^\\.\\.\\.[[:blank:]]*(?:#.*)?$", lines, perl = TRUE)
  if (any(markers & !(start | end))) {
    stop("YAML must contain a single document without directives.",
         call. = FALSE)
  }

  # libyaml evaluates no code, but yaml.load() normally accepts custom tags,
  # merge keys and aliased values. Exclude those syntax forms before loading.
  # Quoted scalars and indented literal/folded block bodies are left alone.
  rubric_yaml_guard(lines)
  number <- function(x) {
    if (!grepl("^[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?$",
               x, perl = TRUE)) {
      return(structure(x, class = "rubric_yaml_unsupported"))
    }
    if (grepl("^[-+]?0[0-9]+$", x)) {
      return(structure(x, class = "rubric_yaml_unsupported"))
    }
    x <- sub("^\\+", "", x)
    x <- sub("^\\.", "0.", x)
    x <- sub("^-\\.", "-0.", x)
    x <- sub("\\.(?=[eE]|$)", ".0", x, perl = TRUE)
    x <- sub("^(-?)0+(?=[0-9])", "\\1", x, perl = TRUE)
    rubric_token(x)
  }
  marked <- function(kind) function(x) structure(x, class = kind)
  handlers <- list(str = marked("rubric_yaml_string"), seq = marked("rubric_yaml_sequence"),
                   map = marked("rubric_yaml_map"), int = number, "float#fix" = number,
                   "float#exp" = number, "float#inf" = number, "float#nan" = number,
                   expr = marked("rubric_yaml_unsupported"))
  document <- withCallingHandlers(
    yaml::yaml.load(text, as.named.list = FALSE, eval.expr = FALSE,
                    handlers = handlers, merge.warning = TRUE),
    warning = function(w) stop(conditionMessage(w), call. = FALSE)
  )
  rubric_yaml_maps(document)
}

rubric_yaml_guard <- function(lines) {
  # Quoting in YAML starts at a token boundary. Keep multiline quoted scalars
  # intact when looking for structural characters and NUL escapes.
  quoted <- "(?m)(^|[[:blank:]:,\\[{>-])(?:\"(?:[^\"\\\\]++|\\\\[\\s\\S])*+\"|'(?:[^']++|'')*+')"
  value_start <- "(?:^ *(?:- +)*|[,\\[{] *)(?:(?:[a-z_]+)? *: *)?"
  delimiters <- paste0(value_start, "(?:[!&*]|<< *:)")
  block <- FALSE
  indent <- 0L
  for (i in seq_along(lines)) {
    line <- lines[[i]]
    leading <- attr(regexpr("^ *", line), "match.length")
    if (block && (leading > indent || !nzchar(trimws(line)))) {
      lines[[i]] <- ""
      next
    }
    block <- grepl("(?::|^ *-)[[:blank:]]+[|>][1-9+-]{0,2}[[:blank:]]*(?:#.*)?\\r?$",
                   line, perl = TRUE)
    indent <- if (block && grepl("^[ ]*- +[a-z_]+ *:", line)) {
      attr(regexpr("^ *- +", line), "match.length")
    } else {
      leading
    }
  }
  joined <- paste(lines, collapse = "\n")
  matches <- regmatches(joined, gregexpr(quoted, joined, perl = TRUE))[[1L]]
  double <- grepl('^[^"]?"', matches)
  if (any(grepl('"(?:[^"\\\\]++|\\\\[\\s\\S])*?\\\\(?:0|x00|u0000|U00000000)',
                matches[double], perl = TRUE))) {
    stop("YAML text cannot contain a NUL character.", call. = FALSE)
  }
  plain <- gsub(quoted, "\\1", joined, perl = TRUE)
  plain <- gsub("(?m)(?:^|[[:blank:]])#[^\\n]*", "", plain, perl = TRUE)
  lines <- strsplit(plain, "\n", fixed = TRUE)[[1L]]
  invalid <- grepl(delimiters, lines, perl = TRUE)
  if (any(invalid)) {
    stop(sprintf("YAML tags, anchors, aliases and merge keys are unsupported (line %d).",
                 which(invalid)[[1L]]), call. = FALSE)
  }
  ambiguous <- paste0(value_start,
                      "(?:[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}(?:T[^,}\\]]*)?|",
                      "[+-]?[0-9]+(?:[:_][0-9_]+)+) *(?:[,}\\]]|$)")
  invalid <- grepl(ambiguous, lines, perl = TRUE)
  if (any(invalid)) {
    stop(sprintf("Quote YAML text resembling dates or nondecimal numbers (line %d).",
                 which(invalid)[[1L]]), call. = FALSE)
  }
}

rubric_yaml_maps <- function(x) {
  if (inherits(x, "rubric_yaml_string")) {
    return(unclass(x))
  }
  if (is.null(x) || is.logical(x) || inherits(x, "rubric_number_token")) {
    return(x)
  }
  if (!inherits(x, c("rubric_yaml_map", "rubric_yaml_sequence"))) {
    stop("Unsupported YAML scalar, collection or tag.", call. = FALSE)
  }
  keys <- attr(x, "keys", exact = TRUE)
  value <- lapply(x, rubric_yaml_maps)
  if (inherits(x, "rubric_yaml_map")) {
    if (!all(vapply(keys, inherits, logical(1), what = "rubric_yaml_string"))) {
      stop("YAML mapping keys must be strings.", call. = FALSE)
    }
    names(value) <- vapply(keys, unclass, character(1))
  }
  value
}

rubric_fields <- function(x, required, optional, where) {
  keys <- names(x)
  if (!is.list(x) || is.null(keys) || anyDuplicated(keys)) {
    stop(sprintf("%s must be a mapping with unique keys.", where), call. = FALSE)
  }
  missing <- setdiff(required, keys)
  unknown <- setdiff(keys, c(required, optional))
  if (length(missing) || length(unknown)) {
    stop(paste0(where, ".",
                if (length(missing)) paste(" Missing fields:", paste(missing, collapse = ", ")),
                if (length(unknown)) paste(" Unknown fields:", paste(unknown, collapse = ", "))),
         call. = FALSE)
  }
}

rubric_sequence <- function(x, where) {
  if (!is.list(x) || !is.null(names(x))) {
    stop(sprintf("%s must be a sequence.", where), call. = FALSE)
  }
  x
}

rubric_wire_level <- function(x, where) {
  rubric_fields(x, "label", c("description", "numeric_value", "source_label"), where)
  label <- x[["label"]]
  source <- x[["source_label"]]
  if (inherits(label, "rubric_number_token")) {
    label <- rubric_source_label(unclass(label))
    if (is.null(source)) {
      source <- rubric_token(label)
    }
  }
  if (inherits(source, "rubric_number_token")) {
    source <- unclass(source)
  } else if (!is.null(source)) {
    source <- assessment_text(source, "source_label", 1L)
    if (!identical(source, label)) {
      stop("`source_label` must represent the same category as `label`.", call. = FALSE)
    }
    source <- NULL
  }
  code <- x[["numeric_value"]]
  if (!is.null(code)) {
    if (!inherits(code, "rubric_number_token")) {
      stop(sprintf("%s: `numeric_value` must be a finite number or null.", where),
           call. = FALSE)
    }
    code <- parse_decimal_labels(unclass(code))
  }
  description <- if ("description" %in% names(x)) x[["description"]] else ""
  rubric_level(label, description, code, source)
}

rubric_from_wire <- function(x) {
  rubric_fields(x, c("rubric_id", "name", "traits"), c("schema_version", "description"),
                "Rubric")
  if ("schema_version" %in% names(x) && !identical(x[["schema_version"]], rubric_token("1"))) {
    stop("`schema_version` must be the integer 1.", call. = FALSE)
  }
  traits <- rubric_sequence(x[["traits"]], "`traits`")
  traits <- lapply(seq_along(traits), function(i) {
    trait <- traits[[i]]
    where <- sprintf("Trait %d", i)
    rubric_fields(trait, c("trait_id", "name", "description", "levels"), character(), where)
    levels <- rubric_sequence(trait[["levels"]], paste(where, "levels"))
    levels <- lapply(seq_along(levels), function(j) {
      rubric_wire_level(levels[[j]], sprintf("%s, level %d", where, j))
    })
    rubric_trait(trait[["trait_id"]], trait[["name"]], trait[["description"]], levels)
  })
  description <- if ("description" %in% names(x)) x[["description"]] else ""
  rubric_spec(x[["rubric_id"]], x[["name"]], traits, description)
}

rubric_to_wire <- function(rubric) {
  traits <- lapply(rubric$traits, function(trait) {
    trait <- unclass(trait)
    trait$levels <- lapply(trait$levels, function(level) {
      level <- unclass(level)
      code <- level$numeric_value
      if (!is.null(code)) {
        level$numeric_value <- rubric_token(rubric_number_text(code))
      }
      if (!is.null(level$source_label)) {
        level$source_label <- rubric_token(level$source_label)
      }
      level
    })
    trait
  })
  c(list(schema_version = rubric_token("1")),
    unclass(rubric)[c("rubric_id", "name", "description")], list(traits = traits))
}

rubric_encode_scalar <- function(x, yaml = FALSE) {
  if (inherits(x, "rubric_number_token")) {
    token <- unclass(x)
    if (yaml && grepl("^-?[0-9]+e", token)) {
      token <- sub("e", ".0e", token, fixed = TRUE)
    }
    return(token)
  }
  if (is.null(x)) {
    return("null")
  }
  text <- as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
  if (yaml) {
    for (code in c(0x85, 0x2028, 0x2029)) {
      text <- gsub(intToUtf8(code), sprintf("\\u%04x", code), text, fixed = TRUE)
    }
  }
  text
}

rubric_encode_json <- function(x, indent = 0L) {
  if (!is.list(x)) {
    return(rubric_encode_scalar(x))
  }
  next_indent <- indent + 2L
  values <- vapply(x, rubric_encode_json, character(1), indent = next_indent)
  if (is.null(names(x))) {
    open <- "["
    close <- "]"
  } else {
    open <- "{"
    close <- "}"
    values <- paste0(vapply(names(x), rubric_encode_scalar, character(1)), ": ", values)
  }
  if (!length(values)) {
    return(paste0(open, close))
  }
  paste0(open, "\n", paste0(strrep(" ", next_indent), values, collapse = ",\n"),
         "\n", strrep(" ", indent), close)
}

rubric_encode_yaml <- function(x, indent = 0L) {
  prefix <- if (is.null(names(x))) rep("-", length(x)) else paste0(names(x), ":")
  unlist(Map(function(value, key) {
    line <- paste0(strrep(" ", indent), key)
    if (is.list(value)) {
      c(line, rubric_encode_yaml(value, indent + 2L))
    } else {
      paste(line, rubric_encode_scalar(value, yaml = TRUE))
    }
  }, x, prefix), use.names = FALSE)
}
