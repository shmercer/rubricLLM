rubric_decimal_pattern <- "\\A-?(?:0|[1-9][0-9]*)(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?\\z"
rubric_yaml_raw_forbidden <- "[\u0001-\u0008\u000b\u000c\u000e-\u001f\u007f-\u0084\u0086-\u009f\ufeff\ufffe\uffff]"

rubric_number_text <- function(x) {
  text <- formatC(x, digits = 17L, format = "g", decimal.mark = ".", flag = "#")
  # Keep an explicit decimal point: YAML 1.1 expects one before an exponent.
  sub("\\.(e|$)", ".0\\1", text)
}

rubric_source_label <- function(token, field = "source_label") {
  token <- assessment_text(token, field, 1L)
  if (!grepl(rubric_decimal_pattern, token, perl = TRUE)) {
    stop(sprintf("`%s` must be a JSON number token.", field), call. = FALSE)
  }
  if (!grepl("[.eE]", token)) {
    return(if (token == "-0") "0" else token)
  }

  value <- parse_decimal_labels(token)
  if (!is.finite(value)) {
    stop(sprintf("`%s` must be finite.", field), call. = FALSE)
  }
  sign <- if (startsWith(token, "-")) "-" else ""
  paste0(sign, rubric_float_label(abs(value)))
}

rubric_float_label <- function(value) {
  if (value == 0) {
    return("0.0")
  }
  # JudgmentLLM uses Python's shortest round-tripping float label, with fixed
  # notation for exponents -4 through 15 and a decimal point for whole floats.
  for (precision in 0:16) {
    scientific <- formatC(value, digits = precision, format = "e", decimal.mark = ".")
    coefficient <- gsub(".", "", sub("e.*$", "", scientific), fixed = TRUE)
    exponent <- as.integer(sub("^.*e", "", scientific))
    rounded <- parse_decimal_labels(scientific)
    if (rounded == value) {
      break
    }

    # Near powers of two, the round-trip interval is asymmetric. When the
    # nearest decimal falls outside it, check the adjacent one toward the value.
    neighbor <- rubric_decimal_neighbor(coefficient, exponent, up = rounded < value)
    candidate <- paste0(neighbor$coefficient, "e", neighbor$exponent - precision)
    if (parse_decimal_labels(candidate) == value) {
      coefficient <- neighbor$coefficient
      exponent <- neighbor$exponent
      break
    }
  }
  coefficient <- sub("0+$", "", coefficient)
  size <- nchar(coefficient)
  if (exponent >= -4L && exponent < 16L) {
    point <- exponent + 1L
    if (point <= 0L) {
      return(paste0("0.", strrep("0", -point), coefficient))
    }
    if (point >= size) {
      return(paste0(coefficient, strrep("0", point - size), ".0"))
    }
    return(paste0(substr(coefficient, 1L, point), ".", substring(coefficient, point + 1L)))
  }
  mantissa <- if (size == 1L) coefficient else {
    paste0(substr(coefficient, 1L, 1L), ".", substring(coefficient, 2L))
  }
  paste0(mantissa, sprintf("e%+03d", exponent))
}

rubric_decimal_neighbor <- function(coefficient, exponent, up) {
  # Work in decimal digits so a 17-digit coefficient does not round in R.
  digits <- utf8ToInt(coefficient) - 48L
  edge <- if (up) 9L else 0L
  places <- which(digits != edge)
  if (!length(places)) {
    digits <- c(1L, rep(0L, length(digits) - 1L))
    exponent <- exponent + 1L
  } else {
    place <- utils::tail(places, 1L)
    digits[place] <- digits[place] + if (up) 1L else -1L
    digits[seq_along(digits) > place] <- 9L - edge
    if (digits[[1L]] == 0L) {
      digits[] <- 9L
      exponent <- exponent - 1L
    }
  }
  list(coefficient = intToUtf8(digits + 48L), exponent = exponent)
}

rubric_token <- function(text) {
  structure(text, class = "rubric_number_token")
}

rubric_json_read <- function(text, redact_errors = FALSE) {
  validation <- jsonlite::validate(text)
  if (!isTRUE(validation)) {
    if (!redact_errors) jsonlite::parse_json(text)
    # The validator's diagnostic can quote input. Read only its numeric offset.
    offset <- attr(validation, "offset", exact = TRUE)
    if (is.integer(offset) && length(offset) == 1L && !is.na(offset)) {
      stop(sprintf("Invalid JSON near byte %d.", offset), call. = FALSE)
    }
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
  if (redact_errors) {
    decode_error <- function(condition) stop("Could not decode JSON.", call. = FALSE)
    parsed <- tryCatch(jsonlite::parse_json(text), error = decode_error, warning = decode_error)
  } else {
    parsed <- jsonlite::parse_json(text)
  }
  rubric_json_decode(parsed)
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
  if (grepl(rubric_yaml_raw_forbidden, text, perl = TRUE)) {
    stop("YAML contains a code point that must be escaped.", call. = FALSE)
  }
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
  # Walk node boundaries before libyaml can expand aliases or discard tags.
  # Inside quoted or block scalars, the same indicators are ordinary text.
  flow <- 0L
  quote <- ""
  block <- NULL
  previous_indent <- -1L
  plain_indent <- pending_indent <- NULL
  ambiguous <- paste0("^(?:[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}(?:T.*)?|",
                      "[+-]?[0-9]+(?:[:_][0-9_]+)+)$")
  for (i in seq_along(lines)) {
    line <- lines[[i]]
    width <- nchar(line)
    indent <- attr(regexpr("^ *", line), "match.length")
    if (!is.null(block)) {
      if (!nzchar(trimws(line))) {
        next
      }
      if (indent >= block$minimum) {
        if (block$infer) {
          block <- list(minimum = indent, infer = FALSE)
        }
        next
      }
      block <- NULL
    }
    if (!nzchar(quote) && grepl("^[[:blank:]]*(?:#|$)", line, perl = TRUE)) {
      next
    }

    node <- is.null(plain_indent) || (flow == 0L && indent <= plain_indent)
    if (node) {
      plain_indent <- NULL
    }
    quoted_key <- FALSE
    column <- indent
    parent <- if (!is.null(pending_indent) && indent > pending_indent) pending_indent else indent
    line <- sub("^---(?=[[:blank:]]|$)", "", line, perl = TRUE)
    while (nzchar(line)) {
      if (nzchar(quote)) {
        pattern <- if (quote == '"') '^(?:[^"\\\\]++|\\\\.)*+' else "^(?:[^']++|'')*+"
        span <- attr(regexpr(pattern, line, perl = TRUE), "match.length")
        if (span < 0L) {
          stop(sprintf("Could not scan quoted YAML near line %d.", i), call. = FALSE)
        }
        if (quote == '"') {
          fragment <- substr(line, 1L, span)
          escaped <- gregexpr('\\\\(?:x[0-9a-fA-F]{2}|u[0-9a-fA-F]{4}|U[0-9a-fA-F]{8}|.)',
                              fragment, perl = TRUE)
          if (any(regmatches(fragment, escaped)[[1L]] %in%
                  c("\\0", "\\x00", "\\u0000", "\\U00000000"))) {
            stop("YAML text cannot contain a NUL character.", call. = FALSE)
          }
        }
        line <- substring(line, span + 1L)
        if (!startsWith(line, quote)) {
          break
        }
        line <- substring(line, 2L)
        quote <- ""
        node <- FALSE
        quoted_key <- TRUE
        next
      }

      line <- sub("^[[:blank:]]+", "", line)
      if (!nzchar(line) || startsWith(line, "#")) {
        break
      }
      position <- width - nchar(line)
      first <- substr(line, 1L, 1L)
      colon <- if (flow > 0L) ":(?=[[:blank:]]|[][{},]|$)" else ":(?=[[:blank:]]|$)"
      if (grepl(paste0("^", colon), line, perl = TRUE) ||
          (flow > 0L && quoted_key && first == ":")) {
        parent <- column
        node <- TRUE
      } else if (flow > 0L && first %in% c("]", "}", ",")) {
        if (first != ",") {
          flow <- flow - 1L
        }
        node <- first == ","
      } else if (node && grepl("^[?-](?=[[:blank:]]|$)", line, perl = TRUE)) {
        parent <- position
      } else if (node && first %in% c('"', "'")) {
        quote <- first
        column <- position
      } else if (node && first %in% c("[", "{")) {
        flow <- flow + 1L
      } else if (node &&
                 (first %in% c("!", "&", "*") || grepl("^<<[[:blank:]]*(?=[:#]|$)", line, perl = TRUE))) {
        stop(sprintf("YAML tags, anchors, aliases and merge keys are unsupported (line %d).",
                     i), call. = FALSE)
      } else if (node && flow == 0L &&
                 grepl("^[|>](?:[1-9][+-]?|[+-][1-9]?)?(?:[[:blank:]]+#.*|[[:blank:]]*)$",
                       line, perl = TRUE)) {
        header <- sub("[[:blank:]].*$", "", line)
        indicator <- gsub("[^1-9]", "", header)
        base <- if (position == indent) previous_indent else parent
        block <- if (nzchar(indicator)) {
          list(minimum = base + as.integer(indicator), infer = FALSE)
        } else {
          list(minimum = base + 1L, infer = TRUE)
        }
        break
      } else {
        # A quote embedded in a plain scalar does not begin a quoted scalar.
        separators <- paste0(colon, "|[[:blank:]]+#", if (flow > 0L) "|[][{},]")
        end <- regexpr(separators, line, perl = TRUE)[[1L]]
        if (end == -1L) {
          end <- nchar(line) + 1L
        }
        if (end == 1L) {
          stop(sprintf("Malformed YAML token near line %d.", i), call. = FALSE)
        }
        if (node) {
          column <- position
          plain_indent <- parent
          scalar <- trimws(substr(line, 1L, end - 1L))
          if (grepl(ambiguous, scalar, perl = TRUE)) {
            stop(sprintf("Quote YAML text resembling dates or nondecimal numbers (line %d).",
                         i), call. = FALSE)
          }
        }
        line <- substring(line, end)
        node <- FALSE
        quoted_key <- FALSE
        next
      }
      line <- substring(line, 2L)
      plain_indent <- NULL
      quoted_key <- FALSE
    }
    pending_indent <- if (node && !nzchar(quote) && is.null(block)) parent else NULL
    previous_indent <- parent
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
    # Escape both disallowed raw characters and characters YAML treats as line breaks.
    pattern <- paste0(rubric_yaml_raw_forbidden, "|[\u0085\u2028\u2029]")
    locations <- gregexpr(pattern, text, perl = TRUE)
    regmatches(text, locations) <- lapply(regmatches(text, locations), function(chars) {
      sprintf("\\u%04x", utf8ToInt(paste0(chars, collapse = "")))
    })
  }
  text
}

rubric_encode_json <- function(x, indent = 0L) {
  if (!is.list(x)) {
    return(rubric_encode_scalar(x))
  }
  if (!length(x)) {
    return(if (is.null(names(x))) "[]" else "{}")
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
