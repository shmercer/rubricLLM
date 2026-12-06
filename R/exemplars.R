#' Prepare optional reference examples
#'
#' Create an exemplar with reference text and optional annotations, then
#' validate an ordered collection for a rubric.
#'
#' @param exemplar_id One nonempty character ID without surrounding whitespace
#'   or ASCII control characters.
#' @param text One character string of reference text, kept verbatim.
#' @param scores A named character vector mapping trait IDs to exact category
#'   labels. Use `character()` for no scores.
#' @param rationales A named character vector mapping trait IDs to rationale
#'   text. Use `character()` for no rationales.
#' @param metadata Optional named list of JSON data stored with the reference
#'   example. Use named lists for objects and unnamed lists for arrays.
#' @param exemplars An ordered list of `rubric_exemplar` objects. The list may
#'   be empty.
#' @param rubric A `rubric_spec` object used to validate annotations and scope.
#' @param responses Optional `rubric_responses` for checking that exemplar IDs
#'   and IDs of responses to be scored are disjoint.
#' @param exemplar_ids_by_trait Optional named list of ordered character vectors
#'   of exemplar IDs, keyed by trait ID. Use `character()` for a trait with
#'   no examples. With a nonempty collection, a supplied list must cover every
#'   rubric trait.
#' @details Scores and rationales are independently optional. A scope can select
#'   an unannotated example for any trait, or an annotated example for any of
#'   its annotated traits. Omit the scope to leave selection unspecified.
#'   JudgmentLLM Decisions requires an explicit scope when using exemplars.
#'   Each selected ID must occur once per trait. The same example can be
#'   selected for more than one eligible trait. `NULL` skips the optional
#'   response overlap check.
#' @return `rubric_exemplar()` returns an S3 list of the record fields.
#'   `rubric_exemplars()` returns an S3 list with the records and trait selection.
#'   `print()` and `summary()` display counts without reference or rationale text.
#' @export
#' @examples
#' clarity <- rubric_trait("01", "Clarity", "", c(Low = 0, High = 4))
#' rubric <- rubric_spec("001", "Writing", list(clarity))
#' anchor <- rubric_exemplar("007", "  A synthetic reference.\n",
#'                           scores = c("01" = "High"))
#' examples <- rubric_exemplars(list(anchor), rubric,
#'                              exemplar_ids_by_trait = list("01" = "007"))
#' summary(examples)
rubric_exemplar <- function(exemplar_id, text, scores = character(),
                            rationales = character(), metadata = NULL) {
  exemplar_id <- assessment_text(exemplar_id, "exemplar_id", 1L, "id")
  text <- assessment_text(text, "text", 1L)
  scores <- assessment_annotations(scores, "scores", "label")
  rationales <- assessment_annotations(rationales, "rationales", "text")
  record <- list(exemplar_id = unname(exemplar_id), text = unname(text),
                 scores = scores, rationales = rationales)
  if (!missing(metadata)) {
    if (!is.vector(metadata, "list")) scoring_invalid("exemplar.metadata", "must be a named list")
    record$metadata <- exemplar_json_value(scoring_map(metadata), "exemplar.metadata", object = TRUE)
  }
  structure(record, class = "rubric_exemplar")
}

exemplar_json_value <- function(x, field, object = FALSE, encode = FALSE) {
  if (is.vector(x, "list")) {
    keys <- names(x)
    if ((object && is.null(keys)) || anyDuplicated(keys)) {
      scoring_invalid(field, "must be a JSON object with unique keys")
    }
    if (!is.null(keys)) assessment_text(keys, field)
    x[] <- lapply(x, exemplar_json_value, field = field, encode = encode)
    return(x)
  }
  if (is.null(x)) return(NULL)
  if (inherits(x, "rubric_number_token")) {
    token <- scoring_number_token(x, field)
    if (!grepl("[.eE]", token) || is.finite(as.numeric(token))) return(x)
  }
  if (is.character(x)) return(unname(assessment_text(x, field, 1L)))
  if (scoring_number(x)) return(if (encode) scoring_number_wire(x) else unname(x))
  if (is.logical(x)) return(scoring_value(x, "bool", field))
  scoring_invalid(field, "must contain only JSON values")
}

assessment_annotations <- function(x, field, kind) {
  keys <- assessment_keys(x, field)
  values <- unname(assessment_text(x, field, kind = kind))
  if (length(values)) {
    names(values) <- keys
  }
  values
}

assessment_keys <- function(x, field) {
  if (!length(x)) {
    return(character())
  }
  keys <- assessment_text(names(x), paste(field, "trait IDs"), kind = "id")
  assessment_unique(keys, paste(field, "trait IDs"))
  keys
}

#' @rdname rubric_exemplar
#' @export
rubric_exemplars <- function(exemplars = list(), rubric, responses = NULL,
                             exemplar_ids_by_trait) {
  assessment_objects(exemplars, "rubric_exemplar", "exemplars")
  if (!inherits(rubric, "rubric_spec")) {
    stop("`rubric` must be a rubric_spec object.", call. = FALSE)
  }
  rubric <- do.call(rubric_spec, unclass(rubric))
  exemplars <- lapply(unname(exemplars), function(exemplar) {
    do.call(rubric_exemplar, unclass(exemplar))
  })
  ids <- vapply(exemplars, "[[", character(1), "exemplar_id")
  assessment_unique(ids, "exemplar_id")
  if (!is.null(responses)) {
    if (!inherits(responses, "rubric_responses")) {
      stop("`responses` must be a rubric_responses object.", call. = FALSE)
    }
    if (any(ids %in% rubric_responses(responses)$ID)) {
      stop("Exemplar IDs overlap IDs in `responses`.", call. = FALSE)
    }
  }
  labels <- lapply(rubric$traits, function(trait) {
    vapply(trait$levels, "[[", character(1), "label")
  })
  names(labels) <- vapply(rubric$traits, "[[", character(1), "trait_id")
  annotated <- lapply(exemplars, function(exemplar) {
    traits <- union(names(exemplar$scores), names(exemplar$rationales))
    if (!all(traits %in% names(labels))) {
      stop("Exemplar annotation refers to an unknown trait ID.", call. = FALSE)
    }
    for (trait in names(exemplar$scores)) {
      if (!exemplar$scores[[trait]] %in% labels[[trait]]) {
        stop("Exemplar score refers to an unknown category label for its trait.",
             call. = FALSE)
      }
    }
    traits
  })

  selection <- list()
  if (!missing(exemplar_ids_by_trait)) {
    selection <- exemplar_selection(exemplar_ids_by_trait, names(labels), ids, annotated)
  }
  structure(list(exemplars = exemplars, exemplar_ids_by_trait = selection),
            class = "rubric_exemplars")
}

exemplar_selection <- function(selection, traits, ids, annotated) {
  if (!is.vector(selection, "list")) {
    stop("`exemplar_ids_by_trait` must be a named list.", call. = FALSE)
  }
  keys <- assessment_keys(selection, "exemplar_ids_by_trait")
  if (!all(keys %in% traits) || (length(ids) && !setequal(keys, traits))) {
    stop("`exemplar_ids_by_trait` must cover the known rubric traits when exemplars are supplied.",
         call. = FALSE)
  }
  field <- "exemplar_ids_by_trait"
  for (i in seq_along(keys)) {
    trait <- keys[[i]]
    selected <- unname(assessment_text(selection[[i]], field, kind = "id"))
    assessment_unique(selected, field)
    index <- match(selected, ids)
    if (anyNA(index)) {
      stop("`exemplar_ids_by_trait` selects an unknown exemplar ID.", call. = FALSE)
    }
    if (!all(vapply(annotated[index], function(x) !length(x) || trait %in% x,
                    logical(1)))) {
      stop("`exemplar_ids_by_trait` selects an exemplar annotated only for another trait.",
           call. = FALSE)
    }
    selection[[i]] <- selected
  }
  names(selection) <- if (length(keys)) keys else NULL
  selection
}

#' @rdname rubric_exemplar
#' @param x,object A `rubric_exemplars` object.
#' @param ... Additional arguments (unused).
#' @export
summary.rubric_exemplars <- function(object, ...) {
  data.frame(
    exemplar_id = vapply(object$exemplars, "[[", character(1), "exemplar_id"),
    scores = vapply(object$exemplars, function(x) length(x$scores), integer(1)),
    rationales = vapply(object$exemplars, function(x) length(x$rationales), integer(1))
  )
}

#' @rdname rubric_exemplar
#' @export
print.rubric_exemplars <- function(x, ...) {
  cat("<rubric_exemplars>\n")
  print(summary(x), row.names = FALSE)
  invisible(x)
}
