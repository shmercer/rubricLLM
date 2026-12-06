scoring_from_document <- function(document) {
  required <- c("schema_version", "task_kind", "provider", "endpoint", "model", "input", "rubric")
  neutral <- list(criteria = list(), pairs = NULL, seed = NULL, allow_ties = FALSE)
  if (is.list(document) && identical(document[["schema_version"]], rubric_token("4"))) {
    neutral["pair_presentations"] <- list(NULL)
  }
  sections <- c("generation", "execution", "prompt")
  rubric_fields(document, required,
                c(sections, "exemplars", "normalization", "account_scope", "capture",
                  "output_path", "strict_capabilities", names(neutral)), "Scoring configuration")
  version <- document[["schema_version"]]
  if (!identical(version, rubric_token("3")) && !identical(version, rubric_token("4"))) {
    scoring_invalid("schema_version", "must be the integer 3 or 4")
  }
  if (!identical(document[["task_kind"]], "rubric")) {
    scoring_invalid("task_kind", "must be 'rubric'")
  }
  for (field in intersect(names(neutral), names(document))) {
    if (!identical(document[[field]], neutral[[field]])) {
      scoring_invalid(field, "is inapplicable to rubric scoring")
    }
  }
  spec <- document[setdiff(names(document), c("task_kind", "normalization", names(neutral)))]
  spec$schema_version <- as.integer(version)
  if (is.list(spec$rubric)) spec$rubric <- rubric_from_wire(spec$rubric)
  if ("exemplars" %in% names(spec) && !is.character(spec$exemplars)) {
    spec$exemplars <- lapply(rubric_sequence(spec$exemplars, "exemplars"), scoring_import_exemplar)
  }
  if ("normalization" %in% names(document)) {
    norm <- document[["normalization"]]
    rubric_fields(norm, character(), "probability_sum_tolerance", "normalization")
    spec[names(norm)] <- norm
  }
  for (name in intersect(sections, names(spec))) {
    section <- spec[[name]]
    if (name == "generation" && is.null(section)) next
    section <- scoring_import_control(section)
    if (!is.list(section) || is.null(names(section))) {
      scoring_invalid(name, "must be a JSON object")
    }
    if (name == "execution" && !is.null(section[["groups"]])) {
      section$groups <- lapply(rubric_sequence(section$groups, "execution.groups"),
                               scoring_import_ids, field = "execution.groups")
    }
    if (name == "prompt" && "exemplar_ids_by_trait" %in% names(section)) {
      field <- "prompt.exemplar_ids_by_trait"
      selection <- section$exemplar_ids_by_trait
      if (is.null(names(selection))) scoring_invalid(field, "must be a JSON object")
      section$exemplar_ids_by_trait <- stats::setNames(lapply(selection, scoring_import_ids, field),
                                                       names(selection))
    }
    spec[[name]] <- structure(section, class = paste0("rubricllm_", name, "_spec"))
  }
  spec$input <- scoring_import_control(spec$input)
  spec <- structure(spec, class = "scoring_spec")
  scoring_wire(spec)
  scoring_import_numbers(spec)
}

# Keep empty JSON arrays distinct while the shared validators check objects.
scoring_import_control <- function(x) {
  if (!is.list(x)) return(x)
  if (identical(x, list())) return(structure(x, class = "scoring_empty_array"))
  x[] <- lapply(x, scoring_import_control)
  x
}

scoring_import_ids <- function(x, field) {
  vapply(rubric_sequence(x, field), assessment_text, character(1),
         field = field, size = 1L, kind = "id")
}

scoring_import_exemplar <- function(x) {
  rubric_fields(x, c("exemplar_id", "text"), c("schema_version", "scores", "rationales", "metadata"),
                "Exemplar")
  if ("schema_version" %in% names(x) && !identical(x[["schema_version"]], rubric_token("1"))) {
    scoring_invalid("exemplar.schema_version", "must be the integer 1")
  }
  if ("metadata" %in% names(x) && is.null(names(x[["metadata"]]))) {
    scoring_invalid("exemplar.metadata", "must be a JSON object")
  }
  for (field in intersect(c("scores", "rationales"), names(x))) {
    values <- x[[field]]
    if (is.null(names(values))) scoring_invalid(field, "must be a JSON object")
    x[[field]] <- stats::setNames(vapply(values, function(value) {
      if (field == "scores" && inherits(value, "rubric_number_token")) {
        return(rubric_source_label(unclass(value), field))
      }
      assessment_text(value, field, 1L)
    }, character(1)), names(values))
  }
  do.call(rubric_exemplar, x[setdiff(names(x), "schema_version")])
}

scoring_import_numbers <- function(x) {
  if (inherits(x, "rubric_number_token")) {
    token <- unclass(x)
    if (grepl("[.eE]", token)) return(as.numeric(token))
    integer <- suppressWarnings(as.integer(token))
    # Keep large JSON integers exact through R, including exemplar metadata.
    if (!is.na(integer)) return(integer)
  } else if (is.list(x)) {
    if (inherits(x, "scoring_empty_array")) return(list())
    x[] <- lapply(x, scoring_import_numbers)
  }
  x
}
