#' Add, update, remove or subset rubric traits
#'
#' @param rubric A [rubric_spec()] object.
#' @param trait A [rubric_trait()] object to append (`add_rubric_trait()`) or
#'   use as a replacement identified by its existing ID (`update_rubric_trait()`).
#' @param trait_ids Nonempty character vector of unique, existing trait IDs.
#' @return A new validated [rubric_spec()] with the same rubric ID, name and
#'   shared guidance. Each retained trait keeps its level order and coding.
#' @details Adding appends a new trait after the existing traits. Updating
#'   replaces a whole trait in its original position. Removing or subsetting
#'   retains traits in the original rubric order, regardless of the order of
#'   `trait_ids`. At least one trait must remain. Changes are made in memory.
#'   Use [write_rubric()] to save a revision to an explicit path.
#' @export
#' @examples
#' draft <- rubric_template()
#' evidence <- rubric_trait("evidence", "Evidence", "", c(Absent = 0, Strong = 7))
#' analytic <- add_rubric_trait(draft, evidence)
#' analytic <- update_rubric_trait(analytic, rubric_trait(
#'   "evidence", "Use of evidence", "Consider relevance.", c(Absent = 0, Strong = 7)
#' ))
#' subset_rubric_traits(analytic, "evidence")
#' identical(remove_rubric_traits(analytic, "evidence"), draft)
add_rubric_trait <- function(rubric, trait) {
  rubric <- validate_rubric_object(rubric)
  rubric$traits <- c(rubric$traits, list(trait))
  validate_rubric_object(rubric)
}

#' @rdname add_rubric_trait
#' @export
update_rubric_trait <- function(rubric, trait) {
  rubric <- validate_rubric_object(rubric)
  if (!inherits(trait, "rubric_trait")) {
    stop("`trait` must be a rubric_trait object.", call. = FALSE)
  }
  position <- rubric_trait_positions(rubric, trait$trait_id, "trait$trait_id")
  rubric$traits[[position]] <- trait
  validate_rubric_object(rubric)
}

#' @rdname add_rubric_trait
#' @export
remove_rubric_traits <- function(rubric, trait_ids) {
  rubric <- validate_rubric_object(rubric)
  positions <- rubric_trait_positions(rubric, trait_ids, "trait_ids")
  if (length(positions) == length(rubric$traits)) {
    stop("Removing those traits would leave an empty rubric.", call. = FALSE)
  }
  rubric$traits <- rubric$traits[-positions]
  rubric
}

#' @rdname add_rubric_trait
#' @export
subset_rubric_traits <- function(rubric, trait_ids) {
  rubric <- validate_rubric_object(rubric)
  positions <- rubric_trait_positions(rubric, trait_ids, "trait_ids")
  rubric$traits <- rubric$traits[sort(positions)]
  rubric
}

rubric_trait_positions <- function(rubric, ids, field) {
  ids <- assessment_text(ids, field, kind = "id")
  if (!length(ids)) {
    stop(sprintf("`%s` must select at least one trait.", field), call. = FALSE)
  }
  assessment_unique(ids, field)
  positions <- match(ids, vapply(rubric$traits, "[[", character(1), "trait_id"))
  if (anyNA(positions)) {
    assessment_invalid(field, "contains unknown trait IDs", is.na(positions))
  }
  positions
}
