#' @rdname validate_scoring
#' @param result An envelope returned by [validate_scoring()] or
#'   [plan_scoring()].
#' @export
print_scoring_preflight <- function(result) {
  if (!is.list(result) || !identical(result[["schema_version"]], 1L) ||
      !result_string(result[["command"]]) || !is.list(result[["data"]])) {
    stop("Supply a result from validate_scoring() or plan_scoring().", call. = FALSE)
  }
  data <- result[["data"]]
  if (identical(result[["command"]], "validate") &&
      (identical(data[["valid"]], TRUE) || identical(data[["valid"]], FALSE)) &&
      result_count(data[["total_issues"]]) &&
      is.list(data[["issues"]])) {
    cat(if (data[["valid"]]) "Scoring validation passed.\n" else
      "Scoring validation rejected [validation].\n")
    if (result_count(data[["response_count"]])) {
      cat("Responses: ", data[["response_count"]], "\n", sep = "")
    }
    decisions <- data[["decisions"]]
    if (is.list(decisions) && identical(decisions[["detail_version"]], 1L) &&
        result_count(decisions[["logical_tasks"]]) &&
        result_count(decisions[["physical_requests"]])) {
      print_preflight_counts(decisions[["logical_tasks"]], decisions[["physical_requests"]])
    }
    cat("Validation issues: ", data[["total_issues"]], "\n", sep = "")
    diagnostics <- unique(vapply(data[["issues"]], preflight_issue_summary, character(1)))
    writeLines(utils::head(diagnostics, 3L))
    if (length(diagnostics) > 3L || isTRUE(data[["truncated"]])) {
      cat("See data$issues for the available issue details.\n")
    }
  } else if (identical(result[["command"]], "plan") &&
             result_count(data[["logical_tasks"]]) && result_count(data[["requests"]])) {
    cat("Scoring plan\n")
    route <- attr(result, "scoring_route", exact = TRUE)
    if (live_object(route) && all(vapply(route[c("provider", "endpoint", "model")],
                                         result_string, logical(1)))) {
      cat("Route: ", paste(route$provider, route$endpoint, sep = "/"),
          " / Model: ", route$model, "\n", sep = "")
      cat("Execution: ", if (result_string(route$mode)) route$mode else "backend default",
          "\n", sep = "")
      if (result_count(data[["response_count"]])) {
        cat("Responses: ", data[["response_count"]], "\n", sep = "")
      }
    }
    print_preflight_counts(data[["logical_tasks"]], data[["requests"]])
    input <- data[["estimated_input_tokens"]]
    output <- data[["estimated_output_tokens"]]
    cost <- data[["estimated_cost"]]
    cat("Backend token estimates: input ",
        if (result_count(input)) input else "unavailable",
        ", output ", if (result_count(output)) output else "unavailable", "\n", sep = "")
    cat("Backend cost estimate: ",
        if (result_number(cost) && cost >= 0) cost else "unavailable", "\n", sep = "")
  } else {
    stop("Supply a result from validate_scoring() or plan_scoring().", call. = FALSE)
  }
  invisible(result)
}

print_preflight_counts <- function(tasks, requests) {
  grouping <- if (requests > 0 && requests < tasks) {
    " (includes grouped requests)"
  } else if (requests > 0 && requests == tasks) {
    " (independent)"
  } else {
    ""
  }
  cat("Logical tasks: ", tasks, "\nPhysical requests: ", requests, grouping, "\n", sep = "")
}

preflight_issue_summary <- function(issue) {
  # The envelope can carry user-controlled text even in diagnostic fields.
  code <- if (is.list(issue)) issue[["code"]]
  hints <- c(
    unsupported_capability = "Check the requested provider, endpoint, model, mode and scoring controls.",
    unsupported = "Check which controls the requested route and mode support.",
    unknown_capability = "Check capability coverage for the exact provider, endpoint, model and mode.",
    capability_scope_mismatch = "Check that capability evidence matches the requested route and settings.",
    invalid_inputs = "Check the local response, rubric, exemplar and template sources.",
    incompatible_generation = "Review the requested reasoning and sampling controls together.",
    generation_out_of_range = "Review the supported range for the requested generation control.",
    invalid_grouping = paste(
      "Use nonempty fixed groups that cover each rubric trait exactly once.",
      "Split any fixed group that exceeds the configured or backend max_traits_per_request limit.",
      "For automatic grouping, set max_traits_per_request if the backend has no known limit."
    ),
    incompatible_levels = "Check the route's supported number of score levels per trait.",
    score_only = "Disable explanations or choose a route that supports them.",
    unsupported_cache_policy = "Check cache policy support for the exact route and installed backend.",
    implicit_cache_uncontrollable = "Review provider-managed caching behavior for this route.",
    unknown_context_limit = "Review the context limits for the requested model before running.",
    context_fit_unverified = "Review the context limits and planned inputs before running.",
    mixed_label_code = "Review the rubric's numeric score mapping and supply explicit codes if needed."
  )
  if (!result_string(code) || !code %in% names(hints)) {
    return("- Review the local scoring configuration and validation issues.")
  }
  field <- issue[["field"]]
  safe_fields <- c(
    "execution.mode", "execution.grouping", "execution.explanations", "execution.cache_policy",
    "execution.bulk_limits.tokens_per_minute", "generation", "generation.reasoning",
    "generation.temperature", "generation.top_p", "generation.max_output_tokens",
    "prompt.structured_output"
  )
  label <- if (result_string(field) && field %in% safe_fields) {
    paste0(code, " / ", field)
  } else {
    code
  }
  paste0("- [", label, "] ", hints[[code]])
}
