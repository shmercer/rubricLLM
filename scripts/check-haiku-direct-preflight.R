# Run from check-ordinary-sonnet-batch.R on the shared installed Messages pin.
check_haiku_direct_preflight <- function(fixture, root, model, mechanism, publish) {
  traits <- fixture$traits[1:2]
  rubric <- subset_rubric_traits(fixture$rubric, traits)
  markdown <- file.path(root, "rubric.md")
  table <- file.path(root, "rubric.csv")
  write_rubric(rubric, markdown)
  write_rubric(read_rubric(markdown), table, layout = "long")
  rubric <- read_rubric(table, layout = "long")
  stopifnot(identical(as_rubric_table(rubric),
                      as_rubric_table(subset_rubric_traits(fixture$rubric, traits))))

  item <- "001"
  essay <- "A café can help visitors.\nHere is my example."
  responses <- rubric_responses(data.frame(ID = item, text = essay, note = "LOCAL-ONLY-NOTE"))
  input <- file.path(root, "responses.csv")
  write.csv(data.frame(item_id = responses$ID, text = responses$text), input,
            row.names = FALSE, fileEncoding = "UTF-8")
  cases <- data.frame(
    grouping = rep(c("grouped", "independent"), each = 4L),
    explanations = rep(c(FALSE, TRUE, TRUE, TRUE), 2L),
    order = rep(c("together", "together", "scores_first", "explanations_first"), 2L),
    effort = c(NA, NA, "low", "high", "medium", "xhigh", "max", NA),
    mode = c(NA, "adaptive", "adaptive", "adaptive", NA, NA, "adaptive", NA)
  )
  for (i in seq_len(nrow(cases))) {
    case <- cases[i, ]
    grouped <- identical(case$grouping, "grouped")
    effort <- if (!is.na(case$effort)) case$effort
    mode <- if (!is.na(case$mode)) case$mode
    name <- sprintf("haiku-%s-%s", case$grouping, if (case$explanations) case$order else "scores")
    source <- paste0(if (grouped) "all_12" else "one_trait", "_score_",
                     if (case$explanations) "explanation" else "only", ".txt")
    draft <- read_prompt_template(file.path(fixture$sources, "prompts", source))
    template <- file.path(root, paste0(name, ".txt"))
    write_prompt_template(draft, template)
    stopifnot(identical(read_prompt_template(template)$source, draft$source))
    spec <- scoring_spec("anthropic", "messages", model, input, rubric, capture = "full",
      generation = generation_spec(max_output_tokens = 4096L, effort = effort, mode = mode),
      execution = execution_spec("batch_native", grouping = case$grouping,
                                 explanations = case$explanations, cache_policy = "off"),
      prompt = prompt_spec(file = template, structured_output = "native",
                           native_mechanism = mechanism, output_order = case$order))
    if (i == 1L) {
      stopifnot(identical(validate_scoring(spec)$status, "ok"),
                identical(plan_scoring(spec)$status, "ok"))
    }
    run <- prepare_scoring_batch(spec, file.path(root, name))
    audit <- scoring_batch_provenance(run, publish(run))
    stopifnot(length(audit$members) == (if (grouped) 1L else 2L),
              nrow(audit$results) == 0L, length(audit$operations) == 0L)
    for (j in seq_along(audit$members)) {
      selected <- if (grouped) traits else traits[[j]]
      view <- preview_scoring(spec, item, selected[[1L]])$data
      member <- audit$members[[j]]$preparation
      directory <- dirname(run$batch$manifest)
      body <- jsonlite::parse_json(rawToChar(study_artifact_bytes(directory, member$payload)))
      schema <- body$output_config$format$schema
      order <- switch(case$order, together = "scores", scores_first = c("scores", "explanations"),
                      explanations_first = c("explanations", "scores"))
      score_fields <- c("trait_id", "category_label",
                        if (case$explanations && case$order == "together") "explanation")
      scores <- schema$properties$scores$items$anyOf
      if (is.null(scores)) scores <- list(schema$properties$scores$items)
      stopifnot(identical(body$model, model), identical(body$max_tokens, 4096L),
        identical(body$service_tier, "standard_only"),
        identical(view$output_commitment$selection$mechanism, mechanism),
        identical(study_text_bytes(view$text), study_artifact_bytes(directory, member$prompt)),
        identical(body$messages[[1L]]$content, view$text),
        grepl(essay, view$text, fixed = TRUE), !grepl("LOCAL-ONLY-NOTE", view$text, fixed = TRUE),
        identical(body$output_config$format, jsonlite::parse_json(
          view$output_commitment$projection$format_fragment_text)$output_config$format),
        identical(names(schema$properties), order), identical(unlist(schema$required), order),
        identical(vapply(scores, function(score) score$properties$trait_id$enum[[1L]], ""), selected),
        all(vapply(scores, function(score) {
          identical(names(score$properties), score_fields) &&
            identical(unlist(score$properties$category_label$enum), fixture$labels)
        }, logical(1))),
        identical("effort" %in% names(body$output_config), !is.null(effort)),
        identical(body$output_config$effort, effort),
        identical("thinking" %in% names(body), !is.null(mode)),
        identical(body$thinking$type, mode))
    }
    cat(name, "verified prompt, native schema and sealed reasoning for", length(audit$members), "members\n")
  }
}
