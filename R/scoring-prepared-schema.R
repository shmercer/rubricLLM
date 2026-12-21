valid_prepared_rubric_schema <- function(schema, tasks, selection) {
  ids <- vapply(tasks, `[[`, "", "trait_id")
  traits <- selection$traits[ids]
  if (any(vapply(traits, is.null, logical(1)))) return(FALSE)
  gemini <- identical(selection$provider, "gemini")
  order <- selection$output_order
  root <- switch(order, together = "scores", scores_first = c("scores", "explanations"),
                 explanations_first = c("explanations", "scores"))
  if (!prepared_schema_object(schema, root, gemini)) return(FALSE)
  fields <- schema[["properties"]]
  scores <- fields[["scores"]]
  if (!prepared_schema_array(scores, length(ids), gemini)) return(FALSE)
  items <- scores[["items"]]
  if (!identical(names(items), "anyOf")) return(FALSE)
  alternatives <- items[["anyOf"]]
  if (!preview_array(alternatives, is.list) || length(alternatives) != length(ids)) return(FALSE)
  score_fields <- c("trait_id", "category_label",
                    if (selection$explanations && identical(order, "together")) "explanation")
  for (i in seq_along(ids)) {
    member <- alternatives[[i]]
    if (!prepared_schema_object(member, score_fields, gemini)) return(FALSE)
    properties <- member[["properties"]]
    labels <- vapply(traits[[i]]$levels, `[[`, "", "label")
    category <- properties[["category_label"]]
    if (!prepared_schema_enum(properties[["trait_id"]], ids[[i]]) ||
        !prepared_schema_enum(category, labels) ||
        ("explanation" %in% score_fields &&
         !identical(properties[["explanation"]], list(type = "string")))) return(FALSE)
  }
  if (identical(order, "together")) return(TRUE)
  explanations <- fields[["explanations"]]
  if (!selection$explanations || !prepared_schema_array(explanations, length(ids), gemini)) return(FALSE)
  member <- explanations[["items"]]
  prepared_schema_object(member, c("trait_id", "text"), gemini) &&
    prepared_schema_enum(member[["properties"]][["trait_id"]], ids) &&
    identical(member[["properties"]][["text"]], list(type = "string"))
}

prepared_schema_object <- function(node, properties, gemini) {
  keys <- c("type", "properties", "required", "additionalProperties",
            if (gemini) "propertyOrdering")
  live_object(node) && setequal(names(node), keys) && identical(node[["type"]], "object") &&
    identical(names(node[["properties"]]), properties) &&
    identical(node[["required"]], as.list(properties)) &&
    identical(node[["additionalProperties"]], FALSE) &&
    (!gemini || identical(node[["propertyOrdering"]], as.list(properties)))
}

prepared_schema_array <- function(node, n, gemini) {
  keys <- c("type", "items", if (gemini) c("minItems", "maxItems"))
  if (!live_object(node) || !identical(node[["type"]], "array") ||
      !live_object(node[["items"]]) || !setequal(names(node), keys)) return(FALSE)
  !gemini || (identical(node[["minItems"]], n) && identical(node[["maxItems"]], n))
}

prepared_schema_enum <- function(node, values) {
  live_object(node) && setequal(names(node), c("type", "enum")) &&
    identical(node[["type"]], "string") && identical(node[["enum"]], as.list(values))
}
