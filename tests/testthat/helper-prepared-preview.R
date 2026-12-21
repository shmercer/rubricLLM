preflight_envelope <- function(command, data, error = NULL) {
  list(schema_version = 1L, command = command,
       status = if (is.null(error)) "ok" else "error",
       run_id = NULL, run_status = NULL, artifacts = setNames(list(), character()),
       data = data, error = error)
}

preflight_process <- function(envelope, status = 0L) {
  list(status = status, stdout = rubric_encode_json(envelope), stderr = "private stderr fixture")
}

prepared_fixture_rubric <- function(ids) {
  rubric_spec("preview", "Preview rubric", lapply(ids, function(id) {
    rubric_trait(id, paste("Trait", id), "Read the response.",
                 c("00" = 1, "01" = 7))
  }))
}

prepared_fixture_schema <- function(ids, explanations = FALSE) {
  object <- function(properties) list(type = "object", properties = properties,
                                     required = as.list(names(properties)), additionalProperties = FALSE)
  alternatives <- lapply(ids, function(id) {
    fields <- list(trait_id = list(type = "string", enum = list(id)),
                   category_label = list(type = "string", enum = list("00", "01")))
    if (explanations) fields$explanation <- list(type = "string")
    object(fields)
  })
  object(list(scores = list(type = "array", items = list(anyOf = alternatives))))
}
