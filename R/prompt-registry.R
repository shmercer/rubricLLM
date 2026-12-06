#' Manage an explicit registry of custom prompt drafts
#'
#' @param registry A registry created with `prompt_template_registry()` or
#'   [load_prompt_templates()].
#' @param name An exact, case-sensitive registry name.
#' @param template A [prompt_template()] object.
#' @param overwrite Whether to replace an existing entry. Defaults to `FALSE`.
#' @return The constructor, register and remove functions return a registry.
#'   List returns the registered names in registration order. Get returns the
#'   named template, and fails for an unknown name.
#' @details Registry operations return values in memory. Assign the registry
#'   returned by register or remove to keep the change. Save and load an
#'   explicit project file with [save_prompt_templates()] and
#'   [load_prompt_templates()]. Name lookup uses only the supplied registry.
#'   For installed presets, use [list_prompt_presets()] and [get_prompt_preset()].
#' @examples
#' drafts <- prompt_template_registry()
#' question <- prompt_template(
#'   "{{ rubric }}\n{{ exemplars }}\n{{ output_instructions }}",
#'   kind = "decisions"
#' )
#' drafts <- register_prompt_template(drafts, "question", question)
#' list_prompt_templates(drafts)
#' @export
prompt_template_registry <- function() {
  structure(list(), class = "rubricllm_prompt_registry")
}

#' @rdname prompt_template_registry
#' @export
list_prompt_templates <- function(registry) {
  if (!inherits(registry, "rubricllm_prompt_registry") || !is.list(registry) ||
      (length(registry) && is.null(names(registry)))) {
    stop("Supply a registry from prompt_template_registry() or load_prompt_templates().",
         call. = FALSE)
  }
  keys <- assessment_text(as.character(names(registry)), "registry names", kind = "id")
  assessment_unique(keys, "registry names")
  keys
}

#' @rdname prompt_template_registry
#' @export
get_prompt_template <- function(registry, name) {
  name <- prompt_registry_name(registry, name)
  checked <- validate_prompt_template(registry[[name]])
  checked
}

#' @rdname prompt_template_registry
#' @export
register_prompt_template <- function(registry, name, template, overwrite = FALSE) {
  name <- assessment_text(name, "name", 1L, "id")
  prompt_overwrite(overwrite)
  if (name %in% list_prompt_templates(registry) && !overwrite) {
    stop("Template name already exists. Use `overwrite = TRUE` to replace the entry.",
         call. = FALSE)
  }
  registry[[name]] <- validate_prompt_template(template)
  registry
}

#' @rdname prompt_template_registry
#' @export
remove_prompt_template <- function(registry, name) {
  name <- prompt_registry_name(registry, name)
  registry[[name]] <- NULL
  registry
}

prompt_registry_name <- function(registry, name) {
  name <- assessment_text(name, "name", 1L, "id")
  if (!name %in% list_prompt_templates(registry)) {
    stop("No custom template with that name is registered.", call. = FALSE)
  }
  name
}

#' Save or load a project prompt registry
#'
#' @param registry A [prompt_template_registry()] object.
#' @param path An explicit local file path for the JSON registry.
#' @param overwrite Whether to replace a registry file. Defaults to `FALSE`.
#' @return `save_prompt_templates()` invisibly returns the path.
#'   `load_prompt_templates()` returns the validated registry.
#' @details Version 1 is UTF-8 JSON with an ordered `templates` array.
#'   Each entry stores the name, kind, mode, source and its SHA-256 commitment.
#'   Use [edit_prompt_template()] followed by registration to revise a
#'   committed source. Use [read_prompt_template()] to import editable text.
#'   See [write_prompt_template()] for filesystem requirements.
#' @export
save_prompt_templates <- function(registry, path, overwrite = FALSE) {
  keys <- list_prompt_templates(registry)
  entries <- lapply(keys, function(name) {
    c(list(name = name), unclass(validate_prompt_template(registry[[name]])))
  })
  json <- rubric_encode_json(list(schema_version = 1L, templates = entries))
  prompt_write_source(paste0(json, "\n"), path, overwrite)
}

#' @rdname save_prompt_templates
#' @export
load_prompt_templates <- function(path) {
  wire <- rubric_json_read(prompt_read_source(path))
  rubric_fields(wire, c("schema_version", "templates"), character(), "Prompt registry")
  if (!identical(wire$schema_version, rubric_token("1"))) {
    stop("Unsupported prompt registry schema version.", call. = FALSE)
  }
  registry <- prompt_template_registry()
  fields <- c("name", "kind", "mode", "source", "source_sha256")
  entries <- rubric_sequence(wire$templates, "Prompt registry templates")
  for (entry in entries) {
    rubric_fields(entry, fields, character(), "Prompt registry entry")
    draft <- structure(entry[fields[-1L]], class = "rubricllm_prompt_template")
    name <- assessment_text(entry$name, "name", 1L, "id")
    if (name %in% names(registry)) {
      stop("Prompt registry names must be unique.", call. = FALSE)
    }
    registry[[name]] <- validate_prompt_template(draft)
  }
  registry
}
