test_that("prepared cache evidence binds the selected markers to the exact native blocks", {
  spec <- scoring_spec("openai", "responses", "gpt-6-luna", "items.csv", prepared_fixture_rubric("02"),
    capture = "full", execution = execution_spec(mode = "batch_native", cache_policy = "explicit"),
    prompt = prompt_spec(structured_output = "native", native_mechanism = "openai.responses.text.format",
                         cache_breakpoints = list(list(after = "assessment")))
  )
  selection <- prepared_preview_selection(scoring_wire(spec), "001", "02")
  selection$traits <- setNames(spec$rubric$traits, "02")
  commitment <- function(text) {
    bytes <- charToRaw(enc2utf8(text))
    list(sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE),
         byte_length = length(bytes))
  }
  prefix <- "Scoring instructions. \u96ea\n"
  suffix <- "Response specific to this essay.\n"
  prompt <- paste0(prefix, suffix)
  body <- list(model = spec$model, input = list(list(role = "user", content = list(
    list(type = "input_text", text = prefix, prompt_cache_breakpoint = list(mode = "explicit")),
    list(type = "input_text", text = suffix)
  ))), prompt_cache_options = list(mode = "explicit"),
    text = list(format = list(type = "json_schema", strict = TRUE, schema = prepared_fixture_schema("02"))))
  payload <- rubric_encode_json(body)
  hash <- commitment(prefix)$sha256
  framed <- function(payload) {
    paste0('{"custom_id":"', hash, '","method":"POST","url":"/v1/responses","body":', payload, "}\n")
  }
  row <- commitment(framed(payload))
  entry <- list(
    request_uid = "request", attempt_id = "attempt", dependency_sha256 = hash, membership_sha256 = hash,
    response_sha256 = hash, left_response_sha256 = NULL, right_response_sha256 = NULL, exemplar_ids = list(),
    tasks = list(list(schema_version = 1L, task_id = "task", trait_id = "02", item_id = "001",
                      pair_uid = NULL, pair_id = NULL)),
    prompt = commitment(prompt), prompt_text = prompt, payload = commitment(payload), payload_text = payload,
    output_format = "native_json_schema", decisions = NULL,
    batch_member = list(shard_id = "shard", member_key = hash, position = 0L,
                        row_sha256 = row$sha256, row_bytes = row$byte_length),
    cache = list(version = 1L, policy = "explicit", qualification = "offline_candidate",
                 effective_ttl = "30m", provider_reference_tokens = 1024L,
                 prefixes = list(list(marker = list(after = "assessment"), prefix = commitment(prefix),
                                      cohort_sha256 = hash, matching_requests = 2L, estimated_tokens = NULL,
                                      warnings = list("unknown_tokens"))))
  )
  expect_identical(read_prepared_entry(entry, selection)$body, body)
  expect_null(read_prepared_entry(utils::modifyList(entry,
    list(batch_member = list(row_sha256 = hash))), selection))
  mismatch <- entry
  mismatch$cache$prefixes[[1L]]$prefix <- commitment(suffix)
  expect_null(read_prepared_entry(mismatch, selection))
  expect_null(read_prepared_entry(utils::modifyList(entry,
    list(cache = list(effective_ttl = "1h"))), selection))

  body$input[[1L]]$content[[2L]]$prompt_cache_breakpoint <- list(mode = "explicit")
  altered <- rubric_encode_json(body)
  row <- commitment(framed(altered))
  expect_null(read_prepared_entry(utils::modifyList(entry,
    list(payload = commitment(altered), payload_text = altered,
         batch_member = list(row_sha256 = row$sha256, row_bytes = row$byte_length))), selection))
})

test_that("Messages cache lifetime is optional and confined to the documented route", {
  spec <- scoring_spec("anthropic", "messages", "claude-sonnet-5-5", "items.csv", "rubric.yaml",
    execution = execution_spec(mode = "batch_native", cache_policy = "explicit"),
    prompt = prompt_spec(structured_output = "native", native_mechanism = "anthropic.messages.output_config.format",
                         cache_breakpoints = list(list(after = "assessment")), anthropic_cache_ttl = "1h")
  )
  expect_identical(jsonlite::parse_json(scoring_json(spec))$prompt$anthropic_cache_ttl, "1h")
  spec$prompt$anthropic_cache_ttl <- NULL
  expect_false("anthropic_cache_ttl" %in% names(jsonlite::parse_json(scoring_json(spec))$prompt))
  spec$prompt$anthropic_cache_ttl <- "1h"
  spec$execution$cache_policy <- "off"
  expect_error(scoring_json(spec), "requires explicit Anthropic Messages with cache breakpoints")
  expect_error(prompt_spec(anthropic_cache_ttl = "30m"), "anthropic_cache_ttl")
})

test_that("explicit prepared preview passes only the optional local token asset path", {
  spec <- scoring_spec("openai", "responses", "gpt-6-luna", "items.csv", "rubric.yaml",
    capture = "minimal", execution = execution_spec(mode = "batch_native", cache_policy = "explicit"),
    prompt = prompt_spec(structured_output = "native", native_mechanism = "openai.responses.text.format",
                         cache_breakpoints = list(list(after = "assessment")))
  )
  withr::local_envvar(c(TIKTOKEN_CACHE_DIR = "/local/token-assets", OPENAI_API_KEY = "test-credential"))
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    installed_backend_identity = function(backend, ...) {
      pin <- read_backend_pin(study_batch_backend_role)
      list(package_version = pin$version, package_payload_sha256 = pin$package_payload_sha256)
    },
    run_backend_process = function(executable, args, env, ...) {
      if (identical(args, c("templates", "preview", "--help"))) {
        expect_false("TIKTOKEN_CACHE_DIR" %in% names(env))
        return(list(status = 0L, stdout = "  --prepared   Inspect offline."))
      }
      expect_identical(unname(env["TIKTOKEN_CACHE_DIR"]), "/local/token-assets")
      expect_false("OPENAI_API_KEY" %in% names(env))
      data <- list(prepared_request_preview_version = 1L, availability = "minimal_capture",
                   preparation_run_id = NULL, provider = NULL, endpoint = NULL, model = NULL,
                   mode = NULL, task_kind = NULL, wire_format = NULL, requests = list())
      envelope <- list(schema_version = 1L, command = "templates preview", status = "ok",
                       run_id = NULL, run_status = NULL, artifacts = scoring_map(list()), data = data, error = NULL)
      list(status = 0L, stdout = rubric_encode_json(envelope))
    }
  )
  expect_identical(preview_scoring(spec, "001", backend = "fixture", prepared = TRUE)$data$availability,
                   "minimal_capture")
})
