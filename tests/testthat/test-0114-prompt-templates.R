test_that("custom drafts commit exact UTF-8 source and are edited by copy", {
  source <- "\ufeff  caf\u00e9\r\n{{ rubric }}\n{{ output_instructions }}\r"
  template <- prompt_template(source, kind = "decisions")
  expect_identical(template$source, source)
  expect_identical(template$source_sha256,
                   digest::digest(charToRaw(enc2utf8(source)), "sha256", serialize = FALSE))
  expect_identical(validate_prompt_template(template), template)
  edited <- edit_prompt_template(template, function(x) paste0(x, "\n  "))
  expect_identical(edited$source, paste0(source, "\n  "))
  expect_identical(edited$kind, "decisions")
  expect_identical(edited$mode, "simple")
  expect_false(identical(edited$source_sha256, template$source_sha256))
  expect_identical(template$source, source)
  expect_identical(edit_prompt_template(template, function(x) NULL), template)
  expect_error(edit_prompt_template(template, function(x) "\t "), "nonblank")
  local_mocked_bindings(rubric_interactive = function() FALSE)
  expect_error(edit_prompt_template(template), "interactive R session")

  tampered <- template
  tampered$source <- edited$source
  expect_error(validate_prompt_template(tampered), "SHA-256 commitment")
  expect_error(prompt_template(NA_character_), "nonmissing text")
  expect_error(prompt_template(""), "nonblank")
  expect_error(prompt_template("text", mode = "executable"), "arg")
  malformed <- template
  malformed$mode <- c("simple", "advanced")
  expect_error(validate_prompt_template(malformed), "Template mode")
})

test_that("text import and export preserve bytes and require explicit replacement", {
  directory <- withr::local_tempdir()
  path <- file.path(directory, "question caf\u00e9.txt")
  source <- "\ufeff\r\n{% if exemplar_items %}{{ exemplars }}{% endif %}\n{{ rubric }}\r\n  "
  template <- prompt_template(source, "decisions", "advanced")
  expect_identical(write_prompt_template(template, path), path)
  expect_identical(readBin(path, "raw", n = file.size(path)), charToRaw(enc2utf8(source)))
  expect_identical(read_prompt_template(path, "decisions", "advanced"), template)

  revised <- edit_prompt_template(template, function(x) "Different question")
  expect_error(write_prompt_template(revised, path), "already exists")
  expect_identical(read_prompt_template(path, "decisions", "advanced"), template)
  write_prompt_template(revised, path, overwrite = TRUE)
  expect_identical(read_prompt_template(path, "decisions", "advanced"), revised)
  expect_error(write_prompt_template(revised, directory, overwrite = TRUE), "already exists")
  expect_error(write_prompt_template(revised, path, overwrite = NA), "overwrite")
  writeBin(as.raw(c(0x41, 0x00)), path)
  expect_error(read_prompt_template(path), "NUL")
  writeBin(as.raw(0xff), path)
  expect_error(read_prompt_template(path), "UTF-8")
  expect_error(read_prompt_template(directory), "existing local file")
})

test_that("interactive editing uses the configured editor and cleans up its copy", {
  draft <- prompt_template("Original\r\n", mode = "advanced")
  paths <- character()
  local_mocked_bindings(rubric_interactive = function() TRUE)
  withr::local_options(editor = function(file, title) {
    paths <<- c(paths, file)
    writeBin(charToRaw("Edited\n"), file)
    FALSE
  })
  expect_identical(edit_prompt_template(draft), draft)
  withr::local_options(editor = function(file, title) {
    paths <<- c(paths, file)
    writeBin(charToRaw("Edited\n"), file)
    TRUE
  })
  edited <- edit_prompt_template(draft)
  expect_identical(edited, prompt_template("Edited\n", mode = "advanced"))
  expect_length(paths, 2L)
  expect_false(any(dir.exists(dirname(paths))))
})

test_that("named registries preserve order and reload deterministic committed drafts", {
  directory <- withr::local_tempdir()
  first <- file.path(directory, "prompt-library.json")
  second <- file.path(directory, "copy.json")
  empty <- prompt_template_registry()
  expect_identical(list_prompt_templates(empty), character())
  save_prompt_templates(empty, first)
  expect_identical(load_prompt_templates(first), empty)
  draft <- prompt_template("{{ rubric }}\n{{ response }}\n{{ output_instructions }}")
  question <- prompt_template("{% if exemplar_items %}{{ exemplars }}{% endif %}\n{{ rubric }}",
                              "decisions", "advanced")
  registry <- register_prompt_template(empty, "02", draft)
  registry <- register_prompt_template(registry, "caf\u00e9", question)
  expect_identical(list_prompt_templates(registry), c("02", "caf\u00e9"))
  expect_identical(get_prompt_template(registry, "02"), draft)
  expect_identical(get_prompt_template(registry, "caf\u00e9"), question)
  expect_error(register_prompt_template(registry, "02", question), "already exists")
  expect_error(get_prompt_template(registry, "2"), "No custom template")
  expect_error(remove_prompt_template(registry, "2"), "No custom template")
  expect_error(register_prompt_template(empty, " leading", draft), "whitespace")
  expect_length(empty, 0L)

  expect_error(save_prompt_templates(registry, first), "already exists")
  save_prompt_templates(registry, first, overwrite = TRUE)
  restored <- load_prompt_templates(first)
  expect_identical(restored, registry)
  save_prompt_templates(restored, second)
  bytes <- function(path) readBin(path, "raw", n = file.size(path))
  expect_identical(bytes(second), bytes(first))
  revised <- register_prompt_template(restored, "02", question, overwrite = TRUE)
  expect_identical(list_prompt_templates(revised), list_prompt_templates(registry))
  expect_identical(get_prompt_template(revised, "02"), question)
  expect_identical(get_prompt_template(registry, "02"), draft)
  revised <- remove_prompt_template(revised, "02")
  expect_identical(list_prompt_templates(revised), "caf\u00e9")
  expect_identical(load_prompt_templates(first), registry)
})

test_that("registry import rejects ambiguous or changed records", {
  path <- withr::local_tempfile(fileext = ".json")
  template <- prompt_template("Inert source")
  entry <- c(list(name = "draft"), unclass(template))
  document <- list(schema_version = 1L, templates = list(entry))
  write_document <- function(x) writeLines(rubric_encode_json(x), path, useBytes = TRUE)
  changed <- document
  changed$schema_version <- 2L
  write_document(changed)
  expect_error(load_prompt_templates(path), "schema version")
  changed <- document
  changed$templates <- list(entry, entry)
  write_document(changed)
  expect_error(load_prompt_templates(path), "unique")
  changed$templates <- list(c(entry, list(mode = "advanced")))
  write_document(changed)
  expect_error(load_prompt_templates(path), "unique keys")
  changed$templates <- list(c(entry, list(unknown = TRUE)))
  write_document(changed)
  expect_error(load_prompt_templates(path), "Unknown fields")
  entry$source <- "Uncommitted source"
  changed$templates <- list(entry)
  write_document(changed)
  expect_error(load_prompt_templates(path), "SHA-256 commitment")
})

test_that("preset operations delegate to the verified console without catalog fallback", {
  listing <- "new_rubric_preset\tInstalled description.\n"
  launched <- list()
  local_mocked_bindings(
    rubricllm_backend = function(executable) {
      expect_identical(executable, "/backend")
      list(executable = executable, version = "test")
    },
    run_backend_process = function(executable, args, env) {
      expect_identical(executable, "/backend")
      expect_true(all(c("PYTHONDONTWRITEBYTECODE", "PYTHONUTF8") %in% names(env)))
      expect_false(any(grepl("API_KEY", names(env))))
      launched[[length(launched) + 1L]] <<- args
      if (identical(args, c("templates", "list"))) {
        return(list(status = 0L, stdout = listing))
      }
      expect_identical(args[c(1L, 2L, 4L)], c("templates", "init", "--output"))
      if (identical(args[[3L]], "--preset=new_rubric_preset")) {
        writeBin(charToRaw("{{ rubric }}\r\n{{ response }}"), args[[5L]])
        return(list(status = 0L, stdout = ""))
      }
      list(status = 2L, stdout = "opaque backend diagnostic")
    }
  )
  backend <- list(executable = "/backend")
  expect_identical(list_prompt_presets(backend), listing)
  copied <- get_prompt_preset("new_rubric_preset", backend)
  expect_identical(copied$source, "{{ rubric }}\r\n{{ response }}")
  expect_false(dir.exists(dirname(launched[[2L]][[5L]])))
  expect_error(get_prompt_preset("absent", backend), "Check the name",
               class = "rubricllm_backend_command_error")
  expect_false(dir.exists(dirname(launched[[3L]][[5L]])))
  expect_identical(prompt_spec(preset = "new_rubric_preset")$preset, "new_rubric_preset")
})
