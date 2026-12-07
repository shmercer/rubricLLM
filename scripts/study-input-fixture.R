# Original JudgmentLLM #39 fixture shared by the installed study input checks.
read_study_rubric <- function(study) {
  sources <- file.path(study, "sources", "rubric")
  rubric <- read_rubric(file.path(sources, "rubric_12_traits.yaml"))
  traits <- vapply(rubric$traits, `[[`, "", "trait_id")
  labels <- c("0", "1", "2")
  codes <- c(0, 1, 2)
  levels <- as_rubric_table(rubric)
  # The source declares string labels and leaves numeric codes implicit.
  stopifnot(length(traits) == 12L, !anyDuplicated(traits),
            identical(levels$label, rep(labels, 12L)),
            all(is.na(levels$numeric_value)))
  list(sources = sources, rubric = rubric, traits = traits, labels = labels, codes = codes)
}

read_study_input_fixture <- function(study) {
  fixture <- read_study_rubric(study)
  archive <- readLines(file.path(study, "native-previews.jsonl.gz.base64"))
  archive <- memDecompress(jsonlite::base64_dec(paste0(archive, collapse = "")),
                           "gzip", asChar = TRUE)
  goldens <- lapply(strsplit(archive, "\n", fixed = TRUE)[[1L]], jsonlite::parse_json)
  cases <- data.frame(
    scenario = c("grouped_scores", "grouped_explanations",
                 "independent_scores", "independent_explanations"),
    template = c("all_12_score_only", "all_12_score_explanation",
                 "one_trait_score_only", "one_trait_score_explanation"),
    grouping = rep(c("grouped", "independent"), each = 2L),
    explanations = rep(c(FALSE, TRUE), 2L),
    cap = c(4096L, 8192L, 2048L, 4096L)
  )
  c(fixture, list(goldens = goldens, cases = cases))
}

study_text_bytes <- function(text) charToRaw(enc2utf8(text))

study_sha256 <- function(bytes) digest::digest(bytes, algo = "sha256", serialize = FALSE)

study_artifact_bytes <- function(run_dir, artifact) {
  path <- file.path(run_dir, artifact$relative_path)
  bytes <- readBin(path, "raw", n = file.size(path))
  stopifnot(length(bytes) == artifact$byte_length,
            identical(study_sha256(bytes), artifact$sha256))
  bytes
}
