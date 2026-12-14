library(rubricLLM)
args <- commandArgs(TRUE)
setwd(args[[1L]])
backend <- args[[2L]]
writeLines('{"schema_version":1,"item_id":"01","text":"Synthetic."}', 'legacy-items.jsonl')
rubric <- rubric_spec('01', 'Fixture', list(rubric_trait('01', 'Evidence', '', c(Low=0, High=1))))
spec <- scoring_spec('gemini', 'models.generate_content', 'gemini-3.8-flash',
  'legacy-items.jsonl', rubric, prompt=prompt_spec(structured_output='text'),
  execution=execution_spec(mode='batch_native', grouping='grouped', cache_policy='off'))
run <- prepare_scoring_batch(spec, 'legacy-native', backend)
manifest <- jsonlite::read_json(run$batch$manifest)
stopifnot(identical(manifest$schema_version, 15L))
Sys.setenv(GOOGLE_API_KEY='synthetic-gemini-developer-original')
refused <- tryCatch(submit_scoring_batch(run, backend), error=identity)
stopifnot(inherits(refused, 'error'), identical(read_scoring_run('legacy-native')$outcome, 'prepared'),
          !dir.exists(file.path('legacy-native', '.batch-submit-attempted')))
cat('Historical text preparation remains offline; legacy execution is refused.\n')
