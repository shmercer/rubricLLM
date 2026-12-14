library(rubricLLM)
args <- commandArgs(TRUE); root <- args[[1]]; console <- args[[2]]; model <- args[[3]]; grouping <- args[[4]]
setwd(root)
Sys.unsetenv(c('GOOGLE_API_KEY', 'GEMINI_API_KEY'))
writeLines(jsonlite::toJSON(list(schema_version=1L,item_id='007',text='Synthetic response.'),auto_unbox=TRUE),'items.jsonl')
rubric <- rubric_spec('001','Fixture',lapply(c('01','02'),function(id) rubric_trait(id,paste('Trait',id),'Evidence',list(rubric_level('00','Basic',1),rubric_level('01','Strong',7)))))
writeLines(c('Assess this response.','{{ rubric }}','{{ output_instructions }}','{{ response }}'),'prompt.txt')
spec <- scoring_spec('gemini','models.generate_content',model,'items.jsonl',rubric,prompt=prompt_spec(file='prompt.txt',structured_output='native',output_order='together',native_mechanism='gemini.generate_content.response_json_schema'),generation=generation_spec(max_output_tokens=128L),execution=execution_spec(mode='batch_native',grouping=grouping,cache_policy='off',explanations=FALSE),capture='full')
preview <- preview_scoring(spec,'007','01',backend=console); stopifnot(identical(preview$data$availability,'exact'))
run <- prepare_scoring_batch(spec, 'run', backend=console)
stopifnot(scoring_status(run, backend=console)$data$batch$accepted_jobs == 0L)
missing <- tryCatch(submit_scoring_batch(run, backend=console), error=identity)
stopifnot(inherits(missing, 'rubricllm_backend_command_error'),
          identical(read_scoring_run('run')$outcome, 'prepared'),
          !dir.exists(file.path('run', '.batch-submit-attempted')),
          scoring_status(run, backend=console)$data$batch$unresolved_operations == 0L)
Sys.setenv(GOOGLE_API_KEY='synthetic-gemini-developer-original')
run <- submit_scoring_batch(run,backend=console)
stopifnot(length(run$batch$accepted_jobs)==1L)
cat('FIRST_OK\n')
