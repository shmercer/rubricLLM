test_that("Anthropic original wave limits follow the sealed partition", {
  manifest <- list(
    task_kind = "rubric", capture = "full", execution = list(cache_policy = "off"),
    batch_shard_count = 1L, batch_member_count = 4L,
    ordinary_partition = list(max_requests = 512L, max_input_bytes = 4194304L,
                              max_result_source_bytes = 33554432L)
  )
  run <- list(batch = list(summary = list(jobs = 1L)))
  local_mocked_bindings(read_anthropic_batch_preparation = function(run) manifest)

  expect_true(check_anthropic_wave_preparation(run))
  expanded <- manifest$ordinary_partition
  manifest$ordinary_partition$max_input_bytes <- 33554432L
  expect_true(check_anthropic_wave_preparation(run))
  for (partition in list(
    modifyList(expanded, list(max_requests = 513L)),
    modifyList(expanded, list(max_input_bytes = 33554433L)),
    modifyList(expanded, list(max_result_source_bytes = 33554431L)),
    modifyList(expanded, list(max_result_source_bytes = 33554433L)),
    list(max_requests = 128L, max_input_bytes = 100000L)
  )) {
    manifest$ordinary_partition <- partition
    expect_error(check_anthropic_wave_preparation(run), class = "rubricllm_backend_protocol_error")
  }

  manifest$batch_shard_count <- run$batch$summary$jobs <- 2L
  expect_false(check_anthropic_wave_preparation(run))
  manifest$ordinary_partition$max_input_bytes <- 100001L
  expect_error(check_anthropic_wave_preparation(run), class = "rubricllm_backend_protocol_error")
  manifest$ordinary_partition <- expanded
  manifest$batch_member_count <- 1025L
  expect_error(check_anthropic_wave_preparation(run), class = "rubricllm_backend_protocol_error")

  manifest$batch_member_count <- 4L
  run$provider <- "anthropic"
  run$endpoint <- "messages"
  run$model <- "claude-haiku-5-5"
  run$batch$summary <- NULL
  run$batch$original_shards <- list("first", "second")
  expect_true(check_anthropic_wave_preparation(run))
})
