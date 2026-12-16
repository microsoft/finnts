# Agent searches and forecast updates on a series whose name looks like a
# number. CSV type guessing reads "123" as the number 123, whose hash names no
# file that preparation or selection uses. Shared fixtures are in
# helper-agent-model-reuse.R and helper-agent-custom-models.R.

test_that("an Agent search and forecast update keep a numeric-looking series name", {
  skip_on_cran()
  responses <- c(
    reuse_proposal(models_to_run = "meanf---snaive"),
    reuse_proposal(models_to_run = "meanf---snaive", lag_periods = "1---2")
  )
  loop <- reuse_agent_loop(responses, reuse = TRUE, max_iter = 2, id = "123")
  expect_identical(nrow(get_best_agent_run(loop$info)), 1L)

  forecast <- reuse_agent_update(loop)
  expect_true(nrow(forecast) > 0)
  expect_identical(unique(as.character(forecast$Combo)), "123")
  files <- list.files(loop$args$project_info$path, recursive = TRUE)
  expect_false(any(grepl(hash_data(123), files, fixed = TRUE)))
  expect_true(any(grepl(hash_data("123"), files, fixed = TRUE)))
})

test_that("Agent EDA saves numeric-looking series under the names its searches read", {
  skip_on_cran()
  # a local search reads each series' EDA by the hash of its text name; EDA
  # used to save "123" under the number's hash, so the search stopped with a
  # missing-artifact error in any project with such a name
  path <- withr::local_tempdir()
  ids <- c("123", "007", "A1")
  input <- do.call(rbind, lapply(ids, function(id) reuse_loop_data(id = id)))
  info <- set_agent_info(project_info = set_project_info(project_name = "numeric-eda", path = path,
    combo_variables = "id", target_variable = "value", date_type = "month"),
    llm = reuse_agent_chat(reuse_proposal()), input_data = input, forecast_horizon = 2,
    back_test_scenarios = 1, run_global_models = TRUE)
  suppressMessages(eda_agent_workflow(info, parallel_processing = NULL, num_cores = 1))

  files <- list.files(file.path(path, "eda"))
  expect_false(any(grepl(hash_data(123), files, fixed = TRUE)))
  for (id in ids) {
    expect_no_error(load_eda_results(info, hash_data(id)))
  }
})
