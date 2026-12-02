# Reuse chains, restarts, series IDs, weekly runs and inner pools
# (R/agent_model_reuse.R). Shared fixtures are in helper-agent-model-reuse.R.

test_that("a copy of a copied model comes from the newest source and matches a full rerun", {
  skip_on_cran()
  path <- withr::local_tempdir()
  models <- c("meanf", "snaive")
  first <- reuse_iteration(path, 0, models)
  second <- reuse_iteration(path, 1, models, lag_periods = c(1, 2),
    reuse = plan_agent_model_reuse(reuse_agent(), hash_data("A"), reuse_history(list(first)), reuse_run_name(1)))
  plan <- plan_agent_model_reuse(reuse_agent(), hash_data("A"), reuse_history(list(first, second)), reuse_run_name(2))
  expect_identical(plan$sources$run_name, reuse_run_name(c(1, 0)))

  sources <- character()
  real <- read_exact_artifact
  local_mocked_bindings(read_exact_artifact = function(run_info, ...) {
    sources <<- c(sources, run_info$run_name)
    real(run_info, ...)
  })
  counts <- reuse_fit_counter()
  third <- reuse_iteration(path, 2, models, rolling_window_periods = c(3, 6), reuse = plan)
  expect_identical(counts$untuned, 0)
  expect_true(reuse_run_name(1) %in% sources)
  expect_false(reuse_run_name(0) %in% sources)

  fresh <- reuse_iteration(path, 3, models, rolling_window_periods = c(3, 6))
  expect_reuse_outputs_identical(third, fresh)

  # rerunning the finished reusing iteration neither fits nor changes outputs
  before <- reuse_file_text(third, "forecasts", "-single_models")
  reuse_iteration(path, 2, models, rolling_window_periods = c(3, 6), reuse = plan)
  expect_identical(counts$untuned, 2)
  expect_identical(reuse_file_text(third, "forecasts", "-single_models"), before)
})

test_that("weekly runs and numeric-looking series names reuse exactly", {
  skip_on_cran()
  numeric <- reuse_compare(list(models = c("meanf", "snaive")),
    list(models = c("meanf", "snaive"), lag_periods = c(1, 2)), id = "123")
  expect_identical(numeric$fits, c(0, 0))
  expect_reuse_outputs_identical(numeric$reused, numeric$fresh, "123")

  data <- reuse_series(id = "W", periods = 104, by = "week")
  settings <- function(...) {
    list(models = c("meanf", "snaive"), data = data, date_type = "week", weekly_to_daily = FALSE, ...)
  }
  weekly <- reuse_compare(settings(), settings(lag_periods = c(1, 2)), id = "W",
    agent = reuse_agent(weekly_to_daily = FALSE, date_type = "week"))
  expect_identical(weekly$fits, c(0, 0))
  expect_reuse_outputs_identical(weekly$reused, weekly$fresh, "W")
})

test_that("an iteration whose models are all reused starts no inner worker pool", {
  skip_on_cran()
  path <- withr::local_tempdir()
  models <- c("meanf", "snaive")
  first <- reuse_iteration(path, 0, models)
  plan <- plan_agent_model_reuse(reuse_agent(), hash_data("A"), reuse_history(list(first)), reuse_run_name(1))
  requested <- list()
  real <- par_start
  local_mocked_bindings(par_start = function(run_info, parallel_processing, num_cores, task_length, inner = FALSE) {
    if (inner) requested <<- c(requested, list(parallel_processing))
    real(run_info, parallel_processing, num_cores, task_length, inner)
  })
  reused <- reuse_iteration(path, 1, models, lag_periods = c(1, 2), inner_parallel = TRUE, reuse = plan)
  expect_true(length(requested) > 0)
  expect_true(all(vapply(requested, is.null, logical(1))))
  # outputs don't depend on inner parallelism
  fresh <- reuse_iteration(path, 2, models, lag_periods = c(1, 2))
  expect_reuse_outputs_identical(reused, fresh)
})
