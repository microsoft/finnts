# Model reuse between hierarchical global Agent iterations (R/agent_model_reuse.R):
# copied node models must reconcile to the same forecasts as the models they
# were copied from. Shared fixtures are in helper-agent-model-reuse.R.

test_that("a hierarchical global iteration copies node models and reconciles to the same forecasts", {
  skip_on_cran()
  skip_if_not_installed("xgboost")
  path <- withr::local_tempdir()
  source <- reuse_global_iteration(path, 0, forecast_approach = "grouped_hierarchy")
  plan <- plan_agent_model_reuse(reuse_agent(), NULL, reuse_history(list(source)), reuse_global_run_name(1))
  counts <- reuse_fit_counter()
  # xgboost doesn't use seasonal periods, so every node's model is copied and
  # a full rerun would produce the source's forecasts
  reused <- reuse_global_iteration(path, 1, seasonal_period = c(4, 6), reuse = plan,
    forecast_approach = "grouped_hierarchy")
  expect_identical(c(counts$untuned, counts$tuned), c(0, 0))

  # every node's saved forecasts and the reconciled forecast, by name without the run
  forecast_texts <- function(info) {
    prefix <- paste0(hash_data(info$project_name), "-", hash_data(info$run_name), "-")
    files <- list.files(file.path(info$path, "forecasts"), full.names = TRUE)
    files <- files[startsWith(basename(files), prefix)]
    stats::setNames(lapply(files, readLines), sub(prefix, "", basename(files), fixed = TRUE))
  }
  reused_texts <- forecast_texts(reused)
  expect_true(any(endsWith(names(reused_texts), "-reconciled.csv")))
  expect_gt(sum(endsWith(names(reused_texts), "-global_models.csv")), 4)
  expect_identical(reused_texts, forecast_texts(source))
  accuracy <- function(info) read_selection_file(info, "logs")$weighted_mape
  expect_identical(accuracy(reused), accuracy(source))
})
