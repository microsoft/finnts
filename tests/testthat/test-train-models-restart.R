# Restart behavior of train_models() for multi-series runs with global models.
# A run can stop between its fit write, its per-series forecast writes and the
# final training-log write; a retry must neither skip unwritten series nor
# leave the log without its training fields.

# Train one copy of the shared prepared run with local and global models once,
# and return its run info. Restart cases copy outputs from it.
restart_trained_run <- local({
  cache <- new.env(parent = emptyenv())
  function() {
    if (is.null(cache$info)) {
      cache$info <- speedup_run(withr::local_tempdir(.local_envir = cache))
      train_models(cache$info, run_global_models = TRUE, run_local_models = TRUE, seed = 123)
    }
    cache$info
  }
})

# Copy the prepared run into `path` (its log has no training fields) and add
# the trained run's fits and the forecast files `keep` selects from their
# names. Returns the copy's run info.
restart_copy <- function(path, keep = function(files) files) {
  trained <- restart_trained_run()
  info <- speedup_run(path)
  for (folder in c("models", "forecasts")) {
    files <- fs::dir_ls(fs::path(trained$path, folder))
    if (folder == "forecasts") files <- keep(files)
    fs::file_copy(files, fs::path(path, folder, fs::path_file(files)))
  }
  info
}

# Count recipe reads, one per trained series task, while training still runs.
count_training_tasks <- function(env = parent.frame()) {
  calls <- new.env()
  calls$n <- 0
  real <- get_recipe_data
  testthat::local_mocked_bindings(get_recipe_data = function(...) {
    calls$n <- calls$n + 1
    real(...)
  }, .env = env)
  calls
}

test_that("a retry after every output was written records training without fitting", {
  skip_on_cran()
  skip_if_not_installed("xgboost")
  info <- restart_copy(withr::local_tempdir())
  expect_false("seed" %in% names(read_selection_file(info, "logs")))
  calls <- count_training_tasks()

  train_models(info, run_global_models = TRUE, run_local_models = TRUE, seed = 123)

  expect_identical(calls$n, 0)
  log <- read_selection_file(info, "logs")
  expect_true(as.logical(log$run_global_models))
  expect_true(as.logical(log$run_local_models))
  expect_equal(as.numeric(log$seed), 123)
  expect_false(as.logical(log$negative_forecast))
})

test_that("a retry after a partial global write trains the global task again", {
  skip_on_cran()
  skip_if_not_installed("xgboost")
  missing <- paste0("-", hash_data("B"), "-global_models.csv")
  info <- restart_copy(withr::local_tempdir(), function(files) files[!endsWith(files, missing)])
  calls <- count_training_tasks()

  train_models(info, run_global_models = TRUE, run_local_models = TRUE, seed = 123)

  # only the All-Data task runs; both series already have local forecasts
  expect_identical(calls$n, 1)
  global <- fs::dir_ls(fs::path(info$path, "forecasts"), glob = "*-global_models.csv")
  expect_length(global, 2)
  expect_true(as.logical(read_selection_file(info, "logs")$run_global_models))
})

test_that("a changed negative_forecast on a trained run raises the changed-input error", {
  skip_on_cran()
  skip_if_not_installed("xgboost")
  info <- restart_trained_run()
  before <- fs::file_info(fs::dir_ls(fs::path(info$path, "forecasts")))$modification_time

  expect_error(
    train_models(info, run_global_models = TRUE, run_local_models = TRUE, seed = 123,
      negative_forecast = TRUE),
    "Inputs have recently changed in 'train_models'[\\s\\S]*negative_forecast", perl = TRUE
  )
  expect_identical(fs::file_info(fs::dir_ls(fs::path(info$path, "forecasts")))$modification_time, before)
})

test_that("global training completion needs a forecast file for every prepared series", {
  files <- tibble::tibble(
    Combo = c("a", "b", "a", "b"),
    Run_Type = c("single_models.csv", "single_models.csv", "global_models.csv", "global_models.parquet")
  )
  expect_false(global_training_complete(files, c("a", "b"), "csv"))
  files$Run_Type[4] <- "global_models.csv"
  expect_true(global_training_complete(files, c("a", "b"), "csv"))
  expect_false(global_training_complete(files[0, ], character(), "csv"))
})
