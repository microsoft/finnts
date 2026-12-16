# Model reuse between global Agent iterations (R/agent_model_reuse.R): a later
# global iteration copies the built-in global models an earlier one trained
# on identical inputs, and its saved outputs match a full rerun's.

test_that("global iterations plan from earlier global iterations of the same version only", {
  run <- function(name, version = 1) {
    tibble::tibble(run_name = name, agent_version = version, run_global_models = TRUE, run_local_models = FALSE,
      global_model_recipes = "R1", feature_selection = FALSE, seed = 123, date_type = "month",
      weekly_to_daily = TRUE)
  }
  all <- hash_data("all")
  logs <- dplyr::bind_rows(
    run(paste0("agent_rid_", all, "_20260101T000000Z_0")),
    run(paste0("agent_rid_", all, "_20260101T000000Z_1")),
    run(paste0("agent_rid_", all, "_20260101T000000Z_2"), version = 2),
    run(paste0("agent_rid_", hash_data("A"), "_20260101T000000Z_0")),
    run(paste0("agent_other_", all, "_20260101T000000Z_0")),
    run(paste0("agent_rid_", all))
  )
  history <- tibble::tibble(agent_version = 1)
  attr(history, "run_logs") <- logs
  current <- paste0("agent_rid_", all, "_20260101T000000Z_3")

  plan <- plan_agent_model_reuse(reuse_agent(), NULL, history, current)
  expect_identical(plan$sources$run_name, paste0("agent_rid_", all, "_20260101T000000Z_", c(1, 0)))
  # a local search never takes global iterations as sources
  local <- plan_agent_model_reuse(reuse_agent(), hash_data("A"), history,
    paste0("agent_rid_", hash_data("A"), "_20260101T000000Z_1"))
  expect_identical(local$sources$run_name, paste0("agent_rid_", hash_data("A"), "_20260101T000000Z_0"))
  off <- reuse_agent()
  off$model_reuse <- FALSE
  expect_null(plan_agent_model_reuse(off, NULL, history, current))
  expect_null(plan_agent_model_reuse(reuse_agent(date_type = "week"), NULL, history, current))

  # global matches use the global model ID; custom global models are never keyed
  log <- utils::modifyList(as.list(logs[1, ]), list(models_to_run = "xgboost---chronos2---custom_mean",
    forecast_horizon = 3, external_regressors = NA, lag_periods = NA))
  plan$sources$models_to_run <- "xgboost---chronos2---custom_mean"
  plan$sources$forecast_horizon <- 3
  plan$sources$external_regressors <- NA
  plan$sources$lag_periods <- NA
  matches <- match_agent_model_reuse(plan, log,
    tibble::tibble(Model_Name = c("xgboost", "chronos2", "custom_mean"), Model_Recipe = "R1"),
    model_type = "global")
  expect_identical(unique(matches$Model_ID), c("xgboost--global--R1", "chronos2--global--R1"))
})

test_that("a global iteration copies unchanged global models and matches a full rerun", {
  skip_on_cran()
  skip_if_not_installed("xgboost")
  path <- withr::local_tempdir()
  first <- reuse_global_iteration(path, 0, stationary = TRUE)
  plan <- plan_agent_model_reuse(reuse_agent(), NULL, reuse_history(list(first)), reuse_global_run_name(1))
  expect_identical(plan$sources$run_name, reuse_global_run_name(0))

  counts <- reuse_fit_counter()
  listings <- 0
  real_list <- list_files
  testthat::local_mocked_bindings(list_files = function(...) {
    listings <<- listings + 1
    real_list(...)
  })
  # xgboost doesn't use seasonal periods, so it is copied
  reused <- reuse_global_iteration(path, 1, stationary = TRUE, seasonal_period = c(4, 6), reuse = plan)
  expect_identical(c(counts$untuned, counts$tuned), c(0, 0))
  reused_listings <- listings
  fresh <- reuse_global_iteration(path, 2, stationary = TRUE, seasonal_period = c(4, 6))
  expect_identical(c(counts$untuned, counts$tuned), c(0, 1))
  # reuse reads exact paths only; it adds no directory listing
  expect_identical(reused_listings, listings - reused_listings)

  for (id in c("A", "B", "C")) {
    expect_identical(reuse_file_text(reused, "forecasts", "-global_models", id),
      reuse_file_text(fresh, "forecasts", "-global_models", id))
  }
  log_fields <- function(info) {
    log <- read_selection_file(info, "logs")
    fields <- as.list(log[setdiff(names(log), c("run_name", "created"))])
    attr(fields, "problems") <- NULL
    fields
  }
  expect_identical(log_fields(reused), log_fields(fresh))
  fits <- function(info) {
    read_exact_artifact(info, local_artifact_path(info, "models", "-single_models", hash_data("All-Data"),
      extension = "rds"))
  }
  reused_fits <- fits(reused)
  fresh_fits <- fits(fresh)
  expect_identical(reused_fits$Model_ID, "xgboost--global--R1")
  expect_identical(reused_fits$Model_ID, fresh_fits$Model_ID)
  new_data <- read_selection_file(fresh, "prep_data", "-R1", "A")
  expect_equal(predict(reused_fits$Model_Fit[[1]], new_data), predict(fresh_fits$Model_Fit[[1]], new_data))
})

test_that("a global setting the model uses, or an incomplete source, trains it again", {
  skip_on_cran()
  skip_if_not_installed("xgboost")
  path <- withr::local_tempdir()
  first <- reuse_global_source(path)
  plan <- plan_agent_model_reuse(reuse_agent(), NULL, reuse_history(list(first)), reuse_global_run_name(1))
  counts <- reuse_fit_counter()

  # xgboost's lag features change, so it trains again
  reuse_global_iteration(path, 1, lag_periods = c(1, 2), reuse = plan)
  expect_identical(counts$tuned, 1)

  # one series' copy lacks a back-test row, as a failed fold leaves it
  forecast_path <- local_artifact_path(first, "forecasts", "-global_models", hash_data("B"))
  saved <- read_exact_artifact(first, forecast_path, character_columns = c("Combo", "Combo_ID", "Model_ID"))
  drop <- which(saved$Train_Test_ID == 2)[1]
  write_data(saved[-drop, ], "B", first, "data", "forecasts", "-global_models")
  reuse_global_iteration(path, 2, seasonal_period = c(4, 6), reuse = plan)
  expect_identical(counts$tuned, 2)
})

test_that("global reuse reads series files on an I/O pool and in this process when the pool fails", {
  skip_on_cran()
  skip_if_not_installed("xgboost")
  path <- withr::local_tempdir()
  first <- reuse_global_source(path)
  plan <- plan_agent_model_reuse(reuse_agent(), NULL, reuse_history(list(first)), reuse_global_run_name(1))
  paths <- local_artifact_path(first, "forecasts", "-global_models", vapply(c("A", "B", "C"), hash_data, character(1)))
  sequential <- read_agent_reuse_forecasts(first, paths)
  pool <- new.env()
  pool$chunks <- 0
  pool$closed <- character()
  pool$fail <- FALSE
  # a stand-in pool that runs its tasks in this process
  testthat::local_mocked_bindings(
    series_io_pool = function(...) "stub-pool",
    series_io_close = function(cl) pool$closed <- c(pool$closed, cl),
    series_io_apply = function(cl, items, task) {
      if (identical(task, read_agent_reuse_chunk)) {
        if (pool$fail) stop("lost worker")
        pool$chunks <- pool$chunks + length(items)
      }
      lapply(items, series_io_try, task = task)
    }
  )

  expect_equal(read_agent_reuse_forecasts(first, paths, "stub-pool"), sequential, ignore_attr = "problems")
  expect_identical(pool$chunks, 3)
  pool$fail <- TRUE
  expect_equal(read_agent_reuse_forecasts(first, paths, "stub-pool"), sequential, ignore_attr = "problems")
  pool$fail <- FALSE

  counts <- reuse_fit_counter()
  reuse_global_iteration(path, 1, seasonal_period = c(4, 6), reuse = plan)
  expect_identical(counts$tuned, 0)
  expect_identical(pool$chunks, 6)
  expect_true("stub-pool" %in% pool$closed)

  # an error reading a series' file is raised, never taken as a missing file
  testthat::local_mocked_bindings(series_io_apply = function(cl, items, task) {
    list(simpleError("storage access denied"))
  })
  expect_error(read_agent_reuse_forecasts(first, paths, "stub-pool"), "storage access denied", fixed = TRUE)
})

test_that("a global submission hands training its reuse plan and keeps it out of finalization", {
  agent_info <- artifact_test_agent(withr::local_tempdir())
  artifact_test_eda(agent_info)
  agent_info$agent_version <- 1
  agent_info$model_reuse <- TRUE
  source <- paste0("agent_", agent_info$run_id, "_", hash_data("all"), "_20260101T000000Z_0")
  history <- tibble::tibble(agent_version = 1)
  attr(history, "run_logs") <- tibble::tibble(run_name = source, agent_version = 1, run_global_models = TRUE,
    run_local_models = FALSE, global_model_recipes = "R1", feature_selection = FALSE, seed = 123,
    date_type = "month", weekly_to_daily = TRUE)
  seen <- new.env()
  testthat::local_mocked_bindings(
    prep_data = function(...) invisible(NULL),
    prep_models = function(...) invisible(NULL),
    train_models = function(run_info, ...) seen$train <- run_info$model_reuse,
    final_models = function(run_info, ...) {
      seen$final <- "model_reuse" %in% names(run_info)
      list(selections = list(A = list(selected_id = "xgboost--global--R1")))
    },
    validate_run_outputs = function(...) invisible(TRUE)
  )

  result <- submit_fcst_run(agent_info, list(), NULL, "20260101T000000Z_1", run_history = history)
  expect_identical(seen$train$sources$run_name, source)
  expect_false(seen$final)
  expect_false("model_reuse" %in% names(result))
})
