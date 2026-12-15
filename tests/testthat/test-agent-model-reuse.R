# Model reuse between Agent iterations (R/agent_model_reuse.R). A later
# iteration copies models an earlier one trained on identical inputs; its
# saved forecasts, fits and selection must match a full rerun.
# Shared fixtures are in helper-agent-model-reuse.R.

test_that("every built-in model has a reuse class and unknown models are never reused", {
  classes <- agent_reuse_model_class(list_models())
  expect_false(anyNA(classes))
  expect_setequal(unique(classes), c("univariate", "seasonal", "foundation", "multivariate"))
  expect_true(is.na(agent_reuse_model_class("custom-abc")))
  expect_true(is.na(agent_reuse_key(list(date_type = "month"), "custom-abc", "R1")))
})

test_that("custom models depend only on raw C1 inputs and their pinned contract", {
  base <- tibble::tibble(
    date_type = "month", combo_variables = "id", forecast_horizon = 3, hist_start_date = as.Date("2018-01-01"),
    hist_end_date = as.Date("2020-12-01"), combo_cleanup_date = NA, fiscal_year_start = 1,
    forecast_approach = "bottoms_up", clean_missing_values = FALSE, clean_outliers = FALSE, stationary = FALSE,
    box_cox = FALSE, negative_forecast = TRUE, seed = 123, num_hyperparameters = 10, back_test_scenarios = 2,
    back_test_spacing = 1, recipes_to_run = "R1---C1", external_regressors = NA, lag_periods = NA,
    rolling_window_periods = NA, fourier_periods = NA, pca = NA, feature_selection = FALSE,
    multistep_horizon = FALSE, seasonal_period = NA, custom_agent_contract_id = "custom-agent-abc",
    c1_source_id = "f62e4bcf"
  )
  key <- function(changes) agent_reuse_key(utils::modifyList(base, changes), "business_mean", "C1", custom = TRUE)
  same <- key(list())
  expect_false(is.na(same))
  # built-in preparation never reaches the untransformed C1 recipe
  for (change in list(list(stationary = TRUE), list(clean_outliers = TRUE), list(box_cox = TRUE),
    list(lag_periods = "1---3"), list(external_regressors = "x1"), list(feature_selection = TRUE),
    list(seasonal_period = "6"), list(multistep_horizon = TRUE))) {
    expect_identical(key(change), same)
  }
  # missing-value imputation, source data, contract and seed change C1 fits
  for (change in list(list(clean_missing_values = TRUE), list(c1_source_id = "0a1b"),
    list(custom_agent_contract_id = "custom-agent-def"), list(seed = 7), list(back_test_scenarios = 3))) {
    expect_false(identical(key(change), same))
  }
  # a custom alias is keyed only on C1, and only with its identity logged as text
  expect_true(is.na(agent_reuse_key(base, "business_mean", "R1", custom = TRUE)))
  expect_true(is.na(agent_reuse_key(base, "arima", "C1")))
  expect_true(is.na(key(list(c1_source_id = NA))))
  expect_true(is.na(key(list(custom_agent_contract_id = NA))))
  expect_true(is.na(key(list(c1_source_id = 123e45))))

  workflows <- tibble::tibble(Model_Name = c("business_mean", "arima", "glmnet"), Model_Recipe = c("C1", "R1", "R1"))
  source <- utils::modifyList(base, list(run_name = "agent_rid_x_20260101T000000Z_0",
    models_to_run = "business_mean---arima---glmnet"))
  current <- utils::modifyList(base, list(lag_periods = "1---2"))
  matches <- match_agent_model_reuse(list(sources = source), current, workflows, "business_mean")
  expect_identical(matches$Model_Name, c("business_mean", "arima"))
  expect_identical(matches$Model_ID, c("business_mean--local--C1", "arima--local--R1"))
  # without the alias marked as custom, nothing keys it
  expect_identical(match_agent_model_reuse(list(sources = source), base, workflows)$Model_Name,
    c("arima", "glmnet"))
})

test_that("each setting change reuses exactly the models it doesn't affect", {
  base <- tibble::tibble(
    date_type = "month", combo_variables = "id", forecast_horizon = 3, hist_start_date = as.Date("2018-01-01"),
    hist_end_date = as.Date("2020-12-01"), combo_cleanup_date = NA, fiscal_year_start = 1,
    forecast_approach = "bottoms_up", clean_missing_values = TRUE, clean_outliers = FALSE, stationary = TRUE,
    box_cox = FALSE, negative_forecast = FALSE, seed = 123, num_hyperparameters = 10, back_test_scenarios = NA,
    back_test_spacing = NA, recipes_to_run = "R1", external_regressors = NA, lag_periods = NA,
    rolling_window_periods = NA, fourier_periods = NA, pca = NA, feature_selection = FALSE,
    multistep_horizon = TRUE, seasonal_period = NA
  )
  models <- c(arima = "univariate", tbats = "seasonal", chronos2 = "foundation", xgboost = "multivariate")
  reused <- function(changes) {
    changed <- utils::modifyList(base, changes)
    names(models)[vapply(names(models), function(model) {
      identical(agent_reuse_key(base, model, "R1"), agent_reuse_key(changed, model, "R1"))
    }, logical(1))]
  }

  expect_identical(reused(list(seasonal_period = "6---12")), c("arima", "chronos2", "xgboost"))
  expect_identical(reused(list(lag_periods = "1---3")), c("arima", "tbats", "chronos2"))
  expect_identical(reused(list(multistep_horizon = FALSE)), c("arima", "tbats", "chronos2"))
  expect_identical(reused(list(feature_selection = TRUE)), c("arima", "tbats", "chronos2"))
  expect_identical(reused(list(external_regressors = "x1")), c("arima", "tbats"))
  expect_identical(reused(list(clean_outliers = TRUE)), character())
  # hierarchy nodes are different training series, so no model carries over
  expect_identical(reused(list(forecast_approach = "grouped_hierarchy")), character())
  expect_identical(reused(list(seed = 7)), character())
  expect_identical(reused(list(fiscal_year_start = 7)), character())
  # adding R2 changes which recipe plans the back-test splits only when R1 is absent
  expect_identical(reused(list(recipes_to_run = "R1---R2")), names(models))
  expect_identical(reused(list(recipes_to_run = "R2")), character())
  # R2 lags don't depend on multistep, unlike R1's
  changed <- utils::modifyList(base, list(multistep_horizon = FALSE))
  expect_identical(agent_reuse_key(base, "xgboost", "R2"), agent_reuse_key(changed, "xgboost", "R2"))
  # order is part of the key: multistep submodels are fitted in lag order
  expect_false(identical(
    agent_reuse_key(utils::modifyList(base, list(lag_periods = "1---2---3")), "xgboost", "R1"),
    agent_reuse_key(utils::modifyList(base, list(lag_periods = "3---2---1")), "xgboost", "R1")
  ))
})

test_that("regressor names read as numbers or logicals can't form a key", {
  # CSV type guessing reads regressors "3.0" and "3" as the same number
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("number,flag", "3.0,T"), path)
  guessed <- read_file(list(storage_object = NULL), file_list = path)
  expect_null(agent_reuse_value(guessed$number, text_only = TRUE))
  expect_null(agent_reuse_value(guessed$flag, text_only = TRUE))
  log <- list(date_type = "month", external_regressors = guessed$number)
  expect_true(is.na(agent_reuse_key(log, "chronos2", "R1")))
  expect_false(is.na(agent_reuse_key(log, "arima", "R1")))
  text <- read_file(list(storage_object = NULL), file_list = path, character_columns = "number")
  expect_identical(agent_reuse_value(text$number, text_only = TRUE), "3.0")
})

test_that("only recorded iterations of the same call, version and series can supply models", {
  run <- function(name, version = 1, seed = 123) {
    tibble::tibble(run_name = name, agent_version = version, run_global_models = FALSE, run_local_models = TRUE,
      global_model_recipes = "R1", feature_selection = FALSE, seed = seed, date_type = "month",
      weekly_to_daily = TRUE)
  }
  combo <- hash_data("A")
  logs <- dplyr::bind_rows(
    run(paste0("agent_rid_", combo, "_20260101T000000Z_0")),
    run(paste0("agent_rid_", combo, "_20260101T000000Z_1")),
    run(paste0("agent_rid_", combo, "_20260101T000000Z_2"), version = 2),
    run(paste0("agent_rid_", hash_data("B"), "_20260101T000000Z_0")),
    run(paste0("agent_other_", combo, "_20260101T000000Z_0")),
    run(paste0("agent_rid_", combo)),
    run(paste0("agent_rid_", combo, "_default")),
    run(paste0("agent_rid_", combo, "_20260101T000000Z_3"), seed = NA),
    # an earlier iterate_forecast() call, possibly by another finnts build
    run(paste0("agent_rid_", combo, "_20251231T000000Z_5"))
  )
  history <- tibble::tibble(agent_version = 1)
  attr(history, "run_logs") <- logs
  current <- paste0("agent_rid_", combo, "_20260101T000000Z_4")

  plan <- plan_agent_model_reuse(reuse_agent(), combo, history, current)
  expect_identical(plan$sources$run_name, paste0("agent_rid_", combo, "_20260101T000000Z_", c(1, 0)))
  expect_null(plan_agent_model_reuse(reuse_agent(), NULL, history, current))
  expect_null(plan_agent_model_reuse(reuse_agent(), combo, "No Previous Runs", current))
  off <- reuse_agent()
  off$model_reuse <- FALSE
  expect_null(plan_agent_model_reuse(off, combo, history, current))
  default <- reuse_agent()
  default$default_reforecast <- TRUE
  expect_null(plan_agent_model_reuse(default, combo, history, current))
  # custom Agent runs reuse too; their contract is part of each custom key
  custom <- reuse_agent()
  custom$custom_agent_contract <- list(id = "contract")
  expect_identical(plan_agent_model_reuse(custom, combo, history, current), plan)

  # weekly forecasts converted to daily can't be converted back exactly
  expect_null(plan_agent_model_reuse(reuse_agent(date_type = "week"), combo, history, current))
  weekly <- logs
  weekly$date_type <- "week"
  attr(history, "run_logs") <- weekly
  expect_null(plan_agent_model_reuse(reuse_agent(weekly_to_daily = FALSE, date_type = "week"), combo, history, current))
  weekly$weekly_to_daily <- FALSE
  attr(history, "run_logs") <- weekly
  expect_length(plan_agent_model_reuse(reuse_agent(FALSE, "week"), combo, history, current)$sources$run_name, 2)
})

test_that("a series with many logged iterations keeps rarely used settings in its reuse keys", {
  # the history reads every logged iteration of the series at once; a setting
  # value outside the rows sampled for type guessing must not read as missing,
  # or its key would match a default iteration's
  path <- withr::local_tempdir()
  agent <- list(project_info = list(project_name = "reuse_logs", path = path, storage_object = NULL,
    data_output = "csv", object_output = "rds"), run_id = "rid", agent_version = 1, forecast_approach = "bottoms_up")
  name <- function(n) paste0("agent_rid_", hash_data("A"), "_20260101T000000Z_", n)
  logs <- write_logs_with_rare_row(path, paste0("reuse_logs_", hash_data("A")), 300, name, function(run, rare) {
    data.frame(run_name = run, created = "2026-01-01 10:00:00", agent_version = 1,
      agent_forecast_approach = "bottoms_up", weighted_mape = 0.1,
      lag_periods = if (rare) "1---3" else NA_character_, seasonal_period = if (rare) "6---12" else "12")
  })
  # a read that samples rows for type guessing loses the rare values
  expect_warning(sampled <- read_file(list(storage_object = NULL, path = path), file_list = logs$paths,
    return_type = "df"), class = "vroom_parse_issue")
  expect_true(is.na(sampled$lag_periods[sampled$run_name == logs$rare]))

  # from the workflow's own listing, and listed by the history reader
  for (history in list(load_run_results(agent, hash_data("A"), run_log_paths = logs$paths),
    load_run_results(agent, hash_data("A")))) {
    history_logs <- attr(history, "run_logs")
    rare <- history_logs[history_logs$run_name == logs$rare, , drop = FALSE]
    expect_identical(as.character(rare$lag_periods), "1---3")
    expect_identical(as.character(rare$seasonal_period), "6---12")
    default <- history_logs[history_logs$run_name != logs$rare, , drop = FALSE][1, , drop = FALSE]
    expect_false(identical(agent_reuse_key(rare, "xgboost", "R1"), agent_reuse_key(default, "xgboost", "R1")))
  }
})

test_that("saved models are reused only with every expected key once and finite scored forecasts", {
  expected <- tibble::tibble(Train_Test_ID = c(1, 1, 2, 3), Date = as.Date("2021-01-01") + c(0, 31, 0, 0),
    Run_Type = c("Future_Forecast", "Future_Forecast", "Back_Test", "Validation"))
  rows <- tibble::tibble(Train_Test_ID = expected$Train_Test_ID, Date = expected$Date, Forecast = c(1, 2, 3, NA))
  expect_true(agent_reuse_complete(rows, expected))
  expect_false(agent_reuse_complete(rows[-2, ], expected))
  expect_false(agent_reuse_complete(rows[c(1, 1, 3, 4), ], expected))
  expect_false(agent_reuse_complete(transform(rows, Forecast = c(1, Inf, 3, NA)), expected))
  shifted <- rows
  shifted$Date[3] <- shifted$Date[3] + 1
  expect_false(agent_reuse_complete(shifted, expected))
})

test_that("a later iteration copies unchanged models and matches a full rerun", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  path <- withr::local_tempdir()
  models <- c("meanf", "snaive", "glmnet")
  first <- reuse_iteration(path, 0, models)
  plan <- plan_agent_model_reuse(reuse_agent(), hash_data("A"), reuse_history(list(first)), reuse_run_name(1))

  counts <- reuse_fit_counter()
  listings <- 0
  real_list <- list_files
  testthat::local_mocked_bindings(list_files = function(...) {
    listings <<- listings + 1
    real_list(...)
  })
  reused <- reuse_iteration(path, 1, models, lag_periods = c(1, 2), reuse = plan)
  expect_identical(c(counts$untuned, counts$tuned), c(0, 1))
  reused_listings <- listings
  fresh <- reuse_iteration(path, 2, models, lag_periods = c(1, 2))
  expect_identical(c(counts$untuned, counts$tuned), c(2, 2))
  # reuse reads exact paths only; it adds no directory listing
  expect_identical(reused_listings, listings - reused_listings)

  for (suffix in c("-single_models", "-average_models")) {
    expect_identical(reuse_file_text(reused, "forecasts", suffix), reuse_file_text(fresh, "forecasts", suffix))
  }
  # identical logs keep history, duplicate checks, budgets and metrics unchanged
  log_fields <- function(info) {
    log <- read_selection_file(info, "logs")
    fields <- as.list(log[setdiff(names(log), c("run_name", "created"))])
    attr(fields, "problems") <- NULL
    fields
  }
  expect_identical(log_fields(reused), log_fields(fresh))
  reused_fits <- read_exact_artifact(reused, local_artifact_path(reused, "models", "-single_models",
    hash_data("A"), extension = "rds"))
  fresh_fits <- read_exact_artifact(fresh, local_artifact_path(fresh, "models", "-single_models",
    hash_data("A"), extension = "rds"))
  expect_identical(reused_fits$Model_ID, fresh_fits$Model_ID)
  new_data <- dplyr::filter(read_selection_file(fresh, "prep_data", "-R1", "A"), Date > as.Date("2020-12-01"))
  for (index in seq_len(nrow(fresh_fits))) {
    expect_equal(predict(reused_fits$Model_Fit[[index]], new_data), predict(fresh_fits$Model_Fit[[index]], new_data))
  }
  expect_identical(read_selection_file(reused, "logs")$models_to_run, read_selection_file(fresh, "logs")$models_to_run)
})

test_that("a local submission hands training its reuse plan and keeps it out of finalization", {
  agent_info <- artifact_test_agent(withr::local_tempdir())
  artifact_test_eda(agent_info)
  agent_info$agent_version <- 1
  agent_info$model_reuse <- TRUE
  combo <- hash_data("A")
  source <- paste0("agent_", agent_info$run_id, "_", combo, "_20260101T000000Z_0")
  history <- tibble::tibble(agent_version = 1)
  attr(history, "run_logs") <- tibble::tibble(run_name = source, agent_version = 1, run_global_models = FALSE,
    run_local_models = TRUE, global_model_recipes = "R1", feature_selection = FALSE, seed = 123,
    date_type = "month", weekly_to_daily = TRUE)
  seen <- new.env()
  testthat::local_mocked_bindings(
    prep_data = function(...) invisible(NULL),
    prep_models = function(...) invisible(NULL),
    train_models = function(run_info, ...) seen$train <- run_info$model_reuse,
    final_models = function(run_info, ...) {
      seen$final <- "model_reuse" %in% names(run_info)
      list(selections = list(A = list(selected_id = "meanf--local--R1")))
    },
    validate_run_outputs = function(...) invisible(TRUE)
  )

  result <- submit_fcst_run(agent_info, list(), combo, "20260101T000000Z_1", run_history = history)
  expect_identical(seen$train$sources$run_name, source)
  expect_false(seen$final)
  expect_false("model_reuse" %in% names(result))

  # without the history (default reforecasts, updates) nothing is reused
  submit_fcst_run(agent_info, list(), combo, "20260101T000000Z_2")
  expect_null(seen$train)
})

test_that("iterate_forecast reads the reuse kill switch once into agent info", {
  # the option is read on the driver; series workers only see agent info
  seen <- new.env()
  testthat::local_mocked_bindings(
    check_agent_info = function(...) invisible(TRUE),
    load_agent_custom_state = function(agent_info) agent_info,
    agent_custom_preflight = function(...) invisible(TRUE),
    get_eda_data = function(agent_info) {
      seen$reuse <- agent_info$model_reuse
      tibble::tibble(Analysis_Type = "Data_Profile")
    },
    agent_input_series = function(...) stop("stop after setup")
  )
  agent <- list(project_info = list(), forecast_approach = "bottoms_up", run_global_models = FALSE,
    run_local_models = TRUE)
  withr::with_options(list(finnts.agent_model_reuse = FALSE), {
    expect_error(iterate_forecast(agent), "stop after setup")
  })
  expect_false(seen$reuse)
  expect_error(iterate_forecast(agent), "stop after setup")
  expect_true(seen$reuse)
  # series workers receive agent info through this builder
  expect_false(agent_custom_worker_info(list(model_reuse = FALSE), keep_llm = TRUE)$model_reuse)
})

test_that("an iteration whose models are all reused trains nothing and matches a full rerun", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  path <- withr::local_tempdir()
  models <- c("meanf", "snaive")
  first <- reuse_iteration(path, 0, models, data_output = "parquet")
  plan <- plan_agent_model_reuse(reuse_agent(), hash_data("A"), reuse_history(list(first)), reuse_run_name(1))
  counts <- reuse_fit_counter()

  reused <- reuse_iteration(path, 1, models, rolling_window_periods = c(3, 6), data_output = "parquet", reuse = plan)
  expect_identical(c(counts$untuned, counts$tuned), c(0, 0))
  fresh <- reuse_iteration(path, 2, models, rolling_window_periods = c(3, 6), data_output = "parquet")
  for (suffix in c("-single_models", "-average_models")) {
    expect_identical(reuse_file_text(reused, "forecasts", suffix), reuse_file_text(fresh, "forecasts", suffix))
  }
})

test_that("a parquet copy keeps the column types a full rerun saves", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  skip_if_not_installed("glmnet")
  # a source with an untuned model saves Hyperparameter_ID as double; an
  # iteration of tuned models only saves it as integer
  result <- reuse_compare(list(models = c("meanf", "glmnet"), data_output = "parquet"),
    list(models = "glmnet", data_output = "parquet"))
  expect_identical(result$fits, c(0, 0))
  expect_identical(reuse_file_text(result$reused, "forecasts", "-single_models"),
    reuse_file_text(result$fresh, "forecasts", "-single_models"))
})

test_that("an incomplete or missing source model is trained again", {
  skip_on_cran()
  path <- withr::local_tempdir()
  models <- c("meanf", "snaive")
  first <- reuse_iteration(path, 0, models)
  forecast_path <- local_artifact_path(first, "forecasts", "-single_models", hash_data("A"))
  saved <- read_exact_artifact(first, forecast_path, character_columns = c("Combo", "Combo_ID", "Model_ID"))
  # drop one back-test row of meanf, as a failed fold leaves it
  dropped <- function(model) which(saved$Model_ID == model & saved$Train_Test_ID == 2)[1]
  write_data(saved[-dropped("meanf--local--R1"), ], "A", first, "data", "forecasts", "-single_models")
  plan <- plan_agent_model_reuse(reuse_agent(), hash_data("A"), reuse_history(list(first)), reuse_run_name(1))
  plan$sources <- dplyr::bind_rows(
    dplyr::mutate(plan$sources, run_name = reuse_run_name(9)),
    plan$sources
  )
  counts <- reuse_fit_counter()
  fit_path <- as.character(local_artifact_path(first, "models", "-single_models", hash_data("A"),
    extension = "rds"))
  fit_reads <- 0
  real_read <- read_exact_artifact
  testthat::local_mocked_bindings(read_exact_artifact = function(run_info, file_list, ...) {
    if (fit_path %in% as.character(file_list)) fit_reads <<- fit_reads + 1
    real_read(run_info, file_list, ...)
  })

  reuse_iteration(path, 1, models, lag_periods = c(1, 2), reuse = plan)
  # the missing newest source reuses nothing; meanf is incomplete in the other
  expect_identical(counts$untuned, 1)
  expect_identical(fit_reads, 1)

  # a source with no complete model is never asked for its (possibly large) fits
  write_data(saved[-c(dropped("meanf--local--R1"), dropped("snaive--local--R1")), ], "A", first, "data",
    "forecasts", "-single_models")
  reuse_iteration(path, 2, models, rolling_window_periods = c(3, 6), reuse = plan)
  expect_identical(counts$untuned, 3)
  expect_identical(fit_reads, 1)
})
