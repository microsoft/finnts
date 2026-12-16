# tests/testthat/test-summarize_models.R
# Tests for summarize_model_*() functions across all model types

skip_on_cran()

fit_prepared_summary_workflows <- function(run_info, recipe = "R1") {
  prepared_objects <- get_prepped_models(run_info)
  workflow_tbl <- prepared_objects$Data[[
    which(prepared_objects$Type == "Model_Workflows")
  ]]
  hyperparameter_tbl <- prepared_objects$Data[[
    which(prepared_objects$Type == "Model_Hyperparameters")
  ]]
  training_data <- get_prepped_data(run_info, recipe = recipe) %>%
    dplyr::filter(!is.na(Target))

  fitted_workflows <- lapply(seq_len(nrow(workflow_tbl)), function(index) {
    model_name <- workflow_tbl$Model_Name[[index]]
    model_recipe <- workflow_tbl$Model_Recipe[[index]]
    workflow <- workflow_tbl$Model_Workflow[[index]]
    hyperparameters <- hyperparameter_tbl %>%
      dplyr::filter(Model == model_name, Recipe == model_recipe) %>%
      dplyr::pull(Hyperparameters) %>%
      .[[1]]

    if (ncol(hyperparameters) > 0) {
      workflow <- tune::finalize_workflow(
        workflow,
        hyperparameters[1, , drop = FALSE]
      )
    }

    set.seed(123)
    generics::fit(workflow, training_data)
  })

  tibble::tibble(
    Model_Name = workflow_tbl$Model_Name,
    Model_Fit = fitted_workflows
  )
}

# * Univariate models without xregs ----

data_no_xregs <- timetk::m4_monthly %>%
  dplyr::mutate(id = as.character(id)) %>%
  dplyr::rename(Date = date) %>%
  dplyr::filter(
    id == "M2",
    Date >= "2013-01-01"
  )

run_info_univariate <- set_run_info()

prep_data(
  run_info = run_info_univariate,
  input_data = data_no_xregs,
  combo_variables = c("id"),
  target_variable = "value",
  date_type = "month",
  forecast_horizon = 3,
  stationary = FALSE,
  recipes_to_run = "R1"
)

prep_models(
  run_info = run_info_univariate,
  back_test_scenarios = 2,
  models_to_run = c(
    "arima", "ets", "croston", "meanf", "naive", "snaive",
    "theta", "stlm-arima", "stlm-ets", "tbats",
    "nnetar", "prophet", "arimax", "arima-boost",
    "prophet-boost", "prophet-xregs", "nnetar-xregs",
    "cubist", "glmnet", "mars", "svm-poly", "svm-rbf"
  ),
  run_ensemble_models = FALSE,
  num_hyperparameters = 1,
  pca = TRUE
)

trained_non_multistep <- fit_prepared_summary_workflows(run_info_univariate)
trained_univariate <- trained_non_multistep

test_that("summarize arima without xregs", {
  wf <- get_model_workflow(trained_univariate, "arima")
  result <- summarize_model_arima(wf)
  validate_summary_output(result, "arima")
  expect_true("model_arg" %in% result$section)
  sections <- unique(result$section)
  expect_true(any(c("coefficient", "engine_param") %in% sections))
})

test_that("summarize ets without xregs", {
  wf <- get_model_workflow(trained_univariate, "ets")
  result <- summarize_model_ets(wf)
  validate_summary_output(result, "ets")
  expect_true("model_arg" %in% result$section)
})

test_that("summarize croston without xregs", {
  wf <- get_model_workflow(trained_univariate, "croston")
  result <- summarize_model_croston(wf)
  validate_summary_output(result, "croston")
  expect_true("model_arg" %in% result$section)
})

test_that("summarize meanf without xregs", {
  wf <- get_model_workflow(trained_univariate, "meanf")
  result <- summarize_model_meanf(wf)
  validate_summary_output(result, "meanf")
  expect_true("model_arg" %in% result$section)
})

test_that("summarize naive without xregs", {
  wf <- get_model_workflow(trained_univariate, "naive")
  result <- summarize_model_naive(wf)
  validate_summary_output(result, "naive")
  engine_params <- result %>% dplyr::filter(section == "engine_param")
  expect_true(all(c("nobs", "last_value") %in% engine_params$name))
  expect_error(
    summarize_model_naive(get_model_workflow(trained_univariate, "snaive")),
    "set_engine\\('naive'\\)"
  )
})

test_that("summarize snaive without xregs", {
  wf <- get_model_workflow(trained_univariate, "snaive")
  result <- summarize_model_snaive(wf)
  validate_summary_output(result, "snaive")
  sp_row <- result %>% dplyr::filter(section == "model_arg", name == "seasonal_period")
  expect_equal(nrow(sp_row), 1)
})

test_that("summarize theta without xregs", {
  wf <- get_model_workflow(trained_univariate, "theta")
  result <- summarize_model_theta(wf)
  validate_summary_output(result, "theta")
  expect_true("model_arg" %in% result$section)
})

test_that("summarize stlm-arima without xregs", {
  wf <- get_model_workflow(trained_univariate, "stlm-arima")
  result <- summarize_model_stlm_arima(wf)
  validate_summary_output(result, "stlm-arima")
  expect_true("model_arg" %in% result$section)
})

test_that("summarize stlm-ets without xregs", {
  wf <- get_model_workflow(trained_univariate, "stlm-ets")
  result <- summarize_model_stlm_ets(wf)
  validate_summary_output(result, "stlm-ets")
  expect_true("model_arg" %in% result$section)
})

test_that("summarize tbats without xregs", {
  wf <- get_model_workflow(trained_univariate, "tbats")
  result <- summarize_model_tbats(wf)
  validate_summary_output(result, "tbats")
  expect_true("model_arg" %in% result$section)
})

rm(trained_univariate)

# * Multivariate models without xregs ----

trained_multivariate <- trained_non_multistep

test_that("summarize nnetar without xregs", {
  wf <- get_model_workflow(trained_multivariate, "nnetar")
  result <- summarize_model_nnetar(wf)
  validate_summary_output(result, "nnetar")
  expect_true("model_arg" %in% result$section)
})

test_that("summarize prophet without xregs", {
  wf <- get_model_workflow(trained_multivariate, "prophet")
  result <- summarize_model_prophet(wf)
  validate_summary_output(result, "prophet")
  expect_true("model_arg" %in% result$section)
})

test_that("summarize arimax without xregs", {
  wf <- get_model_workflow(trained_multivariate, "arimax")
  result <- summarize_model_arimax(wf)
  validate_summary_output(result, "arimax")
  expect_true("model_arg" %in% result$section)
})

test_that("summarize arima-boost without xregs", {
  wf <- get_model_workflow(trained_multivariate, "arima-boost")
  result <- summarize_model_arima_boost(wf)
  validate_summary_output(result, "arima-boost")
  expect_true("model_arg" %in% result$section)
  expect_importance_output(result, "arima-boost")
})

test_that("summarize prophet-boost without xregs", {
  wf <- get_model_workflow(trained_multivariate, "prophet-boost")
  result <- summarize_model_prophet_boost(wf)
  validate_summary_output(result, "prophet-boost")
  expect_true("model_arg" %in% result$section)
  expect_importance_output(result, "prophet-boost")
})

test_that("summarize prophet-xregs without xregs", {
  wf <- get_model_workflow(trained_multivariate, "prophet-xregs")
  result <- summarize_model_prophet(wf)
  validate_summary_output(result, "prophet-xregs")
  expect_true("model_arg" %in% result$section)
})

test_that("summarize nnetar-xregs without xregs", {
  wf <- get_model_workflow(trained_multivariate, "nnetar-xregs")
  result <- summarize_model_nnetar(wf)
  validate_summary_output(result, "nnetar-xregs")
  expect_true("model_arg" %in% result$section)
})

rm(trained_multivariate)

# * Multistep models without xregs ----

run_info_multistep <- set_run_info()

prep_data(
  run_info = run_info_multistep,
  input_data = data_no_xregs,
  combo_variables = c("id"),
  target_variable = "value",
  date_type = "month",
  forecast_horizon = 2,
  stationary = FALSE,
  recipes_to_run = "R1",
  multistep_horizon = TRUE
)

prep_models(
  run_info = run_info_multistep,
  back_test_scenarios = 2,
  models_to_run = c("xgboost", "cubist", "glmnet", "mars", "svm-poly", "svm-rbf"),
  run_ensemble_models = FALSE,
  num_hyperparameters = 1,
  pca = TRUE
)

trained_multistep <- fit_prepared_summary_workflows(run_info_multistep)

test_that("summarize xgboost multistep without xregs", {
  wf <- get_model_workflow(trained_multistep, "xgboost")
  result <- summarize_model_xgboost(wf)
  validate_summary_output(result, "xgboost-multistep")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  expect_equal(ms_rows$value[[1]], "Multistep Horizon")
  n_models_row <- result %>% dplyr::filter(section == "engine_param", name == "n_models")
  expect_equal(n_models_row$value[[1]], "2")
  expect_importance_output(result, "xgboost-multistep")
})

test_that("summarize cubist multistep without xregs", {
  wf <- get_model_workflow(trained_multistep, "cubist")
  result <- summarize_model_cubist(wf)
  validate_summary_output(result, "cubist-multistep")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  expect_equal(ms_rows$value[[1]], "Multistep Horizon")
  n_models_row <- result %>% dplyr::filter(section == "engine_param", name == "n_models")
  expect_equal(n_models_row$value[[1]], "2")
})

test_that("summarize glmnet multistep without xregs", {
  wf <- get_model_workflow(trained_multistep, "glmnet")
  result <- summarize_model_glmnet(wf)
  validate_summary_output(result, "glmnet-multistep")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  expect_equal(ms_rows$value[[1]], "Multistep Horizon")
  n_models_row <- result %>% dplyr::filter(section == "engine_param", name == "n_models")
  expect_equal(n_models_row$value[[1]], "2")
  expect_importance_output(result, "glmnet-multistep")
})

test_that("summarize mars multistep without xregs", {
  wf <- get_model_workflow(trained_multistep, "mars")
  result <- summarize_model_mars(wf)
  validate_summary_output(result, "mars-multistep")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  expect_equal(ms_rows$value[[1]], "Multistep Horizon")
  n_models_row <- result %>% dplyr::filter(section == "engine_param", name == "n_models")
  expect_equal(n_models_row$value[[1]], "2")
  expect_importance_output(result, "mars-multistep")
})

test_that("summarize svm-poly multistep without xregs", {
  wf <- get_model_workflow(trained_multistep, "svm-poly")
  result <- summarize_model_svm_poly(wf)
  validate_summary_output(result, "svm-poly-multistep")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  expect_equal(ms_rows$value[[1]], "Multistep Horizon")
  n_models_row <- result %>% dplyr::filter(section == "engine_param", name == "n_models")
  expect_equal(n_models_row$value[[1]], "2")
  expect_importance_output(result, "svm-poly-multistep")
})

test_that("summarize svm-rbf multistep without xregs", {
  wf <- get_model_workflow(trained_multistep, "svm-rbf")
  result <- summarize_model_svm_rbf(wf)
  validate_summary_output(result, "svm-rbf-multistep")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  expect_equal(ms_rows$value[[1]], "Multistep Horizon")
  n_models_row <- result %>% dplyr::filter(section == "engine_param", name == "n_models")
  expect_equal(n_models_row$value[[1]], "2")
  expect_importance_output(result, "svm-rbf-multistep")
})

rm(trained_multistep)

# * Non-multistep ML models without xregs ----

trained_standard_ml <- trained_non_multistep

test_that("summarize cubist non-multistep without xregs", {
  wf <- get_model_workflow(trained_standard_ml, "cubist")
  result <- summarize_model_cubist(wf)
  validate_summary_output(result, "cubist-standard")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  if (nrow(ms_rows) > 0) {
    expect_false(ms_rows$value[1] == "Multistep Horizon")
  }
  expect_importance_output(result, "cubist-standard")
})

test_that("summarize glmnet non-multistep without xregs", {
  wf <- get_model_workflow(trained_standard_ml, "glmnet")
  result <- summarize_model_glmnet(wf)
  validate_summary_output(result, "glmnet-standard")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  if (nrow(ms_rows) > 0) {
    expect_false(ms_rows$value[1] == "Multistep Horizon")
  }
  expect_importance_output(result, "glmnet-standard")
})

test_that("summarize mars non-multistep without xregs", {
  wf <- get_model_workflow(trained_standard_ml, "mars")
  result <- summarize_model_mars(wf)
  validate_summary_output(result, "mars-standard")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  if (nrow(ms_rows) > 0) {
    expect_false(ms_rows$value[1] == "Multistep Horizon")
  }
  expect_importance_output(result, "mars-standard")
})

test_that("summarize svm-poly non-multistep without xregs", {
  wf <- get_model_workflow(trained_standard_ml, "svm-poly")
  result <- summarize_model_svm_poly(wf)
  validate_summary_output(result, "svm-poly-standard")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  if (nrow(ms_rows) > 0) {
    expect_false(ms_rows$value[1] == "Multistep Horizon")
  }
  expect_importance_output(result, "svm-poly-standard")
})

test_that("summarize svm-rbf non-multistep without xregs", {
  wf <- get_model_workflow(trained_standard_ml, "svm-rbf")
  result <- summarize_model_svm_rbf(wf)
  validate_summary_output(result, "svm-rbf-standard")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  if (nrow(ms_rows) > 0) {
    expect_false(ms_rows$value[1] == "Multistep Horizon")
  }
  expect_importance_output(result, "svm-rbf-standard")
})

rm(trained_standard_ml)
rm(trained_non_multistep)

# non-multistep xgboost runs as a global model (needs 2+ combos)
data_multi_combo <- timetk::m4_monthly %>%
  dplyr::mutate(id = as.character(id)) %>%
  dplyr::rename(Date = date) %>%
  dplyr::filter(
    id %in% c("M1", "M2"),
    Date >= "2012-01-01"
  )

run_info_xgb_global <- set_run_info()

prep_data(
  run_info = run_info_xgb_global,
  input_data = data_multi_combo,
  combo_variables = c("id"),
  target_variable = "value",
  date_type = "month",
  forecast_horizon = 3,
  stationary = FALSE,
  recipes_to_run = "R1",
  multistep_horizon = FALSE
)

prep_models(
  run_info = run_info_xgb_global,
  back_test_scenarios = 2,
  models_to_run = "xgboost",
  run_ensemble_models = FALSE,
  num_hyperparameters = 1,
  pca = TRUE
)

trained_xgb_global <- fit_prepared_summary_workflows(run_info_xgb_global)

test_that("summarize xgboost non-multistep (global) without xregs", {
  wf <- get_model_workflow(trained_xgb_global, "xgboost")
  result <- summarize_model_xgboost(wf)
  validate_summary_output(result, "xgboost-standard")
  ms_rows <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  expect_equal(ms_rows$value[[1]], "Standard")
  expect_importance_output(result, "xgboost-standard")
})

test_that("xgboost summary omits only importance when vip is unavailable", {
  local_mocked_bindings(
    vip_available = function() FALSE,
    .package = "finnts"
  )

  wf <- get_model_workflow(trained_xgb_global, "xgboost")
  result <- summarize_model_xgboost(wf)

  validate_summary_output(result, "xgboost-without-vip")
  expect_false("importance" %in% result$section)
  expect_true("engine_param" %in% result$section)
  expect_true("predictor" %in% result$section)
})

rm(trained_xgb_global)

# * Multivariate models WITH xregs ----

set.seed(42)
data_with_xregs <- data_no_xregs %>%
  dplyr::mutate(
    xreg1 = value * 0.5 + rnorm(dplyr::n(), mean = 10, sd = 2),
    xreg2 = value * -0.3 + rnorm(dplyr::n(), mean = 50, sd = 5)
  )

run_info_xregs_mv <- set_run_info()

prep_data(
  run_info = run_info_xregs_mv,
  input_data = data_with_xregs,
  combo_variables = c("id"),
  target_variable = "value",
  date_type = "month",
  forecast_horizon = 3,
  external_regressors = c("xreg1", "xreg2"),
  stationary = FALSE,
  recipes_to_run = "R1"
)

prep_models(
  run_info = run_info_xregs_mv,
  back_test_scenarios = 2,
  models_to_run = c(
    "arimax", "arima-boost", "prophet-boost",
    "prophet-xregs", "nnetar-xregs"
  ),
  run_ensemble_models = FALSE,
  num_hyperparameters = 1,
  pca = TRUE
)

trained_xregs_mv <- fit_prepared_summary_workflows(run_info_xregs_mv)

test_that("summarize arimax with xregs", {
  wf <- get_model_workflow(trained_xregs_mv, "arimax")
  result <- summarize_model_arimax(wf)
  validate_summary_output(result, "arimax-xregs")
  preds <- result %>% dplyr::filter(section == "predictor")
  expect_gt(nrow(preds), 0)
})

test_that("summarize arima-boost with xregs", {
  wf <- get_model_workflow(trained_xregs_mv, "arima-boost")
  result <- summarize_model_arima_boost(wf)
  validate_summary_output(result, "arima-boost-xregs")
  preds <- result %>% dplyr::filter(section == "predictor")
  expect_gt(nrow(preds), 0)
  expect_importance_output(result, "arima-boost-xregs")
})

test_that("summarize prophet-boost with xregs", {
  wf <- get_model_workflow(trained_xregs_mv, "prophet-boost")
  result <- summarize_model_prophet_boost(wf)
  validate_summary_output(result, "prophet-boost-xregs")
  preds <- result %>% dplyr::filter(section == "predictor")
  expect_gt(nrow(preds), 0)
  expect_importance_output(result, "prophet-boost-xregs")
})

test_that("summarize prophet-xregs with xregs", {
  wf <- get_model_workflow(trained_xregs_mv, "prophet-xregs")
  result <- summarize_model_prophet(wf)
  validate_summary_output(result, "prophet-xregs-xregs")
  preds <- result %>% dplyr::filter(section == "predictor")
  expect_gt(nrow(preds), 0)
})

test_that("summarize nnetar-xregs with xregs", {
  wf <- get_model_workflow(trained_xregs_mv, "nnetar-xregs")
  result <- summarize_model_nnetar(wf)
  validate_summary_output(result, "nnetar-xregs-xregs")
  preds <- result %>% dplyr::filter(section == "predictor")
  expect_gt(nrow(preds), 0)
})

rm(trained_xregs_mv)

# * TimeGPT summarize ----

has_timegpt_credentials <- function() {
  azure_url <- Sys.getenv("NIXTLA_BASE_URL", unset = NA)
  api_key <- Sys.getenv("NIXTLA_API_KEY", unset = NA)
  if (is.na(azure_url) || is.na(api_key) ||
    !nzchar(azure_url) || !nzchar(api_key)) {
    return(FALSE)
  }
  return(TRUE)
}

test_that("summarize timegpt without xregs", {
  skip_if_not(has_timegpt_credentials(), "NIXTLA credentials not set")

  train_data <- data.frame(
    Date = seq.Date(as.Date("2020-01-01"), by = "month", length.out = 48),
    Combo = "1",
    Target = rnorm(48, mean = 100, sd = 10)
  )

  recipe_spec <- get_recipe_simple(train_data)
  model_spec <- timegpt_model(forecast_horizon = 3) %>%
    parsnip::set_engine("timegpt_model")
  wf <- workflows::workflow() %>%
    workflows::add_recipe(recipe_spec) %>%
    workflows::add_model(model_spec) %>%
    generics::fit(train_data %>% dplyr::select(-Combo))

  result <- summarize_model_timegpt(wf)
  validate_summary_output(result, "timegpt")
  expect_true("model_arg" %in% result$section)
})

test_that("summarize timegpt with xregs", {
  skip_if_not(has_timegpt_credentials(), "NIXTLA credentials not set")

  train_data <- data.frame(
    Date = seq.Date(as.Date("2020-01-01"), by = "month", length.out = 48),
    Combo = "1",
    Target = rnorm(48, mean = 100, sd = 10),
    temperature_original = rnorm(48, mean = 20, sd = 5)
  )

  recipe_spec <- get_recipe_foundation_model(train_data)
  model_spec <- timegpt_model(forecast_horizon = 3) %>%
    parsnip::set_engine("timegpt_model")
  wf <- workflows::workflow() %>%
    workflows::add_recipe(recipe_spec) %>%
    workflows::add_model(model_spec) %>%
    generics::fit(train_data %>% dplyr::select(-Combo))

  result <- summarize_model_timegpt(wf)
  validate_summary_output(result, "timegpt-xregs")
  expect_true("model_arg" %in% result$section)
  xreg_rows <- result %>% dplyr::filter(
    section == "engine_param", name == "n_external_regressors"
  )
  expect_gt(nrow(xreg_rows), 0)
})

# * Chronos model summarize ----

# Whether CHRONOS_API_URL and CHRONOS_API_TOKEN are both set and non-empty;
# this file skips on CRAN first. Returns TRUE or FALSE.
has_chronos_credentials <- function() {
  api_url <- Sys.getenv("CHRONOS_API_URL", unset = NA)
  api_token <- Sys.getenv("CHRONOS_API_TOKEN", unset = NA)
  if (is.na(api_url) || is.na(api_token) ||
    !nzchar(api_url) || !nzchar(api_token)) {
    return(FALSE)
  }
  return(TRUE)
}

chronos_train_data <- data.frame(
  Date = seq.Date(as.Date("2020-01-01"), by = "month", length.out = 48),
  Combo = "1",
  Target = rnorm(48, mean = 100, sd = 10),
  temperature_original = rnorm(48, mean = 20, sd = 5)
)

test_that("summarize chronos2 with xregs resolves args and reports regressors", {
  recipe_spec <- get_recipe_foundation_model(chronos_train_data)
  model_spec <- chronos2_model(forecast_horizon = 3, frequency = 12) %>%
    parsnip::set_engine("chronos2_model")
  wf <- workflows::workflow() %>%
    workflows::add_recipe(recipe_spec) %>%
    workflows::add_model(model_spec) %>%
    generics::fit(chronos_train_data)

  result <- summarize_model_chronos2(wf)
  validate_summary_output(result, "chronos2")

  fh_row <- result %>% dplyr::filter(section == "model_arg", name == "forecast_horizon")
  expect_equal(nrow(fh_row), 1)
  expect_equal(unname(fh_row$value), "3")

  freq_row <- result %>% dplyr::filter(section == "model_arg", name == "frequency")
  expect_equal(nrow(freq_row), 1)
  expect_equal(unname(freq_row$value), "12")

  mt_row <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  expect_equal(nrow(mt_row), 1)
  expect_equal(unname(mt_row$value), "chronos2")

  nobs_row <- result %>% dplyr::filter(section == "engine_param", name == "n_training_obs")
  expect_equal(nrow(nobs_row), 1)
  expect_equal(unname(nobs_row$value), "48")

  nxreg_row <- result %>% dplyr::filter(section == "engine_param", name == "n_external_regressors")
  expect_equal(nrow(nxreg_row), 1)
  expect_gt(as.integer(nxreg_row$value), 0)

  # External regressors listed in engine params
  xreg_list_row <- result %>% dplyr::filter(section == "engine_param", name == "external_regressors")
  expect_equal(nrow(xreg_list_row), 1)
  expect_true(grepl("temperature", xreg_list_row$value))

  # Predictor row for the xreg column exists
  xreg_pred <- result %>% dplyr::filter(section == "predictor", name == "temperature_original")
  expect_equal(nrow(xreg_pred), 1)

  # Importance is permutation importance from the live Chronos API
  skip_if_not(has_chronos_credentials(), "Chronos credentials not set")
  imp_rows <- result %>% dplyr::filter(section == "importance")
  expect_gt(nrow(imp_rows), 0)
})

chronos_train_data_no_xregs <- data.frame(
  Date = seq.Date(as.Date("2020-01-01"), by = "month", length.out = 48),
  Combo = "1",
  Target = rnorm(48, mean = 100, sd = 10)
)

test_that("summarize chronos2 without xregs reports zero regressors", {
  recipe_spec <- get_recipe_simple(chronos_train_data_no_xregs)
  model_spec <- chronos2_model(forecast_horizon = 3, frequency = 12) %>%
    parsnip::set_engine("chronos2_model")
  wf <- workflows::workflow() %>%
    workflows::add_recipe(recipe_spec) %>%
    workflows::add_model(model_spec) %>%
    generics::fit(chronos_train_data_no_xregs %>% dplyr::select(-Combo))

  result <- summarize_model_chronos2(wf)
  validate_summary_output(result, "chronos2-no-xregs")

  nxreg_row <- result %>% dplyr::filter(section == "engine_param", name == "n_external_regressors")
  expect_equal(nrow(nxreg_row), 1)
  expect_equal(unname(nxreg_row$value), "0")
})

test_that("summarize chronos-bolt-base resolves args and filters predictors to Date/Combo", {
  recipe_spec <- get_recipe_foundation_model(chronos_train_data)
  model_spec <- chronos_bolt_base_model(forecast_horizon = 6, frequency = 12) %>%
    parsnip::set_engine("chronos_bolt_base_model")
  wf <- workflows::workflow() %>%
    workflows::add_recipe(recipe_spec) %>%
    workflows::add_model(model_spec) %>%
    generics::fit(chronos_train_data)

  result <- summarize_model_chronos_bolt_base(wf)
  validate_summary_output(result, "chronos-bolt-base")

  fh_row <- result %>% dplyr::filter(section == "model_arg", name == "forecast_horizon")
  expect_equal(nrow(fh_row), 1)
  expect_equal(unname(fh_row$value), "6")

  freq_row <- result %>% dplyr::filter(section == "model_arg", name == "frequency")
  expect_equal(nrow(freq_row), 1)
  expect_equal(unname(freq_row$value), "12")

  preds <- result %>% dplyr::filter(section == "predictor")
  expect_true(all(preds$name %in% c("Date", "Combo")))

  mt_row <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  expect_equal(nrow(mt_row), 1)
  expect_equal(unname(mt_row$value), "chronos-bolt-base")

  nobs_row <- result %>% dplyr::filter(section == "engine_param", name == "n_training_obs")
  expect_equal(nrow(nobs_row), 1)

  nxreg_row <- result %>% dplyr::filter(section == "engine_param", name == "n_external_regressors")
  expect_equal(nrow(nxreg_row), 1)
  expect_equal(unname(nxreg_row$value), "0")
})

test_that("summarize chronos-bolt-tiny resolves args and filters predictors to Date/Combo", {
  recipe_spec <- get_recipe_foundation_model(chronos_train_data)
  model_spec <- chronos_bolt_tiny_model(forecast_horizon = 4, frequency = 12) %>%
    parsnip::set_engine("chronos_bolt_tiny_model")
  wf <- workflows::workflow() %>%
    workflows::add_recipe(recipe_spec) %>%
    workflows::add_model(model_spec) %>%
    generics::fit(chronos_train_data)

  result <- summarize_model_chronos_bolt_tiny(wf)
  validate_summary_output(result, "chronos-bolt-tiny")

  fh_row <- result %>% dplyr::filter(section == "model_arg", name == "forecast_horizon")
  expect_equal(nrow(fh_row), 1)
  expect_equal(unname(fh_row$value), "4")

  freq_row <- result %>% dplyr::filter(section == "model_arg", name == "frequency")
  expect_equal(nrow(freq_row), 1)
  expect_equal(unname(freq_row$value), "12")

  preds <- result %>% dplyr::filter(section == "predictor")
  expect_true(all(preds$name %in% c("Date", "Combo")))

  mt_row <- result %>% dplyr::filter(section == "engine_param", name == "model_type")
  expect_equal(nrow(mt_row), 1)
  expect_equal(unname(mt_row$value), "chronos-bolt-tiny")

  nobs_row <- result %>% dplyr::filter(section == "engine_param", name == "n_training_obs")
  expect_equal(nrow(nobs_row), 1)

  nxreg_row <- result %>% dplyr::filter(section == "engine_param", name == "n_external_regressors")
  expect_equal(nrow(nxreg_row), 1)
  expect_equal(unname(nxreg_row$value), "0")
})

test_that("installed local workers write the shared global summaries for every series", {
  skip_if_fewer_workers(2)
  namespace_path <- getNamespaceInfo(asNamespace("finnts"), "path")
  skip_if_not(
    file.exists(file.path(namespace_path, "Meta", "package.rds")),
    "Local PSOCK workers are verified from the installed namespace"
  )
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  agent_info <- artifact_test_agent(withr::local_tempdir())
  best_runs <- artifact_test_global_models(agent_info)
  local_mocked_bindings(
    check_agent_info = function(...) invisible(NULL),
    vip_available = function(...) TRUE,
    get_best_agent_run = function(...) best_runs,
    summarize_model_xgboost = function(...) tibble::tibble(section = "model_arg", name = "trees", value = "15"),
    summarize_model_chronos2 = function(...) tibble::tibble(section = "importance", name = "x1", value = "0.25")
  )

  summarize_models(agent_info, parallel_processing = "local_machine", num_cores = 2)
  result <- get_summarized_models(agent_info)

  expect_setequal(unique(result$Combo), c("C", "D", "E"))
  expect_setequal(as.character(result$value), c("15", "0.25"))
  expect_identical(unique(result$Best_Model[result$Model_Name == "xgboost"]), "Yes")
})
