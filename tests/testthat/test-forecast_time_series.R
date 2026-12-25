# * custom test functions ----

check_exist <- function(to_check, ret) {
  for (elem in to_check) {
    testthat::expect_true(elem %in% ret)
  }
}

# Yearly hierarchical input: each bottom series alternates one unit around its
# own level, in phase, so the historical mean forecasts every node better than
# the last value. `combos` holds one row per bottom series; returns one row per
# series and year with the combo columns, `Date` (1 July) and `value`.
zigzag_hierarchy_data <- function(combos, years) {
  dplyr::bind_rows(lapply(seq_len(nrow(combos)), function(i) {
    dplyr::bind_cols(
      combos[rep(i, length(years)), , drop = FALSE],
      tibble::tibble(
        Date = as.Date(paste0(years, "-07-01")),
        value = 10 * i + 20 + ifelse(seq_along(years) %% 2 == 0, 1, -1)
      )
    )
  }))
}

# * bottoms up forecast ----

# Basic forecast to test various parts
forecast_horizon <- 3
target_variable <- "value"
combo_variables <- c("id")
models_to_run <- c("snaive")
inp_data <- modeltime::m750 %>%
  dplyr::rename(Date = date) %>%
  dplyr::mutate(id = as.character(id)) %>%
  dplyr::filter(Date >= "2012-01-01")
dt_type <- "month"

finn_forecast <- forecast_time_series(
  input_data = inp_data,
  combo_variables = combo_variables,
  target_variable = target_variable,
  date_type = dt_type,
  forecast_horizon = forecast_horizon,
  run_model_parallel = FALSE,
  back_test_scenarios = 3,
  models_to_run = models_to_run,
  run_global_models = FALSE,
  run_ensemble_models = FALSE,
  average_models = FALSE
)

final_fcst <- finn_forecast$final_fcst %>%
  mutate(Date = as.Date(Date))

back_test_data <- finn_forecast$back_test_data
back_test_best_MAPE <- finn_forecast$back_test_best_MAPE


test_that("final forecast has all columns", {
  cols_to_check <- c(
    "Combo", "Date", "Type",
    "Model", "value", "lo.95",
    "lo.80", "hi.80", "hi.95"
  )
  retcols <- colnames(final_fcst)

  check_exist(cols_to_check, retcols)
})

test_that("back test data has all columns", {
  cols_to_check <- c(
    "Combo", "Date", "Model", "Horizon",
    "FCST", "Target", "Back_Test_Scenario",
    "MAPE", "Best_Model"
  )
  retcols <- colnames(back_test_data)

  check_exist(cols_to_check, retcols)
})

test_that("back test data rows are meaningful", {
  horizons <- unique(back_test_data$Horizon)
  testthat::expect_equal(min(horizons), 1)
  testthat::expect_equal(max(horizons), forecast_horizon)

  check_exist(1:forecast_horizon, horizons)

  best_model_res <- back_test_data %>% dplyr::filter(
    Horizon == 1,
    Best_Model == "Yes"
  )

  testthat::expect_lt(mean(best_model_res$MAPE) * 100, 3)
})

test_that("final forecast data rows are meaningful", {
  types <- unique(final_fcst$Type)

  to_check <- c("Historical", "Forecast")
  check_exist(to_check, types)

  final_fc_dt <- final_fcst %>%
    dplyr::filter(Type == "Historical") %>%
    dplyr::filter(Date == max(Date)) %>%
    dplyr::pull()

  print(paste("First Dt Val", final_fc_dt))

  future_frame <- final_fcst %>%
    dplyr::filter(
      Date > final_fc_dt,
      Model == "Best-Model"
    )

  testthat::expect_equal(nrow(future_frame), forecast_horizon)
})

test_that("back test best MAPE is as expected", {
  best_models <- unlist(strsplit(back_test_best_MAPE$Model, "_"))
  testthat::expect_equal(best_models, "snaive--local--R1")
})

rm(finn_forecast)

# * naive forecast ----

test_that("naive model forecasts the last observed value", {
  naive_input <- inp_data %>%
    dplyr::filter(id == "M750")

  naive_forecast <- forecast_time_series(
    input_data = naive_input,
    combo_variables = "id",
    target_variable = "value",
    date_type = "month",
    forecast_horizon = 3,
    back_test_scenarios = 2,
    models_to_run = "naive",
    run_global_models = FALSE,
    run_ensemble_models = FALSE,
    average_models = FALSE
  )

  last_value <- naive_input %>%
    dplyr::filter(Date == max(Date)) %>%
    dplyr::pull(value)

  future_values <- naive_forecast$final_fcst %>%
    dplyr::filter(Type == "Forecast", Model == "Best-Model") %>%
    dplyr::pull(value)

  testthat::expect_equal(unique(naive_forecast$back_test_best_MAPE$Model), "naive--local--R1")
  testthat::expect_length(future_values, 3)
  testthat::expect_equal(future_values, rep(last_value, 3))
})

# * standard HTS forecast ----

# Basic forecast to test various parts
forecast_horizon <- 3
target_variable <- "value"
combo_variables <- c("ID1", "id")
models_to_run <- c("meanf", "snaive")

inp_data <- zigzag_hierarchy_data(
  tibble::tibble(ID1 = c("A", "A", "A", "B", "B"), id = c("AA", "AB", "AC", "BA", "BB")),
  1992:2007
)

inp_data_combos <- inp_data %>%
  dplyr::mutate(Combo = paste0(ID1, id))

dt_type <- "year"

finn_forecast <- forecast_time_series(
  input_data = inp_data,
  combo_variables = combo_variables,
  target_variable = target_variable,
  date_type = dt_type,
  forecast_horizon = forecast_horizon,
  forecast_approach = "standard_hierarchy",
  run_model_parallel = FALSE,
  back_test_scenarios = 3,
  models_to_run = models_to_run,
  recipes_to_run = "R1",
  run_global_models = FALSE,
  run_ensemble_models = FALSE,
  average_models = FALSE
)

final_fcst <- finn_forecast$final_fcst %>%
  mutate(Date = as.Date(Date))
back_test_data <- finn_forecast$back_test_data
back_test_best_MAPE <- finn_forecast$back_test_best_MAPE

# tests
test_that("final forecast has all columns", {
  cols_to_check <- c(
    "Combo", "Date", "Type",
    "Model", "value", "lo.95",
    "lo.80", "hi.80", "hi.95"
  )
  retcols <- colnames(final_fcst)

  check_exist(cols_to_check, retcols)
})

test_that("back test data has all columns", {
  cols_to_check <- c(
    "Combo", "Date", "Model", "Horizon",
    "FCST", "Target", "Back_Test_Scenario",
    "MAPE"
  )
  retcols <- colnames(back_test_data)

  check_exist(cols_to_check, retcols)
})

test_that("back test data rows are meaningful", {
  horizons <- unique(back_test_data$Horizon)
  expect_equal(min(horizons), 1)
  expect_equal(max(horizons), forecast_horizon)

  check_exist(1:forecast_horizon, horizons)
})

test_that("final forecast data rows are meaningful", {
  types <- unique(final_fcst$Type)

  to_check <- c("Historical", "Forecast")
  check_exist(to_check, types)

  final_fc_dt <- final_fcst %>%
    dplyr::filter(Type == "Historical") %>%
    dplyr::filter(Date == max(Date)) %>%
    dplyr::pull()

  print(paste("First Dt Val", final_fc_dt))

  future_frame <- final_fcst %>%
    dplyr::filter(
      Date > final_fc_dt,
      Model == "Best-Model"
    )

  testthat::expect_equal(nrow(future_frame), length(unique(inp_data_combos$Combo)) * forecast_horizon)
})

test_that("back test best MAPE is as expected", {
  best_models <- unlist(strsplit(back_test_best_MAPE$Model, "_"))
  testthat::expect_equal(unique(best_models), "meanf--local--R1")
})

rm(finn_forecast)

# * grouped HTS forecast ----

# Basic forecast to test various parts
forecast_horizon <- 3
target_variable <- "value"
combo_variables <- c("State", "Sex")
models_to_run <- c("meanf", "snaive")

inp_data <- zigzag_hierarchy_data(
  tidyr::expand_grid(State = c("NSW", "VIC"), Sex = c("female", "male")),
  1985:2003
)

inp_data_combos <- inp_data %>%
  dplyr::mutate(Combo = paste0(State, Sex))

dt_type <- "year"

finn_forecast <- forecast_time_series(
  input_data = inp_data,
  combo_variables = combo_variables,
  target_variable = target_variable,
  date_type = dt_type,
  forecast_horizon = forecast_horizon,
  forecast_approach = "grouped_hierarchy",
  run_model_parallel = FALSE,
  back_test_scenarios = 3,
  models_to_run = models_to_run,
  recipes_to_run = "R1",
  run_global_models = FALSE,
  run_ensemble_models = FALSE,
  average_models = FALSE
)

final_fcst <- finn_forecast$final_fcst %>%
  mutate(Date = as.Date(Date))
back_test_data <- finn_forecast$back_test_data
back_test_best_MAPE <- finn_forecast$back_test_best_MAPE

# tests
test_that("final forecast has all columns", {
  cols_to_check <- c(
    "Combo", "Date", "Type",
    "Model", "value", "lo.95",
    "lo.80", "hi.80", "hi.95"
  )
  retcols <- colnames(final_fcst)

  check_exist(cols_to_check, retcols)
})

test_that("back test data has all columns", {
  cols_to_check <- c(
    "Combo", "Date", "Model", "Horizon",
    "FCST", "Target", "Back_Test_Scenario",
    "MAPE"
  )
  retcols <- colnames(back_test_data)

  check_exist(cols_to_check, retcols)
})

test_that("back test data rows are meaningful", {
  horizons <- unique(back_test_data$Horizon)
  expect_equal(min(horizons), 1)
  expect_equal(max(horizons), forecast_horizon)

  check_exist(1:forecast_horizon, horizons)
})

test_that("final forecast data rows are meaningful", {
  types <- unique(final_fcst$Type)

  to_check <- c("Historical", "Forecast")
  check_exist(to_check, types)

  final_fc_dt <- final_fcst %>%
    dplyr::filter(Type == "Historical") %>%
    dplyr::filter(Date == max(Date)) %>%
    dplyr::pull()

  print(paste("First Dt Val", final_fc_dt))

  future_frame <- final_fcst %>%
    dplyr::filter(
      Date > final_fc_dt,
      Model == "Best-Model"
    )

  testthat::expect_equal(nrow(future_frame), length(unique(inp_data_combos$Combo)) * forecast_horizon)
})

test_that("back test best MAPE is as expected", {
  best_models <- unlist(strsplit(back_test_best_MAPE$Model, "_"))
  testthat::expect_equal(unique(best_models), "meanf--local--R1")
})
