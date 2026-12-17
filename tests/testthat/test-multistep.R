test_that("cubist and xgboost multistep pipelines fit and predict", {
  data <- timetk::m4_monthly %>%
    dplyr::mutate(id = as.character(id)) %>%
    dplyr::rename(Date = date) %>%
    dplyr::filter(
      id == "M2",
      Date >= "2012-01-01"
    )

  run_path <- tempfile("finnts-multistep-engines-")
  dir.create(run_path)
  on.exit(unlink(run_path, recursive = TRUE), add = TRUE)
  run_info <- set_run_info(
    project_name = "multistep_engine_test",
    run_name = "cubist_xgboost",
    path = run_path,
    add_unique_id = FALSE
  )

  prep_data(
    run_info = run_info,
    input_data = data,
    combo_variables = c("id"),
    target_variable = "value",
    date_type = "month",
    forecast_horizon = 2,
    recipes_to_run = "R1",
    multistep_horizon = TRUE
  )

  prep_models(
    run_info = run_info,
    back_test_scenarios = 1,
    models_to_run = c("cubist", "xgboost"),
    run_ensemble_models = FALSE,
    num_hyperparameters = 1,
    pca = TRUE
  )

  train_models(run_info = run_info)

  trained <- get_trained_models(run_info)
  cubist_fit <- trained %>%
    dplyr::filter(Model_Name == "cubist") %>%
    dplyr::pull(Model_Fit) %>%
    .[[1]] %>%
    workflows::extract_fit_engine()
  xgboost_fit <- trained %>%
    dplyr::filter(Model_Name == "xgboost") %>%
    dplyr::pull(Model_Fit) %>%
    .[[1]] %>%
    workflows::extract_fit_engine()

  expect_equal(length(cubist_fit$models), 2)
  expect_equal(length(xgboost_fit$models), 2)
  expect_true(all(grepl("^model_lag_\\d+$", names(xgboost_fit$models))))
  expect_true(is.numeric(xgboost_fit$data$.fitted))
  expect_true(all(!is.na(xgboost_fit$data$.fitted)))
  expect_true(is.numeric(xgboost_fit$data$.residuals))

  future_forecast <- read_unselected_forecast_data(run_info)$forecast %>%
    dplyr::filter(
      Model_Name == "xgboost",
      Run_Type == "Future_Forecast"
    )
  expect_equal(nrow(future_forecast), 2)
  expect_true(is.numeric(future_forecast$Forecast))
  expect_true(all(is.finite(future_forecast$Forecast)))

  final_models(run_info, average_models = FALSE)
  selected_forecast <- get_forecast_data(run_info) %>%
    dplyr::filter(Run_Type == "Future_Forecast", Best_Model == "Yes")
  expect_equal(nrow(selected_forecast), 2)
  expect_true(all(is.finite(selected_forecast$Forecast)))
  expect_true(all(selected_forecast$Model_Name %in% c("cubist", "xgboost")))
})

# Unit tests: xgb version-safe accessors ----

test_that("xgb_get_feature_names returns feature names from model", {
  x <- matrix(rnorm(100), ncol = 2)
  colnames(x) <- c("feat_a", "feat_b")
  y <- rnorm(50)

  dtrain <- xgboost::xgb.DMatrix(data = x, label = y)
  model <- xgboost::xgb.train(
    params = list(max_depth = 2, eta = 0.3, objective = "reg:squarederror", nthread = 1),
    data = dtrain,
    nrounds = 3,
    verbose = 0
  )

  feat_names <- xgb_get_feature_names(model)
  expect_equal(sort(feat_names), c("feat_a", "feat_b"))
})

test_that("xgb_get_niter returns iteration count", {
  x <- matrix(rnorm(100), ncol = 2)
  colnames(x) <- c("f1", "f2")
  y <- rnorm(50)

  dtrain <- xgboost::xgb.DMatrix(data = x, label = y)
  model <- xgboost::xgb.train(
    params = list(max_depth = 2, eta = 0.3, objective = "reg:squarederror", nthread = 1),
    data = dtrain,
    nrounds = 5,
    verbose = 0
  )

  n_iter <- xgb_get_niter(model)
  expect_equal(n_iter, 5)
})

test_that("xgboost multistep fits one submodel per horizon through step 3", {
  rows <- 36
  outcome <- 100 + seq_len(rows)
  predictors <- tibble::tibble(
    Date = seq(as.Date("2020-01-01"), by = "month", length.out = rows),
    Target_lag1 = outcome - 1,
    Target_lag2 = outcome - 2,
    Target_lag3 = outcome - 3
  )

  fit <- xgboost_multistep_fit_impl(
    x = predictors,
    y = outcome,
    max_depth = 2,
    nrounds = 1,
    lag_periods = c(1, 2, 3),
    forecast_horizon = 3,
    nthread = 1,
    verbose = 0
  )

  expect_equal(
    names(fit$models),
    c("model_lag_1", "model_lag_2", "model_lag_3")
  )
})

# Unit tests: selected_features and multistep spec classification ----

test_that("multistep specs are correctly identified by class", {
  multistep_specs <- list(
    cubist   = cubist_multistep(),
    mars     = mars_multistep(),
    glmnet   = glmnet_multistep(),
    svm_poly = svm_poly_multistep(),
    svm_rbf  = svm_rbf_multistep(),
    xgboost  = xgboost_multistep()
  )

  for (name in names(multistep_specs)) {
    spec <- multistep_specs[[name]]
    expect_true(
      any(grepl("_multistep", class(spec))),
      label = paste(name, "multistep spec has _multistep class")
    )
  }

  standard_specs <- list(
    cubist_rules = parsnip::cubist_rules(),
    mars         = parsnip::mars(),
    glmnet       = parsnip::linear_reg() %>% parsnip::set_engine("glmnet"),
    svm_poly     = parsnip::svm_poly(),
    svm_rbf      = parsnip::svm_rbf(),
    xgboost      = parsnip::boost_tree() %>% parsnip::set_engine("xgboost")
  )

  for (name in names(standard_specs)) {
    spec <- standard_specs[[name]]
    expect_false(
      any(grepl("_multistep", class(spec))),
      label = paste(name, "standard spec does not have _multistep class")
    )
  }
})

test_that("multistep engines make tune load finnts on parallel workers", {
  multistep_specs <- list(
    cubist_multistep_horizon   = cubist_multistep(),
    mars_multistep_horizon     = mars_multistep(),
    glmnet_multistep_horizon   = glmnet_multistep(),
    svm_poly_multistep_horizon = svm_poly_multistep(),
    svm_rbf_multistep_horizon  = svm_rbf_multistep(),
    xgboost_multistep_horizon  = xgboost_multistep()
  )

  for (engine in names(multistep_specs)) {
    spec <- parsnip::set_engine(multistep_specs[[engine]], engine)
    expect_true(
      "finnts" %in% parsnip::required_pkgs(spec),
      label = paste(engine, "requires finnts")
    )
  }
})

test_that("multistep engines fit where finnts is loaded but not attached", {
  # Spark workers, background jobs and finnts:: callers load finnts without
  # attaching it; the fit functions must still be found there. load_all()
  # attaches finnts, so this runs against the installed namespace only.
  namespace_path <- getNamespaceInfo(asNamespace("finnts"), "path")
  skip_if_not(file.exists(file.path(namespace_path, "Meta", "package.rds")),
    "Unattached fitting is verified from the installed namespace")
  results <- callr::r(function() {
    loadNamespace("finnts")
    rows <- 36
    outcome <- 100 + seq_len(rows) + sin(seq_len(rows) / 3)
    x <- data.frame(
      Date = seq(as.Date("2020-01-01"), by = "month", length.out = rows),
      Target_lag1 = outcome - 1, Target_lag2 = outcome - 2, Target_lag3 = outcome - 3,
      Target_lag4 = outcome - 4, Target_lag6 = outcome - 6
    )
    specs <- list(
      glmnet_multistep_horizon = finnts::glmnet_multistep(penalty = 0.01, mixture = 0.5),
      xgboost_multistep_horizon = finnts::xgboost_multistep(trees = 2, tree_depth = 2),
      cubist_multistep_horizon = finnts::cubist_multistep(committees = 1),
      mars_multistep_horizon = finnts::mars_multistep(num_terms = 3, prod_degree = 1, prune_method = "backward"),
      svm_poly_multistep_horizon = finnts::svm_poly_multistep(cost = 1, degree = 1),
      svm_rbf_multistep_horizon = finnts::svm_rbf_multistep(cost = 1)
    )
    fits <- vapply(names(specs), function(engine) {
      spec <- stats::update(parsnip::set_engine(specs[[engine]], engine), lag_periods = c(1, 2, 3, 4, 6), forecast_horizon = 3)
      fit <- tryCatch(parsnip::fit_xy(spec, x = x, y = outcome), error = function(e) e)
      if (inherits(fit, "error")) conditionMessage(fit) else "fitted"
    }, character(1))
    list(attached = "package:finnts" %in% search(), fits = fits)
  }, libpath = .libPaths())

  expect_false(results$attached)
  for (engine in names(results$fits)) {
    expect_identical(results$fits[[engine]], "fitted", label = engine)
  }
})

test_that("update(selected_features) works on multistep specs", {
  spec <- cubist_multistep(forecast_horizon = 3)

  updated <- update(spec, selected_features = list(model_lag_1 = c("a", "b")))
  expect_no_error(updated)
  expect_s3_class(updated, "cubist_multistep")

  updated_null <- update(spec, selected_features = NULL)
  expect_no_error(updated_null)
  expect_s3_class(updated_null, "cubist_multistep")
})

test_that("update(selected_features) errors on standard parsnip specs", {
  standard_spec <- parsnip::cubist_rules()

  expect_error(
    update(standard_spec, selected_features = list(model_lag_1 = c("a", "b")))
  )
})

test_that("automatic MARS grids exclude cross-validation and exhaustive pruning", {
  prune_methods <- dials::grid_regular(
    mars_automatic_prune_method(),
    levels = 10
  )$prune_method

  expect_setequal(
    prune_methods,
    c("backward", "none", "forward", "seqrep")
  )
  expect_false(any(c("cv", "exhaustive") %in% prune_methods))
})

test_that("multistep MARS supports explicit cross-validation pruning", {
  rows <- 36
  outcome <- 100 + seq_len(rows) + sin(seq_len(rows) / 3)
  dates <- seq(as.Date("2020-01-01"), by = "month", length.out = rows)
  predictors <- tibble::tibble(
    Date = dates,
    Date_index.num = as.numeric(dates),
    Target_lag1 = outcome - 1,
    Target_lag2 = outcome - 2
  )

  fit <- mars_multistep_fit_impl(
    x = predictors,
    y = outcome,
    nprune = 5,
    degree = 1,
    pmethod = "cv",
    lag_periods = c(1, 2),
    forecast_horizon = 2
  )

  expect_s3_class(fit, "mars_multistep_fit_impl")
  expect_equal(names(fit$models), c("model_lag_1", "model_lag_2"))
  expect_true(all(is.finite(fit$data$.fitted)))

  prediction <- predict(
    fit,
    new_data = predictors[seq_len(2), , drop = FALSE]
  )
  expect_equal(nrow(prediction), 2)
  expect_true(all(is.finite(prediction$.pred)))
})

test_that("multistep svm-poly tunes whole-number polynomial degrees", {
  spec <- svm_poly_multistep(
    cost = tune::tune(), degree = tune::tune(),
    scale_factor = tune::tune(), margin = tune::tune()
  ) %>%
    parsnip::set_engine("svm_poly_multistep_horizon")

  # the grid model_hyperparameters() builds for a run
  set.seed(123)
  grid <- dials::grid_space_filling(workflows::extract_parameter_set_dials(spec), size = 10)

  expect_true(is.integer(grid$degree))
  expect_setequal(unique(grid$degree), 1:3)
})

test_that("multistep svm-poly predicts with the degree kernlab trained", {
  # Random standardized predictors make many kernel inner products fall below
  # -1, so with scale 1 and kernlab's offset of 1 the polynomial kernel base is
  # negative; kernlab trains with an integer degree, and a fractional power of
  # a negative base is NaN.
  set.seed(42)
  rows <- 40
  dates <- seq(as.Date("2020-01-01"), by = "month", length.out = rows)
  predictors <- tibble::tibble(
    Date = dates,
    Date_index.num = as.numeric(dates),
    Target_lag1 = stats::rnorm(rows),
    Target_lag2 = stats::rnorm(rows),
    Target_lag3 = stats::rnorm(rows)
  )
  outcome <- 100 + cumsum(stats::rnorm(rows))
  # Fit with one polynomial degree. Returns the multistep fit bridge.
  fit_degree <- function(degree) {
    svm_poly_multistep_fit_impl(
      x = predictors, y = outcome, C = 1, degree = degree, scale = 1, epsilon = 0.1,
      lag_periods = c(1, 2, 3), forecast_horizon = 3
    )
  }

  fractional <- fit_degree(2.33)
  whole <- fit_degree(2)
  future_rows <- predictors[seq_len(3), , drop = FALSE]

  expect_true(all(is.finite(fractional$data$.fitted)))
  expect_equal(fractional$data$.fitted, whole$data$.fitted)
  expect_equal(predict(fractional, future_rows), predict(whole, future_rows))
})

test_that("multistep lag boundaries cover every supported date frequency", {
  cases <- tibble::tribble(
    ~date_type, ~forecast_horizon, ~expected_lags,
    "year", 2, list(c(1, 2)),
    "quarter", 3, list(c(1, 2, 3)),
    "month", 8, list(c(1, 2, 3, 6, 12)),
    "week", 13, list(c(4, 12, 24)),
    "day", 104, list(c(28, 90, 180))
  )

  for (case_index in seq_len(nrow(cases))) {
    lag_periods <- finnts:::get_lag_periods(
      lag_periods = NULL,
      date_type = cases$date_type[[case_index]],
      forecast_horizon = cases$forecast_horizon[[case_index]],
      multistep_horizon = TRUE
    )
    fitted_lags <- finnts:::get_multi_lags(
      lag_periods = lag_periods,
      forecast_horizon = cases$forecast_horizon[[case_index]]
    )

    expect_equal(
      fitted_lags,
      unlist(cases$expected_lags[[case_index]], use.names = FALSE),
      info = cases$date_type[[case_index]]
    )
    expect_gte(max(fitted_lags), cases$forecast_horizon[[case_index]])
  }

  expect_equal(
    finnts:::get_lag_periods(
      lag_periods = list(7, 14, 28),
      date_type = "day",
      forecast_horizon = 92,
      multistep_horizon = TRUE
    ),
    c(7, 14, 28, 92)
  )
})

test_that("multistep training features are horizon safe and preserve rows", {
  xreg_tbl <- tibble::tibble(
    Combo = rep("Synthetic", 4),
    Target = 101:104,
    Date_index.num = 1:4,
    Date_month.lbl = factor(rep("Jan", 4)),
    Target_lag1 = 11:14,
    Target_lag1_roll2_Avg = 21:24,
    Target_lag2 = 31:34,
    Target_lag2_roll2_Avg = 41:44,
    Target_lag4 = 51:54,
    Historical_Xreg_lag2 = 61:64,
    Historical_Xreg_lag4 = 71:74,
    Future_Xreg = 81:84,
    Historical_Xreg = 91:94,
    Unrelated = 201:204
  )

  selected <- finnts:::multi_feature_selection(
    xreg_tbl = xreg_tbl,
    future_xregs = "Future_Xreg",
    lag_periods = c(1, 2, 4),
    lag = 2,
    target = TRUE
  )

  expect_equal(
    colnames(selected),
    c(
      "Combo", "Target", "Date_index.num", "Date_month.lbl",
      "Target_lag2", "Target_lag2_roll2_Avg", "Historical_Xreg_lag2",
      "Target_lag4", "Historical_Xreg_lag4", "Future_Xreg"
    )
  )
  expect_equal(selected$Date_index.num, xreg_tbl$Date_index.num)
  expect_false(any(grepl("lag1|Historical_Xreg$|Unrelated", colnames(selected))))
})

test_that("multistep feature selection uses custom lag boundaries", {
  feature_names <- function(data) {
    setdiff(colnames(data), c("Combo", "Date", "Target"))
  }
  testthat::local_mocked_bindings(
    vip_available = function() TRUE,
    require_optional_package = function(...) invisible(TRUE),
    target_corr_fn = function(data, threshold) {
      tibble::tibble(term = feature_names(data))
    },
    vip_rf_fn = function(data, seed) {
      tibble::tibble(Variable = feature_names(data))
    },
    vip_cubist_fn = function(data, seed) {
      tibble::tibble(Variable = feature_names(data))
    },
    vip_lm_fn = function(data, seed) {
      tibble::tibble(Variable = feature_names(data))
    },
    .package = "finnts"
  )

  input_data <- tibble::tibble(
    Combo = "Synthetic",
    Date = seq(as.Date("2024-01-01"), by = "day", length.out = 20),
    Target = seq_len(20),
    Date_index.num = seq_len(20),
    Target_lag1 = seq_len(20),
    Target_lag2 = seq_len(20),
    Target_lag4 = seq_len(20)
  )

  selected_features <- finnts:::run_feature_selection(
    input_data = input_data,
    run_info = list(),
    train_test_data = tibble::tibble(),
    date_type = "day",
    fast = TRUE,
    forecast_horizon = 3,
    external_regressors = NULL,
    multistep_horizon = TRUE,
    lag_periods = c(1, 2, 4)
  )

  expect_setequal(names(selected_features), c("model_lag_1", "model_lag_2", "model_lag_4"))
  expect_false(any(grepl("lag1($|_)", selected_features$model_lag_2)))
  expect_false(any(grepl("lag(1|2)($|_)", selected_features$model_lag_4)))
})

test_that("multistep row mapping preserves fiscal date-index collisions", {
  make_case <- function(start_date, rows) {
    dates <- seq(as.Date(start_date), by = "day", length.out = rows)
    data <- tibble::tibble(
      Date = dates,
      Date_index.num = as.numeric(as.POSIXct(lubridate::`%m+%`(dates, lubridate::period(month = 6)), tz = "UTC")),
      marker = seq_along(dates)
    )

    xreg_recipe <- modeltime::create_xreg_recipe(
      data %>% dplyr::select(-Date),
      prepare = TRUE,
      one_hot = TRUE,
      clean_names = FALSE
    )

    object <- list(
      models = list(
        model_lag_28 = 28,
        model_lag_90 = 90,
        model_lag_180 = 180
      ),
      extras = list(xreg_recipe = xreg_recipe)
    )

    prediction <- finnts:::multistep_predict_rows(
      object = object,
      new_data = data,
      predict_model = function(model, new_data) {
        tibble::tibble(.pred = new_data$marker)
      }
    )

    expect_equal(nrow(prediction), rows)
    expect_equal(prediction$.pred, data$marker)
  }

  make_case("2025-10-04", 90)
  make_case("2025-07-06", 92)
  make_case("2025-09-29", 94)
  make_case("2025-06-24", 104)
})

test_that("multistep row mapping preserves repeated dates across combos", {
  dates <- seq(as.Date("2025-07-25"), by = "day", length.out = 35)
  data <- tidyr::crossing(
    Combo = c("Synthetic A", "Synthetic B"),
    Date = dates
  ) %>%
    dplyr::arrange(Date, Combo) %>%
    dplyr::mutate(
      Date_index.num = as.numeric(as.POSIXct(
        lubridate::`%m+%`(Date, lubridate::period(month = 6)),
        tz = "UTC"
      )),
      marker = dplyr::row_number()
    )

  xreg_recipe <- modeltime::create_xreg_recipe(
    data %>% dplyr::select(-Date),
    prepare = TRUE,
    one_hot = TRUE,
    clean_names = FALSE
  )
  object <- list(
    models = list(model_lag_28 = 28, model_lag_90 = 90),
    extras = list(xreg_recipe = xreg_recipe)
  )

  prediction <- finnts:::multistep_predict_rows(
    object = object,
    new_data = data,
    predict_model = function(model, new_data) {
      tibble::tibble(.pred = new_data$marker)
    }
  )

  expect_equal(nrow(prediction), nrow(data))
  expect_equal(prediction$.pred, data$marker)
})

test_that("multistep rows use the smallest fitted lag covering each horizon", {
  dates <- seq(as.Date("2025-06-24"), by = "day", length.out = 104)
  data <- tidyr::crossing(
    Combo = c("Synthetic A", "Synthetic B"),
    Date = dates
  ) %>%
    dplyr::arrange(Date, Combo) %>%
    dplyr::mutate(
      Date_index.num = as.numeric(as.POSIXct(
        lubridate::`%m+%`(Date, lubridate::period(month = 6)),
        tz = "UTC"
      ))
    )

  xreg_recipe <- modeltime::create_xreg_recipe(
    data %>% dplyr::select(-Date),
    prepare = TRUE,
    one_hot = TRUE,
    clean_names = FALSE
  )
  object <- list(
    models = list(model_lag_28 = 28, model_lag_90 = 90, model_lag_180 = 180),
    extras = list(xreg_recipe = xreg_recipe)
  )

  prediction <- finnts:::multistep_predict_rows(
    object = object,
    new_data = data,
    predict_model = function(model, new_data) {
      rep(model, nrow(new_data))
    }
  )

  expected_horizon <- ave(seq_len(nrow(data)), data$Combo, FUN = seq_along)
  expected_lag <- dplyr::case_when(
    expected_horizon <= 28 ~ 28,
    expected_horizon <= 90 ~ 90,
    TRUE ~ 180
  )

  expect_equal(prediction$.pred, expected_lag)
  lag_counts <- table(prediction$.pred)
  expect_equal(names(lag_counts), c("28", "90", "180"))
  expect_equal(as.integer(lag_counts), c(56L, 124L, 28L))
})

test_that("multistep row mapping rejects non-finite predictions", {
  dates <- seq(as.Date("2025-01-01"), by = "day", length.out = 10)
  data <- tibble::tibble(
    Date = dates,
    Date_index.num = as.numeric(as.POSIXct(dates, tz = "UTC")),
    marker = seq_along(dates)
  )
  xreg_recipe <- modeltime::create_xreg_recipe(
    data %>% dplyr::select(-Date),
    prepare = TRUE,
    one_hot = TRUE,
    clean_names = FALSE
  )
  object <- list(
    models = list(model_lag_28 = 28),
    extras = list(xreg_recipe = xreg_recipe)
  )

  expect_error(
    finnts:::multistep_predict_rows(
      object = object,
      new_data = data,
      predict_model = function(model, new_data) {
        c(rep(1, nrow(new_data) - 1), Inf)
      }
    ),
    "non-finite predictions"
  )
})

# Direct xgboost multistep fit arguments: 36 monthly rows of a trend with three
# outcome lags, horizon 3 and lag periods 1-3. Input: extra fit arguments.
# Returns the argument list for xgboost_multistep_fit_impl().
xgboost_multistep_args <- function(...) {
  index <- seq_len(36)
  outcome <- 100 + index + 5 * sin(index / 3) + (index %% 4)
  c(list(
    x = tibble::tibble(
      Date = seq(as.Date("2020-01-01"), by = "month", length.out = 36),
      Target_lag1 = outcome - 1,
      Target_lag2 = outcome - 2 + (index %% 3),
      Target_lag3 = outcome - 3
    ),
    y = outcome, lag_periods = c(1, 2, 3), forecast_horizon = 3,
    objective = "reg:squarederror", nthread = 1, verbose = 0
  ), list(...))
}

# Serialized boosters of one multistep xgboost fit, named by lag submodel, so
# fits can be compared exactly without their R-side attributes.
xgboost_multistep_boosters <- function(fit) {
  lapply(fit$models, xgboost::xgb.save.raw)
}

test_that("discarded multistep xgboost fits match saved fits without evaluation logs", {
  skip_if_not_installed("xgboost")
  settings <- list(
    list(max_depth = 3, nrounds = 8, eta = 0.2, colsample_bynode = 2,
      min_child_weight = 2, subsample = 0.8, tree_method = "hist"),
    list(max_depth = 4, nrounds = 5, colsample_bytree = 0.7, counts = FALSE,
      min_child_weight = 1000, gamma = 0.1)
  )
  for (setting in settings) {
    args <- do.call(xgboost_multistep_args, setting)
    set.seed(11)
    saved <- do.call(xgboost_multistep_fit_impl, args)
    set.seed(11)
    discarded <- do.call(xgboost_multistep_fit_impl, c(args, finnts_discarded_fit = TRUE))

    expect_identical(xgboost_multistep_boosters(discarded), xgboost_multistep_boosters(saved))
    expect_identical(discarded$data, saved$data)
    expect_false(any(vapply(saved$models, function(model) is.null(attr(model, "evaluation_log")), logical(1))))
    expect_true(all(vapply(discarded$models, function(model) is.null(attr(model, "evaluation_log")), logical(1))))
  }
})

test_that("discarded multistep xgboost fits with early stopping match saved fits", {
  skip_if_not_installed("xgboost")
  # early stopping needs evaluation data, so these fits keep the normal trainer
  for (validation in c(0, 0.2)) {
    args <- xgboost_multistep_args(max_depth = 3, nrounds = 8, eta = 0.2, early_stop = 2, validation = validation)
    set.seed(11)
    saved <- do.call(xgboost_multistep_fit_impl, args)
    set.seed(11)
    discarded <- do.call(xgboost_multistep_fit_impl, c(args, finnts_discarded_fit = TRUE))

    expect_identical(xgboost_multistep_boosters(discarded), xgboost_multistep_boosters(saved), label = paste("validation", validation))
    expect_identical(discarded$data, saved$data)
    expect_false(any(vapply(discarded$models, function(model) is.null(attr(model, "evaluation_log")), logical(1))))
  }
})

test_that("multistep xgboost clamps min_child_weight to the training rows without a warning", {
  skip_if_not_installed("xgboost")
  args <- xgboost_multistep_args(max_depth = 2, nrounds = 4)
  expect_no_warning(clamped <- do.call(xgboost_multistep_fit_impl, c(args, min_child_weight = 1000)))
  exact <- do.call(xgboost_multistep_fit_impl, c(args, min_child_weight = nrow(args$x)))
  expect_identical(xgboost_multistep_boosters(clamped), xgboost_multistep_boosters(exact))
})

test_that("discarded multistep xgboost fits fall back when the trainer cannot be copied", {
  skip_if_not_installed("xgboost")
  repeated <- function(x) {
    main_args <- list()
    main_args$evals <- quote(x$watchlist)
    main_args$evals <- quote(x$watchlist)
    main_args
  }
  expect_null(build_xgboost_discarded_impl(xgb_train = function(x, y, ...) NULL))
  expect_null(build_xgboost_discarded_impl(xgb_train = repeated))
  expect_null(build_xgboost_discarded_impl(xgboost_impl = function(x, y, ...) NULL))
  built <- build_xgboost_discarded_impl()
  expect_true(is.function(built))
  expect_identical(environment(built), asNamespace("modeltime"))

  testthat::local_mocked_bindings(xgboost_discarded_impl = function() NULL)
  args <- xgboost_multistep_args(max_depth = 2, nrounds = 4)
  fallback <- do.call(xgboost_multistep_fit_impl, c(args, finnts_discarded_fit = TRUE))
  expect_false(is.null(attr(fallback$models[[1]], "evaluation_log")))
})
