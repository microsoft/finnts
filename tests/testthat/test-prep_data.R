test_that("prep_data grouped_hierarchy with mixed xreg future coverage has no NAs", {
  # Synthetic 2×2 combo grid: Region × Segment
  # 24 months history ending 2024-06-01, 3 future months
  hist_dates <- seq.Date(as.Date("2022-07-01"), as.Date("2024-06-01"), by = "month")
  future_dates <- seq.Date(as.Date("2024-07-01"), by = "month", length.out = 3)
  all_dates <- c(hist_dates, future_dates)

  combos <- tidyr::expand_grid(
    Region = c("East", "West"),
    Segment = c("Consumer", "Commercial")
  )

  set.seed(42)
  data_tbl <- combos %>%
    dplyr::slice(rep(seq_len(dplyr::n()), each = length(all_dates))) %>%
    dplyr::mutate(
      Date = rep(all_dates, nrow(combos)),
      Revenue = dplyr::if_else(
        Date <= as.Date("2024-06-01"),
        rep(runif(length(all_dates), 100, 500), nrow(combos)) + rnorm(dplyr::n(), 0, 10),
        NA_real_
      )
    )

  # Regressor_A: future values for ALL combos (fully covered)
  data_tbl <- data_tbl %>%
    dplyr::mutate(
      Regressor_A = runif(dplyr::n(), 10, 50)
    )

  # Regressor_B: future values for ONLY East combos
  # West combos get NA for future dates (simulates partial coverage)
  data_tbl <- data_tbl %>%
    dplyr::mutate(
      Regressor_B = dplyr::case_when(
        Date <= as.Date("2024-06-01") ~ runif(dplyr::n(), 5, 20),
        Region == "East" ~ runif(dplyr::n(), 5, 20),
        TRUE ~ NA_real_
      )
    )

  run_info <- set_run_info()

  # This is the scenario that previously caused NAs in recipe output:
  # per-combo xregs_future_list would differ (East has both regressors with
  # future values, West only has Regressor_A), causing inconsistent columns
  # when recipes are combined for the global "All-Data" model.
  prep_data(
    run_info = run_info,
    input_data = data_tbl,
    combo_variables = c("Region", "Segment"),
    target_variable = "Revenue",
    date_type = "month",
    forecast_horizon = 3,
    external_regressors = c("Regressor_A", "Regressor_B"),
    hist_end_date = as.Date("2024-06-01"),
    forecast_approach = "grouped_hierarchy",
    recipes_to_run = "R1",
    multistep_horizon = TRUE
  )

  prepped <- get_prepped_data(run_info, recipe = "R1")

  # basic sanity

  expect_gt(nrow(prepped), 0)

  # all hierarchy combos should be present
  combo_list <- unique(prepped$Combo)
  expect_true("Total" %in% combo_list)
  expect_true(any(grepl("^Region_", combo_list)))
  expect_true(any(grepl("^Segment_", combo_list)))

  # key check: no NAs in any numeric feature column
  # Target is intentionally NA for future rows; _original columns may have
  # intentional NAs for future periods (foundation model raw xregs)
  feature_cols <- prepped %>%
    dplyr::select(where(is.numeric)) %>%
    dplyr::select(-tidyselect::any_of(c("Target", "Target_Original"))) %>%
    dplyr::select(-tidyselect::matches("_original$")) %>%
    colnames()

  for (col in feature_cols) {
    na_count <- sum(is.na(prepped[[col]]))
    expect_equal(na_count, 0,
      info = paste("Column", col, "has", na_count, "NAs")
    )
  }

  # schema consistency: every combo should have the same numeric feature columns
  # (combo variable columns like Region/Segment differ by hierarchy level)
  combos_in_data <- unique(prepped$Combo)
  col_sets <- lapply(combos_in_data, function(cb) {
    prepped %>%
      dplyr::filter(Combo == cb) %>%
      dplyr::select(where(is.numeric)) %>%
      colnames()
  })
  for (i in seq_along(col_sets)) {
    expect_equal(sort(col_sets[[i]]), sort(col_sets[[1]]),
      info = paste("Numeric column mismatch for combo:", combos_in_data[i])
    )
  }

  # historical regressor-derived features should not be all zeros
  hist_prepped <- prepped %>%
    dplyr::filter(Date <= as.Date("2024-06-01"))

  reg_a_cols <- grep("^Regressor_A", colnames(hist_prepped), value = TRUE)
  reg_a_cols <- reg_a_cols[!grepl("(_lag|_roll|_original)", reg_a_cols)]
  for (col in reg_a_cols) {
    expect_false(all(hist_prepped[[col]] == 0),
      info = paste("Historical", col, "should not be all zeros")
    )
  }

  reg_b_cols <- grep("^Regressor_B", colnames(hist_prepped), value = TRUE)
  reg_b_cols <- reg_b_cols[!grepl("(_lag|_roll|_original)", reg_b_cols)]
  for (col in reg_b_cols) {
    expect_false(all(hist_prepped[[col]] == 0),
      info = paste("Historical", col, "should not be all zeros")
    )
  }
})

test_that("clean_outliers keeps future Target_Original NA so future Target is not zero", {
  # Regression: the recipe's blanket NA->0 fill previously reset future
  # Target_Original to 0. create_splits() then copied that into the future
  # assessment Target, producing future Target = 0 for every model whenever
  # clean_outliers = TRUE, even for series with no historical zeros. The fix
  # applies to both the R1 and R2 feature-engineering recipes.
  hist_dates <- seq.Date(as.Date("2023-07-01"), as.Date("2026-06-01"), by = "month")
  set.seed(7)
  data_tbl <- tibble::tibble(
    id = "A",
    Date = hist_dates,
    value = runif(length(hist_dates), 3e5, 2e6)
  )

  run_info <- set_run_info()

  prep_data(
    run_info = run_info,
    input_data = data_tbl,
    combo_variables = "id",
    target_variable = "value",
    date_type = "month",
    forecast_horizon = 6,
    hist_end_date = as.Date("2026-06-01"),
    clean_outliers = TRUE,
    recipes_to_run = c("R1", "R2")
  )

  # both recipes must keep future Target and Target_Original as NA
  for (recipe in c("R1", "R2")) {
    prepped <- get_prepped_data(run_info, recipe = recipe)
    future_rows <- prepped %>%
      dplyr::filter(Date > as.Date("2026-06-01"))

    expect_gt(nrow(future_rows), 0)
    expect_true("Target_Original" %in% colnames(future_rows), info = recipe)
    expect_true(all(is.na(future_rows$Target)), info = recipe)
    expect_true(all(is.na(future_rows$Target_Original)), info = recipe)
  }

  # create_splits must not copy zeros into the future assessment Target
  prepped_r1 <- get_prepped_data(run_info, recipe = "R1")
  splits <- tibble::tibble(
    Train_Test_ID = 1,
    Train_End = as.Date("2026-06-01"),
    Test_End = max(prepped_r1$Date)
  )
  resamples <- create_splits(prepped_r1, splits)
  future_assessment <- rsample::assessment(resamples$splits[[1]])
  expect_true(all(is.na(future_assessment$Target)))
})

test_that("cleaning both outliers and missing values keeps raw targets with fewer than two observations", {
  # Regression: imputing Target_Original called approx(), which needs two
  # observed values, so a sparse series stopped prep_data() with both flags on.
  dates <- seq(as.Date("2024-07-01"), by = "month", length.out = 12)
  for (target in list(rep(NA_real_, 12), c(NA, NA, 5, rep(NA, 9)))) {
    cleaned <- clean_outliers_missing_values(
      tibble::tibble(Combo = "A", Date = dates, Target = target),
      clean_outliers = TRUE,
      clean_missing_values = TRUE,
      frequency_number = 12,
      external_regressors = NULL
    )
    expect_identical(cleaned$Target_Original, target)
    expect_identical(cleaned$Target, target)
  }

  # two observed values are still imputed as before
  cleaned <- clean_outliers_missing_values(
    tibble::tibble(Combo = "A", Date = dates, Target = c(NA, 2, rep(NA, 9), 4)),
    clean_outliers = TRUE,
    clean_missing_values = TRUE,
    frequency_number = 12,
    external_regressors = NULL
  )
  expect_false(anyNA(cleaned$Target_Original))
})

test_that("prep_data cleans outliers and missing values beside a one-observation series", {
  full_tbl <- tibble::tibble(
    id = "full",
    Date = seq(as.Date("2024-07-01"), by = "month", length.out = 28),
    value = as.numeric(100 + 1:28)
  )
  data_tbl <- dplyr::bind_rows(
    full_tbl,
    tibble::tibble(id = "sparse", Date = as.Date("2024-07-01"), value = 50)
  )
  run_info <- set_run_info(
    project_name = "sparse_cleaning",
    run_name = "both_cleaning_flags",
    path = withr::local_tempdir()
  )

  prep_data(
    run_info = run_info,
    input_data = data_tbl,
    combo_variables = "id",
    target_variable = "value",
    date_type = "month",
    forecast_horizon = 8,
    hist_end_date = as.Date("2026-10-01"),
    clean_outliers = TRUE,
    clean_missing_values = TRUE,
    recipes_to_run = "R1"
  )

  prepped <- get_prepped_data(run_info, recipe = "R1")
  expect_setequal(unique(prepped$Combo), c("full", "sparse"))

  sparse_tbl <- prepped %>%
    dplyr::filter(Combo == "sparse") %>%
    dplyr::arrange(Date)
  sparse_hist <- sparse_tbl %>% dplyr::filter(Date <= as.Date("2026-10-01"))
  expect_equal(nrow(sparse_hist), 28)
  expect_equal(sparse_hist$Target[[1]], 50)
  expect_equal(sparse_hist$Target_Original, sparse_hist$Target)
  expect_true(all(is.na(sparse_tbl$Target_Original[sparse_tbl$Date > as.Date("2026-10-01")])))
})

test_that("prep_data on a local pool sends each worker only its own series' input", {
  dates <- seq.Date(as.Date("2022-01-01"), as.Date("2024-12-01"), by = "month")
  data_tbl <- tibble::tibble(
    id = rep(c("A", "B", "C"), each = length(dates)),
    Date = rep(dates, 3),
    value = c(100 + seq_along(dates), 200 + 2 * seq_along(dates), 300 + 3 * seq_along(dates))
  )
  exports <- foreach_export_recorder(exported_rows_with(c("Combo", "Target")))
  testthat::local_mocked_bindings(
    # A stand-in pool: the loop runs in this process through the recorder,
    # which counts the rows doParallel would export.
    par_start = function(...) list(cl = "stub-pool", packages = character(), foreach_operator = exports$operator),
    .package = "finnts"
  )
  run_info <- set_run_info(project_name = "prep_exports", run_name = "local", path = withr::local_tempdir())

  prep_data(
    run_info = run_info, input_data = data_tbl, combo_variables = "id", target_variable = "value",
    date_type = "month", forecast_horizon = 3, recipes_to_run = "R1", stationary = FALSE,
    parallel_processing = "local_machine", num_cores = 2
  )

  # previously every worker received all three series' input rows
  expect_identical(exports$values, 0L)
  prepped <- get_prepped_data(run_info, recipe = "R1")
  expect_setequal(unique(prepped$Combo), c("A", "B", "C"))
  for (combo in c("A", "B", "C")) {
    history <- prepped %>% dplyr::filter(Combo == combo, !is.na(Target)) %>% dplyr::arrange(Date)
    source <- data_tbl %>% dplyr::filter(id == combo) %>% dplyr::arrange(Date)
    expect_equal(history$Target, source$value, info = combo)
  }
})

test_that("sequential prep_data filters each series' input inside the loop", {
  dates <- seq.Date(as.Date("2022-01-01"), as.Date("2024-12-01"), by = "month")
  data_tbl <- tibble::tibble(
    id = rep(c("A", "B", "C"), each = length(dates)),
    Date = rep(dates, 3),
    value = c(100 + seq_along(dates), 200 + 2 * seq_along(dates), 300 + 3 * seq_along(dates))
  )
  # Preps the input with a recorder for the per-series loop items, either
  # without a pool or with a stand-in pool. Returns the recorded items and
  # the prepared R1 data.
  prep_with <- function(cl, name) {
    items <- foreach_item_recorder("initial_prep_combo_tbl")
    testthat::local_mocked_bindings(
      par_start = function(...) list(cl = cl, packages = character(), foreach_operator = items$operator),
      .package = "finnts"
    )
    run_info <- set_run_info(project_name = "prep_sequential", run_name = name, path = withr::local_tempdir())
    prep_data(
      run_info = run_info, input_data = data_tbl, combo_variables = "id", target_variable = "value",
      date_type = "month", forecast_horizon = 3, recipes_to_run = "R1", stationary = FALSE
    )
    prepped <- get_prepped_data(run_info, recipe = "R1")
    list(items = items$values, prepped = as.data.frame(prepped[order(prepped$Combo, prepped$Date), ]))
  }

  pooled <- prep_with("stub-pool", "pool")
  sequential <- prep_with(NULL, "seq")

  expect_true(all(vapply(pooled$items[[1]], is.data.frame, logical(1))))
  # previously every series' rows were copied before the loop and kept until it ended
  expect_false(any(vapply(sequential$items[[1]], is.data.frame, logical(1))))
  expect_identical(sequential$prepped, pooled$prepped)
})

test_that("prep_data gives each series its own rows when the input has a column named rows", {
  dates <- seq.Date(as.Date("2022-01-01"), as.Date("2024-12-01"), by = "month")
  data_tbl <- tibble::tibble(
    id = rep(c("A", "B"), each = length(dates)),
    Date = rep(dates, 2),
    value = c(100 + seq_along(dates), 200 + 2 * seq_along(dates)),
    rows = 1
  )
  testthat::local_mocked_bindings(
    # A stand-in pool, so the per-series slices are built; the loop runs in this process.
    par_start = function(...) list(cl = "stub-pool", packages = character(), foreach_operator = foreach::`%do%`),
    .package = "finnts"
  )
  run_info <- set_run_info(project_name = "prep_rows_column", run_name = "seq", path = withr::local_tempdir())

  prep_data(
    run_info = run_info, input_data = data_tbl, combo_variables = "id", target_variable = "value",
    date_type = "month", forecast_horizon = 3, external_regressors = "rows", recipes_to_run = "R1",
    stationary = FALSE
  )

  prepped <- get_prepped_data(run_info, recipe = "R1")
  expect_setequal(unique(prepped$Combo), c("A", "B"))
  for (combo in c("A", "B")) {
    history <- prepped %>% dplyr::filter(Combo == combo, !is.na(Target)) %>% dplyr::arrange(Date)
    source <- data_tbl %>% dplyr::filter(id == combo) %>% dplyr::arrange(Date)
    expect_equal(history$Target, source$value, info = combo)
  }
})

test_that("prep_data on a local pool pairs each task with its series when grouped input is out of order", {
  dates <- seq.Date(as.Date("2022-01-01"), as.Date("2024-12-01"), by = "month")
  # numeric ids in descending order, grouped: a grouped combo table would split
  # tasks in sorted group order while the per-series inputs follow input order
  data_tbl <- tibble::tibble(
    id = rep(c(2, 1), each = length(dates)),
    Date = rep(dates, 2),
    value = c(200 + 2 * seq_along(dates), 100 + seq_along(dates))
  ) %>%
    dplyr::group_by(id)
  testthat::local_mocked_bindings(
    # A stand-in pool, so the per-series slices are built; the loop runs in this process.
    par_start = function(...) list(cl = "stub-pool", packages = character(), foreach_operator = foreach::`%do%`),
    .package = "finnts"
  )
  run_info <- set_run_info(project_name = "prep_grouped_order", run_name = "pool", path = withr::local_tempdir())

  prep_data(
    run_info = run_info, input_data = data_tbl, combo_variables = "id", target_variable = "value",
    date_type = "month", forecast_horizon = 3, hist_start_date = min(dates), hist_end_date = max(dates),
    recipes_to_run = "R1", stationary = FALSE
  )

  prepped <- get_prepped_data(run_info, recipe = "R1")
  expect_setequal(unique(prepped$Combo), c("1", "2"))
  for (combo in c("1", "2")) {
    history <- prepped %>% dplyr::filter(Combo == combo, !is.na(Target)) %>% dplyr::arrange(Date)
    source <- data_tbl %>% dplyr::ungroup() %>% dplyr::filter(id == as.numeric(combo)) %>% dplyr::arrange(Date)
    expect_equal(history$Target, source$value, info = combo)
  }
})

# Stand-in for sparklyr::spark_apply() in prep_data() tests: computes the
# grouped worker's result with spark_apply_grouped_result() and wraps it in a
# lazy stand-in that only dplyr::collect() turns into a data frame, like a
# Spark table. Stores the `columns` argument in `calls`.
prep_data_emulate_spark_apply <- function(calls) {
  function(x, f, columns = NULL, group_by = NULL, context = NULL, ...) {
    calls$columns <- columns
    structure(list(data = spark_apply_grouped_result(x, f, columns, group_by, context)),
      class = "prep_data_fake_sdf")
  }
}

# Run prep_data() on two trending monthly series with the given settings,
# sequentially or through the emulated Spark branch, in its own temporary
# folder. Returns the saved "-orig_combo_info" table sorted by Combo, with the
# emulated spark_apply() `columns` argument as attribute "spark_columns".
prep_data_orig_combo_info <- function(spark, data_output, box_cox, stationary, clean_outliers) {
  dates <- seq.Date(as.Date("2022-01-01"), as.Date("2024-12-01"), by = "month")
  set.seed(11)
  data_tbl <- tibble::tibble(
    id = rep(c("A", "B"), each = length(dates)),
    Date = rep(dates, 2),
    value = c(100 + 8 * seq_along(dates), 500 + 15 * seq_along(dates)) + stats::rnorm(2 * length(dates), 0, 3)
  )
  path <- tempfile("prep-spark-")
  run_info <- set_run_info(path = path, data_output = data_output)
  calls <- new.env()

  if (spark) {
    testthat::skip_if_not_installed("sparklyr")
    registerS3method("collect", "prep_data_fake_sdf", function(x, ...) x$data, envir = asNamespace("dplyr"))
    before <- ls(.GlobalEnv, all.names = TRUE)
    withr::defer(rm(list = setdiff(ls(.GlobalEnv, all.names = TRUE), before), envir = .GlobalEnv))
    assign("sc", structure(list(), class = "spark_connection"), envir = .GlobalEnv)
    testthat::local_mocked_bindings(
      check_parallel_processing = function(...) invisible(NULL),
      adjust_df = function(input_data, return_type = "df") input_data
    )
    testthat::local_mocked_bindings(spark_apply = prep_data_emulate_spark_apply(calls), .package = "sparklyr")
  }

  prep_data(
    run_info = run_info, input_data = data_tbl, combo_variables = "id", target_variable = "value",
    date_type = "month", forecast_horizon = 3, recipes_to_run = "R1", box_cox = box_cox,
    stationary = stationary, clean_outliers = clean_outliers,
    parallel_processing = if (spark) "spark" else NULL
  )

  file <- list.files(file.path(path, "prep_data"), pattern = "-orig_combo_info", full.names = TRUE)
  info <- if (data_output == "parquet") as.data.frame(arrow::read_parquet(file)) else utils::read.csv(file)
  info <- info[order(info$Combo), , drop = FALSE]
  rownames(info) <- NULL
  structure(info, spark_columns = calls$columns)
}

prep_data_spark_settings <- list(
  csv = list(data_output = "csv", box_cox = TRUE, stationary = TRUE, clean_outliers = FALSE),
  parquet = list(data_output = "parquet", box_cox = FALSE, stationary = TRUE, clean_outliers = TRUE)
)
for (format in names(prep_data_spark_settings)) {
  test_that(paste("Spark prep_data saves the same", format, "transformation table as the local path"), {
    if (format == "parquet") skip_if_not_installed("arrow")
    setting <- prep_data_spark_settings[[format]]
    label <- paste(names(setting), unlist(setting), sep = "=", collapse = ", ")
    local <- do.call(prep_data_orig_combo_info, c(list(spark = FALSE), setting))
    spark <- do.call(prep_data_orig_combo_info, c(list(spark = TRUE), setting))

    spark_columns <- attr(spark, "spark_columns")
    expect_identical(names(spark_columns), names(local), info = label)
    expect_identical(spark_columns$Combo, "character", info = label)
    expect_identical(names(spark), names(local), info = label)
    numeric_cols <- setdiff(names(local), c("Combo", "Combo_Hash"))
    as_numbers <- function(x) dplyr::mutate(x, dplyr::across(dplyr::all_of(numeric_cols), as.numeric))
    expect_equal(as_numbers(structure(spark, spark_columns = NULL)), as_numbers(local), info = label)
  })
}
