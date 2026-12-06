#' Prep hierarchical data
#'
#' @param input_data initial historical data
#' @param run_info run info
#' @param combo_variables combo variables
#' @param external_regressors external regressors
#' @param forecast_approach whether it's a bottoms up or hierarchical forecast
#' @param frequency_number frequency of time series
#'
#' @details Level-mapped additive regressors count each observed source entity
#'   once within each node's actual bottom-series membership. Original bottom
#'   values are preserved. Invalid or ambiguous source grains fail before writes.
#' @return data aggregated to the correct data hierarchies
#' @noRd
prep_hierarchical_data <- function(input_data,
                                   run_info,
                                   combo_variables,
                                   external_regressors,
                                   forecast_approach,
                                   frequency_number) {
  if (forecast_approach == "bottoms_up") {
    return(input_data)
  }

  df_return_type <- ifelse(inherits(input_data, "tbl_spark"), "sdf", "df")

  # initial data prep
  input_data_adj <- input_data %>%
    adjust_df() %>%
    arrange_hierarchy_input(combo_variables, forecast_approach)

  combo_tbl <- input_data_adj %>%
    dplyr::select(tidyselect::all_of(combo_variables)) %>%
    dplyr::distinct()

  hts_nodes <- combo_tbl %>%
    pick_right_hierarchy(
      combo_variables,
      forecast_approach
    )

  bottom_level_tbl <- input_data_adj %>%
    dplyr::select(Combo, Date, Target) %>%
    tidyr::pivot_wider(
      names_from = Combo,
      values_from = Target
    ) %>%
    dplyr::mutate_if(is.numeric, list(~ replace(., is.na(.), 0))) %>%
    base::suppressWarnings()

  # create aggregations for target variable
  hierarchical_tbl <- sum_hts_data(
    bottom_level_tbl,
    hts_nodes,
    "Target",
    forecast_approach,
    frequency_number
  )

  # create aggregations for external regressors
  if (!is.null(external_regressors)) {
    regressor_mapping <- external_regressor_mapping(
      input_data_adj,
      combo_variables,
      external_regressors
    )

    regressor_agg <- foreach::foreach(
      regressor_tbl = regressor_mapping %>%
        dplyr::group_split(dplyr::row_number(), .keep = FALSE),
      .combine = "rbind",
      .errorhandling = "stop",
      .verbose = FALSE,
      .inorder = FALSE,
      .multicombine = TRUE,
      .noexport = NULL
    ) %do% {
      regressor_var <- regressor_tbl$Regressor
      value_level <- regressor_tbl$Var

      if (value_level == "Global") {
        temp_tbl <- input_data_adj %>%
          dplyr::select(Date, tidyselect::all_of(regressor_var)) %>%
          dplyr::distinct()

        hierarchical_tbl <- hierarchical_tbl %>%
          dplyr::left_join(temp_tbl, by = c("Date"))
      } else if (value_level != "All") {
        temp_tbl <- aggregate_hierarchy_regressor(
          input_data_adj, bottom_level_tbl, hts_nodes, forecast_approach,
          frequency_number, value_level, regressor_var
        )
        hierarchical_tbl <- dplyr::left_join(hierarchical_tbl, temp_tbl,
          by = c("Combo", "Date"))
      } else if (value_level == "All") {
        bottom_level_temp_tbl <- input_data_adj %>%
          dplyr::select(Combo, Date, tidyselect::all_of(regressor_var)) %>%
          tidyr::pivot_wider(
            names_from = Combo,
            values_from = tidyselect::all_of(regressor_var)
          ) %>%
          dplyr::mutate_if(is.numeric, list(~ replace(., is.na(.), 0))) %>%
          base::suppressWarnings()

        temp_tbl <- sum_hts_data(
          bottom_level_temp_tbl,
          hts_nodes,
          regressor_var,
          forecast_approach,
          frequency_number
        )

        hierarchical_tbl <- hierarchical_tbl %>%
          dplyr::left_join(temp_tbl, by = c("Date", "Combo"))
      }
      return(regressor_tbl)
    }
  }

  # write hierarchy structure to disk
  hts_list <- list(
    original_combos = colnames(bottom_level_tbl %>% dplyr::select(-Date)),
    hts_combos = hierarchical_tbl %>% dplyr::pull(Combo) %>% unique(),
    nodes = sum_hts_data(bottom_level_tbl,
      hts_nodes,
      "Target",
      forecast_approach,
      frequency_number,
      return_type = "nodes"
    )
  )

  write_data(
    x = hts_list,
    combo = NULL,
    run_info = run_info,
    output_type = "object",
    folder = "prep_data",
    suffix = "-hts_info"
  )

  # write bottom level data to disk
  write_data(
    x = input_data_adj,
    combo = NULL,
    run_info = run_info,
    output_type = "data",
    folder = "prep_data",
    suffix = "-hts_data"
  )

  return_data <- hierarchical_tbl %>%
    adjust_df(return_type = df_return_type) %>%
    dplyr::select(Combo, Date, Target, tidyselect::any_of(external_regressors))

  return(return_data)
}

#' Order input rows for hierarchy construction
#'
#' Standard hierarchies need bottom series ordered top to bottom: rows are
#' arranged by combo variables in increasing distinct-count order, so the
#' bottom columns match the node counts from `get_standard_nodes()`. Grouped
#' hierarchies and other approaches keep the input row order.
#'
#' @param input_data local data frame containing the combo variables
#' @param combo_variables combo variables
#' @param forecast_approach forecast approach
#'
#' @return `input_data`, arranged for standard hierarchies. No I/O.
#' @noRd
arrange_hierarchy_input <- function(input_data,
                                    combo_variables,
                                    forecast_approach) {
  if (forecast_approach != "standard_hierarchy") {
    return(input_data)
  }

  combo_tbl_temp <- input_data %>%
    dplyr::select(tidyselect::all_of(combo_variables)) %>%
    dplyr::distinct()

  hierarchy_length_tbl <- tibble::tibble()

  for (variable in combo_variables) {
    hierarchy_length_tbl <- rbind(
      hierarchy_length_tbl,
      tibble::tibble(
        Variable = variable,
        Count = length(unique(combo_tbl_temp[[variable]]))
      )
    )
  }

  hierarchy_order <- hierarchy_length_tbl %>%
    dplyr::arrange(Count) %>%
    dplyr::pull(Variable)

  input_data %>%
    dplyr::arrange(dplyr::across(tidyselect::all_of(hierarchy_order)))
}

#' Build the series names a hierarchy would use, without data or I/O
#'
#' Mirrors `prep_hierarchical_data()` on the series structure only: rows are
#' ordered with `arrange_hierarchy_input()`, nodes come from
#' `pick_right_hierarchy()`, and names from `hts_node_names()` on an all-zero
#' two-period panel. Used by `validate_prepared_input()` so validation raises the
#' same errors as preparation, such as a combo column mixing missing values and
#' `"NA"` text, colliding series names, or fewer than two series.
#'
#' @param input_data local data frame with a `Combo` column and the combo
#'   variables, one or more rows per bottom series
#' @param combo_variables combo variables
#' @param forecast_approach `"standard_hierarchy"` or `"grouped_hierarchy"`
#'
#' @return character vector of hierarchy series names; errors propagate from
#'   the shared helpers. No I/O.
#' @noRd
hierarchy_series_names <- function(input_data,
                                   combo_variables,
                                   forecast_approach) {
  input_data <- arrange_hierarchy_input(input_data, combo_variables, forecast_approach)

  hts_nodes <- input_data %>%
    dplyr::select(tidyselect::all_of(combo_variables)) %>%
    dplyr::distinct() %>%
    pick_right_hierarchy(combo_variables, forecast_approach)

  bottom_combos <- unique(input_data$Combo)
  bottom_level <- matrix(0, nrow = 2, ncol = length(bottom_combos),
    dimnames = list(NULL, bottom_combos))
  hierarchical_object <- get_hts(stats::ts(bottom_level), hts_nodes, forecast_approach)

  hts_node_names(colnames(hts::allts(hierarchical_object)))
}

#' Return correct data frame format
#'
#' @param input_data initial historical data
#' @param return_type whether it should be returned as standard df or spark df
#'
#' @return data frame
#' @noRd
adjust_df <- function(input_data,
                      return_type = "df") {
  if (return_type == "sdf" & inherits(input_data, c("tbl", "tbl_df", "data.frame"))) {
    input_data <- sparklyr::sdf_copy_to(sc, input_data, overwrite = TRUE) %>%
      sparklyr::sdf_register()
    return(input_data)
  } else if (return_type == "sdf" & inherits(input_data, "tbl_spark")) {
    # sparklyr::tbl_cache(sc, 'input_data', force = TRUE)
    input_data
  } else {
    input_data %>% dplyr::collect()
  }
}

#' Get the righ hierarchical data structure
#'
#' @param input_data initial historical data
#' @param nodes hts info
#' @param forecast_approach forecast approach
#'
#' @return transformed data frame with proper hierarchies
#' @noRd
get_hts <- function(input_data,
                    nodes,
                    forecast_approach) {
  if (forecast_approach == "grouped_hierarchy") {
    input_data %>%
      hts::gts(groups = nodes) %>%
      base::suppressMessages()
  } else {
    input_data %>%
      hts::hts(nodes = nodes) %>%
      base::suppressMessages()
  }
}


#' Get the correct hierarchical structure
#'
#' @param input_data initial historical data
#' @param combo_variables combo variables
#' @param forecast_approach whether it's a bottoms up or hierarchical forecast
#'
#' @return hierarchical structure
#' @noRd
pick_right_hierarchy <- function(input_data,
                                 combo_variables,
                                 forecast_approach) {
  if (forecast_approach == "grouped_hierarchy") {
    input_data %>% get_grouped_nodes(combo_variables)
  } else {
    input_data %>% get_standard_nodes(combo_variables)
  }
}

#' Reject a combo column whose missing values cannot be told apart
#'
#' finnts names a missing combo value `"NA"`, both in `tidyr::unite()` combo
#' names and in hierarchy labels, and blank values are already missing after
#' `normalize_combo_values()`. A column holding a missing value together with
#' the literal text `"NA"` therefore merges two distinct groups or series, so
#' standard and grouped hierarchies and `detect_hierarchy()` reject it;
#' bottoms-up input only warns in `check_input_mixed_missing_labels()`.
#' Grouped hierarchies and `detect_hierarchy()` also treat numeric `NaN` as
#' missing, so `include_nan = TRUE` also rejects numeric `NA` together with
#' `NaN`. Standard hierarchies keep their distinct `"NA"` and `"NaN"` names.
#'
#' @param values combo column values, already normalized when character-like;
#'   factors are compared by their labels
#' @param variable combo column name used in the error message
#' @param include_nan whether numeric `NA` together with `NaN` is rejected
#'
#' @return `NULL` invisibly; stops with an actionable error naming the column
#'   when it mixes a rejected pair. No I/O.
#' @noRd
check_mixed_missing_labels <- function(values, variable, include_nan = TRUE) {
  if (include_nan && is.numeric(values) && any(is.nan(values)) && any(is.na(values) & !is.nan(values))) {
    stop(
      "Combo column '", variable, "' contains both NA and NaN values, ",
      "which a grouped hierarchy treats as one missing label. Use one of them ",
      "consistently, or replace one with a distinct label.",
      call. = FALSE
    )
  }
  if (anyNA(values) && any(as.character(values) == "NA", na.rm = TRUE)) {
    stop(
      "Combo column '", variable, "' contains both missing values and the text \"NA\", ",
      "which finnts names identically. Replace the missing values or the \"NA\" text ",
      "with a distinct label.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Grouped hierarchy structure
#'
#' Builds the group matrix passed to [hts::gts()]: one row per combo variable
#' and one column per bottom series, in the row order of `input_data`.
#' Missing combo values, including numeric `NaN`, are stored as the text label
#' `"NA"`, matching the hts level names (for example `Leader_NA`);
#' `hts::combinef()` cannot reconcile `NA` group labels. `NaN` is converted per
#' column so the result does not depend on other columns' types. The matrix
#' keeps its original type when no value is missing. A column mixing missing
#' values with literal `"NA"` text, or `NA` with `NaN`, stops with an error
#' rather than merging them into one group.
#'
#' @param input_data distinct combo rows, one per bottom series
#' @param combo_variables combo variables
#'
#' @return group matrix, with rows reordered and an optional constant guard
#'   row so [hts::gts()] builds its Total and Bottom levels
#' @noRd
get_grouped_nodes <- function(input_data,
                              combo_variables) {
  group_list <- vector()

  for (variable in combo_variables) {
    var <- input_data[[variable]]
    check_mixed_missing_labels(var, variable)
    if (is.numeric(var)) {
      var[is.nan(var)] <- NA
    }

    group_list <- rbind(group_list, var)
  }
  rownames(group_list) <- combo_variables

  # Guarded because assigning text coerces a numeric matrix even when no
  # element is selected.
  if (anyNA(group_list)) {
    group_list[is.na(group_list)] <- "NA"
  }

  # Reorder rows to avoid hts::gts() / GmatrixG() dimension mismatch.
  # GmatrixG() conditionally skips adding a "Total" row when the first
  # row is all-constant (all 1s after integer encoding), and skips a
  # "Bottom" row when the last row encodes as seq(1, m). But gts()
  # unconditionally expects both in rownames, causing a dimnames error.
  # Fix: move a non-constant row to position 1, and a row whose encoding
  # != seq(1, m) to the last position. If no such row exists for the last
  # position, append a constant guard row.
  m <- ncol(group_list)
  n <- nrow(group_list)

  if (m > 1 && n >= 2) {
    is_constant <- apply(group_list, 1, function(r) length(unique(r)) == 1L)
    encodes_as_seq <- apply(group_list, 1, function(r) {
      identical(as.integer(factor(r, levels = unique(r))), seq_len(m))
    })

    row_order <- seq_len(n)

    # ensure first row is not constant
    if (is_constant[row_order[1]]) {
      non_const <- which(!is_constant[row_order])
      if (length(non_const) > 0) {
        pick <- non_const[1]
        row_order <- c(row_order[pick], row_order[-pick])
      }
    }

    # ensure last row does not encode as seq(1, m)
    if (encodes_as_seq[row_order[n]]) {
      safe <- which(!encodes_as_seq[row_order])
      if (length(safe) > 0) {
        pick <- safe[length(safe)]
        row_order <- c(row_order[-pick], row_order[pick])
      }
    }

    # re-check first row after the last-row swap
    if (is_constant[row_order[1]]) {
      non_const <- which(!is_constant[row_order])
      if (length(non_const) > 0) {
        pick <- non_const[1]
        row_order <- c(row_order[pick], row_order[-pick])
      }
    }

    group_list <- group_list[row_order, , drop = FALSE]

    # If the last row still encodes as seq(1, m) (all rows have m unique
    # values), append a constant guard row. This encodes as rep(1, m) which
    # is never seq(1, m) for m > 1, preventing GmatrixG from skipping the
    # Bottom row. The guard row adds one aggregation level equivalent to
    # Total; it is harmless during reconciliation (combinef keep="bottom"
    # discards it) and is never seen in final output.
    last_row <- group_list[nrow(group_list), ]
    last_encodes_seq <- identical(
      as.integer(factor(last_row, levels = unique(last_row))),
      seq_len(m)
    )
    if (last_encodes_seq) {
      guard_row <- matrix(rep("_hts_guard_", m), nrow = 1)
      rownames(guard_row) <- ".guard"
      group_list <- rbind(group_list, guard_row)
    }
  }

  return(group_list)
}

#' Standard hierarchy structure
#'
#' Counts the child nodes under each parent, with levels ordered by increasing
#' distinct count. A combo column mixing missing values with the text `"NA"`
#' stops with an error before any counting, because the two would share one
#' series name; numeric `NA` and `NaN` stay distinct.
#'
#' @param input_data distinct combo rows, one per bottom series
#' @param combo_variables combo variables
#'
#' @return hierarchy structure: the top-level node count, then one vector of
#'   child counts per lower level
#' @noRd
get_standard_nodes <- function(input_data,
                               combo_variables) {
  for (variable in combo_variables) {
    check_mixed_missing_labels(input_data[[variable]], variable, include_nan = FALSE)
  }

  hierarchy_length_tbl <- tibble::tibble()

  node_list <- list()

  num <- 1

  for (variable in combo_variables) {
    hierarchy_length_tbl <- rbind(
      hierarchy_length_tbl,
      tibble::tibble(
        Variable = variable,
        Count = length(unique(input_data[[variable]]))
      )
    )
  }

  hierarchy_combo_variables <- hierarchy_length_tbl %>%
    dplyr::arrange(Count) %>%
    dplyr::select(Variable) %>%
    unlist(use.names = FALSE)

  for (variable in hierarchy_combo_variables) {
    if (num == 1) {
      node_list <- append(node_list, length(unique(input_data[[variable]])))

      num <- num + 1
    } else {
      grouping_current <- variable

      grouping_minus_1 <- hierarchy_combo_variables[num - 1]

      grouping_values <- input_data %>%
        dplyr::mutate(Sum = 1) %>%
        dplyr::group_by(dplyr::across(tidyselect::all_of(c(grouping_minus_1, grouping_current)))) %>%
        dplyr::summarise(Sum = sum(Sum, na.rm = TRUE)) %>%
        dplyr::mutate(Sum = 1) %>%
        dplyr::group_by(dplyr::across(tidyselect::all_of(grouping_minus_1))) %>%
        dplyr::summarise(Count = sum(Sum)) %>%
        dplyr::select(Count) %>%
        unlist(use.names = FALSE)

      node_list <- append(node_list, list(grouping_values))
      num <- num + 1
    }
  }

  return(node_list)
}

#' Get the correct hts nodes
#'
#' @param hts_object hts_object
#' @param forecast_approach forecast approach
#'
#' @return hierarchy structure
#' @noRd
get_hts_nodes <- function(hts_object,
                          forecast_approach) {
  if (forecast_approach == "grouped_hierarchy") {
    suppressMessages(hts_object %>% hts::get_groups())
  } else {
    suppressMessages(hts_object %>% hts::get_nodes())
  }
}

#' Calculate finite reconciliation weights with bounded nonnegative confidence
#'
#' Finite zero or subnormal MSE is floored to the smallest positive normal
#' double before inversion. Nonnegative reconciliation also retains its relative
#' confidence bound. Partial missing residuals are omitted; all-missing or
#' nonfinite MSE raises a node-specific error. Inputs are not changed.
#'
#' @param residuals Numeric matrix with one column per hierarchy node.
#' @param negative_forecast Whether negative forecasts are allowed.
#' @return Named inverse-MSE weights in the original column order.
#' @noRd
reconciliation_weights <- function(residuals, negative_forecast) {
  if (!is.matrix(residuals) || !is.numeric(residuals) || any(dim(residuals) == 0L)) {
    stop("Reconciliation requires a nonempty numeric residual matrix.", call. = FALSE)
  }

  mse <- colMeans(residuals^2, na.rm = TRUE)
  invalid <- which(!is.finite(mse))
  if (length(invalid) > 0L) {
    nodes <- if (is.null(names(mse))) invalid else names(mse)[invalid]
    stop(paste0(
      "Reconciliation requires finite positive residual MSE for every node. Check back-test residuals for: ",
      paste(nodes, collapse = ", "), "."
    ), call. = FALSE)
  }

  mse <- pmax(mse, .Machine$double.xmin)
  if (!negative_forecast) {
    max_weight_ratio <- 1e15
    mse <- pmax(mse, max(mse) / max_weight_ratio)
  }
  weights <- 1 / mse
  if (any(!is.finite(weights) | weights <= 0)) {
    stop("Reconciliation requires finite positive weights. Check the scale of the back-test residuals.",
      call. = FALSE
    )
  }

  weights
}

#' Arrow schema for unreconciled hierarchy forecast artifacts
#'
#' Shared by the Spark reconciliation workers and the custom coverage check so
#' that CSV and Parquet forecast files are read with the same column types and
#' CSV `"NA"` values are parsed as missing. `Hyperparameter_ID` is read as a
#' string because simple-average artifacts store it as `"NA"` text, which
#' Parquet keeps as a string column; reconciliation does not use its value.
#'
#' @return An Arrow schema with identity, split, date, target, forecast and
#'   prediction-interval fields in forecast-artifact column order.
#' @noRd
hierarchy_forecast_schema <- function() {
  arrow::schema(
    arrow::field("Combo_ID", arrow::string()),
    arrow::field("Model_ID", arrow::string()),
    arrow::field("Model_Name", arrow::string()),
    arrow::field("Model_Type", arrow::string()),
    arrow::field("Recipe_ID", arrow::string()),
    arrow::field("Train_Test_ID", arrow::float64()),
    arrow::field("Hyperparameter_ID", arrow::string()),
    arrow::field("Best_Model", arrow::string()),
    arrow::field("Combo", arrow::string()),
    arrow::field("Horizon", arrow::float64()),
    arrow::field("Date", arrow::date32()),
    arrow::field("Target", arrow::float64()),
    arrow::field("Forecast", arrow::float64()),
    arrow::field("lo_95", arrow::float64()),
    arrow::field("lo_80", arrow::float64()),
    arrow::field("hi_80", arrow::float64()),
    arrow::field("hi_95", arrow::float64())
  )
}

#' Check custom hierarchy candidate coverage before reconciliation
#'
#' Every enrolled candidate, any reconciled ensemble and the selected mixture
#' must cover every node/fold key before reconciliation can fill gaps or publish
#' partial coverage. Custom candidates must be present on C1; each selected
#' built-in must be present under at least one R recipe, and every built-in
#' recipe variant that is present must be complete. Simple averages are
#' validated by membership only, because hierarchy reconciles their components
#' rather than the average rows. No winner quota is imposed and no artifact is
#' written. Forecasts are summarised once per model identity, node and split,
#' with dates joined to the expected calendar keys; every check then runs on
#' that summary. Arrow inputs therefore need a single grouped scan, plus one
#' best-row scan only when best rows for a node and split span model groups.
#' Forecast rows are not collected into memory.
#'
#' @param forecasts Unreconciled forecast rows from single, global, average and
#'   ensemble artifacts; may be a data frame or an Arrow dataset, table or
#'   query read with [hierarchy_forecast_schema()].
#' @param metadata Hierarchy metadata with `hts_combos`.
#' @param splits Train/test split table.
#' @param custom_run Loaded custom run.
#'
#' @return Invisibly, a data frame of distinct `Model_ID`, `Model_Name`,
#'   `Combo` and `Best_Model` values, where `Best_Model` is `"Yes"` when any row
#'   of that model and node is a best row. Errors on any coverage or identity
#'   gap.
#' @noRd
custom_reconciliation_coverage <- function(forecasts, metadata, splits, custom_run) {
  required <- c("Combo", "Date", "Train_Test_ID", "Forecast", "Target", "Best_Model")
  identity_columns <- c("Model_ID", "Model_Name", "Model_Type", "Recipe_ID")
  lazy <- inherits(forecasts, c("Dataset", "ArrowTabular", "arrow_dplyr_query"))
  if ((!is.data.frame(forecasts) && !lazy) || !all(c(required, identity_columns) %in% names(forecasts)) ||
    (!lazy && !nrow(forecasts))) {
    stop("Custom hierarchy requires complete candidate coverage.", call. = FALSE)
  }
  incomplete <- function() {
    stop("Custom hierarchy requires complete finite candidate coverage.", call. = FALSE)
  }
  uncovered <- function() {
    stop("Custom hierarchy requires complete unique candidate/node/date coverage; no fallback is permitted.", call. = FALSE)
  }
  selected_splits <- splits[splits$Run_Type %in% c("Back_Test", "Future_Forecast"), , drop = FALSE]
  if (!all(c("Back_Test", "Future_Forecast") %in% selected_splits$Run_Type) || anyDuplicated(selected_splits$Train_Test_ID)) {
    stop("Custom hierarchy requires complete backtest and future coverage.", call. = FALSE)
  }
  context <- list(train_test_split = selected_splits, calendar = seq(min(as.Date(selected_splits$Train_End)),
    max(as.Date(selected_splits$Test_End)), by = custom_run$manifest$context$date_type))
  expected <- dplyr::bind_rows(forecast_selection_keys(context, "Back_Test"), forecast_selection_keys(context, "Future_Forecast"))
  if (!nrow(expected)) incomplete()
  expected_keys <- data.frame(
    Train_Test_ID = as.numeric(expected$Train_Test_ID), Date = as.Date(expected$Date), expected_key = TRUE
  )
  if (lazy) {
    expected_keys <- arrow::arrow_table(expected_keys)
    forecasts <- dplyr::mutate(forecasts, Train_Test_ID = as.numeric(Train_Test_ID))
  } else {
    forecasts$Date <- as.Date(forecasts$Date)
    forecasts$Train_Test_ID <- as.numeric(forecasts$Train_Test_ID)
  }
  # One grouped scan per call; dates outside the expected calendar have no key.
  summarise_coverage <- function(rows, groups) {
    rows %>%
      dplyr::left_join(expected_keys, by = c("Train_Test_ID", "Date")) %>%
      dplyr::group_by(!!!rlang::syms(groups)) %>%
      dplyr::summarise(
        row_count = dplyr::n(),
        date_count = dplyr::n_distinct(Date),
        invalid_dates = sum(dplyr::if_else(is.na(expected_key), 1L, 0L)),
        best_rows = sum(dplyr::if_else(!is.na(Best_Model) & Best_Model == "Yes", 1L, 0L)),
        invalid_best = sum(dplyr::if_else(is.na(Best_Model) | !(Best_Model %in% c("Yes", "No")), 1L, 0L)),
        forecast_missing = sum(dplyr::if_else(is.na(Forecast), 1L, 0L)),
        forecast_min = min(Forecast, na.rm = TRUE),
        forecast_max = max(Forecast, na.rm = TRUE),
        target_missing = sum(dplyr::if_else(is.na(Target), 1L, 0L)),
        target_min = min(Target, na.rm = TRUE),
        target_max = max(Target, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::collect() %>%
      suppressWarnings()
  }
  summary <- summarise_coverage(forecasts, c(identity_columns, "Combo", "Train_Test_ID"))
  if (!is.numeric(summary$forecast_min) || !is.numeric(summary$target_min)) incomplete()

  candidates <- custom_run_candidates(custom_run, TRUE, FALSE)
  identities <- dplyr::distinct(summary[, identity_columns])
  custom_run_membership(identities, custom_run, candidates, averages = TRUE, required_custom = TRUE, ensembles = TRUE)
  present <- candidates$Model_ID %in% identities$Model_ID
  builtin_key <- paste(candidates$Model_Name, candidates$Model_Type)
  builtin_key[candidates$Recipe_ID == "C1"] <- NA_character_
  missing_builtin <- setdiff(stats::na.omit(builtin_key), builtin_key[present])
  required_ids <- candidates$Model_ID[candidates$Recipe_ID == "C1" | present]
  reconciled_ids <- unique(c(required_ids, identities$Model_ID[identities$Recipe_ID %in% "ensemble"]))

  selected_ids <- selected_splits$Train_Test_ID
  selected <- summary[summary$Train_Test_ID %in% selected_ids, , drop = FALSE]
  if (!nrow(selected) || anyNA(selected$Combo) || any(selected$invalid_best != 0) ||
    !setequal(unique(selected$Combo), metadata$hts_combos) || !all(required_ids %in% selected$Model_ID) ||
    length(missing_builtin) || any(selected$forecast_missing != 0) ||
    any(!is.finite(selected$forecast_min)) || any(!is.finite(selected$forecast_max))) {
    incomplete()
  }

  expected_counts <- dplyr::count(expected, Train_Test_ID, name = "expected_rows")
  backtest_ids <- selected_splits$Train_Test_ID[selected_splits$Run_Type == "Back_Test"]
  # Each key must appear once with exactly the expected distinct calendar dates.
  check_coverage <- function(observed, keys, expected_groups) {
    expected_rows <- expected_counts$expected_rows[match(observed$Train_Test_ID, expected_counts$Train_Test_ID)]
    backtest <- observed$Train_Test_ID %in% backtest_ids
    if (nrow(observed) != expected_groups || anyDuplicated(observed[, keys]) || anyNA(expected_rows) ||
      any(observed$row_count != expected_rows) || any(observed$date_count != expected_rows) ||
      any(observed$invalid_dates != 0) ||
      any(backtest & (observed$target_missing != 0 | !is.finite(observed$target_min) | !is.finite(observed$target_max)))) {
      uncovered()
    }
  }
  node_splits <- length(metadata$hts_combos) * nrow(expected_counts)
  check_coverage(
    selected[selected$Model_ID %in% reconciled_ids, , drop = FALSE],
    c("Model_ID", "Combo", "Train_Test_ID"), length(reconciled_ids) * node_splits
  )

  # Best rows normally come from one model per node and split, so its group
  # summary is exact. Rescan only when best rows are split across groups.
  best <- selected[selected$best_rows > 0, , drop = FALSE]
  if (anyDuplicated(best[, c("Combo", "Train_Test_ID")]) || any(best$best_rows != best$row_count)) {
    best <- summarise_coverage(
      dplyr::filter(forecasts, Best_Model == "Yes", Train_Test_ID %in% selected_ids),
      c("Combo", "Train_Test_ID")
    )
  }
  check_coverage(best, c("Combo", "Train_Test_ID"), node_splits)

  summary %>%
    dplyr::mutate(Best_Model = ifelse(best_rows > 0, "Yes", "No")) %>%
    dplyr::distinct(Model_ID, Model_Name, Combo, Best_Model) %>%
    invisible()
}

#' Select one model's rows for local hierarchical reconciliation
#'
#' @param model A Model_ID, or `"Best-Model"` for the selected best-model rows.
#' @param forecasts Unreconciled forecast table with `Model_ID` and
#'   `Best_Model` columns.
#'
#' @return The rows of `forecasts` the model's reconciliation task uses, in
#'   their original order.
#' @noRd
reconcile_model_rows <- function(model, forecasts) {
  if (model == "Best-Model") {
    forecasts %>% dplyr::filter(Best_Model == "Yes")
  } else {
    forecasts %>% dplyr::filter(Model_ID == model)
  }
}

#' Reconcile hierarchical forecasts down to lowest bottoms up level
#'
#' @param run_info run info
#' @param parallel_processing parallel processing
#' @param forecast_approach forecast approach
#' @param negative_forecast negative forecast
#' @param weekly_to_daily convert weekly data to daily
#' @param date_type date type
#' @param num_cores number of cores for parallel processing
#' @param custom_run Optional validated custom enrollment passed by finalization.
#'   Its exact candidate IDs restore readable aliases in reconciled output.
#'   Custom hierarchy requires complete candidate coverage, retains finite base
#'   predictions without large-value capping and propagates errors instead of
#'   fallback. Like other runs, it floors near-zero predictions when negative
#'   forecasts are disallowed.
#'
#' @details Spark runs read the forecast files as the typed Arrow dataset the
#'   Spark workers use, with [hierarchy_forecast_schema()], instead of a Spark
#'   table. CSV `"NA"` values therefore stay missing, and Parquet files that
#'   store `Hyperparameter_ID` as numbers and as text can be read together.
#'   Path-based Spark runs list the forecast files once and pass that list to
#'   every Spark task. The dataset stays lazy during preflight: one distinct
#'   model/node index, or the custom coverage summary, serves the enrollment
#'   guard, the model list and the best-model check, so forecast rows are not
#'   collected or rescanned per check. Reconciled output is written to the
#'   existing forecast artifact path.
#'
#'   Local-pool runs read the forecasts once on the driver and give each
#'   model's task only that model's rows (the best-model rows for
#'   `"Best-Model"`, see `reconcile_model_rows()`); only the snaive rows that
#'   fill missing nodes are shared by every worker, so no worker holds the full
#'   forecast table. Sequential runs filter each model's rows inside the loop,
#'   so the driver never holds a second copy of the table.
#'
#' @return hierarchy structure
#' @noRd
reconcile_hierarchical_data <- function(run_info,
                                        parallel_processing,
                                        forecast_approach,
                                        negative_forecast = FALSE,
                                        weekly_to_daily = TRUE,
                                        date_type,
                                        num_cores,
                                        custom_run = NULL) {
  if (!is.null(custom_run)) {
    custom_run_eligibility(custom_run$pool, custom_run$manifest$context)
    custom_run_hierarchy_controls(custom_run$manifest$context, weekly_to_daily = weekly_to_daily)
    custom_run_training_controls(custom_run, TRUE, FALSE, negative_forecast)
  }
  # get run splits
  model_train_test_tbl <- read_file(run_info,
    path = paste0(
      "/prep_models/", hash_data(run_info$project_name), "-", hash_data(run_info$run_name),
      "-train_test_split.", run_info$data_output
    ),
    return_type = "df"
  ) %>%
    dplyr::mutate(Train_Test_ID = as.numeric(Train_Test_ID))

  # get hierarchical info
  hts_list <- read_file(run_info,
    path = paste0("/prep_data/", hash_data(run_info$project_name), "-", hash_data(run_info$run_name), "-hts_info.", run_info$object_output),
    return_type = "object"
  )

  hts_nodes <- hts_list$nodes
  original_combo_list <- hts_list$original_combos
  hts_combo_list <- hts_list$hts_combos

  # check if data has been condensed
  cond_path <- paste0(
    run_info$path, "/forecasts/*", hash_data(run_info$project_name), "-",
    hash_data(run_info$run_name), "*condensed", ".", run_info$data_output
  )

  condensed_files <- list_files(run_info$storage_object, fs::path(cond_path))

  if (length(condensed_files) > 0) {
    condensed <- TRUE
  } else {
    condensed <- FALSE
  }

  # get unreconciled forecast data
  # Spark runs read the typed Arrow dataset the Spark workers reconcile. Spark's
  # own readers infer CSV "NA" values as text and cannot combine Parquet files
  # that store Hyperparameter_ID as both numbers and text.
  spark_run <- identical(parallel_processing, "spark")

  if (condensed) {
    fcst_path <- paste0(
      "/forecasts/*", hash_data(run_info$project_name), "-",
      hash_data(run_info$run_name), "*condensed", ".", run_info$data_output
    )
  } else {
    fcst_path <- paste0(
      "/forecasts/*", hash_data(run_info$project_name), "-",
      hash_data(run_info$run_name), "*models", ".", run_info$data_output
    )
  }

  # Path-based runs discover forecast files once: Spark tasks share the list and
  # mounted re-reads (see read_settled()) reuse it. Provider-backed runs download
  # per task because driver temp files are not visible to Spark workers.
  forecast_files <- if (is.null(run_info$storage_object) && !is.null(run_info$path)) {
    if (condensed) condensed_files else list_files(NULL, fs::path(run_info$path, fcst_path))
  }

  # a finished Spark stage's forecasts can be stale on a mount; only the read repeats
  forecasts <- read_settled(function() {
    unreconciled_tbl <- if (spark_run) {
      read_file(run_info,
        path = fcst_path, file_list = forecast_files, return_type = "arrow",
        schema = hierarchy_forecast_schema()
      )
    } else if (condensed && is.null(run_info$storage_object) &&
      run_info$data_output %in% c("csv", "parquet", "rds")) {
      read_local_artifacts(run_info, condensed_files)
    } else read_file(run_info,
      path = fcst_path,
      file_list = forecast_files,
      return_type = "df"
    )
    unreconciled_tbl <- unreconciled_tbl %>%
      dplyr::mutate(Train_Test_ID = as.numeric(Train_Test_ID))

    # One small model/node index serves the enrollment guard, the model list and
    # the best-model check, so lazy forecasts are not rescanned for each.
    forecast_index <- if (is.null(custom_run)) {
      unreconciled_tbl %>%
        dplyr::select(dplyr::any_of(c("Model_ID", "Model_Name", "Combo", "Best_Model"))) %>%
        dplyr::distinct() %>%
        dplyr::collect()
    } else {
      custom_reconciliation_coverage(unreconciled_tbl, hts_list, model_train_test_tbl, custom_run)
    }
    list(unreconciled_tbl = unreconciled_tbl, forecast_index = forecast_index)
  }, function(forecasts) best_models_complete(forecasts$forecast_index), run_info$path, "forecasts to reconcile")
  unreconciled_tbl <- forecasts$unreconciled_tbl
  forecast_index <- forecasts$forecast_index
  # doSpark serializes this frame for its tasks; keep one copy of the forecasts
  rm(forecasts)
  if (is.null(custom_run) && any(grepl("^custom-[a-f0-9]{64}--", forecast_index$Model_ID))) {
    stop("Custom hierarchy requires validated enrollment before reconciliation.", call. = FALSE)
  }

  # get models to reconcile down to lowest level
  model_list <- forecast_index %>%
    dplyr::filter(!is.na(Model_Name) & Model_Name != "NA") %>%
    dplyr::pull(Model_ID) %>%
    unique() %>%
    c("Best-Model") %>%
    suppressWarnings()

  validate_best_model(forecast_index, context = "reconcile_hierarchical_data")

  if (is.null(parallel_processing) || parallel_processing == "local_machine") {
    hist_tbl <- read_file(run_info,
      path = paste0("/prep_data/", hash_data(run_info$project_name), "-", hash_data(run_info$run_name), "-hts_data.", run_info$data_output)
    ) %>%
      dplyr::select(Combo, Date, Target)

    # parallel run info
    par_info <- par_start(
      run_info = run_info,
      parallel_processing = parallel_processing,
      num_cores = num_cores,
      task_length = length(model_list)
    )
    par_end_on_exit(par_info$cl)

    cl <- par_info$cl
    packages <- par_info$packages
    `%op%` <- par_info$foreach_operator

    # On a pool each task receives only its model's forecasts as a foreach
    # item, plus the snaive rows that fill missing nodes. Referencing
    # unreconciled_tbl in the loop body would make doParallel copy every
    # model's forecasts to every worker (num_cores copies of the whole table).
    # Without a pool the loop runs in this process, so each task filters its
    # own model from `sequential_tbl` instead: slicing every model up front
    # would hold the table twice. `sequential_tbl` is NULL on a pool, so
    # nothing extra is exported.
    sequential_tbl <- if (is.null(cl)) unreconciled_tbl else NULL
    model_forecasts <- if (is.null(cl)) {
      vector("list", length(model_list))
    } else {
      lapply(model_list, reconcile_model_rows, forecasts = unreconciled_tbl)
    }
    snaive_forecasts <- unreconciled_tbl %>%
      dplyr::filter(Model_Name == "snaive")
    rm(unreconciled_tbl)

    # submit tasks
    reconciled_tbl <- foreach::foreach(
      x = model_list,
      model_forecast_tbl = model_forecasts,
      .combine = "rbind",
      .packages = packages,
      .errorhandling = "stop",
      .verbose = FALSE,
      .inorder = FALSE,
      .multicombine = TRUE,
      .noexport = NULL
    ) %op%
      {
        model <- x

        ts_combined <- NULL

        tryCatch(
          {
            if (!is.null(sequential_tbl)) {
              model_forecast_tbl <- reconcile_model_rows(model, sequential_tbl)
            }
            model_tbl <- model_forecast_tbl %>%
              dplyr::left_join(model_train_test_tbl %>% dplyr::select(Run_Type, Train_Test_ID),
                by = "Train_Test_ID"
              ) %>%
              dplyr::filter(Run_Type %in% c("Future_Forecast", "Back_Test"))

            if (is.null(custom_run) && length(unique(model_tbl$Combo)) != length(hts_combo_list)) {
              # add snaive fcst to missing combos to get a full hierarchy of forecasts to reconcile
              snaive_combo_list <- setdiff(hts_combo_list, unique(model_tbl$Combo))

              snaive_tbl <- snaive_forecasts %>%
                dplyr::left_join(model_train_test_tbl %>% dplyr::select(Run_Type, Train_Test_ID),
                  by = "Train_Test_ID"
                ) %>%
                dplyr::filter(
                  Run_Type %in% c("Future_Forecast", "Back_Test"),
                  Combo %in% snaive_combo_list
                )

              model_tbl <- model_tbl %>%
                rbind(snaive_tbl)
            }

            validate_reconciliation_predictions(model_tbl)
            # floor near-zero forecasts to prevent slow nonnegative reconciliation
            if (!negative_forecast) {
              model_tbl <- model_tbl %>%
                dplyr::mutate(
                  Forecast = ifelse(Forecast > -0.001 & Forecast < 0.001, 0.001, Forecast)
                )
            }

            forecast_tbl <- model_tbl %>%
              dplyr::select(Date, Train_Test_ID, Combo, Forecast) %>%
              dplyr::mutate(Forecast = if (is.null(custom_run)) ifelse(Forecast > 100000000000000, 100000000000000, Forecast) else Forecast) %>%
              dplyr::group_by(Date, Train_Test_ID, Combo) %>%
              dplyr::summarise(Forecast = mean(Forecast, na.rm = TRUE), .groups = "drop") %>%
              tidyr::pivot_wider(names_from = Combo, values_from = Forecast)

            if (is.null(custom_run)) forecast_tbl[is.na(forecast_tbl)] <- 0

            date_tbl <- forecast_tbl %>%
              dplyr::select(Date, Train_Test_ID)

            ts <- forecast_tbl %>%
              dplyr::select(-Date, -Train_Test_ID) %>%
              dplyr::select(tidyselect::all_of(hts_combo_list)) %>%
              stats::ts()

            residual_multiplier <- 10 # shrink extra large residuals to prevent recon issues

            residuals_tbl <- model_tbl %>%
              dplyr::filter(Run_Type == "Back_Test") %>%
              dplyr::mutate(
                Forecast_Adj = ifelse((abs(Target) + 1) * residual_multiplier < abs(Forecast), (Target + 1) * residual_multiplier, Forecast), # prevent hts recon issues
                Residual = Target - Forecast_Adj
              ) %>%
              dplyr::mutate(Residual = ifelse(Residual == 0, 0.0001, Residual)) %>%
              dplyr::select(Combo, Date, Train_Test_ID, Residual) %>%
              dplyr::group_by(Combo, Date, Train_Test_ID) %>%
              dplyr::summarise(Residual = mean(Residual, na.rm = TRUE), .groups = "drop") %>%
              tidyr::pivot_wider(names_from = Combo, values_from = Residual) %>%
              dplyr::select(-Date, -Train_Test_ID) %>%
              dplyr::select(tidyselect::all_of(hts_combo_list)) %>%
              as.matrix()

            weights <- reconciliation_weights(residuals_tbl, negative_forecast)

            if (forecast_approach == "standard_hierarchy") {
              ts_combined <- data.frame(hts::combinef(ts,
                nodes = hts_nodes, weights = weights,
                keep = "bottom", nonnegative = !negative_forecast
              ))
              colnames(ts_combined) <- original_combo_list
            } else if (forecast_approach == "grouped_hierarchy") {
              ts_combined <- data.frame(hts::combinef(ts,
                groups = hts_nodes, weights = weights,
                keep = "bottom", nonnegative = !negative_forecast
              ))
              colnames(ts_combined) <- original_combo_list
            }
          },
          error = function(e) {
            if (!is.null(custom_run)) stop(e)
            if (inherits(e, "finnts_forecast_selection_rejected")) {
              if (model == "Best-Model") stop(e)
              return(NULL)
            }
            if (model != "Best-Model") {
              warning(paste0("The model '", model, "' was not able to be reconciled, skipping: ", conditionMessage(e)),
                call. = FALSE
              )
            } else {
              stop(paste0("The 'Best-Model' was not able to be properly reconciled. Underlying error: ", conditionMessage(e)),
                call. = FALSE
              )
            }
          }
        )

        # return if there was an error in the recon process for non best-model
        if (is.null(ts_combined)) {
          return(tibble::tibble())
        }

        # final transformations before writing to disk
        reconciled_tbl <- ts_combined %>%
          tibble::add_column(
            Train_Test_ID = date_tbl$Train_Test_ID,
            .before = 1
          ) %>%
          tibble::add_column(
            Date = date_tbl$Date,
            .before = 1
          ) %>%
          tidyr::pivot_longer(!c(Date, Train_Test_ID),
            names_to = "Combo",
            values_to = "Forecast"
          ) %>%
          dplyr::left_join(hist_tbl, by = c("Date", "Combo")) %>%
          dplyr::rename(Combo_ID = Combo) %>%
          dplyr::mutate(
            Model_ID = model,
            Best_Model = ifelse(model == "Best-Model", "Yes", "No"),
            Combo = Combo_ID
          ) %>%
          dplyr::group_by(Combo_ID, Model_ID, Train_Test_ID) %>%
          dplyr::mutate(Horizon = dplyr::row_number()) %>%
          dplyr::ungroup() %>%
          dplyr::mutate(Hyperparameter_ID = NA) %>%
          dplyr::select(Combo_ID, Model_ID, Train_Test_ID, Hyperparameter_ID, Best_Model, Combo, Horizon, Date, Target, Forecast) %>%
          create_prediction_intervals(model_train_test_tbl) %>%
          tidyr::separate(
            col = Model_ID,
            into = c("Model_Name", "Model_Type", "Recipe_ID"),
            remove = FALSE,
            sep = "--"
          ) %>%
          convert_weekly_to_daily(date_type, weekly_to_daily) %>%
          suppressWarnings()

        if (!is.null(custom_run)) {
          candidates <- custom_run_candidates(custom_run, TRUE, FALSE)
          positions <- match(reconciled_tbl$Model_ID, candidates$Model_ID)
          known <- !is.na(positions)
          reconciled_tbl$Model_Name[known] <- candidates$Model_Name[positions[known]]
        }

        write_data(
          x = reconciled_tbl, combo = model, run_info = run_info,
          output_type = "data", folder = "forecasts", suffix = "-reconciled"
        )
        return(tibble::tibble())
      } %>%
      base::suppressPackageStartupMessages()

    # clean up any parallel run process
    par_end(cl)
  } else {
    rm(unreconciled_tbl)

    # parallel run info
    par_info <- par_start(
      run_info = run_info,
      parallel_processing = parallel_processing,
      num_cores = num_cores,
      task_length = length(model_list)
    )
    par_end_on_exit(par_info$cl)

    cl <- par_info$cl
    packages <- par_info$packages
    `%op%` <- par_info$foreach_operator

    # submit tasks
    reconciled_tbl <- foreach::foreach(
      x = model_list,
      .combine = "rbind",
      .packages = packages,
      .errorhandling = "stop",
      .verbose = FALSE,
      .inorder = FALSE,
      .multicombine = TRUE,
      .noexport = NULL
    ) %op%
      {
        model <- x

        ts_combined <- NULL

        tryCatch(
          {
            hist_tbl <- read_file(run_info,
              path = paste0("/prep_data/", hash_data(run_info$project_name), "-", hash_data(run_info$run_name), "-hts_data.", run_info$data_output)
            ) %>%
              dplyr::select(Combo, Date, Target)

            unreconciled_tbl <- read_file(run_info,
              path = fcst_path,
              file_list = forecast_files,
              return_type = "arrow",
              schema = hierarchy_forecast_schema()
            )

            if (model == "Best-Model") {
              model_tbl <- unreconciled_tbl %>%
                dplyr::filter(Best_Model == "Yes") %>%
                dplyr::collect() %>%
                dplyr::left_join(model_train_test_tbl %>% dplyr::select(Run_Type, Train_Test_ID),
                  by = "Train_Test_ID"
                ) %>%
                dplyr::filter(Run_Type %in% c("Future_Forecast", "Back_Test"))
            } else {
              model_tbl <- unreconciled_tbl %>%
                dplyr::filter(Model_ID == model) %>%
                dplyr::collect() %>%
                dplyr::left_join(model_train_test_tbl %>% dplyr::select(Run_Type, Train_Test_ID),
                  by = "Train_Test_ID"
                ) %>%
                dplyr::filter(Run_Type %in% c("Future_Forecast", "Back_Test"))
            }

            if (length(unique(model_tbl$Combo)) != length(hts_combo_list)) {
              # add snaive fcst to missing combos to get a full hierarchy of forecasts to reconcile
              snaive_combo_list <- setdiff(hts_combo_list, unique(model_tbl$Combo))

              snaive_tbl <- unreconciled_tbl %>%
                dplyr::filter(Model_Name == "snaive") %>%
                dplyr::collect() %>%
                dplyr::left_join(model_train_test_tbl %>% dplyr::select(Run_Type, Train_Test_ID),
                  by = "Train_Test_ID"
                ) %>%
                dplyr::filter(
                  Run_Type %in% c("Future_Forecast", "Back_Test"),
                  Combo %in% snaive_combo_list
                )

              model_tbl <- model_tbl %>%
                rbind(snaive_tbl)
            }

            validate_reconciliation_predictions(model_tbl)
            # floor near-zero forecasts to prevent slow nonnegative reconciliation
            if (!negative_forecast) {
              model_tbl <- model_tbl %>%
                dplyr::mutate(
                  Forecast = ifelse(Forecast > -0.001 & Forecast < 0.001, 0.001, Forecast)
                )
            }

            forecast_tbl <- model_tbl %>%
              dplyr::select(Date, Train_Test_ID, Combo, Forecast) %>%
              dplyr::group_by(Date, Train_Test_ID, Combo) %>%
              dplyr::summarise(Forecast = mean(Forecast, na.rm = TRUE), .groups = "drop") %>%
              tidyr::pivot_wider(names_from = Combo, values_from = Forecast)

            forecast_tbl[is.na(forecast_tbl)] <- 0

            date_tbl <- forecast_tbl %>%
              dplyr::select(Date, Train_Test_ID)

            ts <- forecast_tbl %>%
              tibble::as_tibble() %>%
              dplyr::select(tidyselect::all_of(hts_combo_list)) %>%
              stats::ts()

            residual_multiplier <- 10 # shrink extra large residuals to prevent recon issues

            residuals_tbl <- model_tbl %>%
              dplyr::filter(Run_Type == "Back_Test") %>%
              dplyr::mutate(
                Forecast_Adj = ifelse((abs(Target) + 1) * residual_multiplier < abs(Forecast), (Target + 1) * residual_multiplier, Forecast), # prevent hts recon issues
                Residual = Target - Forecast_Adj
              ) %>%
              dplyr::mutate(Residual = ifelse(Residual == 0, 0.0001, Residual)) %>%
              dplyr::select(Combo, Date, Train_Test_ID, Residual) %>%
              dplyr::group_by(Combo, Date, Train_Test_ID) %>%
              dplyr::summarise(Residual = mean(Residual, na.rm = TRUE), .groups = "drop") %>%
              tidyr::pivot_wider(names_from = Combo, values_from = Residual) %>%
              tibble::as_tibble() %>%
              dplyr::select(tidyselect::all_of(hts_combo_list)) %>%
              as.matrix()

            weights <- reconciliation_weights(residuals_tbl, negative_forecast)

            if (forecast_approach == "standard_hierarchy") {
              ts_combined <- data.frame(hts::combinef(ts,
                nodes = hts_nodes, weights = weights,
                keep = "bottom", nonnegative = !negative_forecast
              ))
              colnames(ts_combined) <- original_combo_list
            } else if (forecast_approach == "grouped_hierarchy") {
              ts_combined <- data.frame(hts::combinef(ts,
                groups = hts_nodes, weights = weights,
                keep = "bottom", nonnegative = !negative_forecast
              ))
              colnames(ts_combined) <- original_combo_list
            }
          },
          error = function(e) {
            if (!is.null(custom_run)) stop(e)
            if (inherits(e, "finnts_forecast_selection_rejected")) {
              if (model == "Best-Model") stop(e)
              return(NULL)
            }
            if (model != "Best-Model") {
              warning(paste0("The model '", model, "' was not able to be reconciled, skipping: ", conditionMessage(e)),
                call. = FALSE
              )
            } else {
              stop(paste0("The 'Best-Model' was not able to be properly reconciled. Underlying error: ", conditionMessage(e)),
                call. = FALSE
              )
            }
          }
        )

        # return if there was an error in reconciling a non best-model
        if (is.null(ts_combined)) {
          return(tibble::tibble())
        }

        # final transformations before writing to disk
        reconciled_tbl <- ts_combined %>%
          tibble::add_column(
            Train_Test_ID = date_tbl$Train_Test_ID,
            .before = 1
          ) %>%
          tibble::add_column(
            Date = date_tbl$Date,
            .before = 1
          ) %>%
          tidyr::pivot_longer(!c(Date, Train_Test_ID),
            names_to = "Combo",
            values_to = "Forecast"
          ) %>%
          dplyr::left_join(hist_tbl, by = c("Date", "Combo")) %>%
          dplyr::rename(Combo_ID = Combo) %>%
          dplyr::mutate(
            Model_ID = model,
            Best_Model = ifelse(model == "Best-Model", "Yes", "No"),
            Combo = Combo_ID
          ) %>%
          dplyr::group_by(Combo_ID, Model_ID, Train_Test_ID) %>%
          dplyr::mutate(Horizon = dplyr::row_number()) %>%
          dplyr::ungroup() %>%
          dplyr::mutate(Hyperparameter_ID = NA) %>%
          dplyr::select(Combo_ID, Model_ID, Train_Test_ID, Hyperparameter_ID, Best_Model, Combo, Horizon, Date, Target, Forecast) %>%
          create_prediction_intervals(model_train_test_tbl) %>%
          tidyr::separate(
            col = Model_ID,
            into = c("Model_Name", "Model_Type", "Recipe_ID"),
            remove = FALSE,
            sep = "--"
          ) %>%
          convert_weekly_to_daily(date_type, weekly_to_daily) %>%
          suppressWarnings()

        if (!is.null(custom_run)) {
          candidates <- custom_run_candidates(custom_run, TRUE, FALSE)
          positions <- match(reconciled_tbl$Model_ID, candidates$Model_ID)
          known <- !is.na(positions)
          reconciled_tbl$Model_Name[known] <- candidates$Model_Name[positions[known]]
        }

        write_data(
          x = reconciled_tbl, combo = model, run_info = run_info,
          output_type = "data", folder = "forecasts", suffix = "-reconciled"
        )
        return(tibble::tibble())
      } %>%
      base::suppressPackageStartupMessages()

    # clean up any parallel run process
    par_end(cl)
  }
  invisible(NULL)
}

#' Determine how external regressors should be aggregated
#'
#' @param data data
#' @param combo_variables combo variables
#' @param external_regressors external regressors
#'
#' @details A source grain must determine at most one nonmissing value per date
#'   and reduce repetition relative to full bottom tuples. Try single columns,
#'   then progressively wider tuples only when no narrower grain is valid.
#'   Within that width, prefer the fewest grain/date/value tuples. Equally coarse
#'   grains must identify the same partition; otherwise inference fails.
#'   Search is limited to 1,024 candidates per regressor. A width is checked
#'   completely or rejected before scanning, so exhaustion cannot hide ambiguity.
#'   Missing values do not create conflicting observations. Full-bottom conflicts
#'   and nonfinite values fail; valid bottom-specific drivers retain the All route.
#' @return data frame of regressor mappings, without artifact I/O
#' @noRd
external_regressor_mapping <- function(data,
                                       combo_variables,
                                       external_regressors) {
  # Count grain/date/value tuples, including missing values, for coarseness ranking.
  count_unique <- function(var_list, regressor) {
    data %>%
      dplyr::distinct(
        dplyr::across(
          tidyselect::all_of(c(var_list, "Date", regressor))
        )
      ) %>%
      nrow()
  }

  # Exhaustion is a hard input error, never an inferred All mapping or write.
  stop_search_budget <- function(regressor) {
    stop("External regressor '", regressor,
      "' source-grain inference exceeds the 1,024-candidate search budget. ",
      "Reduce redundant combo columns or prepare the driver at its known source grain; ",
      "no bottom-level fallback was applied.", call. = FALSE)
  }

  # get final mapping of regressor to combo var level
  regressor_mapping_tbl <- foreach::foreach(
    regressor = external_regressors,
    .combine = "rbind",
    .errorhandling = "stop",
    .verbose = FALSE,
    .inorder = FALSE,
    .multicombine = TRUE,
    .noexport = NULL
  ) %do% {
    observed <- data %>%
      dplyr::filter(!is.na(.data[[regressor]]))
    if (any(is.nan(data[[regressor]])) || any(!is.finite(observed[[regressor]]))) {
      stop("External regressor '", regressor, "' contains nonfinite values.", call. = FALSE)
    }
    full_values <- observed %>%
      dplyr::distinct(dplyr::across(tidyselect::all_of(c(combo_variables, "Date", regressor))))
    full_keys <- full_values %>%
      dplyr::distinct(dplyr::across(tidyselect::all_of(c(combo_variables, "Date"))))
    if (nrow(full_values) != nrow(full_keys)) {
      stop("External regressor '", regressor,
        "' has conflicting values for a bottom-series/date. Correct the input data.",
        call. = FALSE)
    }
    # check if regressor is global (same value per date across all combos)
    if (length(unique(data$Date)) == data %>%
      dplyr::select(Date, tidyselect::all_of(regressor)) %>%
      dplyr::distinct() %>%
      nrow()) {
      return(data.frame(Regressor = regressor, Var = "Global"))
    }

    # compute "All" unique count (full combo granularity)
    all_unique <- count_unique(combo_variables, regressor)

    # fast path: test each single combo variable first (O(n))
    # exclude variables with only 1 unique value since they provide
    # no grouping information and would always appear as false candidates
    multi_value_vars <- combo_variables[
      vapply(combo_variables, function(v) {
        dplyr::n_distinct(data[[v]]) > 1
      }, logical(1))
    ]

    if (length(multi_value_vars) == 0) {
      return(data.frame(Regressor = regressor, Var = "All"))
    }

    grains <- lapply(multi_value_vars, function(variable) variable)
    candidates_checked <- 0L
    while (length(grains) > 0) {
      if (length(grains) > 1024L - candidates_checked) {
        stop_search_budget(regressor)
      }
      candidates_checked <- candidates_checked + length(grains)
      counts <- vapply(grains, count_unique, numeric(1), regressor = regressor)
      # Adding columns cannot restore repetition once a tuple is bottom-specific.
      grains <- grains[counts < all_unique]
      counts <- counts[counts < all_unique]
      valid <- vapply(grains, function(grain) {
        values <- observed %>%
          dplyr::distinct(dplyr::across(tidyselect::all_of(c(grain, "Date", regressor))))
        keys <- values %>%
          dplyr::distinct(dplyr::across(tidyselect::all_of(c(grain, "Date"))))
        nrow(values) == nrow(keys)
      }, logical(1))
      if (any(valid)) {
        best_grains <- grains[valid & counts == min(counts[valid])]
        first <- best_grains[[1]]
        equivalent <- vapply(best_grains, function(grain) {
          pairs <- dplyr::distinct(data[, unique(c(first, grain)), drop = FALSE])
          nrow(pairs) == nrow(dplyr::distinct(pairs[, first, drop = FALSE])) &&
            nrow(pairs) == nrow(dplyr::distinct(pairs[, grain, drop = FALSE]))
        }, logical(1))
        if (!all(equivalent)) {
          stop("External regressor '", regressor, "' has ambiguous source levels: ",
            paste(vapply(best_grains, paste, character(1), collapse = "---"), collapse = ", "),
            ". Supply data with an unambiguous source grain.", call. = FALSE)
        }
        return(data.frame(Regressor = regressor, Var = paste(first, collapse = "---")))
      }
      next_grains <- list()
      for (grain in grains) {
        remaining <- multi_value_vars[seq_along(multi_value_vars) >
          match(utils::tail(grain, 1), multi_value_vars)]
        for (variable in remaining) {
          next_grains[[length(next_grains) + 1L]] <- c(grain, variable)
          if (length(next_grains) > 1024L - candidates_checked) {
            stop_search_budget(regressor)
          }
        }
      }
      grains <- next_grains
    }

    # No valid source grain reduces repetition relative to bottom tuples.
    return(data.frame(Regressor = regressor, Var = "All"))
  }

  return(regressor_mapping_tbl)
}

# Aggregate an additive level driver through HTS bottom membership, counting each
# source tuple once per node/date rather than distinct numeric values or all labels.
# Preserve bottom observations and missing bottoms; aggregate missing-only dates
# remain NA. source_level encodes column names with "---", not source values;
# tuple identity is assigned by an exact join. Inputs use the exact column order
# of bottom_level_tbl. Output Combo names come from hts_node_names(), matching
# sum_hts_data() so regressors join every node. No writes.
aggregate_hierarchy_regressor <- function(input_data, bottom_level_tbl, nodes,
                                          forecast_approach, frequency_number,
                                          source_level, regressor) {
  object <- get_hts(stats::ts(as.matrix(bottom_level_tbl[, -1, drop = FALSE]),
    frequency = frequency_number), nodes, forecast_approach)
  membership <- hts::smatrix(object)
  node_names <- hts_node_names(colnames(hts::allts(object)))
  bottom_names <- colnames(bottom_level_tbl)[-1]
  source_columns <- strsplit(source_level, "---", fixed = TRUE)[[1]]
  source_keys <- dplyr::distinct(input_data[, source_columns, drop = FALSE])
  source_id <- utils::tail(make.unique(c(names(input_data), ".source_id")), 1)
  source_keys[[source_id]] <- seq_len(nrow(source_keys))
  source_data <- dplyr::left_join(
    input_data[, unique(c("Combo", "Date", regressor, source_columns)), drop = FALSE],
    source_keys, by = source_columns
  )
  bottom_labels <- dplyr::distinct(source_data[, c("Combo", source_id), drop = FALSE])
  labels <- bottom_labels[[source_id]][match(bottom_names, bottom_labels$Combo)]
  source_values <- source_data %>%
    dplyr::filter(!is.na(.data[[regressor]])) %>%
    dplyr::distinct(dplyr::across(tidyselect::all_of(c("Date", source_id, regressor))))
  aggregate_count <- nrow(membership) - length(bottom_names)
  aggregates <- lapply(seq_len(aggregate_count), function(i) {
    source_labels <- unique(labels[membership[i, ] != 0])
    values <- source_values %>%
      dplyr::filter(.data[[source_id]] %in% source_labels) %>%
      dplyr::group_by(Date) %>%
      dplyr::summarise(Value = sum(.data[[regressor]]), .groups = "drop")
    values <- dplyr::left_join(data.frame(Date = bottom_level_tbl$Date), values, by = "Date")
    names(values)[2] <- regressor
    values$Combo <- node_names[i]
    values
  })
  bottoms <- input_data %>%
    dplyr::select(Combo, Date, tidyselect::all_of(regressor))
  bottoms$Combo <- node_names[aggregate_count + match(bottoms$Combo, bottom_names)]
  dplyr::bind_rows(aggregates, bottoms)
}

#' Name hierarchy series as finnts saves them
#'
#' Converts the column labels of an hts/gts object (for example `Total`,
#' `Leader/A`, or a bottom combo such as `2024--X`) into the series names used
#' for `hts_combos`, hierarchical data, and regressor joins. Labels are made
#' syntactic and unique with [make.names()], exactly as `data.frame()` does, and
#' then converted with `snakecase::to_any_case(case = "none")`, so existing
#' names such as `X2024_X` are unchanged. Every caller must use this helper so
#' all hierarchy tables agree on series names. Labels that [make.names()]
#' already maps to one string (for example `A B` and `A-B`) keep the existing
#' behavior: later ones get a numeric suffix (`_1`) in hierarchy order.
#'
#' @param hts_labels character vector of `colnames(hts::allts(object))`, in
#'   hierarchy order
#'
#' @return character vector of unique series names in the same order. Errors,
#'   listing up to five conflicts, when snake-case cleanup maps different series
#'   to one name (for example labels that differ only by `.` versus `_`), because
#'   such series would otherwise be silently merged. No I/O.
#' @noRd
hts_node_names <- function(hts_labels) {
  node_names <- snakecase::to_any_case(make.names(hts_labels, unique = TRUE), case = "none")
  duplicate_names <- unique(node_names[duplicated(node_names)])

  if (length(duplicate_names) > 0) {
    conflicts <- vapply(duplicate_names, function(name) {
      paste0(paste0("'", hts_labels[node_names == name], "'", collapse = " and "), " -> '", name, "'")
    }, character(1))

    stop(
      "Hierarchy series names must stay unique after name cleanup, but these series map to the same name: ",
      paste(utils::head(conflicts, 5), collapse = "; "), ". ",
      "Rename the combo values so they differ by more than punctuation, and so no combo value ",
      "combined with its column name matches another series name.",
      call. = FALSE
    )
  }

  node_names
}

#' Create hierarchical aggregations
#'
#' @param bottom_level_tbl bottom level table
#' @param hts_nodes hts nodes
#' @param sum_var column to get aggregated
#' @param forecast_approach forecast approach
#' @param frequency_number frequency number
#' @param return_type return type
#'
#' @return data frame of hierarchical aggregations with series names from
#'   `hts_node_names()`, or the final hts node structure when `return_type` is
#'   `"nodes"`
#' @noRd
sum_hts_data <- function(bottom_level_tbl,
                         hts_nodes,
                         sum_var,
                         forecast_approach,
                         frequency_number,
                         return_type = "data") {
  # create aggregations for target variable
  Date <- bottom_level_tbl$Date

  hierarchical_object <- bottom_level_tbl %>%
    dplyr::select(-Date) %>%
    stats::ts(frequency = frequency_number) %>%
    get_hts(
      hts_nodes,
      forecast_approach
    )

  hts_nodes_final <- get_hts_nodes(
    hierarchical_object,
    forecast_approach
  )

  if (return_type == "nodes") {
    return(hts_nodes_final)
  }

  all_series <- hts::allts(hierarchical_object)
  node_names <- hts_node_names(colnames(all_series))

  hierarchical_tbl <- all_series %>%
    data.frame() %>%
    stats::setNames(node_names) %>%
    tibble::add_column(
      Date = Date,
      .before = 1
    ) %>%
    tidyr::pivot_longer(!Date,
      names_to = "Combo",
      values_to = sum_var
    )

  return(hierarchical_tbl)
}

#' Get hierarchy summary for an agent
#'
#' @param agent_info Agent info from [set_agent_info()]
#'
#' @return A data frame containing the hierarchy summary mapping
#' @noRd
get_hierarchy_summary <- function(agent_info) {
  # Check inputs
  check_agent_info(agent_info = agent_info)

  # Get project info
  project_info <- agent_info$project_info

  # Read hierarchy summary from disk
  hierarchy_summary_tbl <- read_file(
    run_info = project_info,
    path = paste0(
      "/final_output/", hash_data(project_info$project_name), "-",
      hash_data(agent_info$run_id), "-hierarchy_summary.", project_info$data_output
    )
  )

  return(hierarchy_summary_tbl)
}

#' Summarize hierarchical structure
#'
#' @param agent_info Agent info from [set_agent_info()]
#'
#' @return A data frame with one row per hierarchy-to-bottom mapping, saved to disk:
#'   \itemize{
#'     \item Hierarchy_Combo: The aggregated hierarchy level combo name (from hts_combos)
#'     \item Hierarchy_Level_Type: The type of level (Total, Level 1, Level 2, etc. for standard; grouping variable name for grouped)
#'     \item Bottom_Combo: Individual bottom-level series name (from original_combos)
#'     \item Is_Bottom: Logical indicating if this is a bottom-level series (Hierarchy_Combo == Bottom_Combo)
#'     \item Parent_Level: The hierarchical level above this one (NA for Total)
#'   }
#' @noRd
summarize_hierarchy <- function(agent_info) {
  # Check inputs
  check_agent_info(agent_info = agent_info)

  # Get project info
  project_info <- agent_info$project_info
  project_info$run_name <- agent_info$run_id

  # Read hierarchical info from disk
  hts_list <- read_file(
    run_info = project_info,
    path = paste0("/prep_data/", hash_data(project_info$project_name), "-", hash_data(agent_info$run_id), "-hts_info.", project_info$object_output),
    return_type = "object"
  )

  original_combos <- hts_list$original_combos
  hts_combos <- hts_list$hts_combos
  nodes <- hts_list$nodes

  # Determine if this is a grouped or standard hierarchy
  is_grouped <- inherits(nodes, "gmatrix") || is.matrix(nodes)

  if (is_grouped) {
    # Grouped hierarchy
    summary_df <- summarize_grouped_hierarchy(original_combos, hts_combos, nodes)
  } else {
    # Standard hierarchy
    summary_df <- summarize_standard_hierarchy(original_combos, hts_combos, nodes)
  }

  # Convert to normalized long-format mapping
  result_list <- list()

  for (i in seq_len(nrow(summary_df))) {
    row <- summary_df[i, ]

    # Split the comma-separated original combos
    bottom_series <- trimws(strsplit(row$Original_Combos, ",")[[1]])

    # Create one row per bottom series
    for (bottom in bottom_series) {
      result_list[[length(result_list) + 1]] <- data.frame(
        Hierarchy_Combo = row$Hierarchy_Level,
        Hierarchy_Level_Type = row$Level_Type,
        Bottom_Combo = bottom,
        Is_Bottom = row$Level_Type == "Bottom",
        stringsAsFactors = FALSE
      )
    }
  }

  result_df <- do.call(rbind, result_list) %>%
    dplyr::mutate(
      # Add parent level logic
      Parent_Level = dplyr::case_when(
        Hierarchy_Level_Type == "Total" ~ NA_character_,
        Hierarchy_Level_Type == "Bottom" & !is_grouped ~ paste0("Level ", length(nodes) - 1),
        Hierarchy_Level_Type == "Bottom" & is_grouped ~ "Multiple",
        !is_grouped & grepl("^Level ", Hierarchy_Level_Type) ~ {
          level_num <- suppressWarnings(as.integer(gsub("Level ", "", Hierarchy_Level_Type)))
          ifelse(level_num == 1, "Total", paste0("Level ", level_num - 1))
        },
        is_grouped ~ "Total",
        TRUE ~ NA_character_
      )
    )

  # Write outputs to disk
  write_data(
    x = result_df,
    combo = NULL,
    run_info = project_info,
    output_type = "data",
    folder = "final_output",
    suffix = "-hierarchy_summary"
  )
}

#' Summarize standard hierarchy structure (helper function)
#'
#' @param original_combos Character vector of bottom-level time series names
#' @param hts_combos Character vector of all hierarchical level names
#' @param nodes List containing hierarchical node structure
#'
#' @return A data frame mapping hierarchy levels to original combos (wide format, for internal use)
#' @noRd
summarize_standard_hierarchy <- function(original_combos, hts_combos, nodes) {
  # Create a dummy time series object to extract the hierarchy structure
  n_bottom <- length(original_combos)
  dummy_data <- matrix(1, nrow = 1, ncol = n_bottom)
  colnames(dummy_data) <- original_combos

  # Create HTS object
  hts_obj <- hts::hts(dummy_data, nodes = nodes) %>%
    suppressMessages()

  # Get the summing matrix (S matrix) which shows how bottom series aggregate
  S <- hts::smatrix(hts_obj)

  if (nrow(S) != length(hts_combos)) {
    stop(paste0("Mismatch between S matrix rows (", nrow(S), ") and hts_combos length (", length(hts_combos), ")"))
  }

  # Build a map of group size → level, accounting for hierarchy order
  # We need to track cumulative groups across levels
  level_info <- list()
  cumulative_groups <- 1

  for (j in seq_along(nodes)) {
    if (j < length(nodes)) {
      node_val <- nodes[[j]]

      if (length(node_val) == 1) {
        # Single value means this many equal-sized groups at this level
        n_groups_at_level <- node_val
        cumulative_groups <- cumulative_groups * n_groups_at_level
        items_per_group <- n_bottom / cumulative_groups

        level_info[[j]] <- list(
          level_num = j,
          group_sizes = rep(items_per_group, n_groups_at_level),
          n_groups = n_groups_at_level
        )
      } else {
        # Vector of different group sizes
        n_groups_at_level <- length(node_val)

        # Each parent from the previous level splits into node_val[i] children
        # Calculate the size of each group at this level
        if (j == 1) {
          # First level with unequal splits shouldn't happen, but handle it
          group_sizes <- (node_val / sum(node_val)) * n_bottom
        } else {
          # Get parent group sizes from previous level
          parent_sizes <- level_info[[j - 1]]$group_sizes
          group_sizes <- c()
          for (k in seq_along(node_val)) {
            parent_size <- parent_sizes[k]
            child_size <- parent_size / node_val[k]
            group_sizes <- c(group_sizes, rep(child_size, node_val[k]))
          }
        }

        level_info[[j]] <- list(
          level_num = j,
          group_sizes = group_sizes,
          n_groups = sum(node_val) # Total number of groups is sum of all splits
        )

        cumulative_groups <- cumulative_groups * n_groups_at_level
      }
    }
  }

  # Create result list
  result_list <- list()

  # Track which level we expect to be processing (start after Total)
  expected_level <- 1
  groups_remaining_at_level <- if (length(level_info) > 0) level_info[[1]]$n_groups else 0
  group_idx_at_level <- 1

  # Process each row of S matrix with corresponding hts_combo name
  for (i in seq_len(nrow(S))) {
    hier_name <- hts_combos[i]

    # Find which bottom series contribute to this hierarchy level
    contributing_series <- original_combos[S[i, ] != 0]

    if (length(contributing_series) == 0) {
      next
    }

    n_contributing <- length(contributing_series)

    # Determine level type
    if (i == 1 || n_contributing == n_bottom) {
      level_type <- "Total"
    } else if (n_contributing == 1) {
      level_type <- "Bottom"
    } else {
      # Use sequential level assignment based on S matrix order
      # Check if this matches the expected level's group size
      if (expected_level <= length(level_info) &&
        group_idx_at_level <= length(level_info[[expected_level]]$group_sizes)) {
        expected_size <- level_info[[expected_level]]$group_sizes[group_idx_at_level]

        if (abs(n_contributing - expected_size) < 0.5) {
          # Matches expected level
          level_type <- paste0("Level ", expected_level)

          # Move to next group in this level
          group_idx_at_level <- group_idx_at_level + 1
          groups_remaining_at_level <- groups_remaining_at_level - 1

          # Check if we've finished this level
          if (groups_remaining_at_level <= 0) {
            expected_level <- expected_level + 1
            if (expected_level <= length(level_info)) {
              groups_remaining_at_level <- level_info[[expected_level]]$n_groups
              group_idx_at_level <- 1
            }
          }
        } else {
          # Doesn't match expected - mark as unknown
          level_type <- "Unknown"
        }
      } else {
        level_type <- "Unknown"
      }
    }

    result_list[[i]] <- data.frame(
      Hierarchy_Level = hier_name,
      Level_Type = level_type,
      Original_Combos = paste(contributing_series, collapse = ", "),
      Num_Bottom_Series = n_contributing,
      stringsAsFactors = FALSE
    )
  }

  if (length(result_list) == 0) {
    stop("Failed to create hierarchy summary. No hierarchy levels were processed.")
  }

  result_df <- do.call(rbind, result_list)
  rownames(result_df) <- NULL

  # Ensure proper ordering
  result_df <- result_df %>%
    dplyr::mutate(
      Sort_Order = dplyr::case_when(
        Level_Type == "Total" ~ 1,
        grepl("^Level ", Level_Type) ~ suppressWarnings(as.numeric(gsub("Level ", "", Level_Type))) + 1,
        Level_Type == "Bottom" ~ 999,
        Level_Type == "Unknown" ~ 500,
        TRUE ~ 500
      )
    ) %>%
    dplyr::arrange(Sort_Order, Hierarchy_Level) %>%
    dplyr::select(-Sort_Order)

  return(result_df)
}

#' Summarize grouped hierarchy structure (helper function)
#'
#' @param original_combos Character vector of bottom-level time series names
#' @param hts_combos Character vector of all hierarchical level names
#' @param nodes Matrix containing grouped hierarchy structure
#'
#' @return A data frame mapping hierarchy levels to original combos (wide format, for internal use)
#' @noRd
summarize_grouped_hierarchy <- function(original_combos, hts_combos, nodes) {
  n_bottom <- length(original_combos)
  result_list <- list()

  # Get row names and identify grouping levels (exclude "Total" and "Bottom")
  all_levels <- rownames(nodes)
  group_levels <- all_levels[!(all_levels %in% c("Total", "Bottom"))]

  # Build a mapping of each hts_combo to its original combos
  combo_idx <- 1

  # Total level
  result_list[[combo_idx]] <- data.frame(
    Hierarchy_Level = hts_combos[combo_idx],
    Level_Type = "Total",
    Original_Combos = paste(original_combos, collapse = ", "),
    Num_Bottom_Series = n_bottom,
    stringsAsFactors = FALSE
  )
  combo_idx <- combo_idx + 1

  # Process each grouping level in order
  for (group_level in group_levels) {
    # Get unique group values for this level
    group_row <- nodes[group_level, ]
    unique_groups <- unique(group_row)

    # Sort to ensure consistent ordering
    unique_groups <- sort(unique_groups)

    for (group_val in unique_groups) {
      # Find which bottom series belong to this group
      matching_indices <- which(group_row == group_val)
      node_combos <- original_combos[matching_indices]

      result_list[[combo_idx]] <- data.frame(
        Hierarchy_Level = hts_combos[combo_idx],
        Level_Type = group_level,
        Original_Combos = paste(node_combos, collapse = ", "),
        Num_Bottom_Series = length(node_combos),
        stringsAsFactors = FALSE
      )
      combo_idx <- combo_idx + 1
    }
  }

  # Bottom level - each original combo maps to itself
  for (i in seq_along(original_combos)) {
    result_list[[combo_idx]] <- data.frame(
      Hierarchy_Level = hts_combos[combo_idx],
      Level_Type = "Bottom",
      Original_Combos = original_combos[i],
      Num_Bottom_Series = 1,
      stringsAsFactors = FALSE
    )
    combo_idx <- combo_idx + 1
  }

  result_df <- do.call(rbind, result_list)
  rownames(result_df) <- NULL

  return(result_df)
}
