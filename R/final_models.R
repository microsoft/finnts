#' Final Models
#'
#' Select Best Models and Prep Final Outputs
#'
#' @details Candidates are screened for complete, finite predictions and extreme
#'   future magnitudes using original-scale prepared actuals. Among eligible
#'   candidates within 0.5 percentage points or 5 percent relative weighted MAPE
#'   of the best eligible accuracy, whichever allowance is larger, selection
#'   prefers lower risk and fewer future level, trend, and seasonal concerns.
#'   Tied candidates with assessed seasonal evidence then prefer smaller amplitude
#'   distortion beyond historical cycle variation, before weighted MAPE and model
#'   identifier. This preference alone does not reject a forecast. Repeated strong
#'   historical seasonality can also support phase checks over at least three
#'   informative future periods, even when the horizon is shorter than a cycle.
#'   Short histories remain usable; unsupported seasonal checks are not assessed.
#'   Sufficient regular prepared history can support an additive or proportional
#'   trend reference when it improves both chronological historical validation
#'   blocks. Level checks then follow the projected trend and seasonal offsets,
#'   with uncertainty from historical residuals and drift variation. Proportional
#'   references use log-scale changes and seasonal comparisons only for suitable
#'   positive history. Unsupported or unstable trends retain the existing
#'   seasonal-naive or recent-median reference. Backtests retain the historical
#'   magnitude bound; supported future paths use 100 times the larger of the
#'   historical robust scale and the absolute projected reference at each step.
#'   Prepared-history imputation remains part of the evidence. These checks are
#'   engineering guardrails, not calibrated intervals or accuracy guarantees.
#'   If normal selection has no winner, complete finite candidates with usable
#'   backtest accuracy may receive a plausibility fallback. It prefers fewer
#'   failed checks, lower maximum normalized severity (including extreme
#'   magnitude), lower weighted MAPE, then stable model identity. A classed
#'   `finnts_forecast_selection_fallback` warning identifies the selected model
#'   and concerns. Missing/duplicate required keys, nonfinite predictions and
#'   unavailable accuracy cannot be relaxed; an entirely unusable pool errors.
#'   Strictly rejected components are not added to averages or ensemble training.
#'   Evaluation is deterministic for fixed inputs and creates no diagnostic files.
#'   If an individual model wins, the best eligible simple average is still saved
#'   with `Best_Model = "No"`, using the same quality-aware ranking among averages.
#'   If an average wins overall, that exact average is saved as the best model.
#'   No average artifact is required when no eligible average can be formed.
#'   Quality selection happens before hierarchical reconciliation, at each prepared
#'   hierarchy node. The selected mixture is reconciled without a second future
#'   plausibility evaluation or a whole-hierarchy replacement model. Reconciled
#'   backtests still supply reported accuracy; reconciliation does not require
#'   retained quality rankings. On retry, saved individual and average outputs
#'   must identify one complete winner per series. A `Best_Model` column or an
#'   average filename alone is not proof of completion. Incomplete selections
#'   rebuild averages and winner flags from existing predictions without fitting
#'   models again. Complete saved winners are reused without future-quality
#'   reassessment, and every series remains in the returned result. Reconciled
#'   output is reused only when all original series have complete, unique backtest
#'   and future keys with finite forecasts, including every day of a daily-expanded
#'   week. Incomplete reconciled output is rebuilt from selected source forecasts
#'   and checked before completion is logged; storage and read errors propagate.
#'   During model-result repair of an accepted default forecast, old average
#'   outputs and selection-completion flags are not reused. Selection is rebuilt
#'   from the replacement individual predictions through the same policy, with
#'   stale averages reset using the ordinary forecast schema. This recovery does
#'   not change preparation. Older plausibility-only rejected defaults can
#'   recover from usable saved predictions and fits without training again;
#'   structurally unusable defaults remain rejected. Fresh defaults also use
#'   fallback when the normal winner has soft concerns. Ordinary update
#'   assessment and retuning do not opt into this final-selection policy.
#'   Single-series finalization reads its known log, splits and prediction paths
#'   directly, including daily-expanded weekly rows, without directory discovery.
#'   Fallback evidence is in memory only; no tracking fields are persisted.
#'   If only one individual remains eligible, the schema-correct empty optional
#'   average represents no average and remains readable during publication and
#'   restart. Empty required artifacts and malformed optional averages are errors.
#'
#'   Experimental custom runs validate the pinned approved pool, fitted context
#'   and saved candidate membership before selection or completion reuse.
#'   Foreign custom models, excluded models and averages containing foreign
#'   components are errors. Custom aliases remain in `Model_Name`; content
#'   hashes identify custom `Model_ID` components without conflicting with
#'   average separators. Simple averages may combine complete eligible custom,
#'   built-in and ensemble components. Ranking,
#'   accuracy allowances and plausibility policy are unchanged; custom enrollment
#'   does not guarantee that a candidate will be selected.
#'
#'   Explicitly reviewed custom hierarchy runs allow `average_models` and require
#'   native weekly output (`weekly_to_daily = FALSE` for weekly data).
#'   Every enrolled candidate must have complete finite node/fold/date coverage
#'   before reconciliation. No missing-node substitution or silent candidate
#'   omission is permitted. Existing hts weighting and selection remain unchanged;
#'   reconciliation may adjust base forecasts before bottom-level publication.
#'   Eligibility comes from the shared requested mixed pool, not the winners:
#'   custom models may win at every node. Custom aliases and full version IDs
#'   remain in per-model outputs; the selected mixture retains `Best-Model`.
#'
#' @param run_info run info using the [set_run_info()] function.
#' @param average_models If TRUE, create simple averages of individual models
#'  and save the eligible average selected by accuracy and future-quality checks.
#' @param max_model_average Max number of models to average together. Will
#'   create model averages for 2 models up until input value or max number of
#'   models ran.
#' @param weekly_to_daily If TRUE, convert a week forecast down to day by
#'   evenly splitting across each day of week. Helps when aggregating
#'   up to higher temporal levels like month or quarter.
#' @param parallel_processing Default of NULL runs no parallel processing and
#'   forecasts each individual time series one after another. 'local_machine'
#'   leverages all cores on current machine Finn is running on. 'spark'
#'   runs time series in parallel on a spark cluster in Azure Databricks or
#'   Azure Synapse.
#' @param inner_parallel Run components of forecast process inside a specific
#'   time series in parallel. Can only be used if parallel_processing is
#'   set to NULL or 'spark'.
#' @param num_cores Number of cores to run when parallel processing is set up.
#'   Used when running parallel computations on local machine or within Azure.
#'   Default of NULL uses every available core minus one, respecting container
#'   CPU limits. With `parallel_processing = "spark"` and `inner_parallel =
#'   TRUE`, NULL instead gives each time series its share of the executor
#'   node's cores (see `vignette("parallel-processing")`). Can't be greater
#'   than the available cores minus one.
#'
#' @return Final model outputs are written to disk.
#'
#' @examples
#' \donttest{
#' data_tbl <- timetk::m4_monthly %>%
#'   dplyr::rename(Date = date) %>%
#'   dplyr::mutate(id = as.character(id)) %>%
#'   dplyr::filter(
#'     Date >= "2013-01-01",
#'     Date <= "2015-06-01"
#'   )
#'
#' run_info <- set_run_info(run_name = "final_models_example")
#'
#' prep_data(run_info,
#'   input_data = data_tbl,
#'   combo_variables = c("id"),
#'   target_variable = "value",
#'   date_type = "month",
#'   forecast_horizon = 3
#' )
#'
#' prep_models(run_info,
#'   models_to_run = c("arima", "ets"),
#'   back_test_scenarios = 3
#' )
#'
#' train_models(run_info,
#'   run_global_models = FALSE
#' )
#'
#' final_models(run_info)
#' }
#' @export
final_models <- function(run_info,
                         average_models = TRUE,
                         max_model_average = 3,
                         weekly_to_daily = TRUE,
                         parallel_processing = NULL,
                         inner_parallel = FALSE,
                         num_cores = NULL) {
  cli::cli_progress_step("Selecting Best Models")

  # A lazy argument's promise keeps the caller's frame alive. Spark tasks
  # serialize this frame, so force arguments that might otherwise stay unread
  # (weekly_to_daily is unused by hierarchical weekly runs before dispatch).
  force(weekly_to_daily)

  # check input values
  check_input_type("run_info", run_info, "list")
  check_input_type("average_models", average_models, "logical")
  check_input_type("max_model_average", max_model_average, "numeric")
  check_input_type("num_cores", num_cores, c("NULL", "numeric"))
  check_parallel_processing(
    run_info,
    parallel_processing,
    inner_parallel
  )
  # inner pools only; num_cores itself is passed on unchanged
  inner_num_cores <- spark_inner_cores(num_cores, parallel_processing, inner_parallel)

  # get run splits
  model_train_test_tbl <- read_selection_file(run_info, "prep_models", "-train_test_split")

  # read previous log
  prev_log_df <- read_selection_file(run_info, "logs")
  custom_run <- custom_run_load(run_info, prev_log_df)
  if (!is.null(custom_run)) {
    custom_run_hierarchy_controls(custom_run$manifest$context, weekly_to_daily = weekly_to_daily)
    custom_run_training_controls(custom_run, prev_log_df$run_local_models, prev_log_df$run_global_models,
      prev_log_df$negative_forecast)
  }
  # Multi-series runs list all of the run's forecasts once, before the custom
  # audit, so neither it nor the reconciliation check probes an output that
  # parallel workers write later (FUSE mounts cache "not found"). The listing
  # supplies the series and, on local storage, the Best-Model reconciliation.
  forecast_files <- if (!"combo" %in% names(run_info)) {
    list_files(
      run_info$storage_object,
      paste0(
        run_info$path, "/forecasts/*", hash_data(run_info$project_name), "-",
        hash_data(run_info$run_name), "*.", run_info$data_output
      )
    )
  } else NULL
  custom_saved <- custom_run_audit(run_info, custom_run,
    prev_log_df$run_local_models, prev_log_df$run_global_models, complete = TRUE,
    present = forecast_files)

  date_type <- prev_log_df$date_type
  forecast_approach <- prev_log_df$forecast_approach
  negative_forecast <- prev_log_df$negative_forecast
  run_global_models <- prev_log_df$run_global_models
  run_local_models <- prev_log_df$run_local_models
  run_ensemble_models <- prev_log_df$run_ensemble_models
  selection_results <- list()
  rejected_combos <- character()
  all_reused <- FALSE
  local_reads <- is.null(run_info$storage_object) &&
    run_info$data_output %in% c("csv", "parquet", "rds")

  if (forecast_approach != "bottoms_up" & date_type == "week") {
    # turn off daily conversion before hts recon
    initial_weekly_to_daily <- FALSE
  } else {
    initial_weekly_to_daily <- weekly_to_daily
  }

  # define columns to check for input changes
  cols_check_list <- c("average_models", "max_model_average", "weekly_to_daily")

  # check if input values have changed from previous run
  if (all(cols_check_list %in% colnames(prev_log_df))) {
    # create current log
    current_log_df <- tibble::tibble(
      average_models = average_models,
      max_model_average = max_model_average,
      weekly_to_daily = weekly_to_daily
    ) %>%
      data.frame()

    # get previous log
    prev_log_df_aligned <- prev_log_df %>%
      dplyr::select(tidyselect::all_of(cols_check_list)) %>%
      data.frame()

    if (hash_data(normalize_log_df(current_log_df)) != hash_data(normalize_log_df(prev_log_df_aligned))) {
      diff_details <- format_input_diff(prev_log_df_aligned, current_log_df)
      stop(
        "Inputs have recently changed in 'final_models'.\n",
        "The following inputs differ from the previous run:\n",
        diff_details, "\n",
        "Please revert back to original inputs or start a ",
        "new run with 'set_run_info'.",
        call. = FALSE
      )
    }
  }

  # get combos and check previous completion
  if ("combo" %in% names(run_info)) {
    # Single combo mode - no need to check previously completed combos
    combo_list <- run_info$combo
    combo_diff <- combo_list
  } else {
    # Multi combo mode - get all combos from the model forecasts listed above
    model_files <- forecast_files[endsWith(fs::path_file(as.character(forecast_files)),
      paste0("_models.", run_info$data_output))]
    combo_list <- model_files %>%
      tibble::tibble(
        Path = .,
        File = fs::path_file(.)
      ) %>%
      tidyr::separate(File, into = c("Project", "Run", "Combo", "Type"), sep = "-", remove = TRUE) %>%
      dplyr::filter(Combo != hash_data("All-Data")) %>%
      dplyr::pull(Combo) %>%
      unique()

    combo_diff <- combo_list
  }

  # check if previous run is complete
  recon_complete <- TRUE
  if (forecast_approach != "bottoms_up") {
    recon_path <- local_artifact_path(run_info, "forecasts", "-reconciled", hash_data("Best-Model"))
    recon_files <- if (local_reads && !is.null(forecast_files)) {
      # validate only a listed reconciliation; never probe the name before it is written
      listed <- as.character(forecast_files)[fs::path_file(as.character(forecast_files)) == fs::path_file(recon_path)]
      if (length(listed)) local_artifact_files(listed) else character()
    } else if (local_reads) {
      local_artifact_files(recon_path, allow_missing = TRUE)
    } else list_files(
      run_info$storage_object,
      paste0(
        run_info$path, "/forecasts/*", hash_data(run_info$project_name), "-",
        hash_data(run_info$run_name), "-", hash_data("Best-Model"),
        "-reconciled.", run_info$data_output
      )
    )
    recon_complete <- length(recon_files) > 0
  }

  if (!length(combo_diff)) stop("No forecast data found for this run.", call. = FALSE)

  if (length(combo_diff) > 0) {
    # filter to only combos that need to be processed
    current_combo_list_final <- combo_diff %>%
      sample()
    # several series per Spark task; see spark_stage_batches()
    combo_batches <- spark_stage_batches(current_combo_list_final, parallel_processing)

    # parallel run info
    par_info <- par_start(
      run_info = run_info,
      parallel_processing = parallel_processing,
      num_cores = num_cores,
      task_length = length(combo_batches)
    )
    par_end_on_exit(par_info$cl)

    cl <- par_info$cl
    packages <- par_info$packages
    `%op%` <- par_info$foreach_operator

    # submit tasks; each runs its series one after another
    best_model_tbl <- foreach::foreach(
      batch = combo_batches,
      .combine = "rbind",
      .packages = packages,
      .errorhandling = "stop",
      .verbose = FALSE,
      .inorder = FALSE,
      .multicombine = TRUE,
      .noexport = NULL
    ) %op%
      {
        do.call(rbind, lapply(batch, function(x) {
        combo <- x

        # get individual and ensemble model predictions
        train_test_id_list <- model_train_test_tbl %>%
          dplyr::filter(Run_Type %in% c("Back_Test", "Future_Forecast")) %>%
          dplyr::mutate(Train_Test_ID = as.numeric(Train_Test_ID)) %>%
          dplyr::pull(Train_Test_ID) %>%
          unique()

        single_model_tbl <- NULL
        if (run_local_models) {
          single_model_tbl <- if (!is.null(custom_run)) custom_saved[[combo]]$single else
            read_final_predictions(run_info, combo, "-single_models")
        }

        ensemble_model_tbl <- NULL
        if (run_ensemble_models) {
          ensemble_model_tbl <- read_final_predictions(run_info, combo, "-ensemble_models")
        }

        global_model_tbl <- NULL
        if (run_global_models) {
          global_model_tbl <- if (!is.null(custom_run)) custom_saved[[combo]]$global else
            read_final_predictions(run_info, combo, "-global_models")
        }

        all_model_tbl <- dplyr::bind_rows(single_model_tbl, ensemble_model_tbl, global_model_tbl)

        # error if no forecast data was found
        if (is.null(all_model_tbl) || nrow(all_model_tbl) == 0) {
          stop(paste0("No forecast data found for combo '", combo, "'."), call. = FALSE)
        }

        # validate required columns before proceeding
        required_cols <- c("Combo", "Model_ID", "Model_Name", "Model_Type", "Recipe_ID", "Train_Test_ID", "Date", "Forecast", "Target")
        missing_cols <- setdiff(required_cols, colnames(all_model_tbl))
        if (length(missing_cols) > 0) {
          stop(paste0(
            "Combo '", combo, "': forecast data is missing required columns: ",
            paste(missing_cols, collapse = ", ")
          ), call. = FALSE)
        }

        combo_name <- unique(all_model_tbl$Combo)
        series_data <- read_series_history(run_info, combo_name, run_log = prev_log_df)
        if (!isTRUE(run_info$rebuild_update_models) &&
          isTRUE(run_info$allow_quality_rejection) && length(combo_name) == 1 &&
          identical(as.character(prev_log_df[["selection_status"]]), "rejected")) {
          candidates <- native_forecast_rows(all_model_tbl, date_type)
          usable <- vapply(split(candidates, candidates$Model_ID), function(rows) {
            rows$Best_Model <- "Yes"
            !is.na(selected_forecast_accuracy(rows, series_data, model_train_test_tbl)$selected_id)
          }, logical(1))
          if (!any(usable)) {
            rejected <- rejected_agent_selection(combo_name, "rejected_evaluation")
            return(selection_worker_result(combo_name, rejected$selections[[1]], reused = TRUE))
          }
        }
        if (isTRUE(run_info$rebuild_update_models)) {
          saved_average <- all_model_tbl[0, , drop = FALSE]
          if (average_models) {
            write_data(saved_average, combo = combo_name, run_info = run_info,
              output_type = "data", folder = "forecasts", suffix = "-average_models")
          }
        } else {
          saved_average <- if (!is.null(custom_run)) custom_saved[[combo]]$average else
            read_selection_file(run_info, "forecasts", "-average_models", combo_name, optional = TRUE)
          if (!is.null(custom_run) && is.null(saved_average)) saved_average <- all_model_tbl[0, , drop = FALSE]
        }
        saved_rows <- dplyr::bind_rows(native_forecast_rows(all_model_tbl, date_type),
          if (average_models) native_forecast_rows(saved_average, date_type))
        # Completion belongs to the combined artifacts: all individual flags can
        # be No when an average is the winner. Reuse only validated content;
        # otherwise rebuild selection below from saved predictions, without fits.
        existing_selection <- if (isTRUE(run_info$rebuild_update_models)) NULL else
          completed_forecast_selection(saved_rows, series_data, model_train_test_tbl)
        if (!is.null(existing_selection) && isTRUE(run_info$default_reforecast)) {
          checked <- select_series_forecasts(
            saved_rows[saved_rows$Model_ID == existing_selection$selected_id, ],
            series_data, model_train_test_tbl)
          score <- checked$rankings[checked$rankings$Model_ID == existing_selection$selected_id, ]
          if (!usable_forecast_selection(checked) || !isTRUE(score$Violations == 0)) {
            existing_selection <- NULL
          } else existing_selection <- checked
        }
        if (!is.null(existing_selection)) {
          return(selection_worker_result(combo_name, existing_selection, reused = TRUE))
        }
        if (nrow(saved_average)) {
          saved_average$Best_Model <- "No"
          write_data(saved_average, combo = combo_name, run_info = run_info,
            output_type = "data", folder = "forecasts", suffix = "-average_models")
        }
        single_model_tbl <- unfinalized_forecast_rows(single_model_tbl, date_type)
        ensemble_model_tbl <- unfinalized_forecast_rows(ensemble_model_tbl, date_type)
        global_model_tbl <- unfinalized_forecast_rows(global_model_tbl, date_type)
        local_model_tbl <- if (is.null(single_model_tbl) && is.null(ensemble_model_tbl)) {
          NULL
        } else dplyr::bind_rows(single_model_tbl, ensemble_model_tbl)
        all_model_tbl <- dplyr::bind_rows(local_model_tbl, global_model_tbl)

        # combine all forecasts
        predictions_tbl <- all_model_tbl %>%
          dplyr::select(Combo, Model_ID, Model_Name, Model_Type, Recipe_ID, Train_Test_ID, Date, Forecast, Target) %>%
          dplyr::filter(Train_Test_ID %in% train_test_id_list) %>%
          adjust_combo_column()

        # identify models with incomplete back test coverage. tune::fit_resamples
        # silently drops folds that error out (transient API failures from
        # foundation model endpoints, etc). a model with missing back test
        # folds would otherwise be evaluated on a smaller, often easier sample
        # than its competitors and could win Best_Model unfairly. flag these
        # models so downstream Best_Model selection excludes them, while still
        # keeping their partial rows in the output for visibility. only back
        # test Train_Test_ID values are considered here; future forecast output
        # is not part of back test fold coverage.
        back_test_id_list <- setdiff(train_test_id_list, 1)
        expected_back_test_fold_count <- length(back_test_id_list)

        if (expected_back_test_fold_count > 0) {
          model_back_test_coverage <- predictions_tbl %>%
            dplyr::filter(Train_Test_ID %in% back_test_id_list) %>%
            dplyr::group_by(Combo, Model_ID) %>%
            dplyr::summarise(
              fold_count = dplyr::n_distinct(Train_Test_ID),
              actual_ids = list(sort(unique(Train_Test_ID))),
              .groups = "drop"
            )

          partial_models_tbl <- model_back_test_coverage %>%
            dplyr::filter(fold_count < expected_back_test_fold_count) %>%
            dplyr::mutate(
              missing_ids = lapply(
                actual_ids,
                function(ids) sort(setdiff(back_test_id_list, ids))
              )
            )
        } else {
          partial_models_tbl <- data.frame(
            Combo = character(),
            Model_ID = character(),
            fold_count = integer(),
            actual_ids = I(list()),
            missing_ids = I(list()),
            stringsAsFactors = FALSE
          )
          model_back_test_coverage <- data.frame(
            Combo = character(),
            Model_ID = character(),
            fold_count = integer(),
            stringsAsFactors = FALSE
          )
        }

        if (nrow(partial_models_tbl) > 0) {
          for (i in seq_len(nrow(partial_models_tbl))) {
            partial_combo <- partial_models_tbl$Combo[i]
            partial_model_id <- partial_models_tbl$Model_ID[i]
            actual_ids <- partial_models_tbl$actual_ids[[i]]
            missing_ids <- partial_models_tbl$missing_ids[[i]]
            cli::cli_alert_warning(
              "Combo '{partial_combo}': model '{partial_model_id}' produced only {length(actual_ids)} of {expected_back_test_fold_count} back test folds (missing fold IDs: {paste(missing_ids, collapse = ', ')}). Excluding from Best_Model selection."
            )
          }
        }

        complete_model_ids <- if (expected_back_test_fold_count > 0) {
          model_back_test_coverage %>%
            dplyr::filter(fold_count == expected_back_test_fold_count) %>%
            dplyr::pull(Model_ID) %>%
            unique()
        } else {
          predictions_tbl %>%
            dplyr::pull(Model_ID) %>%
            unique()
        }

        # get model list
        if (!is.null(local_model_tbl)) {
          local_model_list <- local_model_tbl %>%
            dplyr::pull(Model_ID) %>%
            unique()
          local_model_list <- intersect(local_model_list, complete_model_ids)
          if (length(local_model_list) == 0) local_model_list <- NULL
        } else {
          local_model_list <- NULL
        }

        if (!is.null(global_model_tbl)) {
          global_model_list <- global_model_tbl %>%
            dplyr::pull(Model_ID) %>%
            unique()
          global_model_list <- intersect(global_model_list, complete_model_ids)
          if (length(global_model_list) == 0) global_model_list <- NULL
        } else {
          global_model_list <- NULL
        }

        final_model_list <- c(local_model_list, global_model_list)

        # Screen components before forming averages. Soft concerns do not remove
        # a component here, but averaging must never conceal a hard-invalid path.
        individual_selection <- select_series_forecasts(
          predictions_tbl, series_data, model_train_test_tbl,
          unique(predictions_tbl$Model_ID), allow_plausibility_fallback = TRUE
        )
        final_model_list <- individual_selection$rankings$Model_ID[
          individual_selection$rankings$Eligible
        ]
        if (length(final_model_list) == 0 && is.na(individual_selection$selected_id)) {
          write_rejected_forecasts(
            list("-single_models" = single_model_tbl, "-ensemble_models" = ensemble_model_tbl,
              "-global_models" = global_model_tbl),
            run_info, unique(predictions_tbl$Combo), model_train_test_tbl, date_type, initial_weekly_to_daily
          )
          return(selection_worker_result(unique(predictions_tbl$Combo), individual_selection))
        }

        # simple model averaging
        averages_tbl <- if (average_models & length(final_model_list) > 1) {
          average_model_forecasts(predictions_tbl, final_model_list, max_model_average,
            run_info = run_info, inner_parallel = inner_parallel, num_cores = inner_num_cores
          )
        } else {
          NULL
        }

        # choose best overall model
        final_predictions_tbl <- predictions_tbl %>%
          dplyr::select(Combo, Model_ID, Train_Test_ID, Date, Forecast, Target) %>%
          rbind(averages_tbl)

        back_test_mape <- final_predictions_tbl %>%
          dplyr::mutate(
            Train_Test_ID = as.numeric(Train_Test_ID),
            Target = ifelse(Target == 0, 0.1, Target)
          ) %>%
          dplyr::filter(Train_Test_ID != 1) %>%
          dplyr::mutate(MAPE = round(abs((Forecast - Target) / abs(Target)), digits = 4))

        # Fresh-default fallback ranks all usable individuals, not just strict
        # averaging components. The selector still rejects structural failures.
        eligible_model_ids <- unique(c(
          if (isTRUE(run_info$default_reforecast) || !length(final_model_list)) {
            unique(predictions_tbl$Model_ID)
          } else final_model_list,
          if (!is.null(averages_tbl)) unique(averages_tbl$Model_ID) else character(0)
        ))

        # Rank the delivered candidate pool once it includes requested averages.
        # A standard run may keep the best available candidate with soft concerns.
        selection <- select_series_forecasts(
          final_predictions_tbl, series_data, model_train_test_tbl, eligible_model_ids,
          allow_plausibility_fallback = TRUE,
          require_clean_selection = isTRUE(run_info$default_reforecast)
        )
        if (is.na(selection$selected_id)) {
          abort_forecast_selection(unique(predictions_tbl$Combo), selection)
        }
        if (!is.null(averages_tbl)) {
          # Retain one average artifact even when an individual wins. Rank this
          # subset with its own accuracy allowance, not by minimum WMAPE alone.
          average_selection <- rank_forecast_candidates(selection$rankings[
            selection$rankings$Model_ID %in% averages_tbl$Model_ID, , drop = FALSE
          ])
          avg_best_model_tbl <- tibble::tibble(
            Combo = unique(predictions_tbl$Combo), Model_ID = average_selection$selected_id
          ) %>% dplyr::filter(!is.na(Model_ID))
        }
        selected_checks <- selection$rankings[selection$rankings$Model_ID == selection$selected_id, ]
        if (selected_checks$Violations > 0 && is.null(selection$fallback_id)) {
          cli::cli_alert_warning("Selected forecast has plausibility concerns: {paste(selected_checks$Reasons[[1]], collapse = ', ')}")
        }
        best_model_mape <- selection$rankings %>%
          dplyr::filter(Model_ID == selection$selected_id) %>%
          dplyr::transmute(
            Combo = unique(predictions_tbl$Combo), Model_ID, Rolling_MAPE = .data$WMAPE
          )

        best_model_tbl <- best_model_mape %>%
          dplyr::mutate(Best_Model = "Yes") %>%
          dplyr::select(Combo, Model_ID, Best_Model)

        back_test_mape_final <- back_test_mape %>%
          dplyr::left_join(best_model_tbl,
            by = c("Combo", "Model_ID")
          ) %>%
          dplyr::mutate(
            Best_Model = ifelse(!is.na(Best_Model), "Yes", "No"),
            Train_Test_ID = Train_Test_ID - 1
          ) %>%
          dplyr::rename(Back_Test_Scenario = Train_Test_ID) %>%
          dplyr::group_by(Combo, Model_ID, Back_Test_Scenario) %>%
          dplyr::mutate(Horizon = dplyr::row_number()) %>%
          dplyr::ungroup() %>%
          dplyr::select(Combo, Model_ID, Back_Test_Scenario, Horizon, Date, Forecast, Target, MAPE, Best_Model)

        best_model_final_tbl <- tibble::tibble(Model_ID = stringr::str_split(best_model_tbl$Model_ID, "_")[[1]]) %>%
          dplyr::mutate(
            Combo = best_model_tbl$Combo,
            Best_Model = "Yes"
          ) %>%
          tidyr::separate(col = "Model_ID", into = c("Model_Name", "Recipe_ID", "Model_Type"), sep = "--", remove = FALSE)

        # if a simple model average is the most accurate store the results
        if (nrow(best_model_final_tbl) > 1) {
          model_avg_final_tbl <- final_predictions_tbl %>%
            dplyr::right_join(best_model_tbl,
              by = c("Combo", "Model_ID")
            ) %>%
            dplyr::mutate(
              Combo_ID = Combo,
              Model_Name = "NA",
              Model_Type = "local",
              Recipe_ID = "simple_average",
              Hyperparameter_ID = "NA",
              Best_Model = "Yes"
            ) %>%
            adjust_combo_column() %>%
            dplyr::group_by(Combo_ID, Model_ID, Train_Test_ID) %>%
            dplyr::mutate(Horizon = dplyr::row_number()) %>%
            dplyr::ungroup() %>%
            create_prediction_intervals(model_train_test_tbl) %>%
            convert_weekly_to_daily(date_type, initial_weekly_to_daily)

          write_data(
            x = model_avg_final_tbl,
            combo = unique(model_avg_final_tbl$Combo_ID),
            run_info = run_info,
            output_type = "data",
            folder = "forecasts",
            suffix = "-average_models"
          )

          if (!is.null(single_model_tbl)) {
            single_model_final_tbl <- single_model_tbl %>%
              adjust_combo_column() %>%
              dplyr::mutate(Best_Model = "No") %>%
              create_prediction_intervals(model_train_test_tbl) %>%
              convert_weekly_to_daily(date_type, initial_weekly_to_daily)

            write_data(
              x = single_model_final_tbl,
              combo = unique(single_model_final_tbl$Combo),
              run_info = run_info,
              output_type = "data",
              folder = "forecasts",
              suffix = "-single_models"
            )
          }

          if (!is.null(ensemble_model_tbl)) {
            ensemble_model_final_tbl <- ensemble_model_tbl %>%
              adjust_combo_column() %>%
              dplyr::mutate(Best_Model = "No") %>%
              create_prediction_intervals(model_train_test_tbl) %>%
              convert_weekly_to_daily(date_type, initial_weekly_to_daily)

            write_data(
              x = ensemble_model_final_tbl,
              combo = unique(ensemble_model_final_tbl$Combo),
              run_info = run_info,
              output_type = "data",
              folder = "forecasts",
              suffix = "-ensemble_models"
            )
          }

          if (!is.null(global_model_tbl)) {
            global_model_final_tbl <- global_model_tbl %>%
              adjust_combo_column() %>%
              dplyr::mutate(Best_Model = "No") %>%
              create_prediction_intervals(model_train_test_tbl) %>%
              convert_weekly_to_daily(date_type, initial_weekly_to_daily)

            write_data(
              x = global_model_final_tbl,
              combo = unique(global_model_final_tbl$Combo),
              run_info = run_info,
              output_type = "data",
              folder = "forecasts",
              suffix = "-global_models"
            )
          }
        } else { # choose the most accurate individual model and write outputs
          # build allow-list of every Model_ID that appears in the per-model
          # outputs (complete + partial). complete models that win Best_Model
          # get "Yes"; everything else (including partial-coverage models)
          # gets "No". this mirrors the prior contract that every row in
          # *_models.csv has a non-NA Best_Model flag.
          all_single_model_ids <- if (!is.null(single_model_tbl)) {
            unique(single_model_tbl$Model_ID)
          } else {
            character(0)
          }
          all_ensemble_model_ids <- if (!is.null(ensemble_model_tbl)) {
            unique(ensemble_model_tbl$Model_ID)
          } else {
            character(0)
          }
          all_global_model_ids <- if (!is.null(global_model_tbl)) {
            unique(global_model_tbl$Model_ID)
          } else {
            character(0)
          }
          all_known_model_ids <- unique(c(
            final_model_list,
            all_single_model_ids,
            all_ensemble_model_ids,
            all_global_model_ids
          ))

          final_model_tbl <- tibble::tibble(Model_ID = all_known_model_ids) %>%
            dplyr::left_join(
              best_model_final_tbl %>%
                dplyr::select(Model_ID, Best_Model),
              by = "Model_ID"
            ) %>%
            dplyr::mutate(Best_Model = ifelse(!is.na(Best_Model), "Yes", "No"))

          if (!is.null(averages_tbl) && nrow(avg_best_model_tbl) > 0) {
            avg_model_final_tbl <- averages_tbl %>%
              dplyr::right_join(avg_best_model_tbl,
                by = c("Combo", "Model_ID")
              ) %>%
              dplyr::mutate(
                Combo_ID = Combo,
                Model_Name = "NA",
                Model_Type = "local",
                Recipe_ID = "simple_average",
                Hyperparameter_ID = "NA",
                Best_Model = "No"
              ) %>%
              adjust_combo_column() %>%
              dplyr::group_by(Combo_ID, Model_ID, Train_Test_ID) %>%
              dplyr::mutate(Horizon = dplyr::row_number()) %>%
              dplyr::ungroup() %>%
              create_prediction_intervals(model_train_test_tbl) %>%
              convert_weekly_to_daily(date_type, initial_weekly_to_daily)

            write_data(
              x = avg_model_final_tbl,
              combo = unique(avg_model_final_tbl$Combo),
              run_info = run_info,
              output_type = "data",
              folder = "forecasts",
              suffix = "-average_models"
            )
          }

          if (!is.null(single_model_tbl)) {
            single_model_final_tbl <- single_model_tbl %>%
              adjust_combo_column() %>%
              remove_best_model() %>%
              dplyr::left_join(final_model_tbl,
                by = "Model_ID"
              ) %>%
              create_prediction_intervals(model_train_test_tbl) %>%
              convert_weekly_to_daily(date_type, initial_weekly_to_daily)

            write_data(
              x = single_model_final_tbl,
              combo = unique(single_model_final_tbl$Combo),
              run_info = run_info,
              output_type = "data",
              folder = "forecasts",
              suffix = "-single_models"
            )
          }

          if (!is.null(ensemble_model_tbl)) {
            ensemble_model_final_tbl <- ensemble_model_tbl %>%
              adjust_combo_column() %>%
              remove_best_model() %>%
              dplyr::left_join(final_model_tbl,
                by = "Model_ID"
              ) %>%
              create_prediction_intervals(model_train_test_tbl) %>%
              convert_weekly_to_daily(date_type, initial_weekly_to_daily)

            write_data(
              x = ensemble_model_final_tbl,
              combo = unique(ensemble_model_final_tbl$Combo),
              run_info = run_info,
              output_type = "data",
              folder = "forecasts",
              suffix = "-ensemble_models"
            )
          }

          if (!is.null(global_model_tbl)) {
            global_model_final_tbl <- global_model_tbl %>%
              adjust_combo_column() %>%
              remove_best_model() %>%
              dplyr::left_join(final_model_tbl,
                by = "Model_ID"
              ) %>%
              create_prediction_intervals(model_train_test_tbl) %>%
              convert_weekly_to_daily(date_type, initial_weekly_to_daily)

            write_data(
              x = global_model_final_tbl,
              combo = unique(global_model_final_tbl$Combo),
              run_info = run_info,
              output_type = "data",
              folder = "forecasts",
              suffix = "-global_models"
            )
          }
        }

        return(selection_worker_result(unique(predictions_tbl$Combo), selection))
        }))
      } %>%
      base::suppressPackageStartupMessages()

    # clean up any parallel run process
    par_end(cl)
    selection_results <- stats::setNames(best_model_tbl$Selection, best_model_tbl$Combo)
    all_reused <- all(best_model_tbl$Reused)
    rejected_combos <- names(selection_results)[vapply(selection_results, function(result) {
      !is.null(result) && is.na(result$selected_id)
    }, logical(1))]
    for (combo in names(selection_results)) {
      warn_forecast_fallback(selection_results[[combo]], combo)
    }

    # condense outputs into less files for larger runs
    if (length(combo_list) > 3000 && length(rejected_combos) == 0 && !all_reused) {
      cli::cli_progress_step("Condensing Forecasts")

      condense_data(
        run_info,
        parallel_processing,
        num_cores
      )
    }
  } # end combo processing

  if (length(rejected_combos)) {
    if (forecast_approach != "bottoms_up") {
      abort_forecast_selection(rejected_combos, selection_results[[rejected_combos[1]]])
    }
    if (!isTRUE(run_info$allow_quality_rejection)) {
      rejection <- selection_results[[rejected_combos[1]]]
      if (all(vapply(rejection$rankings$Reasons, function(reasons) "incomplete_backtests" %in% reasons, logical(1)))) {
        rejection$rankings$Reasons[[1]] <- c(rejection$rankings$Reasons[[1]], "no models produced complete back test coverage")
      }
      abort_forecast_selection(rejected_combos, rejection)
    }
    partial_log <- read_selection_file(run_info, "logs")
    partial_log$average_models <- average_models
    partial_log$max_model_average <- max_model_average
    partial_log$weekly_to_daily <- weekly_to_daily
    partial_log$weighted_mape <- NA_real_
    write_data(partial_log, combo = NULL, run_info = run_info, output_type = "log", folder = "logs", suffix = NULL)
    return(invisible(list(selections = selection_results, rejected_combos = rejected_combos)))
  }

  fcst_data <- NULL
  selection_cache <- new.env(parent = emptyenv())
  if (forecast_approach != "bottoms_up") {
    recon_path <- local_artifact_path(run_info, "forecasts", "-reconciled", hash_data("Best-Model"))
    read_reconciliation <- function(files = NULL) {
      if (local_reads) {
        if (is.null(files)) files <- local_artifact_files(recon_path)
        if (identical(run_info$data_output, "parquet")) {
          arrow::read_parquet(files[[1]], mmap = FALSE)
        } else read_file(run_info, file_list = files, strict = TRUE)
      } else {
        read_file(run_info, path = fs::path("forecasts", fs::path_file(recon_path)), strict = TRUE)
      }
    }
    if (all_reused && recon_complete) {
      fcst_data <- read_reconciliation(recon_files)
      recon_complete <- complete_reconciled_forecast(fcst_data, run_info, prev_log_df,
        model_train_test_tbl, weekly_to_daily, selection_cache)
    }
  }

  # reconcile hierarchical forecasts
  if (forecast_approach != "bottoms_up" && (!all_reused || !recon_complete)) {
    cli::cli_progress_step("Reconciling Hierarchical Forecasts")

    reconcile_hierarchical_data(
      run_info,
      parallel_processing,
      forecast_approach,
      negative_forecast,
      weekly_to_daily,
      date_type,
      num_cores,
      custom_run = custom_run
    )
    # a finished Spark stage's reconciled forecasts can be stale on a mount (see
    # read_settled()); the completeness check of the last read is kept so it
    # isn't repeated
    reconciled_complete <- NA
    fcst_data <- read_settled(function() {
      reconciled_complete <<- NA
      read_reconciliation()
    }, function(forecasts) {
      reconciled_complete <<- complete_reconciled_forecast(forecasts, run_info, prev_log_df,
        model_train_test_tbl, weekly_to_daily, selection_cache)
    }, run_info$path, "reconciled forecasts")
    if (is.na(reconciled_complete)) {
      reconciled_complete <- complete_reconciled_forecast(fcst_data, run_info, prev_log_df,
        model_train_test_tbl, weekly_to_daily, selection_cache)
    }
    if (!reconciled_complete) {
      stop("Reconciled forecasts are incomplete or invalid. Restore the selected source forecasts and retry final_models().",
        call. = FALSE)
    }
  }

  # validate that every combo has a best model
  if (forecast_approach == "bottoms_up") {
    if (length(run_info$combo) == 1L) {
      suffixes <- c(if (run_local_models) "-single_models",
        if (run_global_models) "-global_models", if (run_ensemble_models) "-ensemble_models",
        if (average_models) "-average_models")
      fcst_data <- dplyr::bind_rows(lapply(suffixes, function(suffix) {
        if (identical(suffix, "-average_models")) {
          read_selection_file(run_info, "forecasts", suffix, names(selection_results), optional = TRUE)
        } else read_final_predictions(run_info, run_info$combo, suffix)
      })) %>%
        dplyr::select(-tidyselect::any_of("Run_Type")) %>%
        dplyr::left_join(model_train_test_tbl[, c("Train_Test_ID", "Run_Type")], by = "Train_Test_ID")
    } else fcst_data <- get_forecast_data(run_info = run_info)
  } else {
    fcst_data <- fcst_data %>%
      dplyr::select(-tidyselect::any_of("Run_Type")) %>%
      dplyr::mutate(Train_Test_ID = as.numeric(Train_Test_ID)) %>%
      dplyr::left_join(dplyr::select(model_train_test_tbl, Run_Type, Train_Test_ID), by = "Train_Test_ID") %>%
      dplyr::arrange(Combo, dplyr::desc(Best_Model), Model_ID, Train_Test_ID, Date)
  }

  # calculate weighted mape
  weighted_mape <- fcst_data %>%
    dplyr::filter(
      Run_Type == "Back_Test",
      Best_Model == "Yes"
    ) %>%
    dplyr::mutate(
      Target = ifelse(Target == 0, 0.1, Target)
    ) %>%
    dplyr::mutate(
      MAPE = round(abs((Forecast - Target) / abs(Target)), digits = 4),
      Total = sum(abs(Target), na.rm = TRUE),
      Weight = (MAPE * abs(Target)) / Total
    ) %>%
    dplyr::pull(Weight) %>%
    sum(na.rm = TRUE) %>%
    round(digits = 4)

  # update logging file
  log_df <- prev_log_df %>%
    dplyr::mutate(
      average_models = average_models,
      max_model_average = max_model_average,
      weekly_to_daily = weekly_to_daily,
      weighted_mape = round(weighted_mape, digits = 4)
    )

  if (!all_reused || !recon_complete || !isTRUE(as.numeric(prev_log_df[["weighted_mape"]]) == weighted_mape)) {
    write_data(
      x = log_df,
      combo = NULL,
      run_info = run_info,
      output_type = "log",
      folder = "logs",
      suffix = NULL
    )
  }
  if (all_reused) cli::cli_alert_info("Best Models Already Selected")
  result <- list(selections = selection_results, rejected_combos = rejected_combos)
  if (forecast_approach != "bottoms_up") {
    result <- hierarchical_selection_result(run_info, prev_log_df, selection_results,
      fcst_data, model_train_test_tbl, cache = selection_cache)
  }
  invisible(result)
}

#' Simple model-average combinations for one series
#'
#' Every combination of 2 up to `max_model_average` eligible models, in
#' lexicographic order of the sorted IDs (the order `gtools::combinations()`
#' gave before), with members joined by `"_"`. Saved average Model_IDs depend
#' on this order. Model IDs never contain `"_"`, so the label also lists its
#' members.
#'
#' @param model_ids Eligible model IDs.
#' @param max_model_average Largest number of models in one average.
#'
#' @return Character vector of combination IDs.
#' @noRd
model_average_combinations <- function(model_ids, max_model_average) {
  model_ids <- sort(unique(model_ids))
  unlist(lapply(2:min(length(model_ids), max_model_average), function(number) {
    utils::combn(model_ids, number, FUN = paste, collapse = "_")
  }))
}

#' Compute simple model averages for a set of combinations
#'
#' One grouped pass replaces a filter and summarise per combination. Joining
#' the predictions to the membership table keeps each group's rows in
#' prediction order, so base `mean()` sees the same values in the same order
#' as the per-combination loop and the averages are bit-identical. Uses only
#' `pkg::` calls and base R so it can run on pool workers.
#'
#' @param combos Combination IDs from `model_average_combinations()`.
#' @param predictions_tbl Predictions with `Combo`, `Model_ID`,
#'   `Train_Test_ID`, `Date`, `Target` and `Forecast`.
#'
#' @return Tibble with `Combo`, `Model_ID` (the combination ID),
#'   `Train_Test_ID`, `Date`, `Target` (mean ignoring `NA`) and `Forecast`
#'   (mean), one row per combination and Train_Test_ID/Date, unordered.
#' @noRd
average_model_chunk <- function(combos, predictions_tbl) {
  members <- strsplit(combos, "_", fixed = TRUE)
  membership <- data.frame(
    Model_Combo = rep(combos, lengths(members)), Model_ID = unlist(members),
    stringsAsFactors = FALSE
  )
  long <- dplyr::inner_join(predictions_tbl, membership, by = "Model_ID", relationship = "many-to-many")
  key <- paste(long$Model_Combo, long$Combo, long$Train_Test_ID, as.numeric(long$Date), sep = "\r")
  groups <- factor(key, levels = unique(key))
  out <- as.data.frame(long[!duplicated(key), c("Combo", "Model_Combo", "Train_Test_ID", "Date")])
  out$Target <- vapply(split(long$Target, groups), mean, numeric(1), na.rm = TRUE, USE.NAMES = FALSE)
  out$Forecast <- vapply(split(long$Forecast, groups), mean, numeric(1), USE.NAMES = FALSE)
  names(out)[names(out) == "Model_Combo"] <- "Model_ID"
  tibble::as_tibble(out[, c("Combo", "Model_ID", "Train_Test_ID", "Date", "Target", "Forecast")])
}

#' Simple model averages for one series
#'
#' Averages every combination of up to `max_model_average` eligible models
#' with `average_model_chunk()`. Below `pool_threshold` combinations (3,000,
#' where a pool's startup stops paying off on Windows and Synapse) everything
#' runs in this process. Above it, with `inner_parallel`, chunks run on an
#' inner pool. A chunk that fails there is recomputed in this process with the
#' same function, so a lost worker can never silently drop an average and
#' change the selected model (one warning reports it). Averages feed the
#' Agent's average-model accuracy signal, so the result is bit-identical to
#' the per-combination loop it replaced, in the same row order.
#'
#' @param predictions_tbl Predictions for one series with `Combo`,
#'   `Model_ID`, `Train_Test_ID`, `Date`, `Target` and `Forecast`.
#' @param model_ids Eligible model IDs to average.
#' @param max_model_average Largest number of models in one average.
#' @param run_info Run info for the pool (needed only on the pool path).
#' @param inner_parallel `TRUE` to allow the pool path.
#' @param num_cores Core limit for the pool, or `NULL` for the default.
#' @param pool_threshold Smallest combination count that uses the pool.
#'
#' @return `NULL` when fewer than two models are eligible, otherwise a tibble
#'   with `Combo`, `Model_ID`, `Train_Test_ID`, `Date`, `Target` and
#'   `Forecast`, ordered by combination, then `Combo`, `Train_Test_ID` and
#'   `Date`. Errors, naming the series, when an average can't be computed in
#'   this process either.
#' @noRd
average_model_forecasts <- function(predictions_tbl,
                                    model_ids,
                                    max_model_average,
                                    run_info = NULL,
                                    inner_parallel = FALSE,
                                    num_cores = NULL,
                                    pool_threshold = 3000L) {
  if (length(model_ids) < 2) {
    return(NULL)
  }

  combos <- model_average_combinations(model_ids, max_model_average)
  series <- paste(unique(as.character(predictions_tbl$Combo)), collapse = ", ")
  predictions_tbl <- predictions_tbl[, c("Combo", "Model_ID", "Train_Test_ID", "Date", "Target", "Forecast")]
  chunk_fn <- average_model_chunk
  parts <- list()
  missing <- combos

  if (isTRUE(inner_parallel) && length(combos) >= pool_threshold) {
    par_info <- par_start(
      run_info = run_info,
      parallel_processing = "local_machine",
      num_cores = num_cores,
      task_length = ceiling(length(combos) / 200),
      inner = TRUE
    )
    par_end_on_exit(par_info$cl)
    `%op%` <- par_info$foreach_operator
    chunk_size <- ceiling(length(combos) / max(1L, length(par_info$cl)))
    chunks <- unname(split(combos, ceiling(seq_along(combos) / chunk_size)))

    results <- foreach::foreach(
      chunk = chunks,
      .packages = par_info$packages,
      .errorhandling = "pass",
      .inorder = TRUE
    ) %op% {
      chunk_fn(chunk, predictions_tbl)
    }
    par_end(par_info$cl)

    failed <- vapply(results, function(result) inherits(result, "condition"), logical(1))
    parts <- results[!failed]
    done <- unique(unlist(lapply(parts, function(part) part$Model_ID)))
    missing <- setdiff(combos, done)
    if (length(missing) > 0) {
      reason <- if (any(failed)) conditionMessage(results[[which(failed)[1]]]) else "no result returned"
      warning(
        length(missing), " model average(s) for series '", series, "' failed on parallel workers ",
        "and were recomputed in the main process. First worker error: ", reason,
        call. = FALSE
      )
    }
  }

  if (length(missing) > 0) {
    recomputed <- tryCatch(
      lapply(unname(split(missing, ceiling(seq_along(missing) / 5000))), chunk_fn, predictions_tbl = predictions_tbl),
      error = function(e) {
        stop("Model averages could not be computed for series '", series, "': ", conditionMessage(e), call. = FALSE)
      }
    )
    parts <- c(parts, recomputed)
  }

  averages <- dplyr::bind_rows(parts)
  averages[order(match(averages$Model_ID, combos), averages$Combo, averages$Train_Test_ID, averages$Date,
    method = "radix"
  ), ]
}

#' Check that a reconciled Best-Model forecast is complete and well formed
#'
#' Requires one selected model per original bottom series, finite forecasts,
#' valid dates, and exactly the back-test and future keys each series'
#' prepared history and the train/test splits imply (daily keys when weekly
#' forecasts were converted to days). Rows are grouped by series once
#' (`forecast_rows_by_combo()`), and when every series has one model the
#' histories are first read into `cache` in parallel on mounted Spark storage
#' (`prefetch_series_histories()`); series are still checked in order, so an
#' unreadable history raises the same error as before.
#'
#' @param forecasts Reconciled Best-Model forecast rows.
#' @param run_info Run info.
#' @param run_log One-row run log.
#' @param splits Train/test split table.
#' @param weekly_to_daily Whether weekly forecasts were converted to days.
#' @param cache Selection cache shared with later steps, or `NULL`.
#'
#' @return `TRUE` when the forecast is complete, otherwise `FALSE`.
#' @noRd
complete_reconciled_forecast <- function(forecasts, run_info, run_log, splits,
                                         weekly_to_daily, cache) {
  required <- c("Combo", "Model_ID", "Best_Model", "Train_Test_ID", "Date", "Target", "Forecast")
  if (!is.data.frame(forecasts) || !nrow(forecasts) || !all(required %in% names(forecasts)) ||
      !is.numeric(forecasts$Forecast) || !is.numeric(forecasts$Target) ||
      any(!is.finite(forecasts$Forecast)) || anyNA(forecasts$Combo) ||
      anyNA(forecasts$Model_ID) || any(!nzchar(as.character(forecasts$Model_ID))) ||
      anyNA(forecasts$Best_Model) || any(forecasts$Best_Model != "Yes")) return(FALSE)
  forecast_dates <- tryCatch(as.Date(forecasts$Date), error = function(error) NULL)
  if (is.null(forecast_dates) || anyNA(forecast_dates)) return(FALSE)
  forecasts$Date <- forecast_dates
  daily <- identical(run_log$date_type, "week") && weekly_to_daily
  if (daily != ("Date_Day" %in% names(forecasts))) return(FALSE)
  if (daily) {
    daily_dates <- tryCatch(as.Date(forecasts$Date_Day), error = function(error) NULL)
    if (is.null(daily_dates) || anyNA(daily_dates)) return(FALSE)
    forecasts$Date_Day <- daily_dates
  }
  hierarchy <- read_selection_hierarchy(run_info, cache)
  combos <- hierarchy$original_combos
  if (!setequal(as.character(forecasts$Combo), combos)) return(FALSE)
  stored_combos <- utils::tail(hierarchy$hts_combos, length(combos))
  rows_by_combo <- forecast_rows_by_combo(forecasts, combos)
  one_model <- vapply(rows_by_combo, function(rows) length(unique(forecasts$Model_ID[rows])) == 1L, logical(1))
  # an invalid table returns FALSE at its first bad series, so don't read every history first
  if (all(one_model)) prefetch_series_histories(run_info, stored_combos, run_log, cache)
  for (combo_index in seq_along(combos)) {
    rows <- forecasts[rows_by_combo[[combos[combo_index]]], , drop = FALSE]
    if (length(unique(rows$Model_ID)) != 1L) return(FALSE)
    series <- read_series_history(run_info, stored_combos[combo_index], run_log, cache)
    series$train_test_split <- splits
    expected <- dplyr::bind_rows(forecast_selection_keys(series, "Back_Test"),
      forecast_selection_keys(series, "Future_Forecast"))
    if (daily) {
      expected <- expected[rep(seq_len(nrow(expected)), each = 7L), , drop = FALSE]
      native_dates <- expected$Date
      expected$Date <- expected$Date + rep(0:6, length.out = nrow(expected))
      daily_rows <- data.frame(Train_Test_ID = rows$Train_Test_ID, Date = rows$Date_Day)
      if (!forecast_keys_complete(daily_rows, expected)) return(FALSE)
      row_order <- order(as.character(rows$Train_Test_ID), rows$Date_Day, method = "radix")
      expected_order <- order(as.character(expected$Train_Test_ID), expected$Date, method = "radix")
      if (!identical(as.numeric(rows$Date[row_order]), as.numeric(native_dates[expected_order]))) return(FALSE)
    } else if (!forecast_keys_complete(rows, expected)) return(FALSE)
  }
  TRUE
}

#' Create prediction intervals
#'
#' @param fcst_tbl forecast table to use to create prediction intervals
#' @param train_test_split train test split
#'
#' @return data frame with prediction intervals
#' @noRd
create_prediction_intervals <- function(fcst_tbl,
                                        train_test_split) {
  back_test_id <- train_test_split %>%
    dplyr::filter(Run_Type == "Back_Test") %>%
    dplyr::select(Train_Test_ID) %>%
    dplyr::pull(Train_Test_ID)

  prediction_interval_tbl <- fcst_tbl %>%
    dplyr::filter(Train_Test_ID %in% back_test_id) %>%
    dplyr::mutate(Residual = Target - Forecast) %>%
    dplyr::group_by(Combo, Model_ID) %>%
    dplyr::summarise(Residual_Std_Dev = sd(Residual, na.rm = TRUE)) %>%
    dplyr::ungroup()

  final_tbl <- fcst_tbl %>%
    dplyr::left_join(prediction_interval_tbl,
      by = c("Model_ID", "Combo")
    ) %>%
    dplyr::mutate(
      lo_80 = ifelse(Train_Test_ID == 1, Forecast - (1.28 * Residual_Std_Dev), NA),
      lo_95 = ifelse(Train_Test_ID == 1, Forecast - (1.96 * Residual_Std_Dev), NA),
      hi_80 = ifelse(Train_Test_ID == 1, Forecast + (1.28 * Residual_Std_Dev), NA),
      hi_95 = ifelse(Train_Test_ID == 1, Forecast + (1.96 * Residual_Std_Dev), NA)
    ) %>%
    dplyr::select(-Residual_Std_Dev)

  return(final_tbl)
}

#' Convert weekly forecast down to daily
#'
#' @param fcst_tbl forecast table to use to create prediction intervals
#' @param date_type date type
#' @param weekly_to_daily if weekly forecast should be converted to daily
#'
#' @return data frame with final forecasts
#' @noRd
convert_weekly_to_daily <- function(fcst_tbl,
                                    date_type,
                                    weekly_to_daily) {
  if (date_type == "week" & weekly_to_daily) { # allocate from weekly to daily

    final_tbl <- fcst_tbl %>%
      dplyr::group_by(
        Combo_ID, Model_ID, Model_Name, Model_Type, Recipe_ID,
        Train_Test_ID, Hyperparameter_ID, Best_Model, Combo, Horizon
      ) %>%
      dplyr::group_split() %>%
      purrr::map(.f = function(df) {
        daily_tbl <- df %>%
          dplyr::mutate(Date_Day = Date) %>%
          timetk::pad_by_time(Date_Day, .by = "day", .pad_value = NA, .end_date = max(df$Date) + 6) %>%
          tidyr::fill(tidyr::everything(), .direction = "down") %>%
          dplyr::mutate(
            Target = Target / 7,
            Forecast = Forecast / 7,
            lo_95 = lo_95 / 7,
            lo_80 = lo_80 / 7,
            hi_80 = hi_80 / 7,
            hi_95 = hi_95 / 7
          ) %>%
          dplyr::select(
            Combo_ID, Model_ID, Model_Name, Model_Type, Recipe_ID, Train_Test_ID, Hyperparameter_ID,
            Best_Model, Combo, Horizon, Date, Date_Day, Target, Forecast, lo_95, lo_80, hi_80, hi_95
          )

        return(daily_tbl)
      }) %>%
      dplyr::bind_rows()
  } else {
    final_tbl <- fcst_tbl %>%
      dplyr::select(
        Combo_ID, Model_ID, Model_Name, Model_Type, Recipe_ID, Train_Test_ID, Hyperparameter_ID,
        Best_Model, Combo, Horizon, Date, Target, Forecast, lo_95, lo_80, hi_80, hi_95
      )
  }

  return(final_tbl)
}

#' Combos without a selected best model
#'
#' @param forecast_tbl data frame (or Spark table) with Combo and Best_Model
#'   columns
#'
#' @return Character vector of Combo values with no `Best_Model == "Yes"` row.
#' @noRd
missing_best_model_combos <- function(forecast_tbl) {
  forecast_tbl %>%
    dplyr::group_by(Combo) %>%
    dplyr::summarise(has_best = any(Best_Model == "Yes", na.rm = TRUE), .groups = "drop") %>%
    dplyr::filter(!has_best) %>%
    dplyr::pull(Combo)
}

#' Check, without an error, that every combo has a best model
#'
#' Readiness test for [read_settled()]: the same rule as
#' [validate_best_model()], which still raises the error after the read.
#'
#' @param forecast_tbl data frame (or Spark table) of forecasts
#'
#' @return `TRUE` when a Best_Model column exists and every combo has a
#'   `Best_Model == "Yes"` row, otherwise `FALSE`.
#' @noRd
best_models_complete <- function(forecast_tbl) {
  "Best_Model" %in% colnames(forecast_tbl) && !length(missing_best_model_combos(forecast_tbl))
}

#' Validate that every combo has at least one Best_Model = "Yes"
#'
#' @param forecast_tbl data frame with Combo and Best_Model columns
#' @param context character string describing the calling function for error messages
#'
#' @return forecast_tbl invisibly if valid; otherwise stops with an error
#' @noRd
validate_best_model <- function(forecast_tbl, context = "forecast") {
  if (!"Best_Model" %in% colnames(forecast_tbl)) {
    stop(
      paste0("Error in ", context, "(). Best_Model column is missing from forecast data."),
      call. = FALSE
    )
  }

  combos_missing <- missing_best_model_combos(forecast_tbl)

  if (length(combos_missing) > 0) {
    stop(
      paste0(
        "Error in ", context, "(). The following combos are missing a best model (Best_Model == 'Yes'): ",
        paste(combos_missing, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  invisible(forecast_tbl)
}

#' Check if there is a best model column and remove it
#'
#' @param df data frame
#'
#' @return data frame with no best model column
#' @noRd
remove_best_model <- function(df) {
  if ("Best_Model" %in% names(df)) {
    df <- df %>% dplyr::select(-Best_Model)
  }
  return(df)
}

#' Adjust Combo column if read in as logical
#'
#' @param input_data input data
#'
#' @return data frame with adjusted Combo column
#' @noRd
adjust_combo_column <- function(input_data) {
  # adjust Combo column if read in as logical, converting FALSE to F and TRUE to T
  if ("Combo" %in% names(input_data) && is.logical(input_data$Combo)) {
    input_data <- input_data %>%
      dplyr::mutate(Combo = ifelse(Combo, as.character("T"), as.character("F")))
  }
  return(input_data)
}
