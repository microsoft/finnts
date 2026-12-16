#' Train Individual Models
#'
#' @details Ordinary calls retain the saved-training reuse checks. When invoked
#'   by forecast-update recovery for an unusable accepted default result, model
#'   fitting may be repeated despite an existing training log. Preparation and
#'   output formats are unchanged; the recovery control is internal and is not
#'   saved in the run log.
#'
#'   Selected experimental custom models use the pinned enrollment from
#'   [prep_models()]. They run only in declared enabled local/global modes,
#'   execute before built-in candidates within each mode, bypass tuning, and
#'   retain chronological analysis-fold isolation. Custom
#'   source/dependency failures and missing fold predictions are hard errors,
#'   including in mixed pools. Required predictors and finite historical targets
#'   must remain available. No source regeneration or dependency installation
#'   occurs. Custom `Model_Name` retains its alias; `Model_ID` begins with
#'   `custom-` and the full version hash, followed by model type and recipe.
#'   Saved workflows, fits and forecasts must match the pinned pool before reuse.
#'   Custom models train on the untransformed `C1` recipe, so stationary and
#'   Box-Cox inverse steps are skipped for them and feature selection applies
#'   only to built-in models. Global custom models always use `C1` regardless
#'   of `global_model_recipes`. Sequential, `local_machine`, `spark` and
#'   `inner_parallel` execution are supported.
#'   `negative_forecast = FALSE` floors custom forecasts at zero, as for
#'   built-in models. Existing built-in-only behavior is unchanged.
#'   Temporal custom definitions evaluate complete horizons from existing
#'   predictor rows during resampling, then retain only the original scoring
#'   rows. Analysis cutoffs, scored targets and selection rules do not change.
#'
#'   Reviewed custom hierarchy runs additionally require `run_local_models = TRUE`
#'   and `run_global_models = FALSE`. Each prepared hierarchy node is fitted
#'   independently under the same explicitly enrolled mixed pool. These are base
#'   forecasts; [final_models()] applies normal reconciliation to the bottom level.
#'   Missing or changed topology, inputs, approval or candidate artifacts cannot
#'   be treated as successful saved results.
#'
#'   Within one [iterate_forecast()] call, later iterations of a series copy
#'   each model an earlier iteration of that call trained on identical inputs,
#'   its saved forecasts and fit, instead of training it again; later global
#'   iterations do the same for the built-in global models (xgboost, chronos2,
#'   timegpt). Copies are written in the usual order and format, so selection
#'   and later steps see the same outputs a full rerun writes. Direct calls
#'   never reuse models.
#'
#'   Training is complete once its log records the training inputs, which are
#'   written last. A rerun after an interruption trains the global model again
#'   unless every series has its global forecasts, and records the training
#'   inputs without fitting again when every output was written.
#'
#' @param run_info run info using the [set_run_info()] function
#' @param run_global_models If TRUE, run multivariate models on the entire data
#'   set (across all time series) as a global model. Can be override by
#'   models_not_to_run. Default of NULL runs global models for all date types
#'   except week and day.
#' @param run_local_models If TRUE, run models by individual time series as
#'   local models.
#' @param global_model_recipes Recipes to use in global models.
#' @param feature_selection Implement feature selection before model training.
#'   This requires the optional `Boruta`, `corrr`, `ranger`, and `vip` packages.
#'   `vip` is available from <https://bgreenwell.r-universe.dev> and requires R
#'   4.1 or newer.
#' @param negative_forecast If TRUE, allow forecasts to dip below zero.
#'   Rerunning a trained run with a different value stops with the
#'   changed-input error, like the other training inputs.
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
#' @param seed Set seed for random number generator. Numeric value.
#' @param debug If TRUE, will stop on errors and show traceback.
#'
#' @return trained model outputs are written to disk.
#' @export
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
#' run_info <- set_run_info(run_name = "train_models_example")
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
#'   models_to_run = c("arima", "glmnet"),
#'   num_hyperparameters = 2,
#'   back_test_scenarios = 6,
#'   run_ensemble_models = FALSE
#' )
#'
#' train_models(run_info)
#' }
train_models <- function(run_info,
                         run_global_models = FALSE,
                         run_local_models = TRUE,
                         global_model_recipes = c("R1"),
                         feature_selection = FALSE,
                         negative_forecast = FALSE,
                         parallel_processing = NULL,
                         inner_parallel = FALSE,
                         num_cores = NULL,
                         seed = 123,
                         debug = FALSE) {
  cli::cli_progress_step("Training Individual Models")

  # check input values
  check_input_type("run_info", run_info, "list")
  check_input_type("run_global_models", run_global_models, c("NULL", "logical"))
  check_input_type("run_local_models", run_local_models, "logical")
  check_input_type("global_model_recipes", global_model_recipes, c("character", "list"))
  check_input_type("num_cores", num_cores, c("NULL", "numeric"))
  check_input_type("seed", seed, "numeric")
  check_parallel_processing(
    run_info,
    parallel_processing,
    inner_parallel
  )
  # inner pools only; num_cores itself is passed on unchanged
  inner_num_cores <- spark_inner_cores(num_cores, parallel_processing, inner_parallel)

  # get input values
  log_df <- read_file(run_info,
    path = paste0("logs/", hash_data(run_info$project_name), "-", hash_data(run_info$run_name), ".csv"),
    return_type = "df"
  )
  custom_run <- custom_run_load(run_info, log_df)

  combo_variables <- strsplit(log_df$combo_variables, split = "---")[[1]]
  date_type <- log_df$date_type
  forecast_approach <- log_df$forecast_approach
  stationary <- log_df$stationary
  box_cox <- log_df$box_cox
  multistep_horizon <- log_df$multistep_horizon
  forecast_horizon <- log_df$forecast_horizon
  external_regressors <- if (is.na(log_df$external_regressors)) {
    NULL
  } else {
    unlist(strsplit(log_df$external_regressors, split = "---"))
  }
  lag_periods <- if (!"lag_periods" %in% colnames(log_df) ||
    length(log_df$lag_periods) == 0 || is.na(log_df$lag_periods[[1]])) {
    NULL
  } else {
    as.numeric(unlist(strsplit(as.character(log_df$lag_periods[[1]]), split = "---")))
  }

  if (is.null(run_global_models) & date_type %in% c("day", "week")) {
    run_global_models <- FALSE
  } else if (is.null(run_global_models)) {
    run_global_models <- TRUE
  } else {
    # do nothing
  }

  # get model prep info
  custom_run_training_controls(custom_run, run_local_models, run_global_models, negative_forecast)
  model_train_test_tbl <- read_file(run_info,
    path = paste0(
      "/prep_models/", hash_data(run_info$project_name), "-", hash_data(run_info$run_name),
      "-train_test_split.", run_info$data_output
    ),
    return_type = "df"
  )

  model_workflow_tbl <- read_file(run_info,
    path = paste0(
      "/prep_models/", hash_data(run_info$project_name), "-", hash_data(run_info$run_name),
      "-model_workflows.", run_info$object_output
    ),
    return_type = "df"
  )

  model_hyperparameter_tbl <- read_file(run_info,
    path = paste0(
      "/prep_models/", hash_data(run_info$project_name), "-", hash_data(run_info$run_name),
      "-model_hyperparameters.", run_info$object_output
    ),
    return_type = "df"
  )

  # adjust based on models planned to run
  model_workflow_tbl <- custom_run_check_workflows(model_workflow_tbl, custom_run)
  if (!is.null(custom_run)) {
    model_workflow_tbl <- model_workflow_tbl %>%
      dplyr::arrange(!(Model_Name %in% names(custom_run$pool$custom)))
  }
  model_workflow_list <- model_workflow_tbl %>%
    dplyr::pull(Model_Name) %>%
    unique()

  global_model_list <- list_global_models()
  if (!is.null(custom_run)) {
    global_model_list <- c(global_model_list, names(custom_run$pool$custom)[vapply(
      custom_run$pool$custom, function(definition) "global" %in% definition$model_type, logical(1))])
  }
  multivariate_model_list <- list_multivariate_models()
  foundation_model_list <- list_foundation_models()
  multistep_model_list <- list_multistep_models()
  fs_model_list <- multivariate_model_list
  # Remove foundation models from feature selection list as they don't use traditional features
  fs_model_list <- setdiff(fs_model_list, foundation_model_list)

  if (sum(model_workflow_list %in% global_model_list) == 0 & run_global_models) {
    run_global_models <- FALSE
    cli::cli_alert_info("Turning global models off since no multivariate models were chosen to run.")
    cli::cli_progress_update()
  }

  # get other time series info
  if (box_cox || stationary) {
    orig_combo_info_tbl <- read_file(run_info,
      path = paste0(
        "/prep_data/", hash_data(run_info$project_name), "-", hash_data(run_info$run_name),
        "-orig_combo_info.", run_info$data_output
      ),
      return_type = "df",
      character_columns = c("Combo", "Combo_Hash")
    )

    # fix potential issues when using vroom to read file
    if (Inf %in% unique(orig_combo_info_tbl$Combo_Hash) || sum(is.numeric(orig_combo_info_tbl$Combo_Hash)) > 0) {
      orig_combo_info_tbl <- orig_combo_info_tbl %>%
        dplyr::rowwise() %>%
        dplyr::mutate(Combo_Hash = hash_data(Combo)) %>%
        dplyr::ungroup()
    }

    # force combo hash to be a character
    orig_combo_info_tbl <- orig_combo_info_tbl %>%
      dplyr::rowwise() %>%
      dplyr::mutate(Combo_Hash = as.character(Combo_Hash)) %>%
      dplyr::ungroup()
  }

  # get list of tasks to run
  current_combo_list <- c()
  recipe_file_list <- NULL

  if ("combo" %in% names(run_info)) {
    # Single combo mode - determine which combo to run
    all_combo_list <- run_info$combo

    if (run_local_models) {
      current_combo_list <- all_combo_list
    }

    if (run_global_models) {
      run_global_models <- FALSE
      cli::cli_alert_info("Turning global models off since there is only a single time series.")
      cli::cli_progress_update()
    }
  } else {
    # Multi combo mode - get all combos from prep_data
    recipe_file_list <- recipe_artifact_files(run_info, include_custom = !is.null(custom_run))
    all_combo_list <- recipe_file_list %>%
      tibble::tibble(
        Path = .,
        File = fs::path_file(.)
      ) %>%
      tidyr::separate(File, into = c("Project", "Run", "Combo", "Recipe"), sep = "-", remove = TRUE) %>%
      dplyr::pull(Combo) %>%
      unique()

    if (run_local_models) {
      current_combo_list <- all_combo_list
    }

    if (length(all_combo_list) == 1 & run_global_models) {
      run_global_models <- FALSE
      cli::cli_alert_info("Turning global models off since there is only a single time series.")
      cli::cli_progress_update()
    }

    if (run_global_models & length(all_combo_list) > 1) {
      current_combo_list <- c(current_combo_list, hash_data("All-Data"))
    }
  }

  # define columns to check for input changes
  custom_run_training_controls(custom_run, run_local_models, run_global_models, negative_forecast)
  cols_check_list <- c(
    "run_global_models", "run_local_models", "global_model_recipes",
    "feature_selection", "seed"
  )
  forecast_pattern <- paste0(
    run_info$path, "/forecasts/*", hash_data(run_info$project_name), "-",
    hash_data(run_info$run_name), "*.", run_info$data_output
  )
  # When multi-series custom training will run on local storage, take the
  # existing completed-forecast listing before the audit (instead of after) so
  # the audit never probes outputs parallel workers write later (FUSE mounts
  # cache "not found"); it is reused below. Completed or changed-input runs
  # return before training, so their audit reads the existing outputs exactly
  # and adds no listing. Averages/ensembles belong to later steps.
  listed_early <- !"combo" %in% names(run_info) && !is.null(custom_run) &&
    is.null(run_info$storage_object) &&
    (!all(cols_check_list %in% colnames(log_df)) || isTRUE(run_info$rebuild_update_models))
  forecast_files <- if (listed_early) list_files(run_info$storage_object, forecast_pattern) else NULL
  custom_run_audit(run_info, custom_run, run_local_models, run_global_models, all_combo_list,
    complete = all(c("run_local_models", "run_global_models", "seed") %in% names(log_df)),
    present = forecast_files, skip = c("-average_models", "-ensemble_models"))

  # check if input values have changed from previous run
  if (all(cols_check_list %in% colnames(log_df))) {
    # create current log
    current_log_df <- tibble::tibble(
      run_global_models = run_global_models,
      run_local_models = run_local_models,
      global_model_recipes = global_model_recipes,
      feature_selection = feature_selection,
      seed = seed
    ) %>%
      data.frame()

    # get previous log
    prev_log_df <- log_df %>%
      dplyr::select(tidyselect::all_of(cols_check_list)) %>%
      data.frame()

    # negative_forecast changes training output; logs written before it was
    # recorded keep comparing only the original training inputs
    if ("negative_forecast" %in% colnames(log_df) && !is.na(log_df$negative_forecast[[1]])) {
      current_log_df$negative_forecast <- negative_forecast
      prev_log_df$negative_forecast <- log_df$negative_forecast
    }

    if (hash_data(normalize_log_df(current_log_df)) != hash_data(normalize_log_df(prev_log_df))) {
      diff_details <- format_input_diff(prev_log_df, current_log_df)
      stop(
        "Inputs have recently changed in 'train_models'.\n",
        "The following inputs differ from the previous run:\n",
        diff_details, "\n",
        "Please revert back to original inputs or start a ",
        "new run with 'set_run_info'.",
        call. = FALSE
      )
    } else if (!isTRUE(run_info$rebuild_update_models)) {
      cli::cli_alert_info("Individual Models Already Trained")
      return(cli::cli_progress_done())
    }
  }

  # check if a previous run already has necessary outputs
  if ("combo" %in% names(run_info)) {
    # Single combo mode - no need to check previously completed combos
    prev_combo_list <- NULL
    combo_diff <- current_combo_list
  } else {
    # Multi combo mode - check which combos have already been completed
    prev_combo_tbl <- (if (listed_early) {
      forecast_files
    } else {
      list_files(run_info$storage_object, forecast_pattern)
    }) %>%
      tibble::tibble(
        Path = .
      ) %>%
      dplyr::rowwise() %>%
      dplyr::mutate(File = ifelse(is.null(Path), "NA", fs::path_file(Path))) %>%
      dplyr::ungroup() %>%
      tidyr::separate(File, into = c("Project", "Run", "Combo", "Run_Type"), sep = "-", remove = TRUE) %>%
      base::suppressWarnings()

    prev_combo_list <- prev_combo_tbl %>%
      dplyr::filter(Run_Type != paste0("global_models.", run_info$data_output)) %>%
      dplyr::pull(Combo)

    # the global task writes one forecast file per series after its fits, so
    # it is complete only when every series has one; a retry after a partial
    # write trains it again instead of skipping the missing series
    if (global_training_complete(prev_combo_tbl, all_combo_list, run_info$data_output)) {
      prev_combo_list <- c(prev_combo_list, hash_data("All-Data"))
    }

    combo_diff <- setdiff(
      current_combo_list,
      prev_combo_list
    )
  }

  # check if previous run is complete
  if (length(combo_diff) == 0 & length(prev_combo_list) > 0) {
    # outputs were all written but the run stopped before recording training
    # completion; record it now so later steps and restarts see the same log
    # a finished run writes, without fitting again
    if (!all(cols_check_list %in% colnames(log_df))) {
      write_training_log(log_df, run_info, run_global_models, run_local_models,
        global_model_recipes, feature_selection, seed, negative_forecast, inner_parallel)
    }
    cli::cli_alert_info("Individual Models Already Trained")
    return(cli::cli_progress_done())
  }

  # filter to only combos that need to be processed
  current_combo_list_final <- combo_diff %>%
    stringr::str_replace(hash_data("All-Data"), "All-Data")

  # An Agent iteration can copy models an earlier iteration trained on
  # identical inputs (see R/agent_model_reuse.R): a local iteration its
  # series' models, a global one its built-in global models. The run log
  # gains the training arguments only after training, so they are overlaid.
  reuse_matches <- NULL
  reuse_scope <- if ("combo" %in% names(run_info)) {
    "local"
  } else if (run_global_models && "All-Data" %in% current_combo_list_final) {
    "global"
  }
  if (!is.null(run_info$model_reuse) && !is.null(reuse_scope)) {
    current_log <- log_df
    current_log$seed <- seed
    current_log$feature_selection <- feature_selection
    current_log$negative_forecast <- negative_forecast
    reuse_workflows <- model_workflow_tbl
    if ("Model_Type" %in% names(reuse_workflows)) {
      reuse_workflows <- reuse_workflows[is.na(reuse_workflows$Model_Type) |
        reuse_workflows$Model_Type == reuse_scope, ]
    }
    if (identical(reuse_scope, "global")) {
      # custom global models always train again; only built-ins are matched
      reuse_workflows <- reuse_workflows[reuse_workflows$Model_Name %in% list_global_models() &
        reuse_workflows$Model_Recipe %in% global_model_recipes, ]
    }
    custom_aliases <- if (identical(reuse_scope, "local")) as.character(names(custom_run$pool$custom)) else character()
    reuse_matches <- match_agent_model_reuse(run_info$model_reuse, current_log,
      dplyr::distinct(reuse_workflows[c("Model_Name", "Model_Recipe")]), custom_aliases,
      model_type = reuse_scope)
    # custom models are saved under their full versioned Model_ID
    reuse_matches$Model_ID <- custom_run_model_ids(
      dplyr::mutate(reuse_matches, Model_Type = reuse_scope, Recipe_ID = Model_Recipe), custom_run
    )$Model_ID
  }

  # parallel run info
  par_info <- par_start(
    run_info = run_info,
    parallel_processing = parallel_processing,
    num_cores = num_cores,
    task_length = length(current_combo_list_final)
  )
  par_end_on_exit(par_info$cl)

  cl <- par_info$cl
  packages <- par_info$packages
  `%op%` <- par_info$foreach_operator
  # series trained one after another in this process share one inner pool
  local_inner_pool(inner_parallel && is.null(parallel_processing))

  # submit tasks
  prepared_custom_workflows <- if (!is.null(custom_run)) model_workflow_tbl else NULL
  # Resolve declared C1 text columns once before dispatch, without worker reads
  # of enrollment metadata. Other recipes and native-format types are unchanged.
  custom_character_columns <- custom_run_character_columns(custom_run)
  # global custom models always train on C1, independent of global_model_recipes
  training_global_recipes <- unique(c(global_model_recipes, if (!is.null(custom_run)) "C1"))
  train_models_tbl <- foreach::foreach(
    x = current_combo_list_final,
    .combine = "rbind",
    .packages = packages,
    .errorhandling = "stop",
    .verbose = FALSE,
    .inorder = FALSE,
    .multicombine = TRUE,
    .export = c("list_files", "safe_dir_ls"),
    .noexport = NULL
  ) %op%
    # a Spark task trains one series; its feature selection and training share
    # one inner pool (sequential runs already share the scope opened above)
    with_inner_pool({
      # get time series
      combo_hash <- x

      if (!is.null(custom_run)) {
        mode <- if (identical(x, "All-Data")) "global" else "local"
        model_workflow_tbl <- prepared_custom_workflows
        model_workflow_tbl <- model_workflow_tbl[is.na(model_workflow_tbl$Model_Type) |
          model_workflow_tbl$Model_Type == mode, ]
      }

      model_recipe_tbl <- get_recipe_data(run_info,
        combo = x,
        recipes = if (identical(x, "All-Data")) {
          intersect(model_workflow_tbl$Model_Recipe, training_global_recipes)
        } else {
          unique(model_workflow_tbl$Model_Recipe)
        },
        file_list = recipe_file_list,
        character_columns = custom_character_columns
      )

      if (combo_hash == "All-Data") {
        model_workflow_tbl <- model_workflow_tbl %>%
          dplyr::filter(
            Model_Name %in% global_model_list,
            Model_Recipe %in% training_global_recipes
          )
      }

      # copy complete models an earlier Agent iteration trained identically;
      # the rest train below in their usual order
      task_type <- if (identical(combo_hash, "All-Data")) "global" else "local"
      reused_models <- if (!is.null(reuse_matches) && nrow(reuse_matches) && identical(task_type, reuse_scope)) {
        read_agent_reuse_models(run_info, combo_hash, reuse_matches, model_recipe_tbl,
          model_train_test_tbl, date_type)
      } else {
        list()
      }
      workflow_ids <- paste(model_workflow_tbl$Model_Name, task_type, model_workflow_tbl$Model_Recipe, sep = "--")
      trained_workflow_tbl <- model_workflow_tbl[!workflow_ids %in% names(reused_models), , drop = FALSE]
      if (length(reused_models)) {
        cli::cli_alert_info(paste0("Reusing ", length(reused_models), " of ", nrow(model_workflow_tbl),
          " models from earlier iterations; training ", nrow(trained_workflow_tbl), "."))
      }

      # get other time series info
      if (box_cox || stationary) {
        if (combo_hash == "All-Data") {
          filtered_combo_info_tbl <- orig_combo_info_tbl
        } else {
          filtered_combo_info_tbl <- orig_combo_info_tbl %>%
            dplyr::filter(Combo_Hash == as.character(combo_hash))
        }
      }

      if (inner_parallel) {
        # ensure variables get exported
        model_train_test_tbl <- model_train_test_tbl
        model_workflow_tbl <- model_workflow_tbl
        model_hyperparameter_tbl <- model_hyperparameter_tbl
        inner_num_cores <- inner_num_cores
        seed <- seed
        combo_variables <- combo_variables
        negative_fcst_adj <- negative_fcst_adj
        negative_forecast <- negative_forecast
        stationary <- stationary
        box_cox <- box_cox
        undifference_forecast <- undifference_forecast
        undifference_recipe <- undifference_recipe
        global_model_list <- global_model_list
        multivariate_model_list <- multivariate_model_list
        foundation_model_list <- foundation_model_list
        multistep_model_list <- multistep_model_list
      }

      if (feature_selection) {
        # ensure feature selection objects get exported
        lofo_fn <- lofo_fn
        target_corr_fn <- target_corr_fn
        vip_rf_fn <- vip_rf_fn
        vip_lm_fn <- vip_lm_fn
        vip_cubist_fn <- vip_cubist_fn
        boruta_fn <- boruta_fn
        feature_selection <- feature_selection
        fs_model_list <- fs_model_list
      }

      # run feature selection (only when a model that uses it is trained here)
      if (feature_selection & sum(unique(trained_workflow_tbl$Model_Name) %in% fs_model_list) > 0) {
        fs_list <- list()

        if ("R1" %in% unique(model_workflow_tbl$Model_Recipe)) {
          R1_fs_list <- model_recipe_tbl %>%
            dplyr::filter(Recipe == "R1") %>%
            dplyr::select(Data) %>%
            tidyr::unnest(Data) %>%
            run_feature_selection(
              run_info = run_info,
              train_test_data = model_train_test_tbl,
              parallel_processing = if (inner_parallel) {
                "local_machine"
              } else {
                NULL
              },
              num_cores = inner_num_cores,
              date_type = date_type,
              fast = FALSE,
              forecast_horizon = forecast_horizon,
              external_regressors = external_regressors,
              multistep_horizon = multistep_horizon,
              lag_periods = lag_periods
            )

          fs_list <- append(fs_list, list(R1 = R1_fs_list))
        }

        if ("R2" %in% unique(model_workflow_tbl$Model_Recipe)) {
          R2_fs_list <- model_recipe_tbl %>%
            dplyr::filter(Recipe == "R2") %>%
            dplyr::select(Data) %>%
            tidyr::unnest(Data) %>%
            run_feature_selection(
              run_info = run_info,
              train_test_data = model_train_test_tbl,
              parallel_processing = if (inner_parallel) {
                "local_machine"
              } else {
                NULL
              },
              num_cores = inner_num_cores,
              date_type = date_type,
              fast = FALSE,
              forecast_horizon = forecast_horizon,
              external_regressors = external_regressors,
              multistep_horizon = FALSE
            )

          fs_list <- append(fs_list, list(R2 = R2_fs_list))
        }
      }

      # train each model
      trained_hyperparameter_tbl <- model_hyperparameter_tbl[paste(model_hyperparameter_tbl$Model,
        model_hyperparameter_tbl$Recipe) %in% paste(trained_workflow_tbl$Model_Name,
        trained_workflow_tbl$Model_Recipe), , drop = FALSE]
      par_info <- par_start(
        run_info = run_info,
        parallel_processing = if (inner_parallel && nrow(trained_workflow_tbl)) {
          "local_machine"
        } else {
          NULL
        },
        num_cores = inner_num_cores,
        task_length = inner_task_count(
          if (length(reused_models)) trained_hyperparameter_tbl else model_hyperparameter_tbl,
          model_train_test_tbl,
          parallel_over = tune_parallel_over(combo_hash)
        ),
        inner = TRUE
      )

      inner_cl <- par_info$cl
      inner_packages <- par_info$packages

      model_tbl <- foreach::foreach(
        model_run = model_workflow_tbl %>%
          dplyr::select(Model_Name, Model_Recipe) %>%
          dplyr::group_split(dplyr::row_number(), .keep = FALSE),
        .combine = "rbind",
        .errorhandling = if (debug || !is.null(custom_run)) "stop" else "remove",
        .verbose = FALSE,
        .inorder = FALSE,
        .multicombine = TRUE,
        .noexport = NULL
      ) %do% {
        # get initial run info
        model <- model_run %>%
          dplyr::pull(Model_Name)

        data_prep_recipe <- model_run %>%
          dplyr::pull(Model_Recipe)

        is_custom <- !is.null(custom_run) && model %in% names(custom_run$pool$custom)
        # Preserve legacy built-in failure removal in mixed runs while custom
        # failures propagate with their exact identity and execution mode.
        tryCatch({
        prep_data <- model_recipe_tbl %>%
          dplyr::filter(Recipe == data_prep_recipe) %>%
          dplyr::select(Data) %>%
          tidyr::unnest(Data)

        # a model copied from an earlier Agent iteration keeps its place in
        # the workflow order, so the combined output matches fresh training
        reused <- reused_models[[paste(model, task_type, data_prep_recipe, sep = "--")]]
        if (!is.null(reused)) {
          reused_fcst <- agent_reuse_forecast_tbl(reused$rows, prep_data,
            data_prep_recipe != "C1" && stationary && model %in% multivariate_model_list &&
              !(model %in% foundation_model_list),
            typeof(model_hyperparameter_tbl$Hyperparameter_Combo))
          return(tibble::tibble(
            Combo_ID = if (identical(task_type, "global")) "All-Data" else unique(reused_fcst$Combo),
            Model_Name = model,
            Model_Type = task_type,
            Recipe_ID = data_prep_recipe,
            Forecast_Tbl = list(reused_fcst),
            Model_Fit = list(reused$fit)
          ))
        }

        workflow <- model_workflow_tbl %>%
          dplyr::filter(
            Model_Name == model,
            Model_Recipe == data_prep_recipe
          ) %>%
          dplyr::select(Model_Workflow)

        workflow <- workflow$Model_Workflow[[1]]

        if (nrow(prep_data) > 500 & model == "xgboost") {
          # update xgboost model to use 'hist' tree method to speed up training
          workflow <- workflows::update_model(
            workflow,
            workflows::extract_spec_parsnip(workflow) %>%
              parsnip::set_args(tree_method = "hist")
          )
        }

        if (combo_hash == "All-Data" && !is_custom) {
          # adjust column types to match original data
          prep_data <- adjust_column_types(
            prep_data,
            workflows::extract_recipe(workflow, estimated = FALSE)
          )
        }

        if (feature_selection & model %in% fs_model_list) {
          # update model workflow to only use features from feature selection process
          if (data_prep_recipe == "R1") {
            final_features_list <- fs_list$R1
          } else {
            final_features_list <- fs_list$R2
          }

          if (multistep_horizon & data_prep_recipe == "R1" & model %in% multistep_model_list) {
            # update() binds selected_features to this loop's frame, which holds prep_data
            updated_model_spec <- workflow %>%
              workflows::extract_spec_parsnip() %>%
              update(selected_features = final_features_list) %>%
              rebind_captured_frames()

            empty_workflow_final <- workflow %>%
              workflows::update_model(updated_model_spec)
          } else {
            final_features_list <- final_features_list[[paste0("model_lag_", forecast_horizon)]]

            updated_recipe <- workflow %>%
              workflows::extract_recipe(estimated = FALSE) %>%
              recipes::remove_role(tidyselect::everything(), old_role = "predictor") %>%
              recipes::update_role(tidyselect::any_of(unique(c(final_features_list, "Date"))), new_role = "predictor") %>%
              base::suppressWarnings()

            empty_workflow_final <- workflow %>%
              workflows::update_recipe(updated_recipe)
          }
        } else {
          empty_workflow_final <- workflow
        }

        hyperparameters <- model_hyperparameter_tbl %>%
          dplyr::filter(
            Model == model,
            Recipe == data_prep_recipe
          ) %>%
          dplyr::select(Hyperparameter_Combo, Hyperparameters) %>%
          tidyr::unnest(Hyperparameters)

        # C1 data is never transformed, so custom rows skip stationary/Box-Cox undo steps
        transformed_recipe <- data_prep_recipe != "C1"

        if (transformed_recipe & stationary & (!(model %in% multivariate_model_list) || model %in% foundation_model_list)) {
          # undifference the data for a univariate model or foundation model

          hist_end_date <- model_train_test_tbl %>%
            dplyr::slice(1) %>%
            dplyr::pull(Train_End)

          # For global models, process each combo separately
          if (combo_hash == "All-Data") {
            prep_data <- prep_data %>%
              dplyr::group_by(Combo) %>%
              dplyr::group_modify(function(.x, .y) {
                combo <- .y$Combo
                combo_diff_tbl <- filtered_combo_info_tbl %>%
                  dplyr::filter(Combo == combo) %>%
                  dplyr::slice(1)

                undiff_data <- .x %>%
                  undifference_recipe(
                    combo_diff_tbl,
                    hist_end_date
                  )

                return(undiff_data)
              }) %>%
              dplyr::ungroup()
          } else {
            # For local models, use single combo's diff info
            prep_data <- prep_data %>%
              undifference_recipe(
                filtered_combo_info_tbl %>% dplyr::slice(1),
                hist_end_date
              )
          }
        }

        # clamp negative Target values for models that require non-negative data
        prep_data <- clamp_negative_target(prep_data, model)

        validation_splits <- model_train_test_tbl %>% dplyr::filter(Run_Type == "Validation")

        # tune hyperparameters
        set.seed(seed)

        if (is_custom) {
          definition <- custom_run$pool$custom[[model]]
          custom_run_predictors(definition, prep_data)
          history <- prep_data$Date <= max(model_train_test_tbl$Train_End)
          if (any(!is.finite(prep_data$Target[history]))) stop("Custom model requires finite historical targets.", call. = FALSE)
          for (package in definition$packages) {
            if (!custom_model_package_available(package)) stop("Custom model requires unavailable package '", package, "'.", call. = FALSE)
          }
          hyperparameter_id <- 1
          finalized_workflow <- empty_workflow_final
        } else if (!has_tuning_parameters(empty_workflow_final) && nrow(validation_splits) > 0) {
          check_untuned_validation(
            discarded_fit_workflow(empty_workflow_final), prep_data, validation_splits, model,
            c(inner_packages, "finnts")
          )
          hyperparameter_id <- 1
          finalized_workflow <- empty_workflow_final
        } else {
        tune_results <- tune::tune_grid(
          object = discarded_fit_workflow(empty_workflow_final),
          resamples = create_splits(prep_data, validation_splits),
          grid = hyperparameters %>% dplyr::select(-Hyperparameter_Combo),
          metrics = model_tuning_metrics(),
          control = tune::control_grid(
            allow_par = inner_parallel,
            pkgs = c(inner_packages, "finnts"),
            parallel_over = tune_parallel_over(combo_hash)
          )
        ) %>%
          base::suppressMessages() %>%
          base::suppressWarnings()

        best_param <- select_best_rmse(tune_results, model)

        if (length(colnames(best_param)) == 1) {
          hyperparameter_id <- 1
        } else {
          hyperparameter_id <- hyperparameters %>%
            dplyr::inner_join(best_param) %>%
            dplyr::select(Hyperparameter_Combo) %>%
            dplyr::pull() %>%
            base::suppressMessages()
        }

        finalized_workflow <- tune::finalize_workflow(empty_workflow_final, best_param)
        }

        set.seed(seed)
        wflow_fit <- generics::fit(finalized_workflow, prep_data %>% tidyr::drop_na(Target)) %>%
          base::suppressMessages()

        # refit on all train test splits
        set.seed(seed)

        refit_tbl <- if (is_custom) {
          custom_run_fit_resamples(finalized_workflow, prep_data,
            create_splits(prep_data, model_train_test_tbl),
            tune::control_resamples(allow_par = inner_parallel, save_pred = TRUE,
              pkgs = c(inner_packages, "finnts"), parallel_over = "everything")) %>%
            base::suppressMessages() %>% base::suppressWarnings()
        } else tune::fit_resamples(
          object = discarded_fit_workflow(finalized_workflow),
          resamples = create_splits(prep_data, model_train_test_tbl),
          metrics = model_tuning_metrics(),
          control = tune::control_resamples(
            allow_par = inner_parallel,
            save_pred = TRUE,
            pkgs = c(inner_packages, "finnts"),
            parallel_over = "everything"
          )
        ) %>%
          collect_resample_predictions(model) %>%
          base::suppressMessages() %>%
          base::suppressWarnings()

        if (is_custom) custom_run_check_predictions(refit_tbl, prep_data,
          create_splits(prep_data, model_train_test_tbl))

        # finalize forecast
        final_fcst <- refit_tbl %>%
          dplyr::rename(
            Forecast = .pred,
            Train_Test_ID = id
          ) %>%
          dplyr::mutate(Train_Test_ID = as.numeric(Train_Test_ID)) %>%
          dplyr::left_join(
            prep_data %>%
              dplyr::mutate(.row = dplyr::row_number()) %>%
              dplyr::select(Combo, Date, .row),
            by = ".row"
          ) %>%
          dplyr::mutate(Hyperparameter_ID = hyperparameter_id) %>%
          dplyr::select(-.row, -.config)

        # check for future forecast
        if (as.numeric(min(unique(final_fcst$Train_Test_ID))) != 1) {
          stop("model is missing future forecast")
        }

        # undo differencing transformation
        if (transformed_recipe & stationary & model %in% multivariate_model_list & !(model %in% foundation_model_list)) {
          if (combo_hash == "All-Data") {
            final_fcst <- undifference_global_forecast(final_fcst, prep_data, filtered_combo_info_tbl)
          } else {
            final_fcst <- final_fcst %>%
              undifference_forecast(
                prep_data,
                filtered_combo_info_tbl
              )
          }
        }

        # undo box-cox transformation
        if (transformed_recipe & box_cox) {
          if (combo_hash == "All-Data") {
            final_fcst <- final_fcst %>%
              dplyr::group_by(Combo) %>%
              dplyr::group_split() %>%
              purrr::map(function(x) {
                combo <- unique(x$Combo)

                lambda <- filtered_combo_info_tbl %>%
                  dplyr::filter(Combo == combo) %>%
                  dplyr::select(Box_Cox_Lambda) %>%
                  dplyr::pull(Box_Cox_Lambda)

                if (!is.na(lambda)) {
                  final_fcst_return <- x %>%
                    dplyr::mutate(
                      Forecast = timetk::box_cox_inv_vec(Forecast, lambda = lambda),
                      Target = timetk::box_cox_inv_vec(Target, lambda = lambda)
                    )
                  if ("Target_Original" %in% colnames(x)) {
                    final_fcst_return <- final_fcst_return %>%
                      dplyr::mutate(
                        Target_Original = timetk::box_cox_inv_vec(Target_Original, lambda = lambda)
                      )
                  }
                } else {
                  final_fcst_return <- x
                }

                return(final_fcst_return)
              }) %>%
              dplyr::bind_rows()
          } else {
            lambda <- filtered_combo_info_tbl$Box_Cox_Lambda

            if (!is.na(lambda)) {
              final_fcst <- final_fcst %>%
                dplyr::mutate(
                  Forecast = timetk::box_cox_inv_vec(Forecast, lambda = lambda),
                  Target = timetk::box_cox_inv_vec(Target, lambda = lambda)
                )
              if ("Target_Original" %in% colnames(final_fcst)) {
                final_fcst <- final_fcst %>%
                  dplyr::mutate(
                    Target_Original = timetk::box_cox_inv_vec(Target_Original, lambda = lambda)
                  )
              }
            }
          }
        }

        # negative forecast adjustment
        final_fcst <- final_fcst %>%
          negative_fcst_adj(negative_forecast)

        # return the forecast
        combo_id <- ifelse(x == "All-Data", "All-Data", unique(final_fcst$Combo))

        final_return_tbl <- tibble::tibble(
          Combo_ID = combo_id,
          Model_Name = model,
          Model_Type = ifelse(combo_id == "All-Data", "global", "local"),
          Recipe_ID = data_prep_recipe,
          Forecast_Tbl = list(final_fcst),
          Model_Fit = list(wflow_fit)
        )

        return(final_return_tbl)
        }, error = function(error) {
          if (is_custom) stop("Custom model ", model, " [", custom_run$pool$custom[[model]]$version_id,
            "] ", if (combo_hash == "All-Data") "global" else "local", ": ", conditionMessage(error), call. = FALSE)
          if (!is.null(custom_run) && !debug) return(NULL)
          stop(error)
        })
      }

      par_end(inner_cl)

      # ensure at least one model ran successfully
      if (is.null(model_tbl)) {
        stop("All models failed to train")
      }

      # write outputs
      fitted_models <- model_tbl %>%
        tidyr::unite(col = "Model_ID", c("Model_Name", "Model_Type", "Recipe_ID"), sep = "--", remove = FALSE) %>%
        dplyr::select(Combo_ID, Model_ID, Model_Name, Model_Type, Recipe_ID, Model_Fit)
      fitted_models <- custom_run_model_ids(fitted_models, custom_run)

      write_data(
        x = fitted_models,
        combo = unique(fitted_models$Combo_ID),
        run_info = run_info,
        output_type = "object",
        folder = "models",
        suffix = "-single_models"
      )

      final_forecast_tbl <- model_tbl %>%
        dplyr::select(-Model_Fit) %>%
        tidyr::unnest(Forecast_Tbl) %>%
        dplyr::arrange(Train_Test_ID) %>%
        tidyr::unite(col = "Model_ID", c("Model_Name", "Model_Type", "Recipe_ID"), sep = "--", remove = FALSE) %>%
        dplyr::group_by(Combo, Model_ID, Train_Test_ID) %>%
        dplyr::mutate(Horizon = dplyr::row_number()) %>%
        dplyr::ungroup()
      final_forecast_tbl <- custom_run_model_ids(final_forecast_tbl, custom_run)

      if (unique(final_forecast_tbl$Combo_ID) == "All-Data") {
        for (combo_name in unique(final_forecast_tbl$Combo)) {
          write_data(
            x = final_forecast_tbl %>% dplyr::filter(Combo == combo_name),
            combo = combo_name,
            run_info = run_info,
            output_type = "data",
            folder = "forecasts",
            suffix = "-global_models"
          )
        }
      } else {
        write_data(
          x = final_forecast_tbl,
          combo = unique(fitted_models$Combo_ID),
          run_info = run_info,
          output_type = "data",
          folder = "forecasts",
          suffix = "-single_models"
        )
      }

      return(data.frame(Combo_Hash = combo_hash))
    }, active = inner_parallel && identical(parallel_processing, "spark"), cores = inner_num_cores) %>%
    base::suppressPackageStartupMessages()

  # clean up any parallel run process
  par_end(cl)

  # check if all time series combos ran correctly
  if (!"combo" %in% names(run_info)) {
    successful_combo_tbl <- list_files(
      run_info$storage_object,
      paste0(
        run_info$path, "/forecasts/*", hash_data(run_info$project_name), "-",
        hash_data(run_info$run_name), "*.", run_info$data_output
      )
    ) %>%
      tibble::tibble(
        Path = .
      ) %>%
      dplyr::rowwise() %>%
      dplyr::mutate(File = ifelse(is.null(Path), "NA", fs::path_file(Path))) %>%
      dplyr::ungroup() %>%
      tidyr::separate(File, into = c("Project", "Run", "Combo", "Run_Type"), sep = "-", remove = TRUE) %>%
      base::suppressWarnings()

    successful_combos <- 0

    if (run_local_models) {
      successful_combos <- successful_combo_tbl %>%
        dplyr::filter(Run_Type != paste0("global_models.", run_info$data_output)) %>%
        dplyr::pull(Combo) %>%
        unique() %>%
        length()
    }

    if (run_global_models &&
      global_training_complete(successful_combo_tbl, all_combo_list, run_info$data_output)) {
      successful_combos <- successful_combos + 1
    }

    total_combos <- current_combo_list %>%
      unique() %>%
      length()

    if (successful_combos != total_combos) {
      stop(
        paste0(
          "Not all time series were completed within 'train_models', expected ",
          total_combos, " time series but only ", successful_combos,
          " time series were ran. ", "Please run 'train_models' again."
        ),
        call. = FALSE
      )
    }
  }

  write_training_log(log_df, run_info, run_global_models, run_local_models,
    global_model_recipes, feature_selection, seed, negative_forecast, inner_parallel)
}

#' Whether the global training task wrote every series' forecasts
#'
#' The All-Data task writes its fits, then one `-global_models` forecast file
#' per series. A run cut off between those writes leaves only some series'
#' files, so one global file is not proof the task finished.
#'
#' @param forecast_tbl Table of the run's listed forecast files with `Combo`
#'   (hashed series identity from the file name) and `Run_Type` (file suffix
#'   and extension) columns, as parsed by `train_models()`.
#' @param all_combo_list Hashed series identities of the run's prepared data.
#' @param data_output The run's data file extension.
#'
#' @return TRUE when the run has distinct global forecast files for at least
#'   as many series as it prepared. Counts are compared rather than names, so
#'   a series whose forecast file name hashes its identity differently is
#'   still counted. No I/O.
#' @noRd
global_training_complete <- function(forecast_tbl, all_combo_list, data_output) {
  global_combos <- forecast_tbl$Combo[forecast_tbl$Run_Type %in% paste0("global_models.", data_output)]
  expected <- length(unique(all_combo_list))
  expected > 0 && length(unique(global_combos)) >= expected
}

#' Record training completion in a run log
#'
#' Writes the training inputs `train_models()` adds to the run log after every
#' series is trained. Restarts compare these fields and later steps read them,
#' so they are written last and act as training's completion record.
#'
#' @param log_df The run log read at the start of `train_models()`.
#' @param run_info Run info of the run.
#' @param run_global_models,run_local_models Effective model scopes.
#' @param global_model_recipes Recipes used by global models.
#' @param feature_selection,seed,negative_forecast,inner_parallel Training
#'   inputs.
#'
#' @return The written log, invisibly. Side effect: overwrites the run log.
#' @noRd
write_training_log <- function(log_df, run_info, run_global_models, run_local_models,
                               global_model_recipes, feature_selection, seed,
                               negative_forecast, inner_parallel) {
  log_df <- log_df %>%
    dplyr::mutate(
      run_global_models = run_global_models,
      run_local_models = run_local_models,
      global_model_recipes = paste(unlist(global_model_recipes), collapse = "---"),
      feature_selection = feature_selection,
      seed = seed,
      negative_forecast = negative_forecast,
      inner_parallel = inner_parallel
    )

  write_data(
    x = log_df,
    combo = NULL,
    run_info = run_info,
    output_type = "log",
    folder = "logs",
    suffix = NULL
  )
  invisible(log_df)
}

#' Clamp negative Target values to zero for models that require non-negative data
#'
#' @param data data frame containing a Target column
#' @param model character string of model name
#'
#' @return Data frame with negative training Target values replaced by zero.
#'   Before clamping, preserves Target in Target_Original when that column is
#'   absent, so create_splits() restores unclamped assessment actuals. Existing
#'   Target_Original values, including missing future actuals, are unchanged.
#'   Warns when clamping occurs; does not write artifacts.
#' @noRd
clamp_negative_target <- function(data, model) {
  nonneg_models <- c("croston")

  if (model %in% nonneg_models && any(data$Target < 0, na.rm = TRUE)) {
    if (!"Target_Original" %in% names(data)) {
      data$Target_Original <- data$Target
    }
    warning(
      sprintf(
        "Model '%s' requires non-negative Target values. %d negative values clamped to zero.",
        model,
        sum(data$Target < 0, na.rm = TRUE)
      ),
      call. = FALSE
    )
    data$Target <- replace(data$Target, which(data$Target < 0), 0)
  }

  return(data)
}

#' Function to convert negative forecasts to zero
#'
#' @param data data frame
#' @param negative_forecast If TRUE, allow forecasts to dip below zero.
#'
#' @return tbl with adjusted
#' @noRd
negative_fcst_adj <- function(data,
                              negative_forecast) {
  fcst_final <- data

  # convert negative forecasts to zero
  if (is.na(negative_forecast)) {
    warning("'negative_forecast' is NA, defaulting to FALSE (negative forecasts will be set to zero)")
    negative_forecast <- FALSE
  }
  if (negative_forecast == FALSE) {
    fcst_final$Forecast <- replace(
      fcst_final$Forecast,
      which(is.finite(fcst_final$Forecast) & fcst_final$Forecast < 0),
      0
    )
  }

  return(fcst_final)
}

#' Explain why every resample of a tune result failed
#'
#' tune records a model error on a resample as a note. When every resample
#' failed it reports only "All models failed" (tuning) or returns no `.pred`
#' column (`fit_resamples()`), so the cause, such as a missing foundation-model
#' API credential, was lost in Spark tasks and Agent logs.
#'
#' @param results A `tune_results` object from `tune::tune_grid()` or
#'   `tune::fit_resamples()`.
#' @param model Model name for the message.
#' @param splits Kind of split that failed: "validation" or "back-test".
#'
#' @return One string naming the model, the split kind and tune's first error
#'   note, or saying tune recorded none.
#' @noRd
resample_failure_message <- function(results, model, splits) {
  notes <- tryCatch(tune::collect_notes(results), error = function(e) NULL)
  if (is.data.frame(notes) && "type" %in% names(notes)) notes <- notes[notes$type == "error", , drop = FALSE]
  reason <- if (is.data.frame(notes) && nrow(notes) > 0L && "note" %in% names(notes)) {
    notes$note[[1]]
  } else {
    "tune recorded no error"
  }
  paste0("Model '", model, "' failed on every ", splits, " split: ", reason)
}

#' Back-test predictions of a `fit_resamples()` result
#'
#' @param resamples A `tune::fit_resamples()` result run with `save_pred = TRUE`.
#' @param model Model name for the error.
#'
#' @return `tune::collect_predictions()` output, unchanged when any resample
#'   predicted. When none did, errors with `resample_failure_message()` instead
#'   of leaving callers to fail on a missing `.pred` column.
#' @noRd
collect_resample_predictions <- function(resamples, model) {
  predictions <- tune::collect_predictions(resamples)
  if (!".pred" %in% names(predictions)) {
    stop(resample_failure_message(resamples, model, "back-test"), call. = FALSE)
  }
  predictions
}

#' Best RMSE hyperparameters of a tuning result
#'
#' @param tune_results A `tune::tune_grid()` result.
#' @param model Model name for the error.
#'
#' @return `tune::select_best(tune_results, metric = "rmse")`. When every
#'   candidate failed on every validation split, errors with
#'   `resample_failure_message()` instead of tune's "All models failed".
#' @noRd
select_best_rmse <- function(tune_results, model) {
  failed <- vapply(tune_results$.metrics, function(metrics) is.null(metrics) || nrow(metrics) == 0L, logical(1))
  if (length(failed) > 0L && all(failed)) {
    stop(resample_failure_message(tune_results, model, "validation"), call. = FALSE)
  }
  tune::select_best(tune_results, metric = "rmse")
}

#' Whether a workflow has hyperparameters to tune
#'
#' @param workflow Unfitted workflow.
#'
#' @return TRUE when its model or recipe marks any argument with `tune()`.
#' @noRd
has_tuning_parameters <- function(workflow) {
  nrow(workflows::extract_parameter_set_dials(workflow)) > 0
}

#' Check that a model without hyperparameters fits a validation split
#'
#' Without tuning parameters, `tune_grid()` has one candidate: `select_best()`
#' returns only `.config` and `finalize_workflow()` changes nothing, so its
#' fits only decided whether the model failed on every validation split. This
#' fits the splits one at a time, in order, and stops at the first that
#' produces metrics. When none does, it raises the error `select_best_rmse()`
#' raised for that `tune_grid()` result, naming the first split tune recorded
#' an error for. Fitting consumes random numbers; callers reset the seed before
#' the fits they keep.
#'
#' @param workflow Unfitted workflow without tuning parameters.
#' @param prep_data Model input data for `create_splits()`.
#' @param validation_splits Validation rows of the train/test split table; at
#'   least one row.
#' @param model Model name for the error.
#' @param packages Packages tune loads for each fit.
#'
#' @return Invisibly, the position of the first split that fit.
#' @noRd
check_untuned_validation <- function(workflow, prep_data, validation_splits, model, packages) {
  failed <- list()
  for (i in seq_len(nrow(validation_splits))) {
    result <- tune::fit_resamples(
      object = workflow,
      resamples = create_splits(prep_data, validation_splits[i, ]),
      metrics = model_tuning_metrics(),
      control = tune::control_resamples(allow_par = FALSE, pkgs = packages)
    ) %>%
      base::suppressMessages() %>%
      base::suppressWarnings()
    metrics <- result$.metrics[[1]]
    if (!is.null(metrics) && nrow(metrics) > 0L) {
      return(invisible(i))
    }
    failed[[length(failed) + 1L]] <- result
  }
  messages <- vapply(failed, resample_failure_message, character(1), model = model, splits = "validation")
  recorded <- !endsWith(messages, ": tune recorded no error")
  stop(c(messages[recorded], messages)[[1]], call. = FALSE)
}

#' Metrics computed when tuning and back-testing built-in models
#'
#' Hyperparameters are selected by RMSE and back-test refits are read only for
#' their predictions, so tune's default set's R-squared is never used; it also
#' warns for constant predictions.
#'
#' @return A yardstick metric set with RMSE only.
#' @noRd
model_tuning_metrics <- function() {
  yardstick::metric_set(yardstick::rmse)
}

#' Mark a workflow's fits as discarded after predicting
#'
#' `tune_grid()` and `fit_resamples()` keep only metrics and predictions from
#' their fits. For multistep xgboost, the engine argument
#' `finnts_discarded_fit = TRUE` lets each lag submodel skip xgboost's
#' per-round training-set evaluation; trees and predictions are unchanged
#' (see `xgboost_lag_fit()`). Other models are returned as they are, because
#' their engine arguments reach the engine's own fitting function. Never use
#' the flagged workflow for a fit that is saved.
#'
#' @param workflow Unfitted workflow.
#'
#' @return The workflow, with the flag set when its model is
#'   `xgboost_multistep()`.
#' @noRd
discarded_fit_workflow <- function(workflow) {
  spec <- workflows::extract_spec_parsnip(workflow)
  if (!inherits(spec, "xgboost_multistep")) {
    return(workflow)
  }
  workflows::update_model(workflow, parsnip::set_args(spec, finnts_discarded_fit = TRUE))
}

#' Function to get train test splits in rsample format
#'
#' @param data data frame
#' @param train_test_splits list of finnts train test splits df
#'
#' @return tbl with train test splits
#' @noRd
create_splits <- function(data, train_test_splits) {
  # Create the rsplit object
  analysis_split <- function(data, train_indices, test_indices) {
    rsplit_object <- rsample::make_splits(
      x = list(analysis = train_indices, assessment = test_indices),
      data = data
    )
  }

  # Create a list to store the splits and a vector to store the IDs
  splits <- list()
  ids <- character()

  # Loop over the rows of the split data frame
  for (i in seq_len(nrow(train_test_splits))) {
    # Get the train and test end dates
    train_end <- train_test_splits$Train_End[i]
    test_end <- train_test_splits$Test_End[i]
    train_test_id <- train_test_splits$Train_Test_ID[i]

    # Create the train and test indices
    train_indices <- which(data$Date <= train_end)

    if ("Train_Test_ID" %in% colnames(data)) {
      test_indices <- which(data$Train_Test_ID == train_test_id)
    } else if ("Horizon" %in% colnames(data)) {
      # adjust for the horizon in R2 recipe data
      train_data <- data %>%
        dplyr::filter(
          Horizon == 1,
          Date <= train_end
        )

      test_indices <- which(data$Date > train_end & data$Date <= test_end & data$Origin == max(train_data$Origin) + 1)
    } else {
      test_indices <- which(data$Date > train_end & data$Date <= test_end)
    }

    data_mod <- data

    # use Target_Original for the assessment rows if available
    if ("Target_Original" %in% base::colnames(data_mod)) {
      data_mod[test_indices, "Target"] <- data_mod[test_indices, "Target_Original"]
    }

    # Create the split and add it to the list
    splits[[i]] <- analysis_split(data_mod, train_indices, test_indices)

    # Add the ID to the vector
    ids[i] <- as.character(train_test_splits$Train_Test_ID[i])
  }

  # Create the resamples
  resamples <- rsample::manual_rset(splits = splits, ids = ids)

  return(resamples)
}

#' Safe wrapper around timetk::diff_inv_vec
#'
#' timetk::diff_inv_vec silently drops mid-vector NAs, returning a shorter
#' vector than the input. This wrapper preserves the original length by
#' temporarily replacing non-leading NAs with 0 before undifferencing,
#' then restoring NA at those positions.
#'
#' @param x numeric vector (differenced values, with leading NAs)
#' @param num_diffs number of differences applied
#' @param initial_value initial values for undifferencing
#'
#' @return numeric vector of the same length as x
#' @noRd
safe_diff_inv_vec <- function(x, num_diffs, initial_value) {
  mid_na <- which(is.na(x) & seq_along(x) > num_diffs)
  if (length(mid_na) > 0) {
    x[mid_na] <- 0
  }
  result <- timetk::diff_inv_vec(x, difference = num_diffs, initial_values = initial_value)
  if (length(mid_na) > 0) {
    result[mid_na] <- NA_real_
  }
  result
}

#' Function to undifference forecast data
#'
#' @param forecast_data forecast data
#' @param recipe_data recipe data
#' @param diff_tbl diff table
#'
#' @return tbl with undifferenced forecast
#' @noRd
get_original_diff_initial_values <- function(diff_tbl, initial_value) {
  columns <- c("Target_Original_Diff_Value1", "Target_Original_Diff_Value2")
  if (all(columns %in% names(diff_tbl))) {
    values <- as.numeric(unlist(diff_tbl[1, columns], use.names = FALSE))
    if (all(is.na(values))) return(numeric())
    values <- values[seq_along(initial_value)]
    if (any(!is.finite(values))) {
      stop("Original-target starting values are incomplete. Regenerate prepared data from the original input.", call. = FALSE)
    }
    return(values)
  }
  if (length(initial_value) == 1) return(initial_value)
  stop(
    "Original-target starting values are missing for second-order differencing. ",
    "Regenerate prepared data from the original input before reconstructing actuals.",
    call. = FALSE
  )
}

#' Undifference one series' forecasts
#'
#' Vectorized form of `undifference_forecast_loop()` with the same contract and
#' output: identical rows, row order, column order, types and values. Each
#' split's history and forecast vectors are built with base R and passed
#' through the shared `safe_diff_inv_vec()`, so NA handling, starting values and
#' Target_Original logic match the loop. Shapes the vectors do not model are
#' handed to the loop so results and errors stay identical: a non-tibble input,
#' missing, non-Date or duplicated forecast dates in a split, fewer history rows
#' than differences, non-double value columns, or an undifferenced vector whose
#' length differs from its input.
#'
#' @param forecast_data One series' back-test and future predictions with
#'   Train_Test_ID, Date, Target and Forecast plus pass-through columns.
#' @param recipe_data That series' recipe rows; reads Date, Target and the
#'   optional Target_Original and Horizon columns.
#' @param diff_tbl That series' combo info row.
#'
#' @return `forecast_data` unchanged when the series was not differenced;
#'   otherwise its rows grouped by split in first-appearance order, with the
#'   pass-through columns followed by undifferenced Forecast and Target. Target
#'   is NA for split 1, the future forecast.
#' @noRd
undifference_forecast <- function(forecast_data,
                                  recipe_data,
                                  diff_tbl) {
  diff1 <- diff_tbl$Diff_Value1
  diff2 <- diff_tbl$Diff_Value2

  if (is.na(diff1) & is.na(diff2)) {
    return(forecast_data)
  }
  if (is.na(diff1) || nrow(forecast_data) == 0) {
    return(tibble::tibble())
  }

  fallback <- function() undifference_forecast_loop(forecast_data, recipe_data, diff_tbl)

  if (!is.na(diff2)) {
    num_diffs <- 2
    initial_value <- c(diff1, diff2)
  } else {
    num_diffs <- 1
    initial_value <- diff1
  }

  f_id <- forecast_data$Train_Test_ID
  f_date <- forecast_data$Date
  f_fc <- forecast_data$Forecast
  f_tg <- forecast_data$Target
  r_date <- recipe_data$Date
  r_tg <- recipe_data$Target
  has_orig <- "Target_Original" %in% names(recipe_data)
  r_orig <- if (has_orig) recipe_data$Target_Original

  if (!identical(class(forecast_data), c("tbl_df", "tbl", "data.frame")) ||
    is.null(f_id) || is.null(f_date) || anyNA(f_id) || anyNA(f_date) ||
    !inherits(f_date, "Date") || !inherits(r_date, "Date") ||
    !is.double(f_fc) || !is.double(f_tg) || !is.double(r_tg) ||
    (has_orig && !is.double(r_orig)) || nrow(recipe_data) == 0) {
    return(fallback())
  }

  keep <- if ("Horizon" %in% colnames(recipe_data)) {
    recipe_data$Horizon == min(unique(recipe_data$Horizon))
  } else {
    TRUE
  }

  # day numbers compare and sort like Date without S3 dispatch per split
  f_day <- unclass(f_date)
  r_day <- unclass(r_date)
  uid <- unique(f_id)
  idx_by_id <- split(seq_along(f_id), match(f_id, uid))
  out_fc <- numeric(length(f_id))
  out_tg <- numeric(length(f_id))

  for (k in seq_along(uid)) {
    p <- idx_by_id[[k]]
    fd <- f_day[p]
    fd_increasing <- !is.unsorted(fd, strictly = TRUE)
    if (!fd_increasing && anyDuplicated(fd)) {
      return(fallback())
    }
    s <- if (fd_increasing) fd[1] else min(fd)
    h <- which(r_day < s & keep)
    nh <- length(h)
    if (nh == 0 || nh < num_diffs) {
      return(fallback())
    }
    if (k == 1L) {
      # the loop resolves starting values in its first split; erroring here keeps that point
      target_initial_value <- initial_value
      if (has_orig) {
        target_initial_value <- get_original_diff_initial_values(diff_tbl, initial_value)
      }
      n_tiv <- length(target_initial_value)
    }

    # history in recipe order with the loop's leading NAs
    h_fc <- r_tg[h]
    h_fc[1] <- NA
    if (!is.na(diff2)) {
      h_fc[2] <- NA
    }
    if (has_orig) {
      h_tg <- r_orig[h]
      if (n_tiv > 0) h_tg[1] <- NA
      if (n_tiv > 1) h_tg[2] <- NA
    } else {
      h_tg <- h_fc
    }

    # the loop's rbind() then stable arrange(Date); history dates all precede
    # the split's forecast dates, so sorted input needs no reordering
    c_day <- c(r_day[h], fd)
    c_fc <- c(h_fc, f_fc[p])
    c_tg <- c(h_tg, f_tg[p])
    if (is.unsorted(c_day)) {
      o <- order(c_day, method = "radix")
      c_fc <- c_fc[o]
      c_tg <- c_tg[o]
      pos <- integer(length(o))
      pos[o] <- seq_along(o)
      fcst_pos <- pos[nh + seq_along(p)]
    } else {
      fcst_pos <- nh + seq_along(p)
    }

    fc_inv <- safe_diff_inv_vec(c_fc, num_diffs, initial_value)
    if (length(fc_inv) != length(c_fc)) {
      return(fallback())
    }
    out_fc[p] <- fc_inv[fcst_pos]

    if (uid[k] == 1) {
      if (n_tiv) {
        # the loop undifferences split 1's history before joining none of it
        tg_hist <- safe_diff_inv_vec(c_tg[seq_len(nh)], num_diffs, target_initial_value)
        if (length(tg_hist) != nh) {
          return(fallback())
        }
      }
      out_tg[p] <- NA_real_
    } else {
      tg_inv <- if (n_tiv) safe_diff_inv_vec(c_tg, num_diffs, target_initial_value) else c_tg
      if (length(tg_inv) != length(c_tg)) {
        return(fallback())
      }
      out_tg[p] <- tg_inv[fcst_pos]
    }
  }

  ord <- unlist(idx_by_id, use.names = FALSE)
  keep_cols <- setdiff(names(forecast_data), c("Target", "Forecast"))
  result <- forecast_data[ord, keep_cols]
  result$Forecast <- out_fc[ord]
  result$Target <- out_tg[ord]
  result
}

#' Undifference one series' forecasts split by split
#'
#' Original implementation behind `undifference_forecast()`, which hands it the
#' shapes its vectors do not model. For each split it filters the history
#' before the split's first forecast date, joins it with the forecasts, and
#' undifferences both columns with `safe_diff_inv_vec()`.
#'
#' @inheritParams undifference_forecast
#'
#' @return Same as `undifference_forecast()`.
#' @noRd
undifference_forecast_loop <- function(forecast_data,
                                       recipe_data,
                                       diff_tbl) {
  # check if data needs to be undifferenced
  diff1 <- diff_tbl$Diff_Value1
  diff2 <- diff_tbl$Diff_Value2

  if (is.na(diff1) & is.na(diff2)) {
    return(forecast_data)
  }

  # return df
  return_tbl <- tibble::tibble()

  # train test id number
  train_test_id <- unique(forecast_data$Train_Test_ID)

  # non seasonal differencing
  if (!is.na(diff1)) {
    # loop through each back test split
    for (id in train_test_id) {
      # get specific train test split
      fcst_temp_tbl <- forecast_data %>%
        dplyr::filter(Train_Test_ID == id)

      fcst_start_date <- min(unique(fcst_temp_tbl$Date))

      # prep recipe data
      if ("Horizon" %in% colnames(recipe_data)) {
        filtered_recipe_data <- recipe_data %>%
          dplyr::filter(
            Date < fcst_start_date,
            Horizon == min(unique(recipe_data$Horizon))
          )
      } else {
        filtered_recipe_data <- recipe_data %>%
          dplyr::filter(Date < fcst_start_date)
      }

      # adjust recipe data
      filtered_recipe_data$Target[1] <- NA

      if (!is.na(diff2)) {
        filtered_recipe_data$Target[2] <- NA
      }

      # get number of differences and initial values
      if (!is.na(diff1) & !is.na(diff2)) {
        num_diffs <- 2
        initial_value <- c(diff1, diff2)
      } else {
        num_diffs <- 1
        initial_value <- diff1
      }
      target_initial_value <- initial_value
      if ("Target_Original" %in% names(filtered_recipe_data)) {
        target_initial_value <- get_original_diff_initial_values(diff_tbl, initial_value)
      }

      # combine historical data with forecast (adjust Target_Originals when needed)
      # then undifference and return forecast
      if ("Target_Original" %in% colnames(filtered_recipe_data)) {
        if (length(target_initial_value) > 0) filtered_recipe_data$Target_Original[1] <- NA

        if (length(target_initial_value) > 1) {
          filtered_recipe_data$Target_Original[2] <- NA
        }
        combined_data <- filtered_recipe_data %>%
          dplyr::mutate(Forecast = Target) %>% # make sure the cleaned target is combined with forecast
          dplyr::mutate(Target = Target_Original) %>% # make sure the original target is used
          dplyr::select(Date, Target, Forecast) %>%
          rbind(
            fcst_temp_tbl %>%
              dplyr::select(Date, Target, Forecast)
          ) %>%
          dplyr::arrange(Date)
      } else {
        combined_data <- filtered_recipe_data %>%
          dplyr::mutate(Forecast = Target) %>%
          dplyr::select(Date, Target, Forecast) %>%
          rbind(
            fcst_temp_tbl %>%
              dplyr::select(Date, Target, Forecast)
          ) %>%
          dplyr::arrange(Date)
      }

      if (id == 1) {
        target_tbl <- combined_data %>%
          dplyr::select(-Forecast) %>%
          dplyr::filter(Date < fcst_start_date) %>%
          dplyr::mutate(Target = if (length(target_initial_value)) safe_diff_inv_vec(Target, num_diffs, target_initial_value) else Target)
      } else {
        target_tbl <- combined_data %>%
          dplyr::select(-Forecast) %>%
          dplyr::mutate(Target = if (length(target_initial_value)) safe_diff_inv_vec(Target, num_diffs, target_initial_value) else Target)
      }

      forecast_tbl <- combined_data %>%
        dplyr::select(-Target) %>%
        dplyr::mutate(Forecast = safe_diff_inv_vec(Forecast, num_diffs, initial_value))

      final_forecast <- fcst_temp_tbl %>%
        dplyr::select(-Target, -Forecast) %>%
        dplyr::left_join(forecast_tbl, by = "Date") %>%
        dplyr::left_join(target_tbl, by = "Date")

      return_tbl <- return_tbl %>%
        rbind(final_forecast)
    }
  }

  return(return_tbl)
}

#' Undifference a global model's forecasts series by series
#'
#' Splits the forecasts, the recipe columns undifferencing reads, and the combo
#' info by Combo once, instead of filtering the full tables for every series.
#' Series are processed in `dplyr::group_by()` key order and rows keep their
#' input order within a series, matching the `group_split()` loop this
#' replaces. Inputs that loop handles differently are passed to it unchanged:
#' a non-tibble or grouped table, or a non-character or missing Combo.
#'
#' @param final_fcst All series' back-test and future predictions with Combo.
#' @param prep_data All series' recipe rows with Combo.
#' @param combo_info_tbl All series' combo info rows with Combo.
#'
#' @return Row-bound `undifference_forecast()` results, one block per series.
#' @noRd
undifference_global_forecast <- function(final_fcst, prep_data, combo_info_tbl) {
  combo <- final_fcst$Combo
  if (!identical(class(final_fcst), c("tbl_df", "tbl", "data.frame")) ||
    !is.character(combo) || anyNA(combo)) {
    return(
      final_fcst %>%
        dplyr::group_by(Combo) %>%
        dplyr::group_split() %>%
        purrr::map(function(x) {
          combo <- unique(x$Combo)
          undifference_forecast(
            x,
            prep_data %>% dplyr::filter(Combo == combo),
            combo_info_tbl %>% dplyr::filter(Combo == combo)
          )
        }) %>%
        dplyr::bind_rows()
    )
  }

  combos <- dplyr::group_keys(dplyr::group_by(final_fcst["Combo"], Combo))$Combo
  fcst_rows <- split(seq_along(combo), factor(combo, levels = combos))
  recipe <- prep_data[intersect(c("Combo", "Date", "Target", "Target_Original", "Horizon"), names(prep_data))]
  recipe_rows <- split(seq_len(nrow(recipe)), factor(recipe$Combo, levels = combos))
  info_rows <- split(seq_len(nrow(combo_info_tbl)), factor(combo_info_tbl$Combo, levels = combos))

  purrr::map(seq_along(combos), function(i) {
    undifference_forecast(
      final_fcst[fcst_rows[[i]], ],
      recipe[recipe_rows[[i]], ],
      combo_info_tbl[info_rows[[i]], ]
    )
  }) %>%
    dplyr::bind_rows()
}

#' Function to undifference recipe data
#'
#' @param recipe_data recipe data
#' @param diff_tbl diff table
#' @param hist_end_date historical data end date
#'
#' @return tbl with undifferenced recipe
#' @noRd
undifference_recipe <- function(recipe_data,
                                diff_tbl,
                                hist_end_date) {
  # check if data needs to be undifferenced
  diff1 <- diff_tbl$Diff_Value1
  diff2 <- diff_tbl$Diff_Value2

  if (is.na(diff1) & is.na(diff2)) {
    return(recipe_data)
  }

  # adjust recipe data
  recipe_data$Target[1] <- NA

  if (!is.na(diff2)) {
    recipe_data$Target[2] <- NA
  }

  # get number of differences and initial values
  if (!is.na(diff1) & !is.na(diff2)) {
    num_diffs <- 2
    initial_value <- c(diff1, diff2)
  } else {
    num_diffs <- 1
    initial_value <- diff1
  }

  # undifference the data
  undiff_recipe_data <- recipe_data %>%
    dplyr::filter(Date <= hist_end_date) %>%
    dplyr::mutate(Target = safe_diff_inv_vec(Target, num_diffs, initial_value))

  # undifference Target_Original col if it exists
  if ("Target_Original" %in% colnames(undiff_recipe_data)) {
    original_initial_value <- get_original_diff_initial_values(diff_tbl, initial_value)
    if (length(original_initial_value) > 0) {
      undiff_recipe_data$Target_Original[seq_along(original_initial_value)] <- NA_real_
      undiff_recipe_data$Target_Original <- safe_diff_inv_vec(
        undiff_recipe_data$Target_Original, num_diffs, original_initial_value
      )
    }
  }

  # combine with future data and return
  future_data <- recipe_data %>%
    dplyr::filter(Date > hist_end_date)

  final_recipe_data <- undiff_recipe_data %>%
    rbind(future_data)

  return(final_recipe_data)
}

#' Function to enforce correct column formatting
#'
#' @param data data
#' @param recipe recipe
#'
#' @return tbl with correct column types
#' @noRd
adjust_column_types <- function(data, recipe) {
  # Extract the required column types from the recipe
  expected_types <- recipe$var_info %>%
    dplyr::select(variable, type) %>%
    dplyr::mutate(type = purrr::map_chr(type, ~ .x[[1]]))

  # Identify and coerce mismatched columns
  for (i in seq_len(nrow(expected_types))) {
    col_name <- expected_types$variable[i]
    expected_type <- expected_types$type[i]

    # Check if column exists and type mismatch
    if (col_name %in% names(data)) {
      actual_type <- class(data[[col_name]])[1]

      # Convert if types are different
      if (expected_type == "string" && actual_type != "character") {
        data[[col_name]] <- as.character(data[[col_name]])
      } else if (expected_type %in% c("numeric", "double") && actual_type != "numeric") {
        data[[col_name]] <- as.numeric(data[[col_name]])
      } else if (expected_type == "date" && actual_type != "Date") {
        data[[col_name]] <- as.Date(data[[col_name]])
      }
    }
  }
  return(data)
}
