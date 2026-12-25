# Shared selection policy: score existing predictions, then choose one candidate
# per series. Callers own fitting, averaging, artifact writes, and reconciliation.
# Read vignettes/best-model-selection.Rmd for the rules and examples, and
# .github/agent-guides/architecture-map.md for workflow owners and regression tests.

# Build original-scale evidence at the historical cutoff. R2 repeats each origin
# across horizons, so only Horizon 1 contributes a unique historical observation.
normalize_series_history <- function(data, hist_end_date, recipe = "R1",
                                     combo_info = NULL, stationary = FALSE,
                                     box_cox = FALSE) {
  required <- c("Date", "Target")
  if (!is.data.frame(data) || !all(required %in% names(data)) || nrow(data) == 0) {
    stop("Prepared history must contain nonempty Date and Target columns.", call. = FALSE)
  }
  if (identical(recipe, "R2")) {
    if (!all(c("Horizon", "Origin") %in% names(data))) {
      stop("R2 history is missing Horizon or Origin.", call. = FALSE)
    }
    data <- data[!is.na(data$Horizon) & data$Horizon == 1, , drop = FALSE]
  }
  data$Date <- as.Date(data$Date)
  data <- data[order(data$Date), , drop = FALSE]
  if (nrow(data) == 0 || anyNA(data$Date) || anyDuplicated(data$Date)) {
    stop("Prepared history must have one observation per date.", call. = FALSE)
  }
  if (identical(recipe, "R2") &&
      (anyNA(data$Origin) || any(diff(data$Origin) != 1))) {
    stop("R2 history has inconsistent Horizon 1 origins.", call. = FALSE)
  }
  calendar <- data$Date
  data <- data[, intersect(c("Combo", "Date", "Target", "Target_Original"), names(data)), drop = FALSE]
  if (stationary || box_cox) {
    if (!is.data.frame(combo_info) || nrow(combo_info) != 1) {
      stop("Original-scale history requires the series transformation metadata.", call. = FALSE)
    }
    if (stationary) {
      if (!all(c("Diff_Value1", "Diff_Value2") %in% names(combo_info))) {
        stop("History transformation metadata is missing differencing values.", call. = FALSE)
      }
      data <- undifference_recipe(data, combo_info, hist_end_date)
    }
    if (box_cox) {
      if (!"Box_Cox_Lambda" %in% names(combo_info)) {
        stop("History transformation metadata is missing Box_Cox_Lambda.", call. = FALSE)
      }
      if (!is.na(combo_info$Box_Cox_Lambda)) {
        for (target_column in intersect(c("Target", "Target_Original"), names(data))) {
          data[[target_column]] <- timetk::box_cox_inv_vec(
            data[[target_column]], lambda = combo_info$Box_Cox_Lambda
          )
        }
      }
    }
  }
  actual_column <- if ("Target_Original" %in% names(data)) "Target_Original" else "Target"
  history <- data.frame(Date = data$Date, Target = data[[actual_column]])
  history <- history[history$Date <= as.Date(hist_end_date), , drop = FALSE]
  if (nrow(history) == 0 || !any(is.finite(history$Target))) {
    stop("Prepared history contains no usable historical actuals.", call. = FALSE)
  }
  list(history = history, calendar = calendar, hist_end_date = as.Date(hist_end_date))
}

# One run/series cache entry serves every candidate; known artifact names are
# read directly, not discovered again inside the candidate loop. CSV series
# identifiers are parsed as text before checking ownership; metrics retain types.
read_series_history <- function(run_info, combo, run_log = NULL, cache = NULL) {
  if (length(combo) != 1 || is.na(combo)) {
    stop("Read prepared history for exactly one series at a time.", call. = FALSE)
  }
  prefix <- paste0(hash_data(run_info$project_name), "-", hash_data(run_info$run_name))
  cache_key <- series_history_cache_key(run_info, combo)
  if (!is.null(cache) && exists(cache_key, envir = cache, inherits = FALSE)) {
    return(get(cache_key, envir = cache, inherits = FALSE))
  }
  if (is.null(run_log)) {
    run_log <- read_exact_artifact(run_info, file_list = fs::path(
      run_info$path, "logs", paste0(prefix, ".csv")
    ), return_type = "df")
  }
  if (nrow(run_log) != 1 || !"hist_end_date" %in% names(run_log)) {
    stop("Prepared history requires the existing run log and historical cutoff.", call. = FALSE)
  }
  recipes <- run_log[["recipes_to_run"]]
  if (is.null(recipes) || is.na(recipes) || recipes == "all") {
    recipe <- "R1"
  } else {
    recipe_list <- strsplit(recipes, "---", fixed = TRUE)[[1]]
    recipe <- if ("R1" %in% recipe_list) "R1" else if ("C1" %in% recipe_list && !"R2" %in% recipe_list) "C1" else "R2"
  }
  prepared <- read_exact_artifact(run_info, file_list = fs::path(
    run_info$path, "prep_data", paste0(prefix, "-", hash_data(combo), "-", recipe, ".", run_info$data_output)
  ), return_type = "df", character_columns = "Combo")
  prepared <- adjust_combo_column(prepared)
  if ("Combo" %in% names(prepared) && any(is.na(prepared$Combo) | as.character(prepared$Combo) != combo)) {
    stop("Prepared history does not match the requested series.", call. = FALSE)
  }
  # C1 holds raw custom-model history, so built-in transformations never apply.
  stationary <- recipe != "C1" && isTRUE(as.logical(run_log[["stationary"]]))
  box_cox <- recipe != "C1" && isTRUE(as.logical(run_log[["box_cox"]]))
  combo_info <- NULL
  if (stationary || box_cox) {
    metadata_key <- paste0(prefix, "-orig_combo_info")
    if (!is.null(cache) && exists(metadata_key, envir = cache, inherits = FALSE)) {
      combo_info <- get(metadata_key, envir = cache, inherits = FALSE)
    } else {
      combo_info <- read_exact_artifact(run_info, file_list = fs::path(
        run_info$path, "prep_data", paste0(metadata_key, ".", run_info$data_output)
      ), return_type = "df", character_columns = "Combo")
      if (!is.null(cache)) assign(metadata_key, combo_info, envir = cache)
    }
    combo_info <- adjust_combo_column(combo_info)
    combo_info <- combo_info[!is.na(combo_info$Combo) & combo_info$Combo == combo, , drop = FALSE]
  }
  result <- normalize_series_history(
    prepared, hist_end_date = run_log$hist_end_date, recipe = recipe,
    combo_info = combo_info, stationary = stationary, box_cox = box_cox
  )
  result$date_type <- run_log$date_type
  result$seasonal_period <- run_log[["seasonal_period"]]
  if (!is.null(cache)) assign(cache_key, result, envir = cache)
  result
}

# Cache key of one series' prepared history in a selection cache: the run
# prefix and the series hash, as written by read_series_history().
series_history_cache_key <- function(run_info, combo) {
  paste(hash_data(run_info$project_name), hash_data(run_info$run_name), hash_data(combo), sep = "-")
}

# Warm a selection cache with many series' prepared histories before a loop
# that calls read_series_history() once per series. On mounted Spark storage
# each read mostly waits on the mount (see series_io_workers()), so a pool of
# R processes reads chunks of series and the results are cached under the same
# keys read_series_history() uses; elsewhere, or for fewer than 100 series,
# nothing happens and the loop reads in sequence as before. Each chunk shares
# one worker-side cache, so run-wide metadata is read once per chunk. Best
# effort: a series whose read fails is not cached, so the loop's own call
# raises the same error at the same point it always did; a pool that cannot
# start or loses a worker caches nothing, so the loop reads every series
# itself. Series already cached never start a pool.
#
# run_info: run info; combos: stored series names; run_log: one-row run log;
# cache: environment shared with the loop. Returns NULL invisibly; the only
# side effect is assignments into `cache`.
prefetch_series_histories <- function(run_info, combos, run_log, cache) {
  if (is.null(cache) || !length(combos)) return(invisible(NULL))
  combos <- unique(as.character(combos))
  cached <- vapply(combos, function(combo) {
    exists(series_history_cache_key(run_info, combo), envir = cache, inherits = FALSE)
  }, logical(1))
  combos <- combos[!cached]
  if (!length(combos)) return(invisible(NULL))
  cl <- tryCatch(series_io_pool(run_info, length(combos)), error = function(e) NULL)
  if (is.null(cl)) return(invisible(NULL))
  on.exit(series_io_close(cl), add = TRUE)
  chunk_size <- ceiling(length(combos) / (4L * max(1L, length(cl))))
  chunks <- unname(split(combos, ceiling(seq_along(combos) / chunk_size)))
  items <- lapply(chunks, function(chunk) list(run_info = run_info, combos = chunk, run_log = run_log))
  results <- tryCatch(series_io_apply(cl, items, read_series_history_chunk), error = function(e) list())
  for (result in results) {
    if (inherits(result, "error")) next
    for (key in names(result)) assign(key, result[[key]], envir = cache)
  }
  invisible(NULL)
}

# Worker task for prefetch_series_histories(): reads one chunk of series with
# a chunk-local cache and returns the successful results as a list named by
# cache key. Failed series are left out rather than raised.
read_series_history_chunk <- function(item) {
  cache <- new.env(parent = emptyenv())
  for (combo in item$combos) {
    tryCatch(read_series_history(item$run_info, combo, item$run_log, cache), error = function(e) NULL)
  }
  keys <- vapply(item$combos, function(combo) series_history_cache_key(item$run_info, combo), character(1))
  mget(keys[vapply(keys, exists, logical(1), envir = cache, inherits = FALSE)], envir = cache)
}

# Row indexes of `forecasts` for each of `combos`, in row order, as
# `forecasts$Combo == combo` would select them. One pass replaces a full-table
# scan per series. Returns NULL when Combo has missing values, whose `==`
# comparison selects rows differently; callers then keep the per-series scan.
forecast_rows_by_combo <- function(forecasts, combos) {
  combo_values <- as.character(forecasts$Combo)
  if (anyNA(combo_values)) return(NULL)
  levels <- unique(as.character(combos))
  stats::setNames(split(seq_len(nrow(forecasts)), factor(combo_values, levels = levels)), levels)
}

forecast_selection_keys <- function(context, run_type) {
  supplied <- context[[if (run_type == "Back_Test") "expected_backtests" else "expected_forecasts"]]
  if (!is.null(supplied)) return(supplied)
  splits <- context$train_test_split
  splits <- splits[splits$Run_Type == run_type, , drop = FALSE]
  dplyr::bind_rows(lapply(seq_len(nrow(splits)), function(split_index) {
    dates <- context$calendar[
      context$calendar > as.Date(splits$Train_End[split_index]) &
        context$calendar <= as.Date(splits$Test_End[split_index])
    ]
    data.frame(Train_Test_ID = rep(splits$Train_Test_ID[split_index], length(dates)), Date = dates)
  }))
}

forecast_keys_complete <- function(predictions, expected) {
  if (length(predictions$Date) != nrow(expected) || nrow(expected) == 0) return(FALSE)
  ids <- as.character(predictions$Train_Test_ID)
  dates <- as.Date(predictions$Date)
  if (anyNA(ids) || anyNA(dates)) return(FALSE)
  key_order <- order(ids, dates, method = "radix")
  ids <- ids[key_order]
  dates <- as.numeric(dates[key_order])
  if (any(utils::head(ids, -1) == utils::tail(ids, -1) & diff(dates) == 0)) return(FALSE)
  expected_ids <- as.character(expected$Train_Test_ID)
  expected_dates <- as.Date(expected$Date)
  expected_order <- order(expected_ids, expected_dates, method = "radix")
  identical(ids, expected_ids[expected_order]) &&
    identical(dates, as.numeric(expected_dates[expected_order]))
}

forecast_seasonal_period <- function(context) {
  configured <- context[["seasonal_period"]]
  if (!is.null(configured) && length(configured) && !all(is.na(configured))) {
    periods <- suppressWarnings(as.numeric(unlist(strsplit(as.character(configured), "---", fixed = TRUE))))
    periods <- periods[is.finite(periods) & periods > 1 & periods == floor(periods)]
    if (length(periods)) return(min(periods))
  }
  switch(context[["date_type"]] %||% "year",
    day = 7L, week = 52L, month = 12L, quarter = 4L, 1L
  )
}

finite_mad <- function(values) {
  values <- values[is.finite(values)]
  if (length(values)) stats::mad(values) else 0
}

# Estimate a robust same-phase drift and seasonal intercepts, not another model
# candidate. NULL means the history does not support a stable nonzero drift.
forecast_trend_fit <- function(values, period, horizon) {
  if (length(values) < max(8, 2 * period) || any(!is.finite(values))) return(NULL)
  slopes <- (values[-seq_len(period)] - utils::head(values, -period)) / period
  drift <- stats::median(slopes)
  slope_mad <- finite_mad(slopes)
  precision <- 64 * .Machine$double.eps * max(1, abs(values))
  if (!is.finite(drift) || abs(drift) <= max(2 * slope_mad, precision)) return(NULL)
  time <- seq_along(values) - length(values)
  phases <- ((time - 1) %% period) + 1
  intercepts <- vapply(seq_len(period), function(phase) {
    stats::median((values - drift * time)[phases == phase])
  }, numeric(1))
  projection <- drift * seq_len(horizon) + rep(intercepts, length.out = horizon)
  if (any(!is.finite(projection))) return(NULL)
  list(drift = drift, slope_mad = slope_mad,
    residual_mad = finite_mad(values - drift * time - intercepts[phases]),
    projection = projection, values = values)
}

# Admit a history-only additive/log reference only after two prefix holdouts
# beat the no-drift baseline. Unsupported or unrepresentable growth returns NULL
# so forecast_reference() retains its seasonal-naive/recent-median fallback.
forecast_trend_reference <- function(history, horizon, context, normalization, scale) {
  period <- forecast_seasonal_period(context)
  history_size <- nrow(history)
  if (history_size < max(12, 3 * period) || horizon < 1 ||
      normalization <= 0 || scale <= 0 || any(!is.finite(history$Target)) ||
      !"Date" %in% names(history)) return(NULL)
  if ("Observed" %in% names(history) &&
      any(is.na(history$Observed) | !history$Observed)) return(NULL)
  cadence <- switch(context[["date_type"]] %||% "year",
    day = "day", week = "week", month = "month", quarter = "3 months", year = "year")
  dates <- as.Date(history$Date)
  if (is.null(cadence) || anyNA(dates) ||
      !identical(dates, seq(dates[1], by = cadence, length.out = history_size))) return(NULL)
  block_size <- max(1L, floor(period / 2))
  origins <- history_size - c(2, 1) * block_size
  if (min(origins) < max(8, 2 * period)) return(NULL)
  values <- history$Target / normalization
  precision <- 64 * .Machine$double.eps
  baseline_errors <- vapply(origins, function(origin) {
    training <- values[seq_len(origin)]
    prediction <- if (period > 1) {
      rep(utils::tail(training, period), length.out = block_size)
    } else rep(stats::median(utils::tail(training, 4)), block_size)
    mean(abs(prediction - values[origin + seq_len(block_size)]))
  }, numeric(1))
  if (any(!is.finite(baseline_errors) | baseline_errors <= precision)) return(NULL)
  modes <- c("additive", if (all(values > sqrt(.Machine$double.eps) * scale)) "log")
  candidates <- lapply(modes, function(mode) {
    working <- if (mode == "log") log(history$Target) - log(normalization) else values
    fitted <- forecast_trend_fit(working, period, horizon)
    if (is.null(fitted)) return(NULL)
    errors <- vapply(origins, function(origin) {
      prefix <- forecast_trend_fit(working[seq_len(origin)], period, block_size)
      if (is.null(prefix) || sign(prefix$drift) != sign(fitted$drift)) return(Inf)
      prediction <- if (mode == "log") exp(prefix$projection) else prefix$projection
      if (any(!is.finite(prediction))) return(Inf)
      mean(abs(prediction - values[origin + seq_len(block_size)]))
    }, numeric(1))
    if (any(!is.finite(errors) | errors > 0.8 * baseline_errors)) return(NULL)
    fitted$mode <- mode
    fitted$validation_errors <- errors
    fitted
  })
  names(candidates) <- modes
  selected <- candidates[["additive"]]
  logarithmic <- candidates[["log"]]
  if (!is.null(logarithmic) && (is.null(selected) ||
      all(selected$validation_errors > precision &
        logarithmic$validation_errors <= 0.8 * selected$validation_errors))) {
    selected <- logarithmic
  }
  if (is.null(selected)) return(NULL)
  log_projection <- if (selected$mode == "log") {
    log(normalization) + selected$projection
  } else log(normalization) + log(abs(selected$projection))
  nonzero <- if (selected$mode == "log") rep(TRUE, horizon) else selected$projection != 0
  if (any(!is.finite(log_projection[nonzero])) ||
      any(log_projection[nonzero] > log(.Machine$double.xmax)) ||
      any(log_projection[nonzero] < log(.Machine$double.xmin) + log(.Machine$double.eps))) return(NULL)
  selected$log_magnitude_scale <- pmax(log(normalization) + log(scale), log_projection)
  noise_floor <- if (selected$mode == "log") log1p(0.05) else 0.05 * scale
  steps <- seq_len(horizon)
  selected$widths <- 6 * sqrt(steps * max(selected$residual_mad, noise_floor)^2 +
    (steps * selected$slope_mad)^2)
  selected$scale <- if (selected$mode == "log") {
    max(as.numeric(stats::quantile(abs(selected$values), 0.95)),
      finite_mad(selected$values), finite_mad(diff(selected$values)))
  } else scale
  selected
}

forecast_reference <- function(history, horizon, context) {
  period <- forecast_seasonal_period(context)
  window_size <- max(12, 3 * period, 2 * horizon)
  if (!is.null(context[["hist_end_date"]])) {
    history <- history[as.Date(history$Date) <= as.Date(context$hist_end_date), , drop = FALSE]
  }
  history <- history[order(history$Date), , drop = FALSE]
  window_history <- utils::tail(history, window_size)
  actuals <- window_history$Target
  if (!any(is.finite(actuals))) {
    stop("Forecast selection requires usable historical actuals in its reference window.", call. = FALSE)
  }
  normalization <- max(abs(actuals[is.finite(actuals)]))
  values <- if (normalization > 0) actuals / normalization else actuals
  finite_values <- values[is.finite(values)]
  scale <- max(as.numeric(stats::quantile(abs(finite_values), 0.95)), finite_mad(values), finite_mad(diff(values)))
  reference <- rep(stats::median(utils::tail(finite_values, min(length(finite_values), max(period, 4)))), horizon)
  differences <- diff(values)
  seasonal_available <- period > 1 && length(values) >= period && all(is.finite(utils::tail(values, period)))
  if (seasonal_available) {
    reference <- rep(utils::tail(values, period), length.out = horizon)
    if (length(values) > period) differences <- values[-seq_len(period)] - utils::head(values, -period)
  }
  trend <- forecast_trend_reference(window_history, horizon, context, normalization, scale)
  profile_values <- if (!is.null(trend) && trend$mode == "log") trend$values else values
  profile <- rep(0, period)
  strength <- NA_real_
  cycle_profiles <- NULL
  amplitude_tolerance <- NA_real_
  short_seasonality <- NULL
  cycles <- floor(length(values) / period)
  if (seasonal_available && cycles >= 2) {
    complete <- utils::tail(profile_values, cycles * period)
    if (all(is.finite(complete))) {
      time <- seq_along(complete)
      detrended <- stats::lm.fit(cbind(1, time), complete)$residuals
      phases <- rep(seq_len(period), cycles)
      profile <- vapply(seq_len(period), function(phase) stats::median(detrended[phases == phase]), numeric(1))
      profile <- profile - mean(profile)
      cycle_profiles <- matrix(detrended, nrow = cycles, byrow = TRUE)
      cycle_profiles <- sweep(cycle_profiles, 1, rowMeans(cycle_profiles), "-")
      cycle_amplitudes <- apply(cycle_profiles, 1, function(cycle) diff(range(cycle)))
      amplitude_tolerance <- max(3 * finite_mad(cycle_amplitudes), 0.05 * diff(range(profile)))
      variation <- stats::var(detrended)
      if (is.finite(variation) && variation > 0) {
        strength <- max(0, 1 - stats::var(detrended - profile[phases]) / variation)
      }
      if (is.finite(strength) && strength >= 0.6 && period >= 3 && horizon >= 3 && horizon < period) {
        observed_phases <- seq_len(horizon)
        observed_profile <- profile[observed_phases]
        observed_amplitude <- diff(range(observed_profile))
        observed_cycles <- cycle_profiles[, observed_phases, drop = FALSE]
        phase_residuals <- sweep(observed_cycles, 2, observed_profile, "-")
        phase_noise <- max(3 * finite_mad(as.numeric(phase_residuals)), 0.05 * diff(range(profile)))
        if (observed_amplitude > phase_noise) {
          observed_amplitudes <- apply(observed_cycles, 1, function(cycle) diff(range(cycle)))
          short_seasonality <- list(
            profile = observed_profile - mean(observed_profile),
            trend = stats::median(diff(complete - profile[phases])),
            phase_noise = phase_noise,
            amplitude_tolerance = max(3 * finite_mad(observed_amplitudes), 0.05 * observed_amplitude)
          )
        }
      }
    }
  }
  list(
    normalization = normalization, scale = scale, values = values,
    reference = reference, width = max(finite_mad(differences), 0.05 * scale),
    period = period, profile = profile, seasonal_strength = strength,
    seasonal_available = seasonal_available, cycle_profiles = cycle_profiles,
    amplitude_tolerance = amplitude_tolerance, short_seasonality = short_seasonality,
    trend = trend
  )
}

forecast_path_risk <- function(forecasts, reference) {
  reasons <- character()
  components <- c(level = NA_real_, trend = NA_real_, seasonality = NA_real_)
  seasonal_fidelity <- NA_real_
  if (!length(forecasts) || any(!is.finite(forecasts))) {
    return(list(risk = 0, reasons = reasons, components = components, seasonal_fidelity = seasonal_fidelity))
  }
  if (reference$normalization == 0) {
    if (any(forecasts != 0)) {
      components["level"] <- 1
      reasons <- "unsupported_level"
    } else {
      components["level"] <- 0
    }
  } else {
    trend <- reference$trend
    logarithmic <- !is.null(trend) && identical(trend$mode, "log")
    if (logarithmic && any(forecasts <= 0)) {
      components["level"] <- 1
      return(list(risk = 1, reasons = "level_deviation", components = components,
        seasonal_fidelity = seasonal_fidelity))
    }
    path <- if (logarithmic) log(forecasts) - log(reference$normalization) else forecasts / reference$normalization
    widths <- if (is.null(trend)) 6 * reference$width * sqrt(seq_along(path)) else trend$widths
    expected <- if (is.null(trend)) reference$reference else trend$projection
    level_deviation <- abs(path - expected)
    level_ratios <- level_deviation / widths
    level_ratios[widths == 0 & level_deviation == 0] <- 0
    components["level"] <- max(0, max(level_ratios) - 1)
    if (components["level"] > 0) reasons <- c(reasons, "level_deviation")
    values <- if (logarithmic) trend$values else reference$values
    working_scale <- if (logarithmic) trend$scale else reference$scale
    period <- reference$period
    strong_seasonality <- is.finite(reference$seasonal_strength) && reference$seasonal_strength >= 0.6
    if (strong_seasonality) {
      phases <- ((seq_along(values) - length(values) - 1) %% period) + 1
      values <- values - reference$profile[phases]
      adjusted <- path - rep(reference$profile, length.out = length(path))
    } else {
      adjusted <- path
    }
    span <- min(length(path), length(values))
    if (span >= 4 && all(is.finite(values))) {
      changes <- diff(values)
      slopes <- if (span %% 2 == 0) {
        stats::runmed(changes, k = span - 1, endrule = "constant")[
          seq.int(span / 2, length.out = length(values) - span + 1)
        ]
      } else {
        vapply(seq_len(length(values) - span + 1), function(start) {
          stats::median(changes[seq.int(start, length.out = span - 1)])
        }, numeric(1))
      }
      slope_scale <- max(finite_mad(slopes), 0.05 * working_scale / span)
      trend_deviation <- abs(stats::median(diff(adjusted)) - stats::median(slopes))
      trend_ratio <- if (slope_scale == 0 && trend_deviation == 0) 0 else trend_deviation / (6 * slope_scale)
      components["trend"] <- max(0, trend_ratio - 1)
      if (components["trend"] > 0) reasons <- c(reasons, "trend_deviation")
    }
    if (strong_seasonality && length(path) >= period && period >= 3) {
      time <- seq_along(path)
      detrended <- stats::lm.fit(cbind(1, time), path)$residuals
      phases <- rep(seq_len(period), length.out = length(path))
      future_profile <- vapply(seq_len(period), function(phase) stats::median(detrended[phases == phase]), numeric(1))
      historical_amplitude <- diff(range(reference$profile))
      future_amplitude <- diff(range(future_profile))
      if (historical_amplitude > 0) {
        amplitude_tolerance <- reference$amplitude_tolerance %||% NA_real_
        if (is.finite(amplitude_tolerance)) {
          seasonal_fidelity <- min(.Machine$double.xmax,
            max(0, (abs(future_amplitude - historical_amplitude) - amplitude_tolerance) / historical_amplitude))
        }
        ratio <- future_amplitude / historical_amplitude
        amplitude_risk <- if (ratio == 0) 100 else max(0, ratio / 3 - 1, 1 / (3 * ratio) - 1)
        phase_correlation <- if (stats::sd(future_profile) > 0) stats::cor(reference$profile, future_profile) else NA_real_
        phase_risk <- if (is.finite(phase_correlation)) max(0, -phase_correlation) else 0
        components["seasonality"] <- max(amplitude_risk, phase_risk)
        if (amplitude_risk > 0) reasons <- c(reasons, "seasonal_amplitude")
        if (phase_risk > 0) reasons <- c(reasons, "seasonal_phase")
      }
    } else if (strong_seasonality && !is.null(reference$short_seasonality) &&
               length(path) == length(reference$short_seasonality$profile)) {
      short_reference <- reference$short_seasonality
      future_profile <- path - short_reference$trend * seq_along(path)
      future_profile <- future_profile - mean(future_profile)
      historical_amplitude <- diff(range(short_reference$profile))
      future_amplitude <- diff(range(future_profile))
      seasonal_fidelity <- min(.Machine$double.xmax,
        max(0, (abs(future_amplitude - historical_amplitude) - short_reference$amplitude_tolerance) /
          historical_amplitude))
      if (future_amplitude > short_reference$phase_noise) {
        phase_correlation <- stats::cor(short_reference$profile, future_profile)
        if (is.finite(phase_correlation)) {
          components["seasonality"] <- max(0, -phase_correlation)
          if (components["seasonality"] > 0) reasons <- c(reasons, "seasonal_phase")
        }
      }
    }
  }
  components[is.infinite(components)] <- .Machine$double.xmax
  list(risk = max(c(0, components), na.rm = TRUE), reasons = reasons, components = components,
    seasonal_fidelity = seasonal_fidelity)
}

# All candidates share the same expected split/date keys and history-only
# reference. Future Target placeholders must never become evaluation evidence.
prepare_forecast_evaluation <- function(history, context) {
  history$Date <- as.Date(history$Date)
  cutoff <- as.Date(context$hist_end_date)
  history <- history[history$Date <= cutoff, , drop = FALSE]
  history <- history[order(history$Date), , drop = FALSE]
  if (anyNA(history$Date) || anyDuplicated(history$Date) || !any(is.finite(history$Target))) {
    stop("Forecast selection requires unique dated historical actuals.", call. = FALSE)
  }
  expected_backtests <- forecast_selection_keys(context, "Back_Test")
  expected_forecasts <- forecast_selection_keys(context, "Future_Forecast")
  list(history = history, expected_backtests = expected_backtests,
    expected_forecasts = expected_forecasts,
    reference = forecast_reference(history, nrow(expected_forecasts), context))
}

# Match original actuals by date without collapsing overlapping backtest splits.
# Preserve the zero-to-0.1 and pointwise four-decimal conventions used by Finn.
forecast_backtest_accuracy <- function(history, backtest) {
  actuals <- history$Target[match(as.Date(backtest$Date), as.Date(history$Date))]
  target <- ifelse(actuals == 0, 0.1, actuals)
  valid_target <- is.finite(target)
  weighted_mape <- NA_real_
  log_weight <- NA_real_
  if (all(is.finite(backtest$Forecast)) && any(valid_target)) {
    target <- target[valid_target]
    errors <- round(abs((backtest$Forecast[valid_target] - target) / abs(target)), 4)
    weights <- abs(target) / max(abs(target))
    weighted_mape <- sum(errors * (weights / sum(weights)))
    log_weight <- log(max(abs(target))) + log(sum(weights))
  }
  list(WMAPE = weighted_mape, Log_Weight = log_weight)
}

# Hard failures control Eligible; soft path concerns only affect ranking.
# Log_Weight carries backtest target mass for stable aggregation across series.
# An explicitly enabled final-selection fallback also scores usable extreme
# paths, retaining strict eligibility and reasons. Nothing here is persisted.
evaluate_forecast_candidates <- function(history, backtests, forecasts, context) {
  evaluation <- context$forecast_evaluation %||% prepare_forecast_evaluation(history, context)
  history <- evaluation$history
  expected_backtests <- evaluation$expected_backtests
  expected_forecasts <- evaluation$expected_forecasts
  candidate_ids <- context$candidate_ids
  if (is.null(candidate_ids)) candidate_ids <- unique(c(backtests$Model_ID, forecasts$Model_ID))
  candidate_ids <- sort(unique(as.character(candidate_ids)), method = "radix")
  if (length(candidate_ids) == 0L) {
    stop("Forecast selection requires at least one candidate.", call. = FALSE)
  }
  if (anyNA(candidate_ids) || any(!nzchar(candidate_ids))) stop("Candidate identities must be nonmissing.", call. = FALSE)
  reference <- evaluation$reference
  rankings <- lapply(candidate_ids, function(candidate_id) {
    backtest_indices <- which(backtests$Model_ID == candidate_id)
    future_indices <- which(forecasts$Model_ID == candidate_id)
    future_indices <- future_indices[order(forecasts$Date[future_indices])]
    backtest <- list(Train_Test_ID = backtests$Train_Test_ID[backtest_indices],
      Date = backtests$Date[backtest_indices], Forecast = backtests$Forecast[backtest_indices])
    future <- list(Train_Test_ID = forecasts$Train_Test_ID[future_indices],
      Date = forecasts$Date[future_indices], Forecast = forecasts$Forecast[future_indices])
    reasons <- character()
    if (!forecast_keys_complete(backtest, expected_backtests)) reasons <- c(reasons, "incomplete_backtests")
    if (!forecast_keys_complete(future, expected_forecasts)) reasons <- c(reasons, "incomplete_forecast")
    predictions <- c(backtest$Forecast, future$Forecast)
    if (any(!is.finite(predictions))) reasons <- c(reasons, "nonfinite_forecast")
    if (reference$normalization > 0 && reference$scale > 0) {
      extreme_backtest <- any(abs(backtest$Forecast / reference$normalization) / reference$scale > 100, na.rm = TRUE)
      trend <- reference$trend
      if (is.null(trend) || length(future$Forecast) != length(trend$log_magnitude_scale)) {
        extreme_future <- any(abs(future$Forecast / reference$normalization) / reference$scale > 100, na.rm = TRUE)
      } else {
        log_forecast <- log(abs(future$Forecast))
        precision <- 8 * .Machine$double.eps * pmax(1, abs(log_forecast), abs(trend$log_magnitude_scale))
        extreme_future <- any(log_forecast - trend$log_magnitude_scale > log(100) + precision, na.rm = TRUE)
      }
      if (extreme_backtest || extreme_future) reasons <- c(reasons, "catastrophic_magnitude")
    }
    accuracy <- forecast_backtest_accuracy(history, backtest)
    if (!is.finite(accuracy$WMAPE)) reasons <- c(reasons, "unavailable_accuracy")
    fallback_path <- isTRUE(context$allow_plausibility_fallback) &&
      all(reasons %in% "catastrophic_magnitude")
    risk <- forecast_path_risk(if (length(reasons) == 0 || fallback_path) future$Forecast else numeric(), reference)
    if (fallback_path && "catastrophic_magnitude" %in% reasons) {
      future_scale <- if (is.null(reference$trend)) {
        log(reference$normalization) + log(reference$scale)
      } else reference$trend$log_magnitude_scale
      excess <- max(c(log(abs(backtest$Forecast)) - log(reference$normalization) -
        log(reference$scale), log(abs(future$Forecast)) - future_scale)) - log(100)
      risk$components["magnitude"] <- max(0, expm1(min(excess, log(.Machine$double.xmax))))
      risk$risk <- max(risk$risk, risk$components["magnitude"])
    }
    tibble::new_tibble(list(
      Model_ID = candidate_id, Eligible = length(reasons) == 0,
      WMAPE = accuracy$WMAPE, Log_Weight = accuracy$Log_Weight, Risk = risk$risk,
      Violations = length(risk$reasons), Reasons = list(c(reasons, risk$reasons)),
      Checks = list(risk$components), Seasonal_Fidelity = risk$seasonal_fidelity
    ), nrow = 1L)
  })
  if (length(rankings) == 1) rankings[[1]] else dplyr::bind_rows(rankings)
}

order_forecast_candidates <- function(rankings) {
  indices <- order(!rankings$Eligible, rankings$Risk, rankings$Violations,
    rankings$WMAPE, rankings$Model_ID, method = "radix", na.last = TRUE)
  if (length(indices) < 2L || !"Seasonal_Fidelity" %in% names(rankings)) return(indices)
  ordered <- rankings[indices, , drop = FALSE]
  same_tier <- utils::head(ordered$Eligible, -1) == utils::tail(ordered$Eligible, -1) &
    utils::head(ordered$Risk, -1) == utils::tail(ordered$Risk, -1) &
    utils::head(ordered$Violations, -1) == utils::tail(ordered$Violations, -1)
  same_tier[is.na(same_tier)] <- FALSE
  groups <- split(seq_along(indices), cumsum(c(TRUE, !same_tier)))
  for (positions in groups) {
    fidelity <- ordered$Seasonal_Fidelity[positions]
    # Compare fidelity only with equal evidence in the whole risk/concern tier.
    # An unassessed seasonal check is NA, not a perfect zero-distortion score.
    if (all(is.finite(fidelity) & fidelity >= 0)) {
      indices[positions] <- indices[positions][order(fidelity, ordered$WMAPE[positions],
        ordered$Model_ID[positions], method = "radix", na.last = TRUE)]
    }
  }
  indices
}

# Identify deliverable fallback rows from existing reasons and accuracy.
# Only known plausibility failures may be relaxed; new structural reasons
# remain disqualifying by default. This never changes strict Eligible flags.
forecast_fallback_candidates <- function(rankings) {
  plausible <- c("catastrophic_magnitude", "unsupported_level", "level_deviation",
    "trend_deviation", "seasonal_amplitude", "seasonal_phase")
  is.finite(rankings$WMAPE) & vapply(seq_len(nrow(rankings)), function(index) {
    reasons <- rankings$Reasons[[index]]
    (isTRUE(rankings$Eligible[index]) || length(reasons) > 0L) &&
      !anyNA(reasons) && all(reasons %in% plausible)
  }, logical(1))
}

# Rank normally first. Explicit fallback may select a structurally usable path
# by issue count, severity, accuracy, then stable ID, without an accuracy window.
# require_clean_selection is only for fresh defaults' stricter acceptance gate.
# When strict ranking already found an eligible selection, the fallback only
# reconsiders eligible rows: a candidate that failed a hard check (for example
# a catastrophic back-test magnitude with a clean future, whose one reason and
# near-zero future risk would otherwise outrank an accurate eligible model with
# one soft concern) enters the pool only when nothing is eligible.
# fallback_id is transient evidence, never an artifact column or quality waiver.
rank_forecast_candidates <- function(rankings, allow_plausibility_fallback = FALSE,
                                      require_clean_selection = FALSE) {
  if (nrow(rankings) == 1 && !allow_plausibility_fallback) {
    selected_id <- if (isTRUE(rankings$Eligible[1]) && is.finite(rankings$WMAPE[1])) {
      rankings$Model_ID[1]
    } else NA_character_
    return(list(selected_id = selected_id, rankings = rankings))
  }
  eligible <- rankings[rankings$Eligible, , drop = FALSE]
  selected_id <- NA_character_
  if (nrow(eligible) > 0) {
    best_accuracy <- min(eligible$WMAPE)
    # WMAPE is a fraction: allow 0.5 percentage points or 5% relative, whichever
    # is larger. This is not the Agent's separate 10% iteration-context rule.
    ceiling <- best_accuracy + max(0.005, 0.05 * best_accuracy)
    tolerance <- 8 * .Machine$double.eps * max(1, abs(ceiling))
    shortlist <- eligible[eligible$WMAPE <= ceiling + tolerance, , drop = FALSE]
    shortlist <- shortlist[order_forecast_candidates(shortlist), , drop = FALSE]
    selected_id <- shortlist$Model_ID[1]
  }
  # Keep all candidates for diagnostics. Consumers must use selected_id, not
  # rankings[1, ], because this full ordering is not restricted to the shortlist.
  rankings <- rankings[order_forecast_candidates(rankings), , drop = FALSE]
  result <- list(selected_id = selected_id, rankings = rankings)
  chosen <- match(selected_id, rankings$Model_ID)
  if (allow_plausibility_fallback && (is.na(selected_id) ||
      (require_clean_selection && !isTRUE(rankings$Violations[chosen] == 0)))) {
    pool <- forecast_fallback_candidates(rankings)
    if (!is.na(selected_id)) pool <- pool & rankings$Eligible %in% TRUE
    candidates <- rankings[pool, , drop = FALSE]
    if (nrow(candidates)) {
      issues <- vapply(candidates$Reasons, function(reasons) length(unique(reasons)), integer(1))
      winner <- order(issues, candidates$Risk, candidates$WMAPE, candidates$Model_ID,
        method = "radix", na.last = TRUE)[1]
      result$selected_id <- candidates$Model_ID[winner]
      result$fallback_id <- result$selected_id
    }
  }
  result
}

# Evaluate and rank one pool; context opts final/default selection into fallback.
# Update and ensemble-training callers retain strict selection by default.
select_forecast_candidate <- function(history, backtests, forecasts, context) {
  rank_forecast_candidates(evaluate_forecast_candidates(history, backtests, forecasts, context),
    allow_plausibility_fallback = isTRUE(context$allow_plausibility_fallback),
    require_clean_selection = isTRUE(context$require_clean_selection))
}

# Storage-free adapter: split one series' existing predictions by run type and
# require exactly one ranking row per requested ID from the internal selector.
# Policy arguments opt finalization into a usable fallback and fresh defaults
# into clean-selection preference; strict callers cannot inherit those options.
select_series_forecasts <- function(predictions, series_data, splits,
                                    candidate_ids = unique(predictions$Model_ID),
                                    selector = select_forecast_candidate,
                                    allow_plausibility_fallback = FALSE,
                                    require_clean_selection = FALSE) {
  context <- series_data
  context$train_test_split <- splits
  context$candidate_ids <- candidate_ids
  context$allow_plausibility_fallback <- allow_plausibility_fallback
  context$require_clean_selection <- require_clean_selection
  backtest_ids <- splits$Train_Test_ID[splits$Run_Type == "Back_Test"]
  future_ids <- splits$Train_Test_ID[splits$Run_Type == "Future_Forecast"]
  predictions$Date <- as.Date(predictions$Date)
  result <- selector(
    series_data$history,
    predictions[predictions$Train_Test_ID %in% backtest_ids, , drop = FALSE],
    predictions[predictions$Train_Test_ID %in% future_ids, , drop = FALSE],
    context
  )
  validate_forecast_selection(result, candidate_ids, allow_plausibility_fallback)
}

screen_ensemble_inputs <- function(predictions, series_data, splits) {
  selection <- select_series_forecasts(predictions, series_data, splits)
  valid_ids <- selection$rankings$Model_ID[selection$rankings$Eligible]
  predictions <- predictions[predictions$Model_ID %in% valid_ids, , drop = FALSE]
  expected <- unique(predictions[, c("Train_Test_ID", "Date"), drop = FALSE])
  valid_ids <- valid_ids[vapply(valid_ids, function(model_id) {
    rows <- predictions[predictions$Model_ID == model_id, , drop = FALSE]
    all(is.finite(rows$Forecast)) && forecast_keys_complete(rows, expected)
  }, logical(1))]
  predictions[predictions$Model_ID %in% valid_ids, , drop = FALSE]
}

# Validate selector identity/shape and enforce strict eligibility unless the
# caller explicitly permits a checked, structurally usable fallback selection.
validate_forecast_selection <- function(selection, candidate_ids, allow_plausibility_fallback = FALSE) {
  if (!is.list(selection) || length(selection$selected_id) != 1 ||
      !is.data.frame(selection$rankings) ||
      !all(c("Model_ID", "Eligible", "WMAPE", "Risk", "Violations", "Reasons") %in% names(selection$rankings)) ||
      anyDuplicated(selection$rankings$Model_ID) ||
      anyNA(selection$rankings$Eligible) ||
      !setequal(selection$rankings$Model_ID, candidate_ids) ||
      (!is.na(selection$selected_id) && !selection$selected_id %in% candidate_ids)) {
    stop("The forecast selector returned an invalid selection contract.", call. = FALSE)
  }
  if (!is.na(selection$selected_id) &&
      !isTRUE(selection$rankings$Eligible[match(selection$selected_id, selection$rankings$Model_ID)]) &&
      !(allow_plausibility_fallback && usable_forecast_selection(selection))) {
    stop("The forecast selector selected an ineligible candidate.", call. = FALSE)
  }
  selection
}

# Recognize an ordinary selected result or an explicitly authorized in-memory
# fallback. Retain strict failure evidence instead of changing Eligible to TRUE.
usable_forecast_selection <- function(selection) {
  if (is.null(selection) || length(selection$selected_id) != 1L || is.na(selection$selected_id)) return(FALSE)
  chosen <- selection$rankings[selection$rankings$Model_ID == selection$selected_id, , drop = FALSE]
  nrow(chosen) == 1L && is.finite(chosen$WMAPE) &&
    (isTRUE(chosen$Eligible) || (identical(selection$fallback_id, selection$selected_id) &&
      isTRUE(forecast_fallback_candidates(chosen))))
}

# Emit a catchable warning only for an actual fallback, outside selection workers.
# The selected model and original reasons are kept in the condition, not on disk.
warn_forecast_fallback <- function(selection, combo) {
  if (is.null(selection$fallback_id)) return(invisible(NULL))
  row <- selection$rankings[selection$rankings$Model_ID == selection$fallback_id, , drop = FALSE]
  concerns <- if (length(row$Reasons[[1]])) paste(row$Reasons[[1]], collapse = ", ") else
    "none (selected outside the normal accuracy shortlist)"
  rlang::warn(paste0("Selected forecast fallback '", selection$fallback_id, "' for series '",
    combo, "'; selection concerns: ", concerns,
    ". Review this forecast before use."),
    class = "finnts_forecast_selection_fallback", combo = combo, model_id = selection$fallback_id)
}

# Carry only fallback warning conditions across worker boundaries in memory.
# Other warnings/errors retain their normal handling; callers re-emit captured
# conditions on the coordinator and never pass this envelope to artifact writers.
capture_forecast_warnings <- function(expr) {
  warnings <- list()
  value <- withCallingHandlers(expr, finnts_forecast_selection_fallback = function(condition) {
    warnings[[length(warnings) + 1L]] <<- condition
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = warnings)
}
abort_forecast_selection <- function(combo, selection) {
  rlang::abort(
    paste0("No acceptable forecast candidate for series '", combo, "': ",
           paste(unique(unlist(selection$rankings$Reasons)), collapse = ", "), "."),
    class = "finnts_forecast_selection_rejected", combo = combo, selection = selection
  )
}

selection_worker_result <- function(combo, selection = NULL, reused = FALSE) {
  result <- data.frame(Combo = combo, stringsAsFactors = FALSE)
  result$Selection <- list(selection)
  result$Reused <- reused
  result
}

rejected_agent_selection <- function(combos, reason) {
  selections <- stats::setNames(lapply(combos, function(combo) {
    list(selected_id = NA_character_, rankings = tibble::tibble(
      Model_ID = "Rejected", Eligible = FALSE, WMAPE = NA_real_, Risk = 0,
      Violations = 0L, Reasons = list(reason)
    ))
  }), combos)
  list(selections = selections, rejected_combos = combos, unpublished = TRUE)
}

write_rejected_forecasts <- function(tables, run_info, combo, splits, date_type, weekly_to_daily) {
  for (suffix in names(tables)) {
    rows <- tables[[suffix]]
    if (is.null(rows) || nrow(rows) == 0) next
    rows$Best_Model <- "No"
    rows <- convert_weekly_to_daily(create_prediction_intervals(rows, splits), date_type, weekly_to_daily)
    write_data(rows, combo = combo, run_info = run_info, output_type = "data", folder = "forecasts", suffix = suffix)
  }
}

native_forecast_rows <- function(rows, date_type) {
  if (identical(date_type, "week") && "Date_Day" %in% names(rows)) {
    invalid <- !is.finite(rows$Forecast)
    if (any(invalid)) {
      groups <- dplyr::group_indices(dplyr::group_by(rows, Combo, Model_ID, Train_Test_ID, Date))
      invalid_values <- vapply(split(rows$Forecast[invalid], groups[invalid]), sum, numeric(1))
      matched <- match(groups, names(invalid_values))
      affected <- !is.na(matched)
      rows$Forecast[affected] <- invalid_values[matched[affected]]
    }
    rows <- rows[!duplicated(rows[, c("Combo", "Model_ID", "Train_Test_ID", "Date")]), , drop = FALSE]
    rows$Forecast <- rows$Forecast * 7
    rows$Target <- rows$Target * 7
    rows$Date_Day <- NULL
  }
  rows
}

# Read exact candidate artifacts for the requested series, at native cadence.
# By default absent/empty candidates error. With allow_missing, only a wholly
# absent unreconciled artifact set returns NULL; existing empty average tables,
# partial sets and storage failures are never reclassified as absent.
read_candidate_forecasts <- function(run_info, combos, run_log = NULL, cache = NULL,
                                     reconciled = TRUE, allow_missing = FALSE) {
  if (is.null(run_log)) run_log <- read_selection_file(run_info, "logs", cache = cache)
  if (reconciled && !identical(run_log$forecast_approach, "bottoms_up")) {
    rows <- read_selection_file(run_info, "forecasts", "-reconciled", "Best-Model", cache = cache)
    rows <- rows[rows$Combo %in% combos, , drop = FALSE]
  } else {
    suffixes <- c(
      if (isTRUE(as.logical(run_log$run_local_models))) "-single_models",
      if (isTRUE(as.logical(run_log$run_global_models))) "-global_models",
      if (isTRUE(as.logical(run_log$run_ensemble_models))) "-ensemble_models",
      if (isTRUE(as.logical(run_log[["average_models"]])) || allow_missing) "-average_models"
    )
    artifacts <- lapply(combos, function(combo) {
      lapply(suffixes, function(suffix) {
        read_selection_file(run_info, "forecasts", suffix, combo, optional = TRUE,
          cache = cache, missing_null = TRUE)
      })
    })
    if (allow_missing && all(vapply(artifacts, function(tables) {
      all(vapply(tables, is.null, logical(1)))
    }, logical(1)))) return(NULL)
    rows <- dplyr::bind_rows(lapply(artifacts, dplyr::bind_rows))
  }
  if (nrow(rows) == 0) stop("No candidate forecasts were found in the exact run artifacts.", call. = FALSE)
  rows$Date <- as.Date(rows$Date)
  native_forecast_rows(rows, run_log$date_type)
}

# Read one exact per-series prediction artifact, retaining text CSV identities.
# Missing local files return NULL; empty content and provider errors propagate.
read_final_predictions <- function(run_info, combo_hash, suffix) {
  filename <- paste0(hash_data(run_info$project_name), "-", hash_data(run_info$run_name),
    "-", combo_hash, suffix, ".", run_info$data_output)
  path <- fs::path(run_info$path, "forecasts", filename)
  if (is.null(run_info$storage_object) && !file.exists(path)) return(NULL)
  rows <- read_exact_artifact(run_info, file_list = path, return_type = "df",
    character_columns = c("Combo", "Combo_ID", "Model_ID"))
  if (!is.data.frame(rows) || !nrow(rows)) {
    stop("The model prediction artifact is empty or unreadable: ", filename, call. = FALSE)
  }
  rows
}

# Restart contract: reuse one complete saved winner, including the exact mean
# of its original components when it is an average. NULL requests reconstruction
# from existing predictions; missing average components require artifact repair.
# This validates content and accuracy, not a fresh future-plausibility decision.
completed_forecast_selection <- function(predictions, series, splits) {
  required <- c("Best_Model", "Model_ID", "Train_Test_ID", "Date", "Forecast",
    "lo_80", "lo_95", "hi_80", "hi_95")
  if (!is.data.frame(predictions) || !nrow(predictions) || !all(required %in% names(predictions)) ||
      anyNA(predictions$Best_Model) || any(!predictions$Best_Model %in% c("Yes", "No"))) {
    return(NULL)
  }
  selection <- selected_forecast_accuracy(predictions, series, splits)
  if (is.na(selection$selected_id)) return(NULL)
  components <- strsplit(selection$selected_id, "_", fixed = TRUE)[[1]]
  if (length(components) > 1) {
    missing <- setdiff(components, unique(predictions$Model_ID))
    if (length(missing)) {
      stop("Saved average component predictions are missing: ", paste(missing, collapse = ", "),
        ". Restore the original model outputs before retrying.", call. = FALSE)
    }
    for (component in components) {
      rows <- predictions[predictions$Model_ID == component, , drop = FALSE]
      rows$Best_Model <- "Yes"
      if (is.na(selected_forecast_accuracy(rows, series, splits)$selected_id)) return(NULL)
    }
    required_ids <- splits$Train_Test_ID[splits$Run_Type %in% c("Back_Test", "Future_Forecast")]
    average <- predictions[predictions$Model_ID %in% components & predictions$Train_Test_ID %in% required_ids, ] %>%
      dplyr::group_by(Train_Test_ID, Date) %>%
      dplyr::summarise(Forecast = mean(Forecast), .groups = "drop") %>%
      dplyr::arrange(Train_Test_ID, Date)
    saved <- predictions[predictions$Model_ID == selection$selected_id & predictions$Train_Test_ID %in% required_ids, ] %>%
      dplyr::arrange(Train_Test_ID, Date)
    if (!isTRUE(all.equal(average$Forecast, saved$Forecast, check.attributes = FALSE))) return(NULL)
  }
  selection
}

unfinalized_forecast_rows <- function(rows, date_type) {
  if (is.null(rows) || !nrow(rows)) return(NULL)
  rows <- native_forecast_rows(rows, date_type)
  rows[, setdiff(names(rows), c("Best_Model", "lo_80", "lo_95", "hi_80", "hi_95", "Run_Type")), drop = FALSE]
}

# Bookkeeping for an already selected path: validate identity/coverage/finite
# values and compute backtest accuracy. Quality fields stay NA because they were
# not reassessed; reconciled backtest reporting may omit the future-key check.
selected_forecast_accuracy <- function(predictions, series, splits, require_forecast = TRUE) {
  series$train_test_split <- splits
  selected <- if ("Best_Model" %in% names(predictions)) {
    predictions[!is.na(predictions$Best_Model) & predictions$Best_Model == "Yes", , drop = FALSE]
  } else predictions[0, , drop = FALSE]
  selected_ids <- unique(as.character(selected$Model_ID))
  backtest <- selected[selected$Train_Test_ID %in% splits$Train_Test_ID[splits$Run_Type == "Back_Test"], , drop = FALSE]
  future <- selected[selected$Train_Test_ID %in% splits$Train_Test_ID[splits$Run_Type == "Future_Forecast"], , drop = FALSE]
  reasons <- character()
  if (length(selected_ids) != 1 || anyNA(selected_ids) || any(!nzchar(selected_ids))) {
    reasons <- c(reasons, "missing_or_ambiguous_winner")
  }
  if (!forecast_keys_complete(backtest, forecast_selection_keys(series, "Back_Test"))) {
    reasons <- c(reasons, "incomplete_backtests")
  }
  if (require_forecast && !forecast_keys_complete(future, forecast_selection_keys(series, "Future_Forecast"))) {
    reasons <- c(reasons, "incomplete_forecast")
  }
  if (any(!is.finite(backtest$Forecast)) || (require_forecast && any(!is.finite(future$Forecast)))) {
    reasons <- c(reasons, "nonfinite_forecast")
  }
  accuracy <- forecast_backtest_accuracy(series$history, backtest)
  if (!is.finite(accuracy$WMAPE)) reasons <- c(reasons, "unavailable_accuracy")
  model_id <- if (length(selected_ids) == 1 && !anyNA(selected_ids)) selected_ids else "Unselected"
  rankings <- tibble::tibble(Model_ID = model_id, Eligible = length(reasons) == 0,
    WMAPE = accuracy$WMAPE, Log_Weight = accuracy$Log_Weight,
    Risk = NA_real_, Violations = NA_integer_, Reasons = list(reasons),
    Checks = list(numeric()), Seasonal_Fidelity = NA_real_)
  list(selected_id = if (rankings$Eligible) model_id else NA_character_, rankings = rankings)
}

# Assess exact saved output without fitting or writes. Strict quality remains
# the default; fresh-default recovery may explicitly permit a usable fallback.
assess_agent_run <- function(run_info, run_log, combos, cache = new.env(parent = emptyenv()),
                             check_quality = FALSE, allow_plausibility_fallback = FALSE) {
  hierarchical <- !identical(run_log$forecast_approach, "bottoms_up")
  splits <- read_selection_file(run_info, "prep_models", "-train_test_split", cache = cache)
  if (hierarchical && !check_quality) {
    rows <- read_candidate_forecasts(run_info, combos, run_log, cache)
    result <- hierarchical_selection_result(run_info, run_log, list(), rows, splits, combos, cache)
    result$run_info <- run_info
    result$run_log <- run_log
    result$forecasts <- rows
    return(result)
  }
  source_combos <- if (hierarchical) read_selection_hierarchy(run_info, cache)$hts_combos else combos
  rows <- read_candidate_forecasts(run_info, source_combos, run_log, cache, reconciled = !hierarchical)
  selections <- stats::setNames(lapply(source_combos, function(combo) {
    series <- read_series_history(run_info, combo, run_log, cache)
    predictions <- rows[rows$Combo == combo, , drop = FALSE]
    if (!check_quality) return(selected_forecast_accuracy(predictions, series, splits))
    selected <- if ("Best_Model" %in% names(predictions)) predictions[!is.na(predictions$Best_Model) & predictions$Best_Model == "Yes", , drop = FALSE] else predictions[0, ]
    selection <- select_series_forecasts(
      if (nrow(selected)) selected else predictions, series, splits,
      allow_plausibility_fallback = allow_plausibility_fallback,
      require_clean_selection = check_quality
    )
    if (nrow(selected) == 0) {
      selection$selected_id <- NA_character_
      selection$fallback_id <- NULL
    }
    selection
  }), source_combos)
  result <- list(selections = selections, source_selections = NULL, rejected_combos = character())
  if (hierarchical) {
    rows <- read_candidate_forecasts(run_info, combos, run_log, cache)
    result <- hierarchical_selection_result(run_info, run_log, selections, rows, splits, combos, cache)
  }
  result$run_info <- run_info
  result$run_log <- run_log
  result$forecasts <- rows
  result
}

# Keep pre-reconciliation source quality separate from delivered bottom-level
# backtest accuracy. Never score reconciled future shapes or choose new models.
# Bottom-series histories are read into `cache` first, on a series I/O pool on
# mounted storage (prefetch_series_histories()), then reused by the loop.
hierarchical_selection_result <- function(run_info, run_log, source_selections, forecasts, splits,
                                          combos = NULL, cache = new.env(parent = emptyenv())) {
  hierarchy <- read_selection_hierarchy(run_info, cache)
  if (is.null(combos)) combos <- hierarchy$original_combos
  stored_combos <- utils::tail(hierarchy$hts_combos, length(hierarchy$original_combos))
  if (anyNA(match(combos, hierarchy$original_combos))) stop("Unknown original hierarchy series.", call. = FALSE)
  forecasts <- native_forecast_rows(forecasts, run_log$date_type)
  stored_for <- stored_combos[match(combos, hierarchy$original_combos)]
  prefetch_series_histories(run_info, stored_for, run_log, cache)
  rows_by_combo <- forecast_rows_by_combo(forecasts, combos)
  selections <- stats::setNames(lapply(combos, function(combo) {
    stored <- stored_combos[match(combo, hierarchy$original_combos)]
    series <- read_series_history(run_info, stored, run_log, cache)
    rows <- if (is.null(rows_by_combo)) forecasts$Combo == combo else rows_by_combo[[combo]]
    selected_forecast_accuracy(forecasts[rows, , drop = FALSE],
      series, splits, require_forecast = FALSE)
  }), combos)
  list(selections = selections, source_selections = source_selections,
    rejected_combos = names(selections)[vapply(selections, function(selection) is.na(selection$selected_id), logical(1))])
}

# Missing entries in the supplied selection set make it partial/rejected.
# Callers must include the full expected series set, including missing selections.
# Ordinary iteration decisions require completeness and finite accuracy only;
# update acceptance explicitly opts into the stricter quality boundary.
# Fresh defaults may also accept an explicitly selected usable fallback;
# its original strict eligibility and issue evidence remain unchanged.
agent_selection_summary <- function(result, check_quality = FALSE, allow_plausibility_fallback = FALSE) {
  chosen <- lapply(result$selections, function(selection) {
    if (is.null(selection) || is.na(selection$selected_id)) return(NULL)
    if (nrow(selection$rankings) == 1 && identical(selection$rankings$Model_ID, selection$selected_id)) {
      return(selection$rankings)
    }
    selection$rankings[selection$rankings$Model_ID == selection$selected_id, , drop = FALSE]
  })
  rows <- dplyr::bind_rows(chosen)
  complete <- length(chosen) > 0 && nrow(rows) == length(chosen) &&
    all(vapply(result$selections, usable_forecast_selection, logical(1))) && all(is.finite(rows$WMAPE))
  source <- if (check_quality && length(result$source_selections)) {
    agent_selection_summary(list(selections = result$source_selections), check_quality = TRUE,
      allow_plausibility_fallback = allow_plausibility_fallback)
  } else NULL
  if (!is.null(source)) complete <- complete && is.finite(source$weighted_mape)
  weights <- if (nrow(rows) && "Log_Weight" %in% names(rows) && all(is.finite(rows$Log_Weight))) {
    exp(rows$Log_Weight - max(rows$Log_Weight))
  } else rep(1, nrow(rows))
  fidelity <- rows[["Seasonal_Fidelity"]]
  quality_ok <- vapply(result$selections, function(selection) {
    if (!usable_forecast_selection(selection)) return(FALSE)
    row <- selection$rankings[selection$rankings$Model_ID == selection$selected_id, , drop = FALSE]
    (isTRUE(row$Eligible) && isTRUE(row$Violations == 0)) || (allow_plausibility_fallback &&
      identical(selection$fallback_id, selection$selected_id))
  }, logical(1))
  list(
    weighted_mape = if (complete) sum(rows$WMAPE * weights) / sum(weights) else Inf,
    acceptable = complete && (!check_quality || isTRUE(result$quality_accepted) ||
      (all(quality_ok) && (is.null(source) || source$acceptable))),
    status = if (complete) "evaluated" else if (nrow(rows)) "partial" else "rejected",
    risk = if (!is.null(source)) source$risk else if (nrow(rows)) max(rows$Risk) else 0,
    violations = if (!is.null(source)) source$violations else if (nrow(rows)) sum(rows$Violations) else 0L,
    seasonal_fidelity = if (!is.null(source)) source$seasonal_fidelity else
      if (complete && length(fidelity) == nrow(rows) && all(is.finite(fidelity) & fidelity >= 0)) {
        max(fidelity)
      } else NA_real_
  )
}

rank_agent_run_selections <- function(results) {
  best_accuracy <- function(rankings) {
    if (!nrow(rankings)) return(NA_integer_)
    rankings <- rankings[!is.na(rankings$Eligible) & rankings$Eligible & is.finite(rankings$WMAPE), , drop = FALSE]
    if (!nrow(rankings)) return(NA_integer_)
    as.integer(rankings$Model_ID[which.min(rankings$WMAPE)])
  }
  combos <- unique(unlist(lapply(results, function(result) names(result$selections))))
  series_winners <- stats::setNames(lapply(combos, function(combo) {
    rankings <- dplyr::bind_rows(lapply(seq_along(results), function(run_index) {
      selection <- results[[run_index]]$selections[[combo]]
      if (is.null(selection) || is.na(selection$selected_id)) return(NULL)
      row <- selection$rankings[selection$rankings$Model_ID == selection$selected_id, , drop = FALSE]
      row$Model_ID <- sprintf("%08d", run_index)
      row
    }))
    best_accuracy(rankings)
  }), combos)
  aggregate <- dplyr::bind_rows(lapply(seq_along(results), function(run_index) {
    result <- results[[run_index]]
    summary <- agent_selection_summary(list(selections = result$selections))
    tibble::tibble(Model_ID = sprintf("%08d", run_index),
      Eligible = is.finite(summary$weighted_mape) && setequal(names(result$selections), combos),
      WMAPE = summary$weighted_mape)
  }))
  list(series = series_winners, best_run_index = best_accuracy(aggregate))
}

agent_selection_pool <- function(agent_info, run_logs, combos, cache = new.env(parent = emptyenv())) {
  if (!is.data.frame(run_logs) || nrow(run_logs) == 0) return(list())
  run_logs <- run_logs[run_logs$agent_version == agent_info$agent_version, , drop = FALSE]
  run_logs <- run_logs[order(run_logs$created, run_logs$run_name), , drop = FALSE]
  lapply(seq_len(nrow(run_logs)), function(run_index) {
    log <- run_logs[run_index, , drop = FALSE]
    info <- agent_info$project_info
    info$project_name <- log$project_name
    info$run_name <- log$run_name
    key <- paste0("selection:", info$project_name, ":", info$run_name, ":", paste(combos, collapse = "|"))
    if (exists(key, cache, inherits = FALSE)) return(get(key, cache, inherits = FALSE))
    result <- if (identical(as.character(log$selection_status), "rejected")) {
      selections <- stats::setNames(lapply(combos, function(combo) {
        list(selected_id = NA_character_, rankings = tibble::tibble(
          Model_ID = "Rejected", Eligible = FALSE, WMAPE = NA_real_, Risk = 0,
          Violations = 0L, Reasons = list("rejected_evaluation")
        ))
      }), combos)
      list(selections = selections, run_info = info, run_log = log)
    } else assess_agent_run(info, log, combos, cache)
    assign(key, result, cache)
    result
  })
}

agent_selection_combos <- function(agent_info, combo = NULL) {
  known <- agent_info$selection_combos
  if (is.null(combo) && length(known)) return(known)
  if (!is.null(combo) && length(known)) {
    hashes <- vapply(known, hash_data, character(1), USE.NAMES = FALSE)
    matched <- known[hashes == combo]
    if (length(matched)) return(matched)
  }
  if (is.null(combo)) stop("Global selection requires the known series list.", call. = FALSE)
  info <- agent_info$project_info
  filename <- paste0(hash_data(info$project_name), "-", hash_data(agent_info$run_id), "-", combo, ".", info$data_output)
  input <- read_exact_artifact(info, file_list = fs::path(info$path, "input_data", filename), return_type = "df")
  combos <- unique(as.character(input$Combo))
  if (length(combos) != 1 || is.na(combos)) stop("Unable to identify the exact series for selection.", call. = FALSE)
  combos
}

# Read one exact selection artifact and optionally cache it by path. Missing
# optional artifacts return an empty table; only optional average predictions
# may also be a schema-correct zero-row table left by result repair. Required
# empty content, malformed averages and storage failures remain hard errors.
# CSV run/series/model identifiers retain their original text; numeric metrics
# and dates keep their ordinary inferred types. missing_null distinguishes true
# optional absence from an existing empty average without changing other reads.
read_selection_file <- function(run_info, folder, suffix = NULL, combo = NULL,
                                optional = FALSE, cache = NULL, missing_null = FALSE) {
  prefix <- paste0(hash_data(run_info$project_name), "-", hash_data(run_info$run_name))
  extension <- if (folder == "logs") "csv" else run_info$data_output
  filename <- paste0(prefix, if (!is.null(combo)) paste0("-", hash_data(combo)), suffix, ".", extension)
  path <- fs::path(run_info$path, folder, filename)
  if (!is.null(cache) && exists(path, cache, inherits = FALSE)) return(get(path, cache, inherits = FALSE))
  result <- read_exact_artifact(run_info, file_list = path, allow_missing = optional,
    character_columns = if (folder == "logs") {
      c("combo", "agent_run_id", "best_run_name", "run_id", "run_name")
    } else c("Combo", "Combo_ID", "Model_ID"))
  if (optional && is.null(result)) return(if (missing_null) NULL else tibble::tibble())
  empty_average <- optional && identical(folder, "forecasts") &&
    identical(suffix, "-average_models") && is.data.frame(result) && nrow(result) == 0L &&
    all(c("Combo", "Model_ID", "Model_Name", "Model_Type", "Recipe_ID",
      "Train_Test_ID", "Date", "Forecast", "Target") %in% names(result))
  if (empty_average) return(tibble::tibble())
  if (!is.data.frame(result) || nrow(result) == 0) {
    stop("The exact forecast artifact is empty or unreadable: ", filename, call. = FALSE)
  }
  if (!is.null(cache)) assign(path, result, cache)
  result
}

read_selection_hierarchy <- function(run_info, cache = NULL) {
  filename <- paste0(hash_data(run_info$project_name), "-", hash_data(run_info$run_name),
    "-hts_info.", run_info$object_output)
  path <- fs::path(run_info$path, "prep_data", filename)
  if (!is.null(cache) && exists(path, cache, inherits = FALSE)) return(get(path, cache, inherits = FALSE))
  hierarchy <- read_exact_artifact(run_info, file_list = path, return_type = "object")
  if (!is.list(hierarchy) || !all(c("original_combos", "hts_combos") %in% names(hierarchy))) {
    stop("Hierarchy metadata is missing the original series mapping.", call. = FALSE)
  }
  if (!is.null(cache)) assign(path, hierarchy, cache)
  hierarchy
}

# Compare source-node meaning on surviving bottom identities, not generated HTS
# labels or row positions. Return current source names whose surviving members
# were reassigned. Removed members may disappear without changing an aggregate's
# identity; reassignment of surviving members cannot.
# Unchanged metadata avoids constructing summing matrices. Invalid hierarchy
# metadata errors through the ordinary HTS constructor, never implies a match.
changed_update_hierarchy_sources <- function(previous, current) {
  if (identical(previous, current)) return(character())
  shared_bottoms <- intersect(previous$original_combos, current$original_combos)
  shared_sources <- intersect(previous$hts_combos, current$hts_combos)
  if (!length(shared_bottoms)) return(current$hts_combos)
  if (!length(shared_sources)) return(character())
  membership <- function(hierarchy) {
    hierarchy_membership(hierarchy)[shared_sources, shared_bottoms, drop = FALSE]
  }
  shared_sources[rowSums(membership(previous) != membership(current)) > 0]
}

# Map each saved hierarchy node to the bottom series it sums. Rows are the saved
# hts_combos and columns the original bottom combos, both in saved order. The
# summing matrix comes from the saved node structure; missing or mismatched
# structure is an error, never an implied match. Returns a logical matrix; no I/O.
hierarchy_membership <- function(hierarchy) {
  if (is.null(hierarchy$nodes)) stop("Update hierarchy is missing its node structure.", call. = FALSE)
  bottom <- matrix(1, nrow = 2, ncol = length(hierarchy$original_combos),
    dimnames = list(NULL, hierarchy$original_combos))
  structure <- get_hts(stats::ts(bottom), hierarchy$nodes,
    if (is.matrix(hierarchy$nodes)) "grouped_hierarchy" else "standard_hierarchy")
  summed <- hts::smatrix(structure)
  if (nrow(summed) != length(hierarchy$hts_combos)) {
    stop("Update hierarchy source identities do not match its node structure.", call. = FALSE)
  }
  dimnames(summed) <- list(hierarchy$hts_combos, hierarchy$original_combos)
  summed != 0
}

# TRUE for saved standard-hierarchy metadata, whose node structure is a list of
# per-level child counts. Grouped metadata stores a group matrix; legacy
# metadata without nodes is neither and keeps its existing handling.
is_standard_hierarchy <- function(hierarchy) {
  is.list(hierarchy) && is.list(hierarchy$nodes) && !is.matrix(hierarchy$nodes)
}

# Standard-hierarchy parent nodes mapped to their member bottom series. Parents
# are named by position (A, B, AA, ...). The summing matrix lists Total first
# and one row per bottom series last; both are excluded. Returns a named list.
standard_hierarchy_parents <- function(hierarchy) {
  membership <- hierarchy_membership(hierarchy)
  parents <- seq_len(nrow(membership) - ncol(membership))[-1]
  stats::setNames(
    lapply(parents, function(row) colnames(membership)[membership[row, ]]),
    rownames(membership)[parents]
  )
}

# Recover exact parent values from a run's existing bottom-input artifact.
# combo_variables are the original columns, not expanded ID names. Ordering by
# distinct count matches standard hierarchy construction, with supplied-order
# ties. Returns one identity hash per parent, including its ancestor columns,
# with a "groups" attribute of readable column/value labels for error messages.
# CSV labels stay text; inconsistent data or storage failures are errors.
# Reads one deterministic hts_data artifact without listings or writes.
standard_hierarchy_parent_keys <- function(hierarchy, run_info, combo_variables) {
  data <- tryCatch(
    read_exact_artifact(run_info,
      local_artifact_path(run_info, "prep_data", "-hts_data"),
      character_columns = c("Combo", combo_variables)),
    error = function(error) {
      rlang::abort(paste0("Cannot read saved hierarchy parent identities: ", conditionMessage(error)),
        class = "finnts_update_artifact_error", parent = error)
    }
  )
  if (!is.data.frame(data) ||
      !all(c("Combo", combo_variables) %in% names(data))) {
    rlang::abort("Saved hierarchy input is missing its original combo columns.",
      class = "finnts_update_artifact_error")
  }
  data <- unique(data[, c("Combo", combo_variables), drop = FALSE])
  if (anyDuplicated(data$Combo) ||
      !setequal(data$Combo, hierarchy$original_combos)) {
    rlang::abort("Saved hierarchy input does not match its original series mapping.",
      class = "finnts_update_artifact_error")
  }
  counts <- vapply(data[, combo_variables, drop = FALSE], dplyr::n_distinct, integer(1))
  variables <- combo_variables[order(counts, seq_along(counts))]
  parents <- standard_hierarchy_parents(hierarchy)
  levels <- rep(seq_len(length(hierarchy$nodes) - 1L),
    times = vapply(utils::head(hierarchy$nodes, -1L), sum, numeric(1)))
  if (length(variables) != length(hierarchy$nodes) ||
      length(levels) != length(parents)) {
    rlang::abort("Saved hierarchy input does not match its parent levels.",
      class = "finnts_update_artifact_error")
  }
  values <- lapply(seq_along(parents), function(index) {
    columns <- variables[seq_len(levels[index])]
    values <- unique(data[match(parents[[index]], data$Combo), columns, drop = FALSE])
    if (nrow(values) != 1L) {
      rlang::abort(paste0("Saved hierarchy input assigns multiple groups to parent '",
        names(parents)[index], "'."), class = "finnts_update_artifact_error")
    }
    lapply(values, as.character)
  })
  keys <- stats::setNames(vapply(values, hash_data, character(1)), names(parents))
  attr(keys, "groups") <- stats::setNames(vapply(values, function(group) {
    paste(names(group), unlist(group, use.names = FALSE), collapse = ", ")
  }, character(1)), names(parents))
  keys
}

# Standard parent letters present in both versions that now name a different
# group: their surviving member series differ, or the versions share no member
# series, so membership alone cannot confirm the group. Membership also cannot
# see levels reordered by added or removed series; the caller resolves both
# with the original saved parent values when they are available. Parents
# only in one version (added or removed after the existing letters) are not
# reassignments. Returns letters in current order; grouped or legacy metadata
# without a standard node list returns none. No I/O.
standard_hierarchy_reassigned_parents <- function(previous, current) {
  if (identical(previous, current) ||
    !is_standard_hierarchy(previous) || !is_standard_hierarchy(current)) {
    return(character())
  }
  before <- standard_hierarchy_parents(previous)
  after <- standard_hierarchy_parents(current)
  shared_bottoms <- intersect(previous$original_combos, current$original_combos)
  labels <- intersect(names(after), names(before))
  changed <- vapply(labels, function(label) {
    old <- before[[label]]
    new <- after[[label]]
    !setequal(intersect(old, shared_bottoms), intersect(new, shared_bottoms)) ||
      !length(intersect(old, new))
  }, logical(1))
  labels[changed]
}

# Stop an update when standard-hierarchy parent letters were reassigned between
# versions, because nodes are matched by letter and would reuse another group's
# history or saved choice. previous_version names the predecessor Agent version
# when known. Raises finnts_hierarchy_change_error listing up to five letters
# with example series; its explanation field holds the message without the
# update_forecast() prefix for reuse in failure-limit errors. Returns invisibly
# when nothing changed.
# Optional previous_info/current_info plus original combo_variables compare
# every shared parent letter by its original column values from the existing
# hts_data files whenever the bottom series changed: membership alone cannot
# confirm fully replaced groups or see levels reordered by changed distinct
# counts. Unchanged series cannot reorder levels and read nothing. Missing or
# inconsistent saved inputs remain errors; identities stay in memory only.
check_standard_hierarchy_parents <- function(previous, current, previous_version = NULL,
                                              previous_info = NULL, current_info = NULL,
                                              combo_variables = NULL) {
  if (identical(previous, current) ||
    !is_standard_hierarchy(previous) || !is_standard_hierarchy(current)) {
    return(invisible(NULL))
  }

  before <- standard_hierarchy_parents(previous)
  after <- standard_hierarchy_parents(current)
  groups <- NULL
  if (length(combo_variables) && !is.null(previous_info) && !is.null(current_info) &&
      !setequal(previous$original_combos, current$original_combos)) {
    old_keys <- standard_hierarchy_parent_keys(previous, previous_info, combo_variables)
    new_keys <- standard_hierarchy_parent_keys(current, current_info, combo_variables)
    labels <- intersect(names(after), names(before))
    reassigned <- labels[old_keys[labels] != new_keys[labels]]
    groups <- list(before = attr(old_keys, "groups"), after = attr(new_keys, "groups"))
  } else {
    reassigned <- standard_hierarchy_reassigned_parents(previous, current)
  }
  if (!length(reassigned)) {
    return(invisible(NULL))
  }

  series <- function(members, label, labels) {
    paste0(
      paste(utils::head(members, 3L), collapse = ", "),
      if (length(members) > 3L) paste0(" and ", length(members) - 3L, " more") else "",
      if (is.null(labels)) "" else paste0(" (", labels[[label]], ")")
    )
  }
  details <- vapply(utils::head(reassigned, 5L), function(label) {
    paste0("- '", label, "' was ", series(before[[label]], label, groups$before),
      "; now ", series(after[[label]], label, groups$after))
  }, character(1))
  if (length(reassigned) > 5L) {
    details <- c(details, paste0("- and ", length(reassigned) - 5L, " more parent nodes"))
  }
  since <- if (is.null(previous_version)) {
    "the previous Agent version"
  } else {
    paste("Agent version", previous_version)
  }

  explanation <- paste0(
    "The standard hierarchy's parent groups changed since ",
    since, ", so this update cannot reuse their history.\n",
    "Standard hierarchies name parent nodes by position (A, B, AA, ...), so adding, ",
    "removing or reordering parent groups can give an existing name to a different group:\n",
    paste(details, collapse = "\n"), "\n",
    "Adding groups that sort after existing ones, or changing series within a group, is allowed.\n",
    "Keep the same parent groups as ", since, ", or start a new history with iterate_forecast()."
  )
  rlang::abort(paste0("Error in update_forecast(). ", explanation),
    class = "finnts_hierarchy_change_error", explanation = explanation)
}

# Recover one hierarchical update source from its already refitted global pool.
# Preserve a hard-valid, concern-free saved choice. Otherwise use the ordinary
# accuracy shortlist and risk ranking; soft concerns do not veto recovery.
# Averages use only hard-eligible components, bounded by the existing request
# and saved combination size. Return selected flags, full ranking diagnostics,
# and whether recovery was needed. No fitting, storage, or reconciliation occurs.
recover_global_update_source <- function(rows, series, splits, components,
                                         max_model_average = 1L) {
  individuals <- rows[rows$Recipe_ID != "simple_average", , drop = FALSE]
  individual_selection <- select_series_forecasts(individuals, series, splits)
  eligible <- individual_selection$rankings$Model_ID[individual_selection$rankings$Eligible]
  previous_id <- if (length(components)) paste(components, collapse = "_") else NA_character_
  combinations <- list()
  maximum <- min(length(eligible), max(max_model_average, length(components)))
  if (maximum >= 2L) {
    combinations <- unlist(lapply(seq.int(2L, maximum), function(size) {
      utils::combn(sort(eligible), size, simplify = FALSE)
    }), recursive = FALSE)
  }
  average_ids <- vapply(combinations, paste, character(1), collapse = "_")
  if (length(components) > 1L && all(components %in% eligible) && !previous_id %in% average_ids) {
    combinations <- c(combinations, list(components))
  }
  averages <- dplyr::bind_rows(lapply(combinations, function(ids) {
    average_update_forecasts(individuals, ids)
  }))
  rankings <- individual_selection$rankings
  if (nrow(averages)) {
    rankings <- dplyr::bind_rows(rankings, select_series_forecasts(averages, series, splits)$rankings)
  }
  selection <- rank_forecast_candidates(rankings)
  previous <- rankings[rankings$Model_ID == previous_id & !is.na(previous_id), , drop = FALSE]
  preserve <- nrow(previous) == 1L && isTRUE(previous$Eligible) &&
    previous$Violations == 0L && all(components %in% eligible)
  if (preserve) selection$selected_id <- previous_id
  if (is.na(selection$selected_id)) {
    return(list(forecasts = rows[0, ], selection = selection, recovered = FALSE))
  }
  # Keep the selected average, or one eligible diagnostic average when a single
  # model wins. Invalid and superseded averages must not survive publication.
  if (nrow(averages)) {
    average_selection <- rank_forecast_candidates(rankings[rankings$Model_ID %in% averages$Model_ID, ])
    average_id <- if (selection$selected_id %in% averages$Model_ID) {
      selection$selected_id
    } else average_selection$selected_id
    averages <- averages[!is.na(average_id) & averages$Model_ID == average_id, , drop = FALSE]
  }
  forecasts <- dplyr::bind_rows(individuals[individuals$Model_ID %in% eligible, , drop = FALSE], averages)
  forecasts$Best_Model <- ifelse(forecasts$Model_ID == selection$selected_id, "Yes", "No")
  list(forecasts = forecasts, selection = selection, recovered = !preserve)
}

# Assess newly refitted predictions. Local and ordinary reuse require hard-valid
# components and a concern-free saved choice. Hierarchical global callers may
# opt into per-source recovery from the existing fitted pool, including new
# sources. Return selected source rows and diagnostics; reconcile only a complete
# hard-valid hierarchy. Reassigned labels still reject reuse. No artifact writes
# occur here; the update writer records recovered identities before completion.
# Missing historical delivery targets use the same original-scale prepared
# history as selection, never invented zeros or future target placeholders.
# Bottom-up comparison_ids name always-run custom models published beside each
# saved winner: they are excluded from that series' quality assessment and
# selection rankings, but their rows remain in the returned forecasts.
assess_update_forecasts <- function(forecasts, run_info, run_log, splits,
                                    expected_components = NULL, cache = new.env(parent = emptyenv()),
                                    combos = NULL, previous_hierarchy = NULL,
                                    recover_global = FALSE, max_model_average = 1L,
                                    comparison_ids = character()) {
  hierarchical <- !is.null(run_log[["forecast_approach"]]) && !identical(run_log$forecast_approach, "bottoms_up")
  hierarchy <- if (hierarchical) read_selection_hierarchy(run_info, cache) else NULL
  if (is.null(combos)) combos <- if (hierarchical) hierarchy$original_combos else unique(as.character(forecasts$Combo))
  if (hierarchical && (!setequal(unique(as.character(forecasts$Combo)), hierarchy$hts_combos) ||
      (!is.null(previous_hierarchy) && length(changed_update_hierarchy_sources(previous_hierarchy, hierarchy))))) {
    cli::cli_alert_warning("Global update rejected: hierarchy source coverage is incomplete or surviving source identities were reassigned.")
    return(list(forecasts = forecasts[0, ], source_forecasts = forecasts, selections = list(),
      source_selections = NULL, quality_rejected_combos = vapply(combos, hash_data, character(1), USE.NAMES = FALSE)))
  }
  if (!hierarchical) forecasts <- forecasts[forecasts$Combo %in% combos, , drop = FALSE]
  accepted <- character()
  rejected <- if (hierarchical) character() else setdiff(combos, unique(as.character(forecasts$Combo)))
  selections <- list()
  source_rows <- list()
  recovered <- character()
  concerned <- character()
  for (combo in unique(as.character(forecasts$Combo))) {
    rows <- forecasts[forecasts$Combo == combo, , drop = FALSE]
    series <- read_series_history(run_info, combo, run_log, cache)
    if (hierarchical && recover_global) {
      choice <- recover_global_update_source(rows, series, splits,
        expected_components[[combo]], max_model_average)
      selection <- choice$selection
      if (is.na(selection$selected_id)) {
        rejected <- c(rejected, combo)
        reasons <- unique(unlist(selection$rankings$Reasons, use.names = FALSE))
        cli::cli_alert_warning("No hard-valid global forecast for source '{combo}': {paste(reasons, collapse = ', ')}.")
      } else {
        accepted <- c(accepted, combo)
        if (choice$recovered) recovered <- c(recovered, combo)
        score <- selection$rankings[selection$rankings$Model_ID == selection$selected_id, ]
        if (score$Violations > 0L) concerned <- c(concerned, combo)
      }
      selections[[combo]] <- selection
      source_rows[[combo]] <- choice$forecasts
      next
    }
    assessed <- rows[!update_comparison_rows(rows, comparison_ids), , drop = FALSE]
    selection <- select_series_forecasts(assessed, series, splits)
    selected_ids <- unique(assessed$Model_ID[assessed$Best_Model == "Yes"])
    components <- unique(assessed$Model_ID[!is.na(assessed$Recipe_ID) & assessed$Recipe_ID != "simple_average"])
    required_components <- if (is.list(expected_components)) expected_components[[combo]] else expected_components
    if (!is.null(required_components)) components <- unique(c(components, required_components))
    required <- unique(c(components, selected_ids))
    required_rows <- match(required, selection$rankings$Model_ID)
    hard_pass <- length(selected_ids) == 1 && !anyNA(required_rows) && all(selection$rankings$Eligible[required_rows])
    delivered <- selection$rankings[selection$rankings$Model_ID %in% selected_ids, , drop = FALSE]
    if (hard_pass && nrow(delivered) == 1 && delivered$Violations == 0) {
      accepted <- c(accepted, combo)
      # Assessment must not replace the saved combination with today's runner-up.
      selection$selected_id <- selected_ids
    } else {
      rejected <- c(rejected, combo)
    }
    selections[[combo]] <- selection
    source_rows[[combo]] <- rows
  }
  forecasts <- dplyr::bind_rows(source_rows)
  result <- list(
    forecasts = forecasts[forecasts$Combo %in% accepted, , drop = FALSE],
    quality_rejected_combos = vapply(rejected, hash_data, character(1), USE.NAMES = FALSE),
    selections = selections, source_selections = NULL, source_forecasts = forecasts,
    recovered_sources = recovered, concerned_sources = concerned
  )
  if (hierarchical) {
    if (length(rejected)) {
      result$forecasts <- forecasts[0, ]
      result$quality_rejected_combos <- vapply(combos, hash_data, character(1), USE.NAMES = FALSE)
      return(result)
    }
    if (recover_global) {
      cli::cli_alert_info("Global source selection: {length(selections) - length(recovered)} reused, {length(recovered)} recovered.")
      if (length(concerned)) {
        cli::cli_alert_warning("{length(concerned)} selected global source forecast{?s} retain soft concerns; all selected components passed hard checks.")
      }
    }
    result$forecasts <- reconcile(forecasts[forecasts$Best_Model == "Yes", , drop = FALSE],
      run_info, run_log$forecast_approach, run_log$negative_forecast)
    result$forecasts <- result$forecasts[result$forecasts$Combo %in% combos, , drop = FALSE]
    if (recover_global) {
      # Raw HTS data can omit dates that preparation padded before fitting.
      # Recover their actuals from the already-validated original-scale history,
      # preserving observed raw targets and leaving genuinely unknown dates NA.
      bottom_sources <- stats::setNames(utils::tail(hierarchy$hts_combos,
        length(hierarchy$original_combos)), hierarchy$original_combos)
      restored <- 0L
      for (combo in combos) {
        missing <- which(result$forecasts$Combo == combo & is.na(result$forecasts$Target) &
          result$forecasts$Date <= as.Date(run_log$hist_end_date))
        if (!length(missing)) next
        history <- read_series_history(run_info, bottom_sources[[combo]], run_log, cache)$history
        targets <- history$Target[match(result$forecasts$Date[missing], history$Date)]
        result$forecasts$Target[missing] <- targets
        restored <- restored + sum(is.finite(targets))
      }
      if (restored) cli::cli_alert_info("Restored {restored} historical delivery targets from prepared source history.")
    }
    selected <- hierarchical_selection_result(run_info, run_log, selections, result$forecasts, splits, combos, cache)
    result$selections <- selected$selections
    result$source_selections <- selections
  }
  result
}

# Rank iteration context from recorded metrics. Callers also use this ranking to
# gate promotion, with separate protection for saved local winners.
# Callers supply chronological rows: earliest minimum WMAPE is the anchor;
# a later near-best result can advance search when its model-pool mean improves.
# Return the original row index, or NA when no eligible iteration exists.
best_agent_iteration <- function(run_logs, agent_version = NULL) {
  if (!is.data.frame(run_logs) || !nrow(run_logs) || !"weighted_mape" %in% names(run_logs)) {
    return(NA_integer_)
  }
  accuracy <- as.numeric(run_logs$weighted_mape)
  eligible <- is.finite(accuracy)
  if (!is.null(agent_version)) {
    eligible <- eligible & !is.na(run_logs$agent_version) &
      as.numeric(run_logs$agent_version) == as.numeric(agent_version)
  }
  if ("selection_status" %in% names(run_logs)) {
    eligible <- eligible & !run_logs$selection_status %in% c("partial", "rejected")
  }
  eligible <- which(eligible)
  if (!length(eligible)) return(NA_integer_)
  winner <- eligible[which.min(accuracy[eligible])]
  average <- as.numeric(run_logs[["model_avg_wmape"]])
  if (length(average) == nrow(run_logs) && is.finite(average[winner])) {
    # Keep the window anchored to the minimum, not a chain of 10% relaxations.
    later <- eligible[eligible > winner &
      abs(accuracy[eligible] - accuracy[winner]) <= accuracy[winner] * 0.10 &
      is.finite(average[eligible]) & average[eligible] < average[winner]]
    if (length(later)) winner <- later[which.min(average[later])]
  }
  as.integer(winner)
}

# Global updates replay one run's settings. Different models within that run
# and separate local winners are valid; mixed global run identities are not.
validate_global_iteration <- function(best_runs) {
  if (!is.data.frame(best_runs) || !nrow(best_runs) || !"model_type" %in% names(best_runs)) {
    return(invisible(best_runs))
  }
  global <- best_runs[!is.na(best_runs$model_type) & best_runs$model_type == "global", , drop = FALSE]
  if (!nrow(global)) return(invisible(best_runs))
  runs <- unique(as.character(global[["best_run_name"]]))
  if (length(runs) != 1L || anyNA(runs) || !nzchar(runs)) {
    stop("All global winners must reference a single global iteration. Restore one complete global best run before continuing.",
      call. = FALSE)
  }
  invisible(best_runs)
}

# Score selected completed-output backtests at their delivered cadence, including
# daily-expanded weekly output. Do not substitute native selector WMAPE: the
# zero-actual convention and rounding can change goal and promotion decisions.
# Missing/unusable series retain Inf and prevent an aggregate success.
agent_forecast_accuracy <- function(forecasts, combos) {
  accuracy <- list(weighted_mape = Inf,
    by_series = stats::setNames(rep(Inf, length(combos)), combos))
  required <- c("Combo", "Run_Type", "Best_Model", "Target", "Forecast")
  if (!length(combos) || !is.data.frame(forecasts) || !all(required %in% names(forecasts)) ||
      !is.numeric(forecasts$Target) || !is.numeric(forecasts$Forecast)) return(accuracy)
  rows <- forecasts[!is.na(forecasts$Run_Type) & forecasts$Run_Type == "Back_Test" &
    !is.na(forecasts$Best_Model) & forecasts$Best_Model == "Yes" &
    forecasts$Combo %in% combos, , drop = FALSE]
  if (!nrow(rows)) return(accuracy)
  target <- ifelse(rows$Target == 0, 0.1, rows$Target)
  errors <- round(abs((rows$Forecast - target) / abs(target)), 4)
  score <- function(indices) {
    if (any(!is.finite(rows$Forecast[indices]))) return(Inf)
    indices <- indices[is.finite(target[indices])]
    if (!length(indices)) return(Inf)
    value <- round(sum(errors[indices] * abs(target[indices]) / sum(abs(target[indices]))), 4)
    if (is.finite(value)) value else Inf
  }
  by_series <- vapply(split(seq_len(nrow(rows)), as.character(rows$Combo)), score, numeric(1))
  accuracy$by_series[names(by_series)] <- by_series
  if (all(is.finite(accuracy$by_series))) accuracy$weighted_mape <- score(seq_len(nrow(rows)))
  accuracy
}

# Local search-direction statistics summarize individual candidate WMAPEs, not
# the WMAPE of a simple-average forecast. Keep unavailable evidence as NA;
# record_agent_selection_attempt() handles the distinct global summary meaning.
agent_model_accuracy <- function(forecasts) {
  unavailable <- list(model_avg_wmape = NA_real_, model_median_wmape = NA_real_,
    model_std_wmape = NA_real_)
  required <- c("Model_ID", "Recipe_ID", "Run_Type", "Target", "Forecast")
  if (!is.data.frame(forecasts) || !all(required %in% names(forecasts))) return(unavailable)
  rows <- forecasts[!is.na(forecasts$Run_Type) & forecasts$Run_Type == "Back_Test" &
    !is.na(forecasts$Recipe_ID) & forecasts$Recipe_ID != "simple_average", , drop = FALSE]
  if (!nrow(rows) || anyNA(rows$Model_ID) || any(!nzchar(as.character(rows$Model_ID)))) return(unavailable)
  if ("Model_Type" %in% names(rows) && all(!is.na(rows$Model_Type) & rows$Model_Type == "global")) {
    return(unavailable)
  }
  accuracy <- vapply(split(seq_len(nrow(rows)), as.character(rows$Model_ID)), function(indices) {
    target <- ifelse(rows$Target[indices] == 0, 0.1, rows$Target[indices])
    observed <- is.finite(target)
    if (!any(observed) || any(!is.finite(rows$Forecast[indices]))) return(NA_real_)
    target <- target[observed]
    errors <- round(abs((rows$Forecast[indices][observed] - target) / abs(target)), 4)
    weights <- abs(target) / max(abs(target))
    sum(errors * (weights / sum(weights)))
  }, numeric(1))
  if (any(!is.finite(accuracy))) return(unavailable)
  list(model_avg_wmape = mean(accuracy), model_median_wmape = stats::median(accuracy),
    model_std_wmape = stats::sd(accuracy))
}

record_agent_selection_attempt <- function(run_log, result, agent_info, model_accuracy = NULL,
                                            forecast_accuracy = NULL) {
  summary <- agent_selection_summary(result)
  accuracy <- if (is.null(forecast_accuracy)) summary$weighted_mape else forecast_accuracy$weighted_mape
  run_log$weighted_mape <- if (isTRUE(summary$acceptable) && length(accuracy) == 1L && is.finite(accuracy)) {
    round(accuracy, 4)
  } else NA_real_
  run_log$selection_status <- if (isTRUE(summary$acceptable) && !is.finite(run_log$weighted_mape)) {
    "rejected"
  } else summary$status
  if (isTRUE(as.logical(run_log[["run_global_models"]]))) {
    run_log$model_avg_wmape <- run_log$weighted_mape
    run_log$model_median_wmape <- run_log$weighted_mape
    run_log$model_std_wmape <- 0
  } else {
    run_log$model_avg_wmape <- model_accuracy$model_avg_wmape %||% NA_real_
    run_log$model_median_wmape <- model_accuracy$model_median_wmape %||% NA_real_
    run_log$model_std_wmape <- model_accuracy$model_std_wmape %||% NA_real_
  }
  run_log$agent_version <- as.numeric(agent_info$agent_version)
  run_log$agent_forecast_approach <- agent_info$forecast_approach
  run_log
}

read_selected_agent_forecasts <- function(run_info, combos, combo_variables) {
  run_log <- read_selection_file(run_info, "logs")
  rows <- read_candidate_forecasts(run_info, combos, run_log)
  splits <- read_selection_file(run_info, "prep_models", "-train_test_split")
  rows <- create_prediction_intervals(rows, splits)
  rows <- convert_weekly_to_daily(rows, run_log$date_type, isTRUE(as.logical(run_log$weekly_to_daily)))
  rows <- rows %>%
    dplyr::select(-tidyselect::any_of(c("Run_Type", "Combo_ID", "Hyperparameter_ID"))) %>%
    dplyr::left_join(splits[, c("Train_Test_ID", "Run_Type")], by = "Train_Test_ID") %>%
    tidyr::separate(Combo, into = combo_variables, sep = "--", remove = FALSE)
  validate_best_model(rows, "read_selected_agent_forecasts")
  rows
}

validate_reconciliation_predictions <- function(predictions) {
  if (any(!is.finite(predictions$Forecast))) {
    rlang::abort("Reconciliation received non-finite forecast predictions.",
      class = "finnts_forecast_selection_rejected",
      combo = unique(predictions$Combo[!is.finite(predictions$Forecast)]))
  }
  invisible(predictions)
}