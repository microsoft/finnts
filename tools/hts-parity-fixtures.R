# Developer-only generator for the hierarchy and differencing parity fixtures.
#
# finnts 0.8.0 replaced the hts package (hierarchy structures and forecast
# reconciliation) and feasts::unitroot_ndiffs() with internal code. This script
# records the outputs of hts 6.0.3 and feasts 0.5.0 on synthetic inputs so
# tests/testthat/test-hierarchy-reconcile.R and test-kpss-ndiffs.R can check the
# replacements without either package installed. It is excluded from the
# package build. Rerun only to extend the fixtures:
#
#   Rscript tools/hts-parity-fixtures.R
#
# Inputs are fixed-seed synthetic data; no package source is copied. Cases that
# exercise the hts defects fixed in 0.8.0 (numeric group rows, single-level
# standard hierarchies, nonnegative rows with one positive bottom series) are
# marked so the tests compare those cases with an independent reference.

stopifnot(
  requireNamespace("hts", quietly = TRUE), utils::packageVersion("hts") == "6.0.3",
  requireNamespace("feasts", quietly = TRUE), utils::packageVersion("feasts") == "0.5.0"
)
set.seed(20261217)

# Evaluates `expr`; returns list(value = result) or list(error = message) so
# hts errors are recorded as fixture data instead of stopping the script.
capture <- function(expr) tryCatch(list(value = expr), error = function(e) list(error = conditionMessage(e)))

structure_cases <- list(
  list(type = "standard", input = list(2L, c(3, 2))),
  list(type = "standard", input = list(2, c(3, 2))),
  list(type = "standard", input = list(30L, rep(2, 30))),
  list(type = "standard", input = list(2L, c(28, 2), rep(2, 30))),
  list(type = "standard", input = list(28L, c(2, rep(1, 27)), c(rep(1, 28), 2))),
  list(type = "standard", input = list(1, 2, c(1, 2), c(2, 1, 3))),
  list(type = "standard", input = list(2, c(1, 2))),
  list(type = "standard", input = list(1L, 3)),
  list(type = "standard", input = list(4L)),
  list(type = "standard", input = list(2, c(3, 3))),
  list(type = "standard", input = list(3, c(3, 2)), error = TRUE),
  list(type = "standard", input = list(2, c(3, 1, 1)), error = TRUE),
  list(type = "standard", input = list(c(2, 3), c(3, 2)), error = TRUE),
  list(type = "standard", input = c(2, 3), error = TRUE),
  list(type = "grouped", input = rbind(Region = c("West", "East", "West", "East", "North"), Product = c("B", "A", "A", "B", "A"))),
  list(type = "grouped", input = rbind(Leader = c("NA", "x", "NA", "x", "y"), Region = c("a", "a", "b", "b", "a"))),
  list(type = "grouped", input = rbind(R1 = c("a", "a", "b", "b", "c"), R2 = c("q", "q", "r", "r", "s"), P = c("x", "y", "x", "y", "x"))),
  list(type = "grouped", input = rbind(A = c("a", "b", "a", "b", "c"), B = c("u", "v", "w", "x", "y"), .guard = rep("_hts_guard_", 5))),
  list(type = "grouped", input = rbind(Year = c("2024", "1e+05", "2024", "0.3", "7"), Code = c("1", "2", "1", "2", "1"))),
  list(type = "grouped", input = rbind(A = c("x y", "A-B", "x y", "A-B"), B = c("k", "k", "k", "k"))),
  list(type = "grouped", input = rbind(Only = c("a", "b", "a", "b", "c"))),
  list(type = "grouped", input = rbind(A = c(1L, 1L, 2L, 2L), B = c(1L, 2L, 1L, 2L))),
  list(type = "grouped", input = rbind(A = c(1, 1, 2, 2), B = c(1, 2, 1, 2))),
  list(type = "grouped", input = rbind(A = c(1, 1, 1, 1), B = c(1, 2, 1, 2), C = c(2, 2, 1, 1))),
  list(type = "grouped", input = rbind(A = c(1, 1, 2, 2), B = c(1, 2, 3, 4))),
  list(type = "grouped", input = rbind(A = rep("k", 4), B = c("x", "y", "x", "y")), error = TRUE),
  list(type = "grouped", input = rbind(A = c("x", "x", "y", "y"), B = c("p", "q", "r", "s")), error = TRUE),
  list(type = "grouped", input = unname(rbind(c("x", "x", "y", "y"), c("p", "q", "p", "q"))))
)

# Random standard hierarchy case: 1-4 levels, sometimes more than 26 top-level
# nodes (hts's NA labels), and integer or double node counts. Returns
# list(type, input) or NULL when the tree has more than 60 bottom series.
random_standard <- function() {
  levels <- sample(1:4, 1, prob = c(0.1, 0.4, 0.3, 0.2))
  nodes <- list(if (runif(1) < 0.1) sample(27:29, 1) else sample(2:5, 1))
  for (level in seq_len(levels)[-1]) nodes[[level]] <- sample(1:3, sum(nodes[[level - 1]]), TRUE)
  if (runif(1) < 0.5) nodes[[1]] <- as.integer(nodes[[1]])
  if (sum(nodes[[levels]]) > 60) return(NULL)
  list(type = "standard", input = nodes)
}
# Random grouped hierarchy case: 4-30 bottom series, 1-3 text group rows
# (including the literal "NA" and values with spaces), and sometimes the
# constant `.guard` row finnts appends. Returns list(type, input).
random_grouped <- function() {
  m <- sample(4:30, 1)
  rows <- sample(1:3, 1)
  groups <- do.call(rbind, lapply(seq_len(rows), function(row) {
    k <- sample(2:min(5, m), 1)
    sample(c(letters, "NA", "x y"), k)[sample(seq_len(k), m, TRUE)]
  }))
  rownames(groups) <- paste0(c("Region", "Product", "Leader")[seq_len(rows)], seq_len(rows))
  if (runif(1) < 0.2) groups <- rbind(groups, .guard = rep("_hts_guard_", m))
  list(type = "grouped", input = groups)
}
while (length(structure_cases) < 200) {
  case <- if (runif(1) < 0.5) random_standard() else random_grouped()
  if (!is.null(case)) structure_cases[[length(structure_cases) + 1]] <- case
}

# Number of bottom series a case's input describes; malformed standard inputs
# (not a list) get 5 so hts can report its own error.
bottom_count <- function(case) {
  if (case$type == "standard") {
    if (is.list(case$input)) sum(case$input[[length(case$input)]]) else 5
  } else {
    ncol(case$input)
  }
}

structures <- lapply(seq_along(structure_cases), function(index) {
  case <- structure_cases[[index]]
  m <- bottom_count(case)
  periods <- sample(1:4, 1)
  bottom <- matrix(round(runif(periods * m, -50, 500), sample(0:3, 1)), nrow = periods,
    dimnames = list(NULL, paste0(sample(c("s", "2024--", "A B "), 1), seq_len(m))))
  bottom <- stats::ts(bottom, start = c(2020, 1), frequency = 12)
  object <- capture(suppressMessages(if (case$type == "standard") {
    hts::hts(bottom, nodes = case$input)
  } else {
    hts::gts(bottom, groups = case$input)
  }))
  record <- list(type = case$type, input = case$input, bottom = bottom)
  if (!is.null(object$error)) {
    record$error <- object$error
    return(record)
  }
  object <- object$value
  numeric_groups <- case$type == "grouped" && !is.character(case$input)
  single_level <- case$type == "standard" && length(case$input) == 1L
  all_series <- hts::allts(object)
  record$labels <- colnames(all_series)
  record$all_series <- all_series
  record$nodes <- if (case$type == "standard") hts::get_nodes(object) else hts::get_groups(object)
  record$hts_defect <- numeric_groups || single_level
  if (!numeric_groups) record$summing <- hts::smatrix(object)
  if (record$hts_defect) return(record)

  series <- ncol(all_series)
  record$reconciliation <- lapply(c(FALSE, TRUE), function(nonnegative) {
    horizons <- sample(1:6, 1)
    noise <- matrix(stats::rnorm(horizons * series, sd = 0.3), nrow = horizons)
    level <- matrix(rep(abs(colMeans(matrix(all_series, nrow = nrow(all_series)))) + 1, each = horizons), nrow = horizons)
    forecasts <- level * (1 + noise)
    if (nonnegative && runif(1) < 0.7) forecasts[sample(length(forecasts), max(1, length(forecasts) %/% 4))] <- -level[1, 1] * runif(1)
    weights <- exp(stats::runif(series, 0, log(1e3)))
    # hts can spend minutes in its single-exchange fallback; skip those cases.
    hts_result <- tryCatch({
      setTimeLimit(elapsed = 15, transient = TRUE)
      on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
      utils::capture.output(value <- suppressWarnings(hts::combinef(stats::ts(forecasts),
        nodes = if (case$type == "standard") record$nodes else NULL,
        groups = if (case$type == "grouped") record$nodes else NULL,
        weights = weights, keep = "bottom", nonnegative = nonnegative
      )))
      value
    }, error = function(e) NULL)
    if (is.null(hts_result)) return(NULL)
    values <- matrix(as.numeric(hts_result), nrow = horizons)
    list(nonnegative = nonnegative, forecasts = forecasts, weights = weights, hts = values,
      hts_class = class(hts_result),
      single_positive = if (nonnegative) rowSums(values != 0) == 1L else rep(FALSE, horizons))
  })
  record$reconciliation <- Filter(Negate(is.null), record$reconciliation)
  record
})

warning_text <- tryCatch(
  hts::combinef(stats::ts(rbind(c(5, -1, 6), c(5, 2, 3))), nodes = list(2), weights = c(1, 1, 1),
    keep = "bottom", nonnegative = TRUE),
  warning = function(w) conditionMessage(w)
)

kpss_series <- lapply(1:400, function(index) {
  n <- sample(c(3:12, 13:60, 61:120), 1)
  kind <- sample(c("noise", "walk", "double_walk", "trend", "seasonal", "intermittent", "shift", "linear", "missing"), 1)
  x <- switch(kind,
    noise = stats::rnorm(n, 100, 10), walk = cumsum(stats::rnorm(n)), double_walk = cumsum(cumsum(stats::rnorm(n))),
    trend = seq_len(n) * stats::runif(1, -3, 3) + stats::rnorm(n),
    seasonal = 10 * sin(2 * pi * seq_len(n) / 12) + stats::rnorm(n) + cumsum(stats::rnorm(n, sd = 0.3)),
    intermittent = stats::rpois(n, 0.4) * 10, shift = c(rep(0, n %/% 2), rep(50, n - n %/% 2)) + stats::rnorm(n),
    linear = 5 + 2 * seq_len(n), missing = replace(cumsum(stats::rnorm(n)), sample(n, max(1, n %/% 6)), NA))
  if (stats::runif(1) < 0.3) x <- round(x * 10^sample(0:6, 1), 2)
  list(kind = kind, x = x, ndiffs = as.numeric(feasts::unitroot_ndiffs(x)),
    kpss = unname(feasts::unitroot_kpss(x)))
})

fixture_dir <- file.path("tests", "testthat", "fixtures")
dir.create(fixture_dir, showWarnings = FALSE, recursive = TRUE)
saveRDS(list(hts_version = "6.0.3", structures = structures, warning = warning_text),
  file.path(fixture_dir, "hts-parity.rds"), version = 2)
saveRDS(list(feasts_version = "0.5.0", series = kpss_series),
  file.path(fixture_dir, "feasts-ndiffs.rds"), version = 2)
cat("structures:", length(structures), " errors:", sum(vapply(structures, function(x) !is.null(x$error), logical(1))),
  " reconciled:", sum(vapply(structures, function(x) !is.null(x$reconciliation), logical(1))), "\n")
