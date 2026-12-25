# Parity of finnts' hierarchy structures and reconciliation with hts 6.0.3,
# which finnts used before 0.8.0. Fixtures were recorded from hts by
# tools/hts-parity-fixtures.R, so these tests need neither hts nor its
# compiled dependencies. Saved artifacts (`-hts_info` nodes and `hts_combos`
# series names) depend on these structures being identical.

# Reads the hts 6.0.3 parity fixture: `structures` (one record per synthetic
# hierarchy: bottom series, input nodes or groups, and hts's labels,
# aggregates, nodes, summing matrix, reconciliations or error message) and
# generation metadata.
hts_fixture <- function() {
  readRDS(testthat::test_path("fixtures", "hts-parity.rds"))
}

# finnts forecast_approach for a fixture record's hierarchy type.
approach_of <- function(record) {
  if (record$type == "standard") "standard_hierarchy" else "grouped_hierarchy"
}

test_that("hierarchy labels, aggregates, node objects and summing matrices are identical to hts", {
  fixture <- hts_fixture()
  checked <- 0L
  for (index in seq_along(fixture$structures)) {
    record <- fixture$structures[[index]]
    info <- paste("structure", index)
    if (!is.null(record$error)) {
      expect_error(suppressMessages(get_hts(record$bottom, record$input, approach_of(record))),
        record$error, fixed = TRUE, info = info)
      next
    }
    hierarchy <- suppressMessages(get_hts(record$bottom, record$input, approach_of(record)))
    all_series <- hierarchy_all_series(hierarchy)
    expect_identical(hierarchy_labels(hierarchy), record$labels, info = info)
    expect_identical(colnames(all_series), record$labels, info = info)
    expect_identical(unclass(all_series), unclass(record$all_series), info = info)
    expect_identical(get_hts_nodes(hierarchy, approach_of(record)), record$nodes, info = info)
    expect_identical(hts_node_names(hierarchy_labels(hierarchy)), hts_node_names(record$labels), info = info)
    if (!is.null(record$summing)) {
      expect_identical(hierarchy_summing_matrix(hierarchy), record$summing, info = info)
    } else {
      # hts's summing matrix is wrong for numeric group rows (a fixed defect),
      # so check ours against hts's aggregates, which are correct.
      expect_equal(
        hierarchy_summing_matrix(hierarchy) %*% t(unclass(record$bottom)),
        t(unname(unclass(record$all_series))),
        tolerance = 1e-12, ignore_attr = TRUE, info = info
      )
    }
    # Saved node objects rebuild the same structure, as reconciliation and
    # update_forecast() read them back.
    rebuilt <- suppressMessages(get_hts(record$bottom, record$nodes, approach_of(record)))
    expect_identical(hierarchy_summing_matrix(rebuilt), hierarchy_summing_matrix(hierarchy), info = info)
    checked <- checked + 1L
  }
  expect_gte(checked, 180L)
})

test_that("reconciliation matches hts except where hts ignored the weights", {
  fixture <- hts_fixture()
  compared <- 0L
  fixed_rows <- 0L
  for (index in seq_along(fixture$structures)) {
    record <- fixture$structures[[index]]
    if (is.null(record$reconciliation)) next
    summing <- record$summing
    for (case in record$reconciliation) {
      info <- paste("structure", index, "nonnegative", case$nonnegative)
      result <- suppressWarnings(reconcile_hierarchy(stats::ts(case$forecasts),
        nodes = if (record$type == "standard") record$nodes else NULL,
        groups = if (record$type == "grouped") record$nodes else NULL,
        weights = case$weights, nonnegative = case$nonnegative
      ))
      expect_identical(class(result), case$hts_class, info = info)
      values <- matrix(as.numeric(result), nrow = nrow(case$forecasts))
      reference <- dense_reconcile_oracle(case$forecasts, summing, case$weights, case$nonnegative)
      for (row in seq_len(nrow(values))) {
        if (case$single_positive[row]) {
          # hts returned the unweighted value for a lone positive series.
          expect_equal(values[row, ], reference[row, ], tolerance = 1e-9, info = info)
          fixed_rows <- fixed_rows + 1L
        } else {
          expect_equal(values[row, ], case$hts[row, ], tolerance = 1e-9, info = info)
          expect_identical(which(values[row, ] == 0), which(case$hts[row, ] == 0), info = info)
        }
        compared <- compared + 1L
      }
    }
  }
  expect_gte(compared, 300L)
  expect_gte(fixed_rows, 1L)
})

test_that("negative base forecasts are truncated with the hts warning", {
  fixture <- hts_fixture()
  expect_warning(
    reconcile_hierarchy(stats::ts(rbind(c(5, -1, 6), c(5, 2, 3))), nodes = list(2), weights = c(1, 1, 1),
      nonnegative = TRUE),
    fixture$warning,
    fixed = TRUE
  )
})

test_that("all-numeric group rows define nodes by value and reconcile consistently with their labels", {
  bottom <- stats::ts(matrix(c(1, 2, 3, 4, 5, 6, 7, 8), nrow = 2,
    dimnames = list(NULL, c("a", "b", "c", "d"))))
  groups <- rbind(Leader = c(2, 2, 1, 1), Product = c(10, 20, 10, 20))
  hierarchy <- get_hts(bottom, groups, "grouped_hierarchy")
  expected_labels <- c("Total", "Leader/2", "Leader/1", "Product/10", "Product/20", "a", "b", "c", "d")
  names(expected_labels) <- c("", "Leader1", "Leader2", "Product1", "Product2", "", "", "", "")
  expect_identical(hierarchy_labels(hierarchy), expected_labels)
  summing <- hierarchy_summing_matrix(hierarchy)
  expect_equal(summing[2, ], c(1, 1, 0, 0))
  expect_equal(summing[3, ], c(0, 0, 1, 1))
  expect_equal(summing[4, ], c(1, 0, 1, 0))
  all_series <- hierarchy_all_series(hierarchy)
  expect_equal(matrix(as.numeric(all_series), nrow = 2), unname(t(summing %*% t(unclass(bottom)))))

  nodes <- get_hts_nodes(hierarchy, "grouped_hierarchy")
  forecasts <- as.matrix(all_series) * c(1.1, 0.9)
  weights <- seq_len(ncol(forecasts))
  for (nonnegative in c(FALSE, TRUE)) {
    expect_equal(
      unname(matrix(as.numeric(reconcile_hierarchy(forecasts, groups = nodes, weights = weights,
        nonnegative = nonnegative)), nrow = 2)),
      unname(dense_reconcile_oracle(forecasts, summing, weights, nonnegative)),
      tolerance = 1e-9
    )
  }
})

test_that("single-level standard hierarchies reconcile", {
  bottom <- stats::ts(matrix(c(3, 4, 5, 6, 7, 8), nrow = 2, dimnames = list(NULL, c("a", "b", "c"))))
  hierarchy <- get_hts(bottom, list(3L), "standard_hierarchy")
  expect_identical(unname(hierarchy_labels(hierarchy)), c("Total", "a", "b", "c"))
  summing <- hierarchy_summing_matrix(hierarchy)
  forecasts <- rbind(c(20, 3, 6, 9), c(10, 4, 4, 4))
  weights <- c(2, 1, 1, 1)
  for (nonnegative in c(FALSE, TRUE)) {
    expect_equal(
      unname(matrix(as.numeric(reconcile_hierarchy(forecasts, nodes = get_hts_nodes(hierarchy),
        weights = weights, nonnegative = nonnegative)), nrow = 2)),
      unname(dense_reconcile_oracle(forecasts, summing, weights, nonnegative)),
      tolerance = 1e-9
    )
  }
})

test_that("reconciliation rejects inputs finnts never sends", {
  forecasts <- rbind(c(10, 4, 6), c(12, 5, 7))
  expect_error(reconcile_hierarchy(forecasts, nodes = list(2), weights = c(1, 1)),
    "one finite positive weight per hierarchy series")
  expect_error(reconcile_hierarchy(forecasts, nodes = list(2), weights = c(1, -1, 1)),
    "one finite positive weight per hierarchy series")
  forecasts[1, 2] <- NA
  expect_error(reconcile_hierarchy(forecasts, nodes = list(2), weights = c(1, 1, 1), nonnegative = TRUE),
    "finite base forecasts")
  expect_error(reconcile_hierarchy(rbind(c(10, 4)), nodes = list(2), weights = c(1, 1)),
    "requires all the forecasts")
})

test_that("nonnegative reconciliation satisfies the optimality conditions across weight spreads", {
  set.seed(31)
  for (case in seq_len(40)) {
    m <- sample(3:25, 1)
    groups <- rbind(Region = sample(c("a", "b", "c"), m, TRUE), Product = sample(c("x", "y"), m, TRUE))
    if (length(unique(groups["Region", ])) < 2 || length(unique(groups["Product", ])) < 2) next
    hierarchy <- get_hts(stats::ts(matrix(1, 2, m, dimnames = list(NULL, paste0("s", seq_len(m))))), groups,
      "grouped_hierarchy")
    summing <- hierarchy_summing_matrix(hierarchy)
    forecasts <- matrix(stats::rnorm(3 * nrow(summing), 5, 8), nrow = 3)
    weights <- exp(stats::runif(nrow(summing), 0, log(10^sample(c(1, 6, 12, 15), 1))))
    result <- suppressWarnings(reconcile_hierarchy(forecasts, groups = get_hts_nodes(hierarchy),
      weights = weights, nonnegative = TRUE))
    values <- matrix(as.numeric(result), nrow = 3)
    truncated <- pmax(forecasts, 0)
    scaled <- weights / max(weights)
    for (row in 1:3) {
      gradient <- as.numeric(crossprod(summing, scaled * (summing %*% values[row, ] - truncated[row, ])))
      scale <- max(abs(crossprod(summing, scaled * truncated[row, ])), 1)
      expect_true(all(values[row, ] >= -sqrt(.Machine$double.eps)), info = case)
      expect_lt(max(abs(gradient[values[row, ] > 0]), 0) / scale, 1e-6)
      expect_true(all(gradient[values[row, ] == 0] >= -1e-6 * scale), info = case)
    }
  }
})

test_that("reconciliation scales to a large grouped hierarchy at the weight cap", {
  skip_on_cran()
  set.seed(7)
  m <- 25000L
  groups <- rbind(Region = rep(sprintf("r%03d", 1:250), each = 100), Product = rep(sprintf("p%03d", 1:100), times = 250))
  hierarchy <- get_hts(stats::ts(matrix(1, 2, m, dimnames = list(NULL, paste0("s", seq_len(m))))), groups,
    "grouped_hierarchy")
  series <- length(hierarchy$members) + m
  # Finance-scale values and weights spanning the 1e15 cap finnts applies to
  # nonnegative reconciliation weights.
  forecasts <- matrix(stats::rnorm(4 * series, 10, 15), nrow = 4) * 1e6
  weights <- exp(stats::runif(series, 0, log(1e15)))
  elapsed <- system.time(result <- suppressWarnings(reconcile_hierarchy(forecasts, groups = get_hts_nodes(hierarchy),
    weights = weights, nonnegative = TRUE)))[["elapsed"]]
  expect_identical(dim(result), c(4L, m))
  expect_true(all(result >= -sqrt(.Machine$double.eps)))
  expect_lt(elapsed, 120)

  # Optimality conditions on the sparse summing matrix (the dense one would
  # need about 5 GB here).
  aggregates <- length(hierarchy$members)
  summing <- rbind(
    Matrix::sparseMatrix(
      i = rep(seq_len(aggregates), lengths(hierarchy$members)), j = unlist(hierarchy$members),
      x = 1, dims = c(aggregates, m)
    ),
    Matrix::Diagonal(m)
  )
  scaled <- weights / max(weights)
  for (row in 1:4) {
    values <- as.numeric(result[row, ])
    truncated <- pmax(forecasts[row, ], 0)
    gradient <- as.numeric(Matrix::crossprod(summing, scaled * (as.numeric(summing %*% values) - truncated)))
    scale <- max(abs(as.numeric(Matrix::crossprod(summing, scaled * truncated))), 1)
    expect_lt(max(abs(gradient[values > 0]), 0) / scale, 1e-6)
    expect_true(all(gradient[values == 0] >= -1e-6 * scale))
  }
})

test_that("the active-set fallback skips an entering series that rounding keeps at zero", {
  # Total plus three bottoms; series 1 has the most negative gradient at zero.
  summing <- Matrix::sparseMatrix(i = c(1, 1, 1), j = 1:3, x = 1, dims = c(1, 3))
  aggregate_forecasts <- 20
  bottom_forecasts <- c(10, 4, 3)
  aggregate_weights <- 1
  bottom_weights <- c(1, 1, 1)
  tolerance <- hierarchy_reconcile_tolerance()
  solve_free <- reconcile_wls
  # Rounding stand-in: series 1's free-set solution always comes out just
  # below zero, so freeing it can never make progress.
  local_mocked_bindings(reconcile_wls = function(aggregate_forecasts, bottom_forecasts, summing,
                                                 aggregate_weights, bottom_weights, free) {
    result <- solve_free(aggregate_forecasts, bottom_forecasts, summing, aggregate_weights, bottom_weights, free)
    if (free[1]) result[, 1] <- -1e-12
    result
  })
  values <- reconcile_nonnegative_active_set(aggregate_forecasts, bottom_forecasts, summing,
    aggregate_weights, bottom_weights, tolerance)

  # The result is the optimum with series 1 held at zero.
  expected <- dense_reconcile_oracle(rbind(c(aggregate_forecasts, bottom_forecasts)),
    rbind(c(1, 1, 1), diag(3))[, 2:3], c(aggregate_weights, bottom_weights), nonnegative = TRUE)
  expect_identical(values[1], 0)
  expect_equal(values[2:3], as.numeric(expected), tolerance = 1e-12)
})
