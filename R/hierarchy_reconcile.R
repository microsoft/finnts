# Hierarchical structure and forecast reconciliation.
#
# finnts used the hts package for the hierarchy objects and reconciliation
# below. These helpers reproduce the behavior finnts relied on, so saved
# hierarchy artifacts (`-hts_info` nodes, `hts_combos` series names) and
# prepared hierarchical data stay identical. Contracts follow the published
# methods (weighted least squares reconciliation; nonnegative reconciliation by
# block principal pivoting, Wickramasuriya, Turlach & Hyndman 2020; Kim & Park
# 2011) and black-box checks against hts 6.0.3. See
# tests/testthat/test-hierarchy-reconcile.R.
#
# Three hts defects are fixed rather than reproduced: group rows holding numeric
# or logical values define their nodes by value, like text rows, instead of
# using the raw values as summing-matrix row positions; single-level standard
# hierarchies (one combo variable) reconcile instead of failing; and
# nonnegative reconciliation keeps the weights when one bottom series of a
# horizon stays positive (hts returned the unweighted value there).

# Feasibility tolerance of nonnegative reconciliation: reconciled values above
# minus this amount are accepted unclamped, matching hts; the dual condition
# uses the same tolerance on gradients expressed in forecast units.
hierarchy_reconcile_tolerance <- function() sqrt(.Machine$double.eps)

#' Build a hierarchy from bottom-level series
#'
#' Replaces `hts::hts()` and `hts::gts()`. Standard hierarchies take a node
#' list (top-level child count, then child counts per node of each level);
#' grouped hierarchies take a group matrix (one row per grouping variable, one
#' column per bottom series) or a saved `gmatrix`.
#'
#' @param input_data multivariate time series (or matrix) of bottom series,
#'   one column per series in hierarchy order
#' @param nodes node list for standard hierarchies, or group matrix /
#'   `gmatrix` for grouped hierarchies
#' @param forecast_approach `"standard_hierarchy"` or `"grouped_hierarchy"`
#'
#' @return a `finnts_hierarchy` list with `bottom` (the input), `labels`
#'   (series labels: `Total`, aggregates, then bottom names, with an
#'   unlist-style names attribute), `nodes` (the node object saved to
#'   `-hts_info`) and `members` (bottom column indices of each aggregate, in
#'   label order). Errors with hts's messages on inconsistent structures. No I/O.
#' @noRd
get_hts <- function(input_data,
                    nodes,
                    forecast_approach) {
  if (!is.matrix(input_data) || ncol(input_data) < 2L) {
    stop("Argument y must be a multivariate time series.", call. = FALSE)
  }
  bottom_names <- colnames(input_data)
  if (is.null(bottom_names)) {
    bottom_names <- paste("Series", seq_len(ncol(input_data)))
  }

  spec <- if (forecast_approach == "grouped_hierarchy") {
    grouped_hierarchy_spec(nodes, bottom_names)
  } else {
    standard_hierarchy_spec(nodes, bottom_names)
  }

  structure(
    list(bottom = input_data, labels = spec$labels, nodes = spec$nodes, members = spec$members),
    class = "finnts_hierarchy"
  )
}

#' Standard hierarchy labels, node object and aggregate membership
#'
#' Validates the node list as hts does (terminal count first, then each level
#' against its parent level) and names it `Level 1..k`, keeping each element's
#' type. Level 1 aggregates are labeled `A`, `B`, ... and deeper aggregates
#' append a letter to their parent's label; positions past 26 have no letter,
#' giving hts's `NA` labels (`NA`, `ANA`, `NAA`). Bottom series are assigned to
#' the last aggregate level in column order.
#'
#' @param nodes node list
#' @param bottom_names bottom series names, in column order
#'
#' @return list with `labels`, `nodes` and `members` (Total first, then each
#'   aggregate level in order). No I/O.
#' @noRd
standard_hierarchy_spec <- function(nodes, bottom_names) {
  if (!is.list(nodes)) {
    stop("Argument nodes must be a list.", call. = FALSE)
  }
  if (length(nodes[[1]]) != 1L) {
    stop("The root node cannot be empty.", call. = FALSE)
  }
  levels <- length(nodes)
  if (sum(nodes[[levels]]) != length(bottom_names)) {
    stop("The number of terminal nodes is not consistent with the number of bottom time series.",
      call. = FALSE
    )
  }
  for (i in seq_len(levels)[-1]) {
    if (length(nodes[[i]]) != sum(nodes[[i - 1L]])) {
      stop("The number of nodes for the level ", i - 2L, " is not equal to the number of series of level ",
        i - 1L, ".",
        call. = FALSE
      )
    }
  }
  names(nodes) <- paste("Level", seq_len(levels))

  # Bottom series under each aggregate node, from the deepest aggregate level
  # (whose child counts are the last node element) up to level 1.
  level_counts <- vector("list", levels - 1L)
  if (levels >= 2L) {
    level_counts[[levels - 1L]] <- as.integer(nodes[[levels]])
    for (level in rev(seq_len(levels - 2L))) {
      children <- as.integer(nodes[[level + 1L]])
      level_counts[[level]] <- as.integer(rowsum(level_counts[[level + 1L]],
        rep(seq_along(children), children),
        reorder = FALSE
      ))
    }
  }

  members <- list(seq_along(bottom_names))
  level_labels <- list()
  parent_labels <- NULL
  for (level in seq_len(levels - 1L)) {
    labels <- if (level == 1L) {
      LETTERS[seq_len(as.integer(nodes[[1]]))]
    } else {
      children <- as.integer(nodes[[level]])
      paste0(rep(parent_labels, children), LETTERS[sequence(children)])
    }
    level_labels[[level]] <- labels
    parent_labels <- labels
    ends <- cumsum(level_counts[[level]])
    starts <- ends - level_counts[[level]] + 1L
    members <- c(members, Map(seq.int, starts, ends))
  }

  label_list <- c(
    list("Total"),
    level_labels,
    list(unname(bottom_names))
  )
  names(label_list) <- paste("Level", seq_along(label_list) - 1L)

  list(labels = unlist(label_list), nodes = nodes, members = members)
}

#' Grouped hierarchy labels, group matrix and aggregate membership
#'
#' A saved `gmatrix` (rows `Total`, the groups, `Bottom`) is used as is. Raw
#' group rows are converted as hts does: text rows become codes in
#' first-appearance order, numeric and integer rows keep their values and
#' logical rows become integers. A `Total` row is added unless the first coded
#' row is all ones, and a `Bottom` row unless the last coded row is `1..m`; a
#' numeric row meeting either condition takes that role, while a text row
#' errors as in hts. Group nodes are the distinct values of each row in
#' first-appearance order, labeled `<row>/<value>`.
#'
#' @param groups group matrix or `gmatrix`
#' @param bottom_names bottom series names, in column order
#'
#' @return list with `labels`, `nodes` (the `gmatrix`) and `members`. No I/O.
#' @noRd
grouped_hierarchy_spec <- function(groups, bottom_names) {
  groups <- as.matrix(groups)
  m <- length(bottom_names)
  if (ncol(groups) != m) {
    stop("Argument groups must have one column per bottom series.", call. = FALSE)
  }

  if (inherits(groups, "gmatrix")) {
    gmatrix <- groups
    group_rows <- seq_len(nrow(gmatrix))[-c(1L, nrow(gmatrix))]
    row_values <- lapply(group_rows, function(i) gmatrix[i, ])
    row_names <- rownames(gmatrix)[group_rows]
  } else {
    if (is.null(rownames(groups))) {
      message("Argument gnames is missing and the default labels are used.")
      rownames(groups) <- paste0("G", seq_len(nrow(groups)))
    }
    coded <- groups
    if (is.character(groups)) {
      coded <- matrix(0L, nrow(groups), m, dimnames = dimnames(groups))
      for (i in seq_len(nrow(groups))) {
        coded[i, ] <- match(groups[i, ], unique(groups[i, ]))
      }
    } else if (is.logical(groups)) {
      storage.mode(coded) <- "integer"
    }
    dimnames(coded) <- list(rownames(groups), NULL)

    first_is_total <- all(coded[1L, ] == 1)
    last_is_bottom <- isTRUE(all(coded[nrow(coded), ] == seq_len(m)))
    if (is.character(groups) && (first_is_total || last_is_bottom)) {
      stop("length of 'dimnames' [1] not equal to array extent", call. = FALSE)
    }

    keep <- seq_len(nrow(coded))
    if (first_is_total) keep <- setdiff(keep, 1L)
    if (last_is_bottom) keep <- setdiff(keep, nrow(coded))
    # hts also rejects numeric rows whose first two rows are both all ones, whose
    # last two rows are both 1..m, or that leave no group row; finnts never
    # builds such matrices.
    if ((first_is_total && nrow(coded) >= 2L && all(coded[2L, ] == 1)) ||
      (last_is_bottom && nrow(coded) >= 2L && isTRUE(all(coded[nrow(coded) - 1L, ] == seq_len(m))))) {
      stop("length of 'dimnames' [1] not equal to array extent", call. = FALSE)
    }
    if (!length(keep)) {
      stop("subscript out of bounds", call. = FALSE)
    }
    row_values <- lapply(keep, function(i) groups[i, ])
    row_names <- rownames(groups)[keep]

    body <- coded[keep, , drop = FALSE]
    gmatrix <- rbind(
      if (first_is_total) coded[1L, , drop = FALSE] else matrix(1L, 1L, m),
      body,
      if (last_is_bottom) coded[nrow(coded), , drop = FALSE] else matrix(seq_len(m), 1L, m)
    )
    dimnames(gmatrix) <- list(c("Total", row_names, "Bottom"), bottom_names)
    class(gmatrix) <- "gmatrix"
  }

  label_list <- list("Total")
  members <- list(seq_len(m))
  for (i in seq_along(row_values)) {
    values <- unname(row_values[[i]])
    distinct <- unique(values)
    label_list[[i + 1L]] <- paste0(row_names[i], "/", as.character(distinct))
    members <- c(members, lapply(distinct, function(value) which(values == value)))
  }
  label_list[[length(label_list) + 1L]] <- unname(bottom_names)
  names(label_list) <- c("", row_names, "")

  list(labels = unlist(label_list), nodes = gmatrix, members = members)
}

#' Series labels of a hierarchy
#'
#' @param hierarchy object from `get_hts()`
#'
#' @return character vector of series labels (`Total`, aggregates, bottoms),
#'   as `colnames(hts::allts())` returned them. No I/O.
#' @noRd
hierarchy_labels <- function(hierarchy) {
  hierarchy$labels
}

#' All series of a hierarchy: aggregates followed by bottoms
#'
#' Replaces `hts::allts()`. Each aggregate is the sequential double-precision
#' sum of its member bottom series in column order, which reproduces hts's
#' values bit for bit; other summation orders can differ in the last digit.
#'
#' @param hierarchy object from `get_hts()`
#'
#' @return multivariate time series with the bottom series' time attributes and
#'   one column per label. No I/O.
#' @noRd
hierarchy_all_series <- function(hierarchy) {
  bottom <- unclass(hierarchy$bottom)
  bottom <- matrix(as.numeric(bottom), nrow = NROW(hierarchy$bottom))
  aggregates <- vapply(hierarchy$members, function(index) {
    total <- bottom[, index[1L]]
    for (j in index[-1L]) {
      total <- total + bottom[, j]
    }
    total
  }, numeric(nrow(bottom)))
  all_series <- cbind(matrix(aggregates, nrow = nrow(bottom)), bottom)
  attr(all_series, "dimnames") <- list(NULL, hierarchy$labels)
  time_attributes <- stats::tsp(hierarchy$bottom)
  if (is.null(time_attributes)) {
    time_attributes <- c(1, nrow(bottom), 1)
  }
  attr(all_series, "tsp") <- time_attributes
  class(all_series) <- c("mts", "ts", "matrix", "array")
  all_series
}

#' Summing matrix of a hierarchy
#'
#' Replaces `hts::smatrix()`: one row per series (aggregates, then bottoms),
#' one column per bottom series, with ones where a series includes a bottom.
#'
#' @param hierarchy object from `get_hts()`
#'
#' @return dense numeric 0/1 matrix without dimnames. No I/O.
#' @noRd
hierarchy_summing_matrix <- function(hierarchy) {
  m <- ncol(hierarchy$bottom)
  aggregate <- matrix(0, nrow = length(hierarchy$members), ncol = m)
  for (i in seq_along(hierarchy$members)) {
    aggregate[i, hierarchy$members[[i]]] <- 1
  }
  rbind(aggregate, diag(1, m))
}

#' Get the hierarchy node object saved with a run
#'
#' Replaces `hts::get_nodes()` and `hts::get_groups()`.
#'
#' @param hts_object object from `get_hts()`
#' @param forecast_approach forecast approach (unused; the object knows its type)
#'
#' @return the `Level` node list (standard) or `gmatrix` (grouped). No I/O.
#' @noRd
get_hts_nodes <- function(hts_object,
                          forecast_approach) {
  hts_object$nodes
}

#' Aggregate membership of a saved hierarchy, without bottom data
#'
#' @param nodes saved node list or `gmatrix`
#' @param groups `TRUE` for a grouped hierarchy
#'
#' @return list with `members` (bottom indices per aggregate) and `m` (number
#'   of bottom series). Errors on inconsistent structures. No I/O.
#' @noRd
hierarchy_members <- function(nodes, groups) {
  m <- if (groups) ncol(nodes) else sum(nodes[[length(nodes)]])
  names <- paste("Series", seq_len(m))
  spec <- if (groups) grouped_hierarchy_spec(nodes, names) else standard_hierarchy_spec(nodes, names)
  list(members = spec$members, m = m)
}

#' Reconcile hierarchical forecasts to the bottom level
#'
#' Replaces `hts::combinef(keep = "bottom")`. Weighted least squares with
#' precision `weights` (one per series, in label order): bottom forecasts
#' b = yb + Wb C' (Wa + C Wb C')^-1 (ya - C yb), with W = 1 / weights and C the
#' aggregate rows of the summing matrix, solved in the aggregate space with a
#' sparse Cholesky factor. With `nonnegative = TRUE`, negative base forecasts
#' are set to zero with hts's warning, rows whose least-squares result is
#' feasible within the tolerance are returned as is, and other rows are solved
#' by block principal pivoting on scale-free weights.
#'
#' @param fcasts matrix or multivariate time series of base forecasts, one row
#'   per horizon and one column per series in label order
#' @param nodes saved standard node list, or `NULL`
#' @param groups saved `gmatrix` or raw group matrix, or `NULL`
#' @param weights positive finite precision per series
#' @param nonnegative whether reconciled forecasts must be nonnegative
#'
#' @return matrix (least squares) or multivariate time series (nonnegative) of
#'   reconciled bottom forecasts without column names, as hts returned. Errors
#'   on missing or nonfinite forecasts, on weights that are not one positive
#'   finite value per series, and when pivoting does not converge. No I/O.
#' @noRd
reconcile_hierarchy <- function(fcasts,
                                nodes = NULL,
                                groups = NULL,
                                weights,
                                nonnegative = FALSE) {
  structure <- if (!is.null(groups)) hierarchy_members(groups, TRUE) else hierarchy_members(nodes, FALSE)
  m <- structure$m
  aggregate_count <- length(structure$members)
  series_count <- aggregate_count + m

  forecasts <- matrix(as.numeric(fcasts), nrow = NROW(fcasts))
  if (ncol(forecasts) != series_count) {
    stop("Argument fcasts requires all the forecasts.", call. = FALSE)
  }
  if (any(!is.finite(forecasts))) {
    stop("Reconciliation requires finite base forecasts for every hierarchy series.", call. = FALSE)
  }
  weights <- as.numeric(weights)
  if (length(weights) != series_count || any(!is.finite(weights) | weights <= 0)) {
    stop("Reconciliation requires one finite positive weight per hierarchy series.", call. = FALSE)
  }

  if (nonnegative && any(forecasts < 0)) {
    warning("Negative base forecasts are truncated to zero.", call. = FALSE)
    forecasts[forecasts < 0] <- 0
  }

  aggregate_index <- seq_len(aggregate_count)
  summing <- Matrix::sparseMatrix(
    i = rep(aggregate_index, lengths(structure$members)),
    j = unlist(structure$members),
    x = 1,
    dims = c(aggregate_count, m)
  )
  # Scale-free weights: reconciliation is invariant to a common factor.
  weights <- weights / max(weights)
  aggregate_weights <- weights[aggregate_index]
  bottom_weights <- weights[-aggregate_index]
  aggregate_forecasts <- forecasts[, aggregate_index, drop = FALSE]
  bottom_forecasts <- forecasts[, -aggregate_index, drop = FALSE]

  reconciled <- reconcile_wls(
    aggregate_forecasts, bottom_forecasts, summing,
    aggregate_weights, bottom_weights, rep(TRUE, m)
  )
  if (!nonnegative) {
    return(reconciled)
  }

  tolerance <- hierarchy_reconcile_tolerance()
  for (row in which(apply(reconciled, 1, function(values) any(values < -tolerance)))) {
    reconciled[row, ] <- reconcile_nonnegative_row(
      aggregate_forecasts[row, ], bottom_forecasts[row, ], summing,
      aggregate_weights, bottom_weights, reconciled[row, ] > 0, tolerance
    )
  }
  attr(reconciled, "tsp") <- c(1, nrow(reconciled), 1)
  class(reconciled) <- c("mts", "ts", "matrix", "array")
  reconciled
}

#' Weighted least squares reconciliation over a subset of free bottom series
#'
#' Bottom series outside `free` are fixed at zero. Uses the aggregate-space
#' identity b_F = yb_F + Wb_F C_F' K^-1 (ya - C_F yb_F),
#' K = Wa + C_F Wb_F C_F', with W = 1 / weights, factored after unit-diagonal
#' scaling and followed by refinement steps. Small systems whose weights span
#' more than ten orders of magnitude are solved by QR instead.
#'
#' @param aggregate_forecasts matrix of aggregate base forecasts (rows are
#'   horizons)
#' @param bottom_forecasts matrix of bottom base forecasts
#' @param summing sparse aggregate rows of the summing matrix
#' @param aggregate_weights,bottom_weights positive weights
#' @param free logical vector of free bottom series
#'
#' @return matrix of reconciled bottom forecasts, zero outside `free`. No I/O.
#' @noRd
reconcile_wls <- function(aggregate_forecasts,
                          bottom_forecasts,
                          summing,
                          aggregate_weights,
                          bottom_weights,
                          free) {
  result <- matrix(0, nrow(bottom_forecasts), ncol(bottom_forecasts))
  if (!any(free)) {
    return(result)
  }
  summing_free <- summing[, free, drop = FALSE]
  free_forecasts <- bottom_forecasts[, free, drop = FALSE]
  free_weights <- bottom_weights[free]
  # Weights spanning more than ten orders of magnitude make the normal
  # equations ill-conditioned; small systems then use a QR solve of the
  # weighted least squares problem, which does not square the condition number.
  weight_range <- range(c(aggregate_weights, free_weights))
  if (weight_range[2] / weight_range[1] > 1e10 &&
    (nrow(summing_free) + sum(free)) * sum(free) <= 250000) {
    design <- rbind(
      as.matrix(summing_free) * sqrt(aggregate_weights),
      diag(sqrt(free_weights), nrow = sum(free))
    )
    response <- rbind(
      t(aggregate_forecasts) * sqrt(aggregate_weights),
      t(free_forecasts) * sqrt(free_weights)
    )
    # LAPACK QR keeps every column; the default rank tolerance would drop
    # columns with tiny weights.
    result[, free] <- t(qr.coef(qr(design, LAPACK = TRUE), response))
    return(result)
  }
  bottom_variance <- 1 / free_weights
  system <- Matrix::Diagonal(x = 1 / aggregate_weights) +
    Matrix::tcrossprod(summing_free %*% Matrix::Diagonal(x = sqrt(bottom_variance)))
  # Unit-diagonal scaling keeps the factor accurate when weights span many
  # orders of magnitude, so the refinement steps below converge.
  scale <- 1 / sqrt(Matrix::diag(system))
  factor <- Matrix::Cholesky(
    Matrix::forceSymmetric(Matrix::Diagonal(x = scale) %*% system %*% Matrix::Diagonal(x = scale)),
    perm = TRUE, LDL = FALSE
  )
  # Solves `system %*% x = right_side` (one column per horizon) through the
  # scaled factor, undoing the unit-diagonal scaling on both sides.
  solve_system <- function(right_side) {
    scale * as.matrix(Matrix::solve(factor, scale * right_side, system = "A"))
  }

  # Applies the inverse normal matrix through the aggregate-space identity.
  apply_inverse <- function(values) {
    scaled <- sweep(values, 2, bottom_variance, "*")
    inner <- solve_system(t(as.matrix(Matrix::tcrossprod(scaled, summing_free))))
    scaled - sweep(as.matrix(Matrix::crossprod(inner, summing_free)), 2, bottom_variance, "*")
  }
  gap <- aggregate_forecasts - as.matrix(Matrix::tcrossprod(free_forecasts, summing_free))
  adjustment <- solve_system(t(gap))
  correction <- as.matrix(Matrix::crossprod(adjustment, summing_free))
  values <- free_forecasts + sweep(correction, 2, bottom_variance, "*")
  # Refinement steps on the normal-equation residual keep extreme weight
  # ratios accurate.
  for (step in 1:3) {
    aggregate_error <- aggregate_forecasts - as.matrix(Matrix::tcrossprod(values, summing_free))
    residual <- sweep(free_forecasts - values, 2, free_weights, "*") +
      as.matrix(sweep(aggregate_error, 2, aggregate_weights, "*") %*% summing_free)
    values <- values + apply_inverse(residual)
  }
  result[, free] <- values
  result
}

#' Nonnegative reconciliation of one horizon by block principal pivoting
#'
#' Kim & Park (2011) block principal pivoting with the full-exchange rule and
#' a backup rule after ten non-improving exchanges, as documented for hts
#' (`control.nn` defaults). A free bottom series is infeasible below
#' `-tolerance`; a fixed one when the objective's gradient, divided by the
#' normal-matrix diagonal to put it in forecast units, is below `-tolerance`.
#' When the free-set solve's own error (its largest scaled gradient on free
#' series, zero in exact arithmetic) exceeds a quarter of `tolerance`, the
#' threshold rises to four times that error, so rounding noise cannot flip a
#' series back and forth. That happens only for large hierarchies whose weights
#' span many orders of magnitude; otherwise decisions match hts. When pivoting
#' still cycles, the
#' Lawson-Hanson active-set method finishes the row. Unlike hts, a free set of
#' one bottom series keeps the reconciliation weights (hts returned the
#' unweighted value there).
#'
#' @param aggregate_forecasts,bottom_forecasts base forecasts of one horizon,
#'   already truncated at zero
#' @param summing sparse aggregate rows of the summing matrix
#' @param aggregate_weights,bottom_weights positive scale-free weights
#' @param free logical starting free set
#' @param tolerance feasibility tolerance
#'
#' @return numeric vector of reconciled bottom forecasts, exactly zero on the
#'   active set. Errors when neither method converges. No I/O.
#' @noRd
reconcile_nonnegative_row <- function(aggregate_forecasts,
                                      bottom_forecasts,
                                      summing,
                                      aggregate_weights,
                                      bottom_weights,
                                      free,
                                      tolerance) {
  m <- length(bottom_forecasts)
  full_exchanges <- 10L
  exchanges_left <- full_exchanges
  fewest_infeasible <- m + 1L
  aggregate_row <- matrix(aggregate_forecasts, nrow = 1L)
  bottom_row <- matrix(bottom_forecasts, nrow = 1L)
  # Gradients divided by the normal-matrix diagonal are in forecast units, so
  # one absolute tolerance serves free and fixed series at any weight.
  curvature <- bottom_weights + as.numeric(Matrix::crossprod(summing, aggregate_weights))

  for (iteration in seq_len(5L * m + 50L)) {
    values <- as.numeric(reconcile_wls(aggregate_row, bottom_row, summing, aggregate_weights, bottom_weights, free))
    aggregate_error <- as.numeric(summing %*% values) - aggregate_forecasts
    gradient <- bottom_weights * (values - bottom_forecasts) +
      as.numeric(Matrix::crossprod(summing, aggregate_weights * aggregate_error))
    scaled_gradient <- gradient / curvature
    solve_error <- if (any(free)) max(abs(scaled_gradient[free])) else 0
    limit <- max(tolerance, 4 * solve_error)
    infeasible <- (free & values < -limit) | (!free & scaled_gradient < -limit)
    count <- sum(infeasible)
    if (count == 0L) {
      values[!free] <- 0
      return(reconcile_nonnegative_polish(
        aggregate_forecasts, bottom_forecasts, summing,
        aggregate_weights, bottom_weights, free, values, scaled_gradient, tolerance
      ))
    }
    if (count < fewest_infeasible) {
      fewest_infeasible <- count
      exchanges_left <- full_exchanges
      free[infeasible] <- !free[infeasible]
    } else if (exchanges_left >= 1L) {
      exchanges_left <- exchanges_left - 1L
      free[infeasible] <- !free[infeasible]
    } else {
      last <- max(which(infeasible))
      free[last] <- !free[last]
    }
  }
  # Rounding can make pivoting cycle under extreme weight ratios; the
  # active-set method always converges to the same optimum.
  reconcile_nonnegative_active_set(
    aggregate_forecasts, bottom_forecasts, summing,
    aggregate_weights, bottom_weights, tolerance
  )
}

#' Free near-optimal bound series whose freed value is positive
#'
#' When weights span many orders of magnitude, the objective is nearly flat
#' along directions that move value between bottom series, so the gradient
#' sign of a bound series is rounding noise. Like the Lawson-Hanson method,
#' this decides on solved values instead: each bound series whose scaled
#' gradient is within `sqrt(tolerance)` of zero is freed in turn, and kept
#' when the free-set least squares solution stays feasible with it positive.
#' Freeing a series whose unconstrained value is positive cannot raise the
#' objective.
#'
#' @inheritParams reconcile_nonnegative_row
#' @param values current feasible reconciled values
#' @param scaled_gradient gradient divided by the normal-matrix diagonal
#'
#' @return numeric vector of reconciled bottom forecasts. No I/O.
#' @noRd
reconcile_nonnegative_polish <- function(aggregate_forecasts,
                                         bottom_forecasts,
                                         summing,
                                         aggregate_weights,
                                         bottom_weights,
                                         free,
                                         values,
                                         scaled_gradient,
                                         tolerance) {
  aggregate_row <- matrix(aggregate_forecasts, nrow = 1L)
  bottom_row <- matrix(bottom_forecasts, nrow = 1L)
  candidates <- which(!free & scaled_gradient < sqrt(tolerance))
  candidates <- candidates[order(scaled_gradient[candidates])]
  for (candidate in candidates) {
    trial_free <- free
    trial_free[candidate] <- TRUE
    trial <- as.numeric(reconcile_wls(aggregate_row, bottom_row, summing, aggregate_weights, bottom_weights, trial_free))
    if (trial[candidate] > tolerance && all(trial[trial_free] >= -tolerance)) {
      free <- trial_free
      values <- trial
    }
  }
  values[!free] <- 0
  values
}

#' Nonnegative reconciliation of one horizon by the Lawson-Hanson active-set method
#'
#' Fallback for `reconcile_nonnegative_row()`: adds the bottom series with the
#' most negative gradient to the free set, solves the free-set least squares
#' problem, and steps back to the feasible region when a free value turns
#' nonpositive. Each accepted step lowers the objective. When rounding leaves
#' the entering series at or below `tolerance` in its own solution, freeing it
#' cannot lower the objective (the step back would have length zero), so it is
#' skipped until the free set changes. With no series left to free, the values
#' meet the optimality conditions within `tolerance`.
#'
#' @inheritParams reconcile_nonnegative_row
#'
#' @return numeric vector of reconciled bottom forecasts, exactly zero on the
#'   active set. Errors when it does not converge within its step budget. No I/O.
#' @noRd
reconcile_nonnegative_active_set <- function(aggregate_forecasts,
                                             bottom_forecasts,
                                             summing,
                                             aggregate_weights,
                                             bottom_weights,
                                             tolerance) {
  m <- length(bottom_forecasts)
  aggregate_row <- matrix(aggregate_forecasts, nrow = 1L)
  bottom_row <- matrix(bottom_forecasts, nrow = 1L)
  # Gradient of the weighted objective at `values` (bottom-series units).
  gradient_at <- function(values) {
    aggregate_error <- as.numeric(summing %*% values) - aggregate_forecasts
    bottom_weights * (values - bottom_forecasts) +
      as.numeric(Matrix::crossprod(summing, aggregate_weights * aggregate_error))
  }
  free <- rep(FALSE, m)
  skipped <- rep(FALSE, m)
  values <- numeric(m)
  curvature <- bottom_weights + as.numeric(Matrix::crossprod(summing, aggregate_weights))
  gradient <- gradient_at(values) / curvature
  # Skipped entries do not count: each skips a different series, at most m
  # per free set.
  steps <- 0L
  while (steps < 3L * m + 10L) {
    candidates <- which(!free & !skipped & gradient < -tolerance)
    if (!length(candidates)) {
      return(values)
    }
    entering <- candidates[which.min(gradient[candidates])]
    free[entering] <- TRUE
    trial <- as.numeric(reconcile_wls(aggregate_row, bottom_row, summing, aggregate_weights, bottom_weights, free))
    if (!(trial[entering] > tolerance)) {
      free[entering] <- FALSE
      skipped[entering] <- TRUE
      next
    }
    steps <- steps + 1L
    repeat {
      if (all(trial[free] > 0)) {
        break
      }
      blocking <- free & trial <= 0
      step_size <- min(values[blocking] / (values[blocking] - trial[blocking]))
      values <- values + step_size * (trial - values)
      free <- free & values > 0
      values[!free] <- 0
      if (!any(free)) {
        trial <- values
        break
      }
      trial <- as.numeric(reconcile_wls(aggregate_row, bottom_row, summing, aggregate_weights, bottom_weights, free))
    }
    values <- trial
    skipped[] <- FALSE
    gradient <- gradient_at(values) / curvature
  }
  stop("Nonnegative reconciliation did not converge.", call. = FALSE)
}
