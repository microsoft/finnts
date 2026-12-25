# Independent dense reference for hierarchy reconciliation tests. Solves the
# weighted least squares problem min sum(weights * (forecast - S b)^2) with a QR
# factorisation of the weighted summing matrix, and its nonnegative version
# (negative base forecasts truncated to zero first, as production does) with the
# Lawson-Hanson active-set method on the same QR solves. It shares no code with
# reconcile_hierarchy(), so agreement checks the production solver.
#
# forecasts: matrix, one row per horizon and one column per hierarchy series.
# summing: dense summing matrix (series by bottom series).
# weights: positive precision per series.
# Returns a matrix of bottom forecasts, one row per horizon.
dense_reconcile_oracle <- function(forecasts, summing, weights, nonnegative = FALSE) {
  forecasts <- matrix(as.numeric(forecasts), nrow = NROW(forecasts))
  if (nonnegative) forecasts[forecasts < 0] <- 0
  design <- summing * sqrt(weights)
  t(vapply(seq_len(nrow(forecasts)), function(period) {
    response <- forecasts[period, ] * sqrt(weights)
    if (!nonnegative) {
      return(qr.coef(qr(design, LAPACK = TRUE), response))
    }
    lawson_hanson_nnls(design, response)
  }, numeric(ncol(summing))))
}

# Lawson-Hanson nonnegative least squares for min ||design x - response||,
# x >= 0, on dense QR solves. Returns the solution vector; after `max_steps`
# outer steps it returns the current iterate without signalling, so callers
# compare it with production results rather than trusting it blindly.
lawson_hanson_nnls <- function(design, response, max_steps = 1000L) {
  n <- ncol(design)
  free <- logical(n)
  solution <- numeric(n)
  gradient <- drop(crossprod(design, response - design %*% solution))
  tolerance <- max(abs(gradient), 1) * 1e-13
  for (step in seq_len(max_steps)) {
    if (!any(!free & gradient > tolerance)) break
    entering <- which(!free)[which.max(gradient[!free])]
    free[entering] <- TRUE
    repeat {
      trial <- numeric(n)
      trial[free] <- qr.coef(qr(design[, free, drop = FALSE], LAPACK = TRUE), response)
      if (all(trial[free] > 0)) break
      blocking <- free & trial <= 0
      step_size <- min(solution[blocking] / (solution[blocking] - trial[blocking]))
      solution <- solution + step_size * (trial - solution)
      free <- free & solution > 0
      solution[!free] <- 0
    }
    solution <- trial
    gradient <- drop(crossprod(design, response - design %*% solution))
  }
  solution
}
