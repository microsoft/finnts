# foreach operator for par_start() mocks. For each loop it records what
# doParallel would export to every worker: foreach::getexports() on the loop
# body, the same call doParallel makes, excluding the loop's own arguments.
# It then runs the loop sequentially with %do%. `measure` turns the list of
# exported objects into one number. Returns an environment: use `$operator`
# as the mocked foreach operator and read `$values`, one entry per loop.
foreach_export_recorder <- function(measure) {
  state <- new.env()
  state$values <- integer()
  state$operator <- function(obj, ex) {
    body <- substitute(ex)
    envir <- parent.frame()
    exports <- new.env()
    foreach::getexports(body, exports, envir, bad = union(obj$noexport, obj$argnames))
    state$values <- c(state$values, measure(as.list(exports)))
    eval(bquote(foreach::`%do%`(.(obj), .(body))), envir)
  }
  state
}

# Measure for foreach_export_recorder(): total rows of exported data frames
# that have every column in `columns`.
exported_rows_with <- function(columns) {
  function(exports) {
    rows <- vapply(exports, function(value) {
      if (is.data.frame(value) && all(columns %in% names(value))) nrow(value) else 0L
    }, integer(1))
    sum(rows)
  }
}

# foreach operator for par_start() mocks that records the values a loop
# receives for its `item` argument (the whole list, evaluated as foreach
# would) and then runs the loop sequentially with %do%. Returns an
# environment: use `$operator` as the mocked foreach operator and read
# `$values`, one list per loop.
foreach_item_recorder <- function(item) {
  state <- new.env()
  state$values <- list()
  state$operator <- function(obj, ex) {
    body <- substitute(ex)
    envir <- parent.frame()
    state$values[[length(state$values) + 1L]] <- eval(obj$args[[item]], obj$evalenv)
    eval(bquote(foreach::`%do%`(.(obj), .(body))), envir)
  }
  state
}
