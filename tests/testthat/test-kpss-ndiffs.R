# kpss_ndiffs() replaced feasts::unitroot_ndiffs() in make_stationary() in
# finnts 0.8.0. Fixtures recorded from feasts 0.5.0 by
# tools/hts-parity-fixtures.R check that differencing orders are unchanged.

test_that("KPSS statistics and differencing orders match feasts", {
  fixture <- readRDS(testthat::test_path("fixtures", "feasts-ndiffs.rds"))
  for (index in seq_along(fixture$series)) {
    case <- fixture$series[[index]]
    info <- paste(index, case$kind)
    expect_equal(kpss_ndiffs(case$x), case$ndiffs, info = info)
    statistic <- kpss_statistic(case$x)
    if (is.nan(case$kpss[1])) {
      expect_true(is.nan(statistic), info = info)
    } else {
      expect_equal(statistic, case$kpss[1], tolerance = 1e-12, info = info)
    }
  }
  expect_length(fixture$series, 400L)
})

test_that("differencing orders follow the KPSS rule on simple series", {
  expect_identical(kpss_ndiffs(5 + 2 * seq_len(40)), 1L)
  expect_identical(kpss_ndiffs((seq_len(40))^2), 2L)
  expect_identical(kpss_ndiffs(rep(5, 20)), 0L)
  expect_identical(kpss_ndiffs(c(seq_len(10), NA, 12:40)), 1L)
})
