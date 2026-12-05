bootstrap_fixture <- function() {
  x <- seq(0.001, 0.012, length.out = 12)
  data.frame(
    Concentration = x,
    Absorbance = ifelse(x <= 0.006, 0.08 + 15 * x, 0.17 + 3 * (x - 0.006)) +
      c(-0.001, 0.001, 0, -0.001, 0.001, 0, 0.001, -0.001, 0, 0.001, -0.001, 0)
  )
}

test_that("bootstrap rejects impossible breakpoint estimates", {
  valid <- CMCStatR:::.cmc_is_valid_bootstrap_breakpoint
  observed_range <- c(0.001, 0.012)

  expect_false(valid(NA_real_, observed_range))
  expect_false(valid(Inf, observed_range))
  expect_false(valid(-0.001, observed_range))
  expect_false(valid(0, observed_range))
  expect_false(valid(0.0005, observed_range))
  expect_false(valid(0.013, observed_range))
  expect_true(valid(0.006, observed_range))
})

test_that("bootstrap keeps exactly the requested valid breakpoint estimates", {
  d <- bootstrap_fixture()
  result <- CMCStatR:::.cmc_bootstrap(d, reps = 200L, seed = 42L)

  expect_length(result$estimates, 200L)
  expect_equal(result$successful, 200L)
  expect_true(all(is.finite(result$estimates)))
  expect_true(all(result$estimates > 0))
  expect_true(all(result$estimates >= min(d$Concentration)))
  expect_true(all(result$estimates <= max(d$Concentration)))
  expect_gte(result$attempts, result$successful)
})

test_that("bootstrap summaries and plot use the validated estimate vector", {
  d <- bootstrap_fixture()
  result <- CMCStatR:::.cmc_bootstrap(d, reps = 200L, seed = 42L)

  expect_equal(result$mean, mean(result$estimates))
  expect_equal(result$median, stats::median(result$estimates))
  expect_equal(result$percentile_CI, CMCStatR:::.cmc_ci(result$estimates))
  expect_equal(result$plot$data$CMC, result$estimates)
  expect_true(all(is.na(result$BCa_CI)) ||
    all(result$BCa_CI >= min(result$estimates) & result$BCa_CI <= max(result$estimates)))
})

test_that("bootstrap restores the caller random-number state", {
  set.seed(123)
  before <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  CMCStatR:::.cmc_bootstrap(bootstrap_fixture(), reps = 200L, seed = 42L)
  expect_identical(get(".Random.seed", envir = .GlobalEnv, inherits = FALSE), before)
})

test_that("bootstrap and leave-one-out retain only physically admissible estimates", {
  d <- bootstrap_fixture()
  boot <- CMCStatR:::.cmc_bootstrap(d, reps = 200L, seed = 42L)
  loo <- CMCStatR:::.cmc_leave_one_out(d)

  expect_identical(boot$estimator, "exhaustive two-line RSS")
  expect_true(all(boot$estimates >= min(d$Concentration) & boot$estimates <= max(d$Concentration)))
  expect_true(all(is.na(loo$table$CMC) |
    (loo$table$CMC >= min(d$Concentration) & loo$table$CMC <= max(d$Concentration))))
})
