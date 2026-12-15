# test-propagate_uncertainty.R

library(testthat)
library(data.table)

# Test data setup
setup_test_data <- function() {
  data.table(
    location = c("A", "B", "C", "D"),
    comp_mean = c(10.5, 15.2, 8.7, 12.3),
    comp_se = c(1.2, 1.8, 0.9, 1.5),
    ref_mean = c(8.3, 12.1, 9.2, 10.8),
    ref_se = c(1.0, 1.5, 1.1, 1.3)
  )
}

setup_ci_data <- function() {
  data.table(
    outcome = c("Death", "Hospitalization", "ICU"),
    comp_rate = c(1.5, 3.2, 2.1),
    comp_lower = c(1.2, 2.8, 1.8),
    comp_upper = c(1.9, 3.7, 2.5),
    ref_rate = c(1.0, 2.1, 1.8),
    ref_lower = c(0.8, 1.8, 1.5),
    ref_upper = c(1.3, 2.5, 2.2)
  )
}

test_that("Basic functionality works with SE inputs", {
  dt <- setup_test_data()

  result <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_mean",
    comp_se_col = "comp_se",
    ref_mean_col = "ref_mean",
    ref_se_col = "ref_se",
    draws = 1000,
    seed = 123
  )

  # Check that new columns are added
  expect_true("contrast" %in% names(result))
  expect_true("contrast_se" %in% names(result))
  expect_true("contrast_lower" %in% names(result))
  expect_true("contrast_upper" %in% names(result))
  expect_true("contrast_pvalue" %in% names(result))

  # Check dimensions
  expect_equal(nrow(result), 4)

  # Check that results are numeric and finite
  expect_true(all(is.finite(result$contrast)))
  expect_true(all(is.finite(result$contrast_se)))
  expect_true(all(result$contrast_se > 0))
})

test_that("CI-only inputs work correctly", {
  dt <- setup_ci_data()

  result <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_rate",
    comp_lower_col = "comp_lower",
    comp_upper_col = "comp_upper",
    ref_mean_col = "ref_rate",
    ref_lower_col = "ref_lower",
    ref_upper_col = "ref_upper",
    draws = 1000,
    seed = 123
  )

  expect_true(all(is.finite(result$contrast)))
  expect_equal(nrow(result), 3)
})

test_that("Ratio contrasts work", {
  dt <- setup_test_data()

  result <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_mean",
    comp_se_col = "comp_se",
    ref_mean_col = "ref_mean",
    ref_se_col = "ref_se",
    contrast_fn = function(x, y) x / y,
    draws = 1000,
    seed = 123
  )

  # Ratios should be positive
  expect_true(all(result$contrast > 0))
})

test_that("Lognormal distribution works", {
  dt <- setup_test_data()

  result <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_mean",
    comp_se_col = "comp_se",
    ref_mean_col = "ref_mean",
    ref_se_col = "ref_se",
    dist = "lognormal",
    draws = 1000,
    seed = 123
  )

  expect_true(all(is.finite(result$contrast)))
})

test_that("Input validation works", {
  dt <- setup_test_data()

  # Missing required column
  expect_error(
    propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "nonexistent",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se"
    ),
    "Missing required columns"
  )

  # Invalid distribution
  expect_error(
    propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      dist = "gamma"
    ),
    "dist must be 'normal' or 'lognormal'"
  )

  # Too few draws
  expect_error(
    propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      draws = 50
    ),
    "draws must be at least 100"
  )

  # Invalid alpha
  expect_error(
    propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      alpha = 1.5
    ),
    "alpha must be between 0 and 1"
  )

  # Invalid input_ci_level values
  expect_error(
    propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      input_ci_level = 1.5
    ),
    "input_ci_level must be a single numeric value between 0 and 1"
  )

  expect_error(
    propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      input_ci_level = -0.05
    ),
    "input_ci_level must be a single numeric value between 0 and 1"
  )

  expect_error(
    propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      input_ci_level = c(0.90, 0.95)
    ),
    "input_ci_level must be a single numeric value between 0 and 1"
  )

  # Not a data.table
  expect_no_warning(
    propagate_uncertainty(
      ph.estimates = setDF(copy(dt)),
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se"
    )
  )

  # Empty data.table
  expect_error(
    propagate_uncertainty(
      ph.estimates = data.table(),
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se"
    ),
    "ph.estimates cannot be empty"
  )

  # Missing uncertainty info
  expect_error(
    propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      ref_mean_col = "ref_mean"
    ),
    "Must provide either comp_se_col OR both comp_lower_col and comp_upper_col"
  )
})

test_that("Warning for both SE and CI provided", {
  dt <- setup_test_data()
  dt[, comp_lower := comp_mean - 1.96 * comp_se]
  dt[, comp_upper := comp_mean + 1.96 * comp_se]

  expect_warning(
    propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      comp_lower_col = "comp_lower",
      comp_upper_col = "comp_upper",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      draws = 1000
    ),
    "Comparator has both SE and CI; prioritizing SE"
  )
})

test_that("All missing uncertainty data produces appropriate warning", {
  dt <- data.table(
    location = "test",
    comp_mean = 5.0,
    comp_se = NA,
    ref_mean = 3.0,
    ref_se = NA
  )

  expect_warning(
    result <- propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      draws = 1000
    ),
    "insufficient uncertainty information"
  )
})

test_that("Zero standard errors are treated as known values, without a warning", {
  dt <- setup_test_data()
  dt[1, comp_se := 0]

  expect_no_warning(
    result <- propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      draws = 10000,
      seed = 123
    )
  )

  # All of the row's uncertainty comes from the reference (SE = 1.0)
  expect_equal(nrow(result), 4)
  expect_equal(result$contrast_se[1], 1.0, tolerance = 0.05)
})

test_that("A target with SE = 0 gives constant draws, without a warning", {
  dt <- data.table(comp = 12, comp_se = 1.5, target = 10, target_se = 0)

  expect_no_warning(
    result <- propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp", comp_se_col = "comp_se",
      ref_mean_col = "target", ref_se_col = "target_se",
      draws = 50000, seed = 98104
    )
  )

  # Subtracting a constant leaves the comparator's SE unchanged
  expect_equal(result$contrast_se, 1.5, tolerance = 0.02)
  expect_equal(result$contrast, 2, tolerance = 0.02)
})

test_that("Normal CIs with a lower bound of 0 or below propagate uncertainty", {
  # Reproducible example from issue 540: a small proportion, 0.01 [0, 0.03]
  dt <- data.table(comp = 0.01, comp_lo = 0, comp_hi = 0.03,
                   ref = 0.05, ref_lo = 0.03, ref_hi = 0.07)
  expected_se <- sqrt(2 * (0.04 / (2 * qnorm(0.975)))^2) # both CIs are 0.04 wide

  expect_no_warning(
    result <- propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp", comp_lower_col = "comp_lo", comp_upper_col = "comp_hi",
      ref_mean_col = "ref", ref_lower_col = "ref_lo", ref_upper_col = "ref_hi",
      dist = "normal", draws = 50000, seed = 98104
    )
  )
  expect_equal(result$contrast_se, expected_se, tolerance = 0.02)

  # A negative lower bound, e.g., a difference of -0.5 [-1.2, 0.2]
  dt_neg <- data.table(comp = -0.5, comp_lo = -1.2, comp_hi = 0.2,
                       ref = 0, ref_se = 0.1)
  result_neg <- propagate_uncertainty(
    ph.estimates = dt_neg,
    comp_mean_col = "comp", comp_lower_col = "comp_lo", comp_upper_col = "comp_hi",
    ref_mean_col = "ref", ref_se_col = "ref_se",
    dist = "normal", draws = 50000, seed = 98104
  )
  expected_se_neg <- sqrt((1.4 / (2 * qnorm(0.975)))^2 + 0.1^2)
  expect_equal(result_neg$contrast_se, expected_se_neg, tolerance = 0.02)
})

test_that("Lognormal CIs with a lower bound of 0 or below still warn", {
  dt <- data.table(comp = 0.01, comp_lo = 0, comp_hi = 0.03,
                   ref = 0.05, ref_lo = 0.03, ref_hi = 0.07)

  expect_warning(
    propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp", comp_lower_col = "comp_lo", comp_upper_col = "comp_hi",
      ref_mean_col = "ref", ref_lower_col = "ref_lo", ref_upper_col = "ref_hi",
      dist = "lognormal", draws = 1000, seed = 98104
    ),
    "insufficient uncertainty information"
  )
})

test_that("Extremely wide confidence intervals work", {
  dt <- data.table(
    location = "test",
    comp_rate = 2.0,
    comp_lower = 0.001,  # Very wide CI
    comp_upper = 1000.0,
    ref_rate = 1.0,
    ref_lower = 0.1,
    ref_upper = 10.0
  )

  expect_no_error(
    result <- propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_rate",
      comp_lower_col = "comp_lower",
      comp_upper_col = "comp_upper",
      ref_mean_col = "ref_rate",
      ref_lower_col = "ref_lower",
      ref_upper_col = "ref_upper",
      draws = 1000,
      seed = 123
    )
  )

  expect_true(result$contrast_se > 0)
})

test_that("Partially missing CI bounds are handled appropriately", {
  dt <- setup_test_data()

  # Test #1: Missing upper bound for comparator
  dt1 <- copy(dt)
  dt1[, comp_lower := comp_mean - 1.96 * comp_se]
  dt1[, comp_upper := NA]  # Missing upper bound
  dt1[, comp_se := NULL]   # Remove SE so it must use CI

  expect_warning(
    result1 <- propagate_uncertainty(
      ph.estimates = dt1,
      comp_mean_col = "comp_mean",
      comp_lower_col = "comp_lower",
      comp_upper_col = "comp_upper",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      draws = 1000,
      seed = 123
    ),
    "insufficient uncertainty information"
  )

  # Test #2: Missing lower bound for reference
  dt2 <- copy(dt)
  dt2[, ref_lower := NA]  # Missing lower bound
  dt2[, ref_upper := ref_mean + 1.96 * ref_se]
  dt2[, ref_se := NULL]   # Remove SE so it must use CI

  expect_warning(
    result2 <- propagate_uncertainty(
      ph.estimates = dt2,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_lower_col = "ref_lower",
      ref_upper_col = "ref_upper",
      draws = 1000,
      seed = 123
    ),
    "insufficient uncertainty information"
  )

  # Should still return results but with warnings
  expect_equal(nrow(result1), 4)
  expect_equal(nrow(result2), 4)
})

test_that("Convergence check works", {
  dt <- setup_test_data()

  result <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_mean",
    comp_se_col = "comp_se",
    ref_mean_col = "ref_mean",
    ref_se_col = "ref_se",
    draws = 50000,
    convergence_check = TRUE,
    seed = 123
  )

  conv_results <- attr(result, "convergence_check")
  expect_true(!is.null(conv_results))
  expect_true("prop_converged" %in% names(conv_results))
})

test_that("Different p-value methods work", {
  dt <- setup_test_data()

  result_prop <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_mean",
    comp_se_col = "comp_se",
    ref_mean_col = "ref_mean",
    ref_se_col = "ref_se",
    pvalue_method = "proportion",
    draws = 1000,
    seed = 123
  )

  result_ttest <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_mean",
    comp_se_col = "comp_se",
    ref_mean_col = "ref_mean",
    ref_se_col = "ref_se",
    pvalue_method = "ttest",
    draws = 1000,
    seed = 123
  )

  expect_true(all(is.finite(result_prop$contrast_pvalue)))
  expect_true(all(is.finite(result_ttest$contrast_pvalue)))
  expect_true(all(result_prop$contrast_pvalue >= 0 & result_prop$contrast_pvalue <= 1))
  expect_true(all(result_ttest$contrast_pvalue >= 0 & result_ttest$contrast_pvalue <= 1))
})

test_that("Metadata is preserved", {
  dt <- setup_test_data()

  result <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_mean",
    comp_se_col = "comp_se",
    ref_mean_col = "ref_mean",
    ref_se_col = "ref_se",
    draws = 1000,
    dist = "normal"
  )

  params <- attr(result, "propagate_uncertainty_params")
  expect_equal(params$dist, "normal")
  expect_equal(params$draws, 1000)
  expect_equal(params$alpha, 0.05)
})

test_that("Handle infinite values from division by zero", {
  dt <- data.table(
    location = "test",
    comp_mean = 5.0,
    comp_se = 0.5,
    ref_mean = 0.0,  # This will cause division by zero
    ref_se = 0
  )

  expect_warning(
    result <- propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      contrast_fn = function(x, y) x / y,
      draws = 1000,
      seed = 123
    ),
    "infinite values in calculated contrasts"
  )

  # Should handle infinites by converting to NA
  expect_true(is.na(result$contrast) || is.finite(result$contrast))
})

test_that("Handle missing values in inputs", {
  dt <- setup_test_data()
  dt[1, comp_mean := NA]

  expect_warning(
    result <- propagate_uncertainty(
      ph.estimates = dt,
      comp_mean_col = "comp_mean",
      comp_se_col = "comp_se",
      ref_mean_col = "ref_mean",
      ref_se_col = "ref_se",
      draws = 1000
    ),
    "rows have missing point estimates"
  )

  expect_equal(nrow(result), 4)
})

test_that("Differences more or less match normal approx (using SE)", {
  dt <- data.table(
    location = "test",
    comp_mean = 15.0,
    comp_se = 2.0,
    ref_mean = 10.0,
    ref_se = 1.5
  )

  # Calc expected difference using normal approx
  expected_diff <- 15.0 - 10.0
  expected_se <- sqrt(2.0^2 + 1.5^2)
  expected_lower <- expected_diff - 1.96 * expected_se
  expected_upper <- expected_diff + 1.96 * expected_se

  result <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_mean",
    comp_se_col = "comp_se",
    ref_mean_col = "ref_mean",
    ref_se_col = "ref_se",
    contrast_fn = function(x, y) x - y,
    dist = "normal",
    draws = 50000, # arbitrary stinkin' big number to get stability
    seed = 98104
  )

  # Check that results are similar to normal approximation
  expect_equal(result$contrast, expected_diff, tolerance = 0.05)
  expect_equal(result$contrast_se, expected_se, tolerance = 0.05)
  expect_equal(result$contrast_lower, expected_lower, tolerance = 0.05)
  expect_equal(result$contrast_upper, expected_upper, tolerance = 0.05)
})

test_that("Differences more or less match normal approx (with CI)", {
  dt <- data.table(
    location = "test",
    comp_rate = 8.5,
    comp_lower = 8.5 - 1.96 * 1.2,
    comp_upper = 8.5 + 1.96 * 1.2,
    ref_rate = 6.0,
    ref_lower = 6.0 - 1.96 * 0.8,
    ref_upper = 6.0 + 1.96 * 0.8
  )

  # Calc expected difference using normal approx
  expected_diff <- 8.5 - 6.0
  expected_se <- sqrt(1.2^2 + 0.8^2)
  expected_lower <- expected_diff - 1.96 * expected_se
  expected_upper <- expected_diff + 1.96 * expected_se

  result <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_rate",
    comp_lower_col = "comp_lower",
    comp_upper_col = "comp_upper",
    ref_mean_col = "ref_rate",
    ref_lower_col = "ref_lower",
    ref_upper_col = "ref_upper",
    contrast_fn = function(x, y) x - y,
    dist = "normal",
    draws = 50000,
    seed = 98104
  )

  # Check that results are similar to normal approximation
  expect_equal(result$contrast, expected_diff, tolerance = 0.05)
  expect_equal(result$contrast_se, expected_se, tolerance = 0.05)
  expect_equal(result$contrast_lower, expected_lower, tolerance = 0.05)
  expect_equal(result$contrast_upper, expected_upper, tolerance = 0.05)
})

test_that("Ratios more or less match delta method (with SE)", {
  # Create test data with moderate values to avoid extreme ratios
  dt <- data.table(
    location = "test",
    comp_mean = 3.0,
    comp_se = 0.3,
    ref_mean = 2.0,
    ref_se = 0.2
  )

  # For Ratio = X / Y, assuming X and Y are independent:
  # Var(Ratio) ≈ (μx / μy)^2 * [ (σx / μx)^2 + (σy / μy)^2 ]
  # a.k.a., Var(Ratio) ≈ Ratio^2 * (CV_x^2 + CV_y^2)
  # so, SE(Ratio) ≈ Ratio * sqrt((CV_x^2 + CV_y^2))
  expected_ratio <- 3.0 / 2.0  # = 1.5
  cv_comp <- 0.3 / 3.0  # coefficient of variation for comp
  cv_ref <- 0.2 / 2.0   # coefficient of variation for ref
  expected_cv_ratio <- sqrt(cv_comp^2 + cv_ref^2)  # CV of ratio
  expected_se_ratio <- expected_ratio * expected_cv_ratio
  expected_lower <- expected_ratio - 1.96 * expected_se_ratio
  expected_upper <- expected_ratio + 1.96 * expected_se_ratio

  result <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_mean",
    comp_se_col = "comp_se",
    ref_mean_col = "ref_mean",
    ref_se_col = "ref_se",
    contrast_fn = function(x, y) x / y,
    dist = "normal",
    draws = 50000,
    seed = 98104
  )

  # Check that results are similar to delta method
  # (Note: tolerances are higher for ratios due to non-linearity)
  expect_equal(result$contrast, expected_ratio, tolerance = 0.05)
  expect_equal(result$contrast_se, expected_se_ratio, tolerance = 0.05)
  expect_equal(result$contrast_lower, expected_lower, tolerance = 0.05)
  expect_equal(result$contrast_upper, expected_upper, tolerance = 0.05)
})

test_that("Ratios are more or less reasonable with lognormal distributions", {
  dt <- data.table(
    location = "test",
    comp_rate = 4.0,
    comp_lower = 3.2,
    comp_upper = 5.0,
    ref_rate = 2.0,
    ref_lower = 1.7,
    ref_upper = 2.4
  )

  # Calc approx SE on log scale (log_upper-log_lower = 2 * 1.96 * log_se)
  comp_se_log <- (log(5.0) - log(3.2)) / (2 * 1.96)
  ref_se_log <- (log(2.4) - log(1.7)) / (2 * 1.96)

  # Expected log ratio and its SE
  expected_log_ratio <- log(4.0) - log(2.0)
  expected_se_log_ratio <- sqrt(comp_se_log^2 + ref_se_log^2)

  # CI is symmetric on log scale
  expected_log_lower <- expected_log_ratio - 1.96 * expected_se_log_ratio
  expected_log_upper <- expected_log_ratio + 1.96 * expected_se_log_ratio

  # Convert back to original scale
  expected_ratio <- exp(expected_log_ratio)
  expected_lower <- exp(expected_log_lower)
  expected_upper <- exp(expected_log_upper)

  result <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_rate",
    comp_lower_col = "comp_lower",
    comp_upper_col = "comp_upper",
    ref_mean_col = "ref_rate",
    ref_lower_col = "ref_lower",
    ref_upper_col = "ref_upper",
    contrast_fn = function(x, y) x / y,
    dist = "lognormal", # this is what is different vs the previous 3 tests
    draws = 50000,
    seed = 123
  )

  # Check that results are reasonable
  expect_equal(result$contrast, expected_ratio, tolerance = 0.05)
  expect_equal(result$contrast_lower, expected_lower, tolerance = 0.05)
  expect_equal(result$contrast_upper, expected_upper, tolerance = 0.05)
})

test_that("input_ci_level works correctly with different CI widths", {
  # Create data & estimates with 90% CIs (z = 1.645)
  dt_90 <- data.table(
    location = "test",
    comp_rate = 8.5,
    comp_lower = 8.5 - 1.645 * 1.2,  # 90% CI
    comp_upper = 8.5 + 1.645 * 1.2,
    ref_rate = 6.0,
    ref_lower = 6.0 - 1.645 * 0.8,
    ref_upper = 6.0 + 1.645 * 0.8
  )

  result_90 <- propagate_uncertainty(
    ph.estimates = dt_90,
    comp_mean_col = "comp_rate",
    comp_lower_col = "comp_lower",
    comp_upper_col = "comp_upper",
    ref_mean_col = "ref_rate",
    ref_lower_col = "ref_lower",
    ref_upper_col = "ref_upper",
    input_ci_level = 0.90,  # Correctly specify 90% CIs
    draws = 50000,
    seed = 98104
  )

  # Same data but with 95% CIs (z = 1.96)
  dt_95 <- data.table(
    location = "test",
    comp_rate = 8.5,
    comp_lower = 8.5 - 1.96 * 1.2,  # 95% CI
    comp_upper = 8.5 + 1.96 * 1.2,
    ref_rate = 6.0,
    ref_lower = 6.0 - 1.96 * 0.8,
    ref_upper = 6.0 + 1.96 * 0.8
  )

  result_95 <- propagate_uncertainty(
    ph.estimates = dt_95,
    comp_mean_col = "comp_rate",
    comp_lower_col = "comp_lower",
    comp_upper_col = "comp_upper",
    ref_mean_col = "ref_rate",
    ref_lower_col = "ref_lower",
    ref_upper_col = "ref_upper",
    input_ci_level = 0.95,  # Correctly specify 95% CIs
    draws = 50000,
    seed = 98104
  )

  # Both should give similar results since they represent the same underlying uncertainty (SE)
  expect_equal(result_90$contrast, result_95$contrast, tolerance = 0.1)
  expect_equal(result_90$contrast_se, result_95$contrast_se, tolerance = 0.1)

  # Now test MISSPECIFICATION: use 90% CIs but tell function they're 95%
  result_90_misspec <- propagate_uncertainty(
    ph.estimates = dt_90,
    comp_mean_col = "comp_rate",
    comp_lower_col = "comp_lower",
    comp_upper_col = "comp_upper",
    ref_mean_col = "ref_rate",
    ref_lower_col = "ref_lower",
    ref_upper_col = "ref_upper",
    input_ci_level = 0.95,  # WRONG ... actually 90% CIs
    draws = 50000,
    seed = 98104
  )

  # Misspecification should produce DIFFERENT (narrower) SE
  expect_true(result_90_misspec$contrast_se < result_90$contrast_se)

  # Amount of misspecification should be proportionate to the ratio of zscores (1.645/1.96)
  expect_equal(result_90_misspec$contrast_se / result_90$contrast_se,
               1.645/1.96, tolerance = 0.05)
})

test_that("alpha controls output CI width independently", {
  dt <- data.table(
    location = "test",
    comp_rate = 8.5,
    comp_lower = 8.5 - 1.96 * 1.2,  # Input: 95% CI
    comp_upper = 8.5 + 1.96 * 1.2,
    ref_rate = 6.0,
    ref_lower = 6.0 - 1.96 * 0.8,
    ref_upper = 6.0 + 1.96 * 0.8
  )

  # Get results with 95% output CI (alpha = 0.05)
  result_95 <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_rate",
    comp_lower_col = "comp_lower",
    comp_upper_col = "comp_upper",
    ref_mean_col = "ref_rate",
    ref_lower_col = "ref_lower",
    ref_upper_col = "ref_upper",
    alpha = 0.05,  # 95% output CI
    input_ci_level = 0.95,
    draws = 50000,
    seed = 98104
  )

  # Get results with 90% output CI (alpha = 0.10)
  result_90 <- propagate_uncertainty(
    ph.estimates = dt,
    comp_mean_col = "comp_rate",
    comp_lower_col = "comp_lower",
    comp_upper_col = "comp_upper",
    ref_mean_col = "ref_rate",
    ref_lower_col = "ref_lower",
    ref_upper_col = "ref_upper",
    alpha = 0.10,  # 90% output CI
    input_ci_level = 0.95,  # Input still 95%
    draws = 50000,
    seed = 98104
  )

  # Point estimates and SE should be identical
  expect_equal(result_95$contrast, result_90$contrast, tolerance = 0.01)
  expect_equal(result_95$contrast_se, result_90$contrast_se, tolerance = 0.01)

  # But CI width should differ
  ci_width_95 <- result_95$contrast_upper - result_95$contrast_lower
  ci_width_90 <- result_90$contrast_upper - result_90$contrast_lower

  # 90% CI should be narrower than 95% CI
  expect_true(ci_width_90 < ci_width_95)

  # Ratio should be proportionate to the ratio of zscores (1.645/1.96) (think through the algebra, everything else cancels out)
  expect_equal(ci_width_90 / ci_width_95, 1.645/1.96, tolerance = 0.05)

})

