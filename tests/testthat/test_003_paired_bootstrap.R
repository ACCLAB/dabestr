test_that("paired bootstraps keep measurements together", {
  x <- seq(10, 120, by = 10)
  change <- c(1, 2, 1, 3, 2, 1, 2, 3, 1, 2, 3, 2)
  n <- length(x)
  df <- data.frame(
    id = rep(seq_len(n), 2),
    visit = rep(c("first", "last"), each = n),
    value = c(x, x + change)
  )

  for (mode in c("baseline", "sequential")) {
    obj <- dabestr::load(
      df, x = visit, y = value, idx = c("first", "last"),
      paired = mode, id_col = id, resamples = 1000
    )
    result <- dabestr::mean_diff(obj, perm_count = 20)
    draws <- result$boot_result$bootstraps[[1]]

    expect_equal(result$boot_result$difference, mean(change))
    expect_true(all(draws >= min(change) & draws <= max(change)))
    expect_gt(stats::sd(draws), 0)
    expect_gt(stats::sd(result$baseline_ec_boot_result$bootstraps[[1]]), 0)
  }
})

test_that("constant paired differences keep the interval columns", {
  result <- get_boot_row(1:10, 4:13, effect_size_mean_func, 123, 200, TRUE, "a", "b", 95)
  expect_equal(c(result$pct_ci_low, result$pct_ci_high), c(3, 3))
  expect_equal(c(result$bca_ci_low, result$bca_ci_high), c(NA_real_, NA_real_))
})
