# Value tests of the method wrappers: each wrapper's output is compared with an
# independent calculation on a small fixed dataset.

test_that("p-uniform reports two-sided p-values of the test of no effect", {

  data <- data.frame(
    yi  = c(0.50, 0.60, 0.45, 0.30, 0.70, 0.20, 0.05, 0.15),
    sei = c(0.20, 0.25, 0.15, 0.12, 0.30, 0.10, 0.15, 0.20)
  )

  # original p-uniform: twice the one-tailed p-value of puniform::puniform()
  fit_original <- puniform::puniform(yi = data$yi, vi = data$sei^2, method = "P", side = "right")
  result       <- run_method("puniform", data, "default")
  expect_true(result$convergence)
  expect_equal(result$p_value, min(1, 2 * fit_original$pval.0))

  # p-uniform*: the likelihood-ratio p-value is already two-sided
  fit_star    <- puniform::puni_star(yi = data$yi, vi = data$sei^2, method = "ML", side = "right")
  result_star <- run_method("puniform", data, "star")
  expect_equal(result_star$p_value, fit_star$pval.0)
})
