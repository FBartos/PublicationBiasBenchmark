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

test_that("AK reports two-sided t-test p-values with the df of its interval", {

  data <- data.frame(
    yi  = c(-0.45, 0.50, -0.28, 0.21, 0.00, 0.57, -0.07, 0.00, 0.57, 0.32,
            -0.22, 0.57,  0.00, 0.01, 0.37, -0.29, -0.12, 0.17, 0.10, -0.24),
    sei = c( 0.26, 0.24,  0.29, 0.12, 0.11, 0.21,  0.18, 0.20, 0.17, 0.14,
             0.23, 0.25,  0.12, 0.16, 0.30,  0.12,  0.21, 0.11, 0.29,  0.11)
  )

  for (setting in c("AK1", "AK2")) {
    result <- run_method("AK", data, setting)
    df     <- nrow(data) - if (setting == "AK1") 3 else 5
    expect_true(result$convergence, info = setting)
    expect_equal(result$p_value,
                 2 * stats::pt(-abs(result$estimate / result$standard_error), df),
                 info = setting)
    expect_equal(result$ci_upper,
                 result$estimate + stats::qt(0.975, df) * result$standard_error,
                 info = setting)
  }
})

test_that("weighted-regression methods report t-based confidence intervals", {

  data <- data.frame(
    yi  = c(0.32, 0.25, 0.41, 0.18, 0.55, 0.12, 0.60, 0.29, 0.75, 0.05),
    sei = c(0.05, 0.08, 0.10, 0.06, 0.20, 0.09, 0.25, 0.12, 0.30, 0.15)
  )
  data$w <- 1 / data$sei^2

  # the interval must equal confint() of the regression that supplies the estimate
  expect_confint <- function(result, model, label) {
    expect_true(result$convergence, info = label)
    expect_equal(c(result$ci_lower, result$ci_upper),
                 unname(stats::confint(model)["(Intercept)", ]), info = label)
  }

  wls_model   <- stats::lm(yi ~ 1, data = data, weights = w)
  pet_model   <- stats::lm(yi ~ sei, data = data, weights = w)
  peese_model <- stats::lm(yi ~ I(sei^2), data = data, weights = w)
  expect_confint(run_method("WLS",   data), wls_model,   "WLS")
  expect_confint(run_method("PET",   data), pet_model,   "PET")
  expect_confint(run_method("PEESE", data), peese_model, "PEESE")

  result_petpeese <- run_method("PETPEESE", data)
  expect_confint(result_petpeese,
                 if (result_petpeese$selected_method == "PET") pet_model else peese_model,
                 "PETPEESE")

  # WAAP: the WLS regression of the adequately powered studies
  result_waap  <- run_method("WAAPWLS", data)
  high_powered <- stats::coef(wls_model)[[1]] / 2.8 >= data$sei
  expect_equal(result_waap$selected_method, "WAAP")
  expect_confint(result_waap,
                 stats::lm(yi ~ 1, data = data[high_powered, ], weights = w),
                 "WAAPWLS")

  # WAAP fallback: no adequately powered study, so the WLS regression of all studies
  mirrored        <- transform(data, yi = -yi)
  result_fallback <- run_method("WAAPWLS", mirrored)
  expect_equal(result_fallback$selected_method, "WLS")
  expect_confint(result_fallback, stats::lm(yi ~ 1, data = mirrored, weights = w), "WAAPWLS fallback")

  # WILS: the WLS regression of the retained studies
  for (setting in c("default", "example")) {
    result_wils <- run_method("WILS", data, setting)
    retained    <- .method_WILS_compute(data$yi, data$sei, version = method_settings("WILS")[[setting]]$version)$data_trimmed
    expect_equal(result_wils$n_removed, nrow(data) - nrow(retained), info = setting)
    expect_confint(result_wils,
                   stats::lm(d ~ 1, data = retained, weights = 1 / retained$sed^2),
                   paste("WILS", setting))
  }
})

test_that("PET-PEESE switches to PEESE only for a significantly positive PET effect", {

  # PET intercept significantly negative (two-sided p <= 0.10)
  data <- data.frame(
    yi  = c(-0.10, 0.02, 0.15, 0.20, 0.38, 0.41, 0.62, 0.70, 0.83, 0.98),
    sei = c( 0.05, 0.10, 0.15, 0.20, 0.25, 0.30, 0.35, 0.40, 0.45, 0.50)
  )
  pet_model <- stats::lm(yi ~ sei, data = data, weights = 1 / sei^2)
  pet_test  <- summary(pet_model)$coefficients["(Intercept)", ]
  expect_lt(pet_test[["Estimate"]], 0)
  expect_lte(pet_test[["Pr(>|t|)"]], 0.10)

  result <- run_method("PETPEESE", data)
  expect_equal(result$selected_method, "PET")
  expect_equal(result$estimate, pet_test[["Estimate"]])
  expect_equal(result$p_value,  pet_test[["Pr(>|t|)"]])
  expect_equal(c(result$ci_lower, result$ci_upper), unname(stats::confint(pet_model)["(Intercept)", ]))

  # mirrored data: PET intercept significantly positive, so PEESE is reported
  mirrored    <- transform(data, yi = -yi)
  peese_model <- stats::lm(yi ~ I(sei^2), data = mirrored, weights = 1 / sei^2)
  result      <- run_method("PETPEESE", mirrored)
  expect_equal(result$selected_method, "PEESE")
  expect_equal(result$estimate, stats::coef(peese_model)[[1]])

  # an undefined PET test is a failure, whatever the sign of the PET effect
  result <- run_method("PETPEESE", data.frame(yi = rep(0, 5), sei = c(0.1, 0.2, 0.3, 0.4, 0.5)))
  expect_false(result$convergence)
})

test_that("WILS fails when trimming leaves a single study", {

  # three significant studies: both settings trim two of them
  data <- data.frame(
    yi  = c(0.402, 0.630, 0.3225),
    sei = c(0.200, 0.300, 0.1500)
  )

  for (setting in c("default", "example")) {
    retained <- .method_WILS_compute(data$yi, data$sei, version = method_settings("WILS")[[setting]]$version)$data_trimmed
    expect_equal(nrow(retained), 1, info = setting)

    result <- run_method("WILS", data, setting, silent = TRUE)
    expect_false(result$convergence, info = setting)
    expect_true(is.na(result$estimate), info = setting)
    expect_true(is.na(result$n_removed), info = setting)
    expect_match(result$note, "WILS trimmed the data to a single study", fixed = TRUE, info = setting)
  }
})
