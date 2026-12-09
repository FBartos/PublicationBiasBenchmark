# Synthetic fits for the scoring tests: every repetition converged, with an interval and a
# test that retains the null.
scoring_test_fits <- function(method, n_repetitions, conditions = 1:2) {
  grid <- expand.grid(repetition_id = seq_len(n_repetitions), condition_id = conditions)
  data.frame(method = method, method_setting = "default", condition_id = grid$condition_id,
             repetition_id = grid$repetition_id, estimate = 0.5, ci_lower = 0, ci_upper = 1,
             p_value = 0.5, convergence = TRUE, stringsAsFactors = FALSE)
}

# Condition 1 is the null matched to the alternative condition 2.
scoring_test_conditions <- data.frame(condition_id = 1:2, mean_effect = c(0, 0.5))

# Score one measure of method A from the synthetic fits in a temporary resources directory
# (B replaces A when replacement is requested) and return the row of condition 2.
scoring_test_score <- function(measure_name, fits, n_repetitions, replacement = FALSE) {
  root <- withr::local_tempdir()
  local_mocked_bindings(
    .get_path = function() root,
    retrieve_dgm_results = function(dgm_name, method, method_setting, ...) fits[[method]]
  )
  replacements <- if (replacement) list("A-default" = list(method = "B", method_setting = "default"))
  compute_single_measure("no_bias", measure_name, "A", "default", conditions = scoring_test_conditions,
                         measure_fun = measure(measure_name), measure_mcse_fun = measure_mcse(measure_name),
                         method_replacements = replacements, n_repetitions = n_repetitions)
  file   <- paste0(measure_name, if (replacement) "-replacement", ".csv")
  scores <- utils::read.csv(file.path(root, "no_bias", "measures", file))
  scores[scores$condition_id == 2, ]
}

test_that("likelihood ratios score only the converged fits of the matched null condition", {
  fits <- list(A = scoring_test_fits("A", 8))
  null <- fits$A$condition_id == 1
  rep  <- fits$A$repetition_id
  # Null: one of the four converged fits rejects; all four non-converged fits reject
  fits$A$p_value[null & rep == 1]      <- 0.01
  fits$A$convergence[null & rep > 4]   <- FALSE
  fits$A$p_value[null & rep > 4]       <- 0.01
  # Alternative: six of the eight converged fits reject
  fits$A$p_value[!null & rep <= 6]     <- 0.01

  positive <- scoring_test_score("positive_likelihood_ratio", fits, n_repetitions = 8)
  expect_equal(positive$positive_likelihood_ratio, log(0.75 / 0.25))
  expect_equal(positive$positive_likelihood_ratio_mcse, positive_likelihood_ratio_mcse(tp = 6, fp = 1, fn = 2, tn = 3))
  expect_equal(positive$n_valid, 12)

  negative <- scoring_test_score("negative_likelihood_ratio", fits, n_repetitions = 8)
  expect_equal(negative$negative_likelihood_ratio, log(0.25 / 0.75))
  expect_equal(negative$negative_likelihood_ratio_mcse, negative_likelihood_ratio_mcse(tp = 6, fp = 1, fn = 2, tn = 3))
  expect_equal(negative$n_valid, 12)
})
