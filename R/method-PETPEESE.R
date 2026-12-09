#' @title PET-PEESE (Precision-Effect Test and Precision-Effect Estimate with
#'  Standard Errors) Method
#'
#' @author František Bartoš \email{f.bartos96@@gmail.com}
#'
#' @description
#' Implements the Precision-Effect Test and Precision-Effect Estimate with
#' Standard Errors (PET-PEESE) regresses effect sizes against standard errors (PET) or
#' standard errors^2 (PEESE) to correct for publication bias. The intercept represents the bias-corrected
#' effect size estimate. Its confidence interval and p-value use the t
#' distribution with the residual degrees of freedom of the selected regression
#' (k - 2). See
#' \insertCite{stanley2014meta;textual}{PublicationBiasBenchmark} for details.
#'
#' @param method_name Method name (automatically passed)
#' @param data Data frame with yi (effect sizes) and sei (standard errors)
#' @param settings List of method settings (see Details)
#'
#' @details
#' The following settings are implemented \describe{
#'   \item{\code{"default"}}{
#'        (\code{conditional_alpha = 0.10}) reports the PEESE estimate when PET's
#'        effect is positive and its two-sided p-value is at most 0.10 (a
#'        one-sided test of a positive effect at 0.05), and the PET estimate
#'        otherwise, including when PET's effect is significantly negative. This
#'        is the rule of the simulation code of
#'        \insertCite{carter2019correcting;textual}{PublicationBiasBenchmark} and
#'        \insertCite{hong2021using;textual}{PublicationBiasBenchmark}.}
#' }
#'
#' @return Data frame with PET-PEESE results
#'
#' @references
#'  \insertAllCited{}
#'
#' @examples
#' # Generate some example data
#' data <- data.frame(
#'   yi = c(0.2, 0.3, 0.1, 0.4, 0.25),
#'   sei = c(0.1, 0.15, 0.08, 0.12, 0.09)
#' )
#'
#' # Apply PETPEESE method
#' result <- run_method("PETPEESE", data)
#' print(result)
#'
#' @export
method.PETPEESE <- function(method_name, data, settings) {

  # Extract data
  effect_sizes    <- data$yi
  standard_errors <- data$sei

  # check input
  if (length(effect_sizes) < 3)
    stop("At least 3 estimates required for PET-PEESE analysis", call. = FALSE)

  if (stats::var(standard_errors) <= 0)
    stop("No variance in standard errors", call. = FALSE)


  pet_model <- stats::lm(effect_sizes ~ standard_errors, weights = 1/standard_errors^2)

  # Extract PET's effect size estimate and two-sided test p-value
  PET_estimate <- stats::coef(pet_model)[["(Intercept)"]]
  PET_pval     <- summary(pet_model)$coefficients["(Intercept)", "Pr(>|t|)"]

  if (is.na(PET_pval))
    stop("The PET test of the effect is not defined", call. = FALSE)

  # Directional rule: PEESE only for a positive PET effect significant at
  # conditional_alpha; a significantly negative PET effect keeps PET
  if (PET_pval <= settings[["conditional_alpha"]] && PET_estimate > 0) {
    petpeese_model  <- stats::lm(effect_sizes ~ I(standard_errors^2), weights = 1/standard_errors^2)
    selected_method <- "PEESE"
  } else {
    petpeese_model  <- pet_model
    selected_method <- "PET"
  }

  # Extract results
  coefficients    <- stats::coef(petpeese_model)
  se_coefficients <- summary(petpeese_model)$coefficients[, "Std. Error"]
  p_values        <- summary(petpeese_model)$coefficients[, "Pr(>|t|)"]

  # The intercept represents the bias-corrected effect size
  estimate         <- coefficients[1]
  estimate_se      <- se_coefficients[1]
  estimate_p       <- p_values[1]
  bias_coefficient <- coefficients[2]
  bias_p_value     <- p_values[2]

  # Calculate confidence interval with the t quantile of the selected model's
  # residual df, matching the t-test p-value
  t_crit       <- stats::qt(0.975, df = stats::df.residual(petpeese_model))
  estimate_lci <- estimate - t_crit * estimate_se
  estimate_uci <- estimate + t_crit * estimate_se

  convergence <- TRUE
  note        <- NA

  return(data.frame(
    method           = method_name,
    estimate         = estimate,
    standard_error   = estimate_se,
    ci_lower         = estimate_lci,
    ci_upper         = estimate_uci,
    p_value          = estimate_p,
    BF               = NA,
    convergence      = convergence,
    note             = note,
    bias_coefficient = bias_coefficient,
    bias_p_value     = bias_p_value,
    selected_method  = selected_method
  ))
}

#' @export
method_settings.PETPEESE <- function(method_name) {

  settings <- list(
    "default" = list(conditional_alpha = 0.10)
  )

  return(settings)
}

#' @export
method_extra_columns.PETPEESE <- function(method_name)
  c("bias_coefficient", "bias_p_value", "selected_method")
