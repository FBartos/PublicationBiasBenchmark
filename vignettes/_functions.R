### Utilities ----
# Format method names consistently across plots and tables
format_method_label <- function(method, setting) {
  paste0(method, " (", setting, ")")
}

# Local/Remote pathing with nested child paths is extremely buggy. This function makes sure that all paths are properly set
child_path <- function(x) {
  # 1) Prefer the directory of the currently knitted Rmd (works for pkgdown/knitr in CI and locally)
  p <- tryCatch({
    here_dir <- dirname(knitr::current_input(dir = TRUE))
    file.path(here_dir, x)
  }, error = function(e) "")
  if (is.character(p) && length(p) == 1 && nzchar(p) && file.exists(p)) {
    return(normalizePath(p, winslash = "/", mustWork = TRUE))
  }

  # 2) Try to get the package name safely (for installed builds)
  pkg <- tryCatch(utils::packageName(), error = function(e) NULL)
  if (is.null(pkg) || length(pkg) != 1 || is.na(pkg) || !nzchar(pkg)) {
    pkg <- tryCatch(desc::desc_get("Package")[[1]], error = function(e) NA_character_)
  }

  # 3) Try the installed vignettes dir (works when pkgdown builds from an installed copy)
  if (!is.null(pkg) && is.character(pkg) && nzchar(pkg)) {
    p <- tryCatch(system.file("vignettes", x, package = pkg), error = function(e) "")
    if (is.character(p) && length(p) == 1 && nzchar(p) && file.exists(p)) {
      return(normalizePath(p, winslash = "/", mustWork = TRUE))
    }
  }

  # 4) Fallback to source tree heuristics without requiring rprojroot
  candidates <- c(
    file.path("vignettes", x),
    file.path(getwd(), "vignettes", x)
  )
  candidates <- candidates[file.exists(candidates)]
  if (length(candidates)) {
    return(normalizePath(candidates[[1]], winslash = "/", mustWork = TRUE))
  }

  stop(sprintf("Could not resolve child path for '%s'", x))
}

### Tables ----
create_ranking_table <- function(rankings_conditional, rankings_replacement,
                                  tables_conditional, tables_replacement,
                                  measure, common_scale = TRUE) {

  # Determine value column label based on measure type and common_scale
  # Measures that depend on common_scale
  if (measure %in% c("RMSE", "Bias", "Emp_se", "CI_width", "interval_score")) {
    value_label <- if (common_scale) "Value" else "Mean Rank"
  }
  # Log-transformed measures
  else if (measure %in% c("pos_LR", "neg_LR")) {
    value_label <- "Log Value"
  }
  # All other measures always use "Value"
  else {
    value_label <- "Value"
  }

  # Get ordering indices
  order_conditional <- order(rankings_conditional[[measure]])
  order_replacement <- order(rankings_replacement[[measure]])

  # Create the table data frame
  table_data <- data.frame(
    Rank_Convergence   = rankings_conditional[[measure]][order_conditional],
    Method_Convergence = format_method_label(rankings_conditional$Method,
                                             rankings_conditional$Setting)[order_conditional],
    Value_Convergence  = tables_conditional[[measure]][order_conditional],
    Rank_Replacement   = rankings_replacement[[measure]][order_replacement],
    Method_Replacement = format_method_label(rankings_replacement$Method,
                                             rankings_replacement$Setting)[order_replacement],
    Value_Replacement  = tables_replacement[[measure]][order_replacement]
  )
  # show methods without a value (mean of no scores is NaN) as missing
  table_data[is.na(table_data)] <- NA

  # Create table with kableExtra
  kbl_table <- kableExtra::kbl(
    table_data,
    col.names = c("Rank", "Method", value_label, "Rank", "Method", value_label),
    digits = 3
  )
  kbl_table <- kableExtra::add_header_above(
    kbl_table,
    c("Conditional on Convergence" = 3, "Replacement if Non-Convergence" = 3)
  )
  kbl_table <- kableExtra::kable_paper(kbl_table, "hover", full_width = FALSE)

  return(kbl_table)
}

make_table_summary <- function(results, common_scale = TRUE) {

  table_summary <- do.call(rbind, lapply(unique(results$label), function(ml)
    with(results[results$label == ml,],
         data.frame(
           "Method"         = unique(method),
           "Setting"        = unique(method_setting),
           "Convergence"    = mean(convergence),
           "Bias"           = if (common_scale) mean(abs(bias),    na.rm = TRUE) else mean(bias_rank,         na.rm = TRUE),
           "Emp_se"         = if (common_scale) mean(empirical_se, na.rm = TRUE) else mean(empirical_se_rank, na.rm = TRUE),
           "RMSE"           = if (common_scale) mean(rmse,         na.rm = TRUE) else mean(rmse_rank,         na.rm = TRUE),
           "Coverage"       = mean(coverage, na.rm = TRUE),
           "CI_width"       = if (common_scale) mean(mean_ci_width,  na.rm = TRUE) else mean(mean_ci_width_rank,  na.rm = TRUE),
           "interval_score" = if (common_scale) mean(interval_score, na.rm = TRUE) else mean(interval_score_rank, na.rm = TRUE),
           "Error"          = mean(power[H0],  na.rm = TRUE),
           "Power"          = mean(power[!H0], na.rm = TRUE),
           "neg_LR"         = mean(negative_likelihood_ratio[!H0], na.rm = TRUE),
           "pos_LR"         = mean(positive_likelihood_ratio[!H0], na.rm = TRUE)
         ))
  ))

  return(table_summary)
}
make_rank_summary  <- function(table_summary, applicable) {

  rank_summary <- table_summary
  applies      <- applicable[format_method_label(table_summary$Method, table_summary$Setting), , drop = FALSE]

  # lower is better (Bias is the mean absolute bias or the mean rank of the absolute bias)
  rank_summary$Bias           <- rank_methods(table_summary$Bias,           applies[, "bias"])
  rank_summary$Emp_se         <- rank_methods(table_summary$Emp_se,         applies[, "empirical_se"])
  rank_summary$RMSE           <- rank_methods(table_summary$RMSE,           applies[, "rmse"])
  rank_summary$Error          <- rank_methods(table_summary$Error,          applies[, "power"])
  rank_summary$CI_width       <- rank_methods(table_summary$CI_width,       applies[, "mean_ci_width"])
  rank_summary$neg_LR         <- rank_methods(table_summary$neg_LR,         applies[, "negative_likelihood_ratio"])
  rank_summary$interval_score <- rank_methods(table_summary$interval_score, applies[, "interval_score"])

  # higher is better
  rank_summary$Convergence    <- rank_methods(-table_summary$Convergence,   applies[, "convergence"])
  rank_summary$Coverage       <- rank_methods(-table_summary$Coverage,      applies[, "coverage"])
  rank_summary$Power          <- rank_methods(-table_summary$Power,         applies[, "power"])
  rank_summary$pos_LR         <- rank_methods(-table_summary$pos_LR,        applies[, "positive_likelihood_ratio"])

  return(rank_summary)
}

### Rankings ----
# A measure applies to a method when the method has a score for it in at least
# one condition (p-curve, for example, has no confidence interval or test).
# Returns a logical matrix with one row per method label and one column per measure.
measure_applicability <- function(results) {
  measures <- c("convergence", "bias", "empirical_se", "rmse", "coverage", "mean_ci_width",
                "interval_score", "power", "positive_likelihood_ratio", "negative_likelihood_ratio")
  applicable <- lapply(measures, function(measure) tapply(!is.na(results[[measure]]), results$label, any))
  applicable <- do.call(cbind, applicable)
  colnames(applicable) <- measures
  return(applicable)
}

# Rank methods on a score where lower is better (callers negate or transform the
# score, so the direction stays visible where they rank). Methods without a score:
#  (a) the measure does not apply to the method: rank NA, left out of the ranking;
#  (b) the measure applies but none of the method's fits could be scored here
#      (e.g., it failed to converge): ranked last among the methods with a score.
# No method is ranked when none has a score (e.g., power in a subset of null conditions).
rank_methods <- function(score, applies) {
  if (all(is.na(score)))
    return(rep(NA_real_, length(score)))
  ranks <- rank(score, ties.method = "min", na.last = "keep")
  ranks[is.na(score) & applies] <- sum(!is.na(score)) + 1
  ranks[!applies] <- NA
  return(ranks)
}

# Rank methods within each condition of each DGM (see rank_methods); `applies`
# is one column of measure_applicability(), named by method label
rank_by_condition <- function(results, score, applies) {
  ranks     <- rep(NA_real_, nrow(results))
  condition <- paste0(results$dgm_name, "-", results$condition_id)
  for (this_condition in unique(condition)) {
    in_condition        <- condition == this_condition
    ranks[in_condition] <- rank_methods(score[in_condition], applies[results$label[in_condition]])
  }
  return(ranks)
}

### Plots ----
create_raincloud_plot <- function(data, y_var, y_label, ylim_range = NULL, reference_line = NULL, title_text = NULL, rank = FALSE) {
  # Generate colors for methods (using a color palette); assign them in
  # case-insensitive alphabetical order so colors do not depend on row order
  method_labels <- unique(data$label)
  method_labels <- method_labels[order(tolower(method_labels), method_labels)]
  method_colors <- hcl.colors(n = length(method_labels), "Batlow", alpha = 0.7)
  names(method_colors) <- method_labels

  # Cap values at axis limits if ylim_range is provided
  if (!rank && !is.null(ylim_range)) {
    data[[y_var]] <- pmax(ylim_range[1], pmin(ylim_range[2], data[[y_var]]))
  }

  ## create slightly different plots for ordinary and rank variables
  if (rank) {
    y_var   <- paste0(y_var, "_rank")
    y_label <- paste0("Rank(", y_label, ")")
    tab <- table(data$label, data[,y_var])
    rank_props <- as.data.frame(prop.table(tab, margin = 1) * 100)
    colnames(rank_props) <- c("label", y_var, "percentage")
    rank_props <- rank_props[!is.na(rank_props$percentage) & rank_props$percentage > 0,] # remove empty ranks and methods without ranks
    rank_props[,y_var] <- as.numeric(as.character(rank_props[,y_var]))
    p <- ggplot(data, aes(x = label, y = .data[[y_var]], fill = label, color = label)) +
      geom_point(data = rank_props, aes(size = percentage)) +
      geom_boxplot(
        width = 0.6,
        outlier.shape = NA,
        alpha = 0.7,
        median.linewidth = 1,
        median.colour = "#000000CC"
      )
  } else {
    p <- ggplot(data, aes(x = label, y = .data[[y_var]], fill = label, color = label)) +
      ggdist::stat_halfeye(
        adjust = 0.5,
        width = 0.6,
        .width = 0,
        justification = -0.2,
        point_colour = NA,
        alpha = 0.7
      ) +
      geom_boxplot(
        width = 0.15,
        outlier.shape = NA,
        alpha = 0.7
      ) +
      geom_point(
        position = position_jitter(width = 0.05, height = 0),
        size = 1,
        alpha = 0.3
      )
  }
  p <- p +
    scale_fill_manual(values = method_colors) +
    scale_color_manual(values = method_colors) +
    labs(
      x = "",
      y = y_label,
      title = title_text
    )

  # Add reference line if provided
  if (!rank && !is.null(reference_line)) {
    p <- p + geom_hline(yintercept = reference_line, linetype = "dashed", alpha = 0.7)
  }

  p <- p +
    theme_minimal() +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
      axis.text.y = element_text(size = 10),
      axis.title.x = element_text(size = 12),
      axis.title.y = element_text(size = 12),
      panel.grid.minor = element_blank()
    )

  # Set y-axis limits if provided
  if (!rank && !is.null(ylim_range)) {
    p <- p + coord_flip(ylim = ylim_range)
  } else {
    p <- p + coord_flip()
  }

  return(p)
}
### Texts ----
generic_overview_text   <- function(dgm_names, results) {

  dgm_names <- sapply(dgm_names, function(name) {
    # Check if name ends with a 4-digit number
    if (grepl("\\d{4}$", name)) {
      # Extract year from end
      name_year <- sub(".*?(\\d{4})$", "\\1", name)
      name_name <- sub("\\d{4}$", "", name)
      sprintf("[%s (%s)](../reference/dgm.%s.html)", name_name, name_year, name)
    } else {
      sprintf("[%s](../reference/dgm.%s.html)", name, name)
    }
    }, USE.NAMES = FALSE)

  if (length(dgm_names) == 1) {
    dgm_names <- paste0(dgm_names, " data-generating mechanism")
  } else if (length(dgm_names) == 2) {
    dgm_names <- paste0(paste0(dgm_names, collapse = " and "), " data-generating mechanisms")
  } else if (length(dgm_names) > 2) {
    dgm_names <- paste0(paste0(dgm_names[-length(dgm_names)], collapse = ", "), ", and ", dgm_names[length(dgm_names)], " data-generating mechanisms")
  }

  if (nrow(results) == 0)
    stop("The subset contains no conditions; check the values used to select it.")
  n_conditions <- length(unique(paste0(results$dgm_name, "-", results$condition_id)))

  text <- sprintf(
    "These results are based on %1$s with a total of %2$i conditions.",
    dgm_names,
    n_conditions
    )

  return(text)
}
conditional_text        <- function() {
  paste(
    'The results below are conditional on method convergence.',
    'Note that the methods might differ in convergence rate and are therefore not compared on the same data sets.'
  )
}
method_replacement_text <- function() {
  paste(
    'The results below incorporate method replacement to handle non-convergence.',
    'If a method fails to converge, its results are replaced with the results from a simpler method (e.g., random-effects meta-analysis without publication bias adjustment).',
    'This emulates what a data analyst may do in practice in case a method does not converge.',
    'However, note that these results do not correspond to "pure" method performance as they might combine multiple different methods.',
    'See [Method Replacement Strategy](Results_Method_Replacement.html) for details of the method replacement specification.'
  )
}
