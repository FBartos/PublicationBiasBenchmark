# Compute Performance Measures

This function provides a modular and extensible way to compute
performance measures (PM) for Data-Generating Mechanisms (DGMs). It
handles different types of measures and automatically determines the
required arguments for each measure function.

## Usage

``` r
compute_single_measure(
  dgm_name,
  measure_name,
  method,
  method_setting,
  conditions,
  measure_fun,
  measure_mcse_fun,
  power_test_type = "p_value",
  estimate_col = "estimate",
  true_effect_col = "mean_effect",
  ci_lower_col = "ci_lower",
  ci_upper_col = "ci_upper",
  p_value_col = "p_value",
  bf_col = "BF",
  convergence_col = "convergence",
  power_threshold_p_value = 0.05,
  power_threshold_bayes_factor = 10,
  method_replacements = NULL,
  n_repetitions = 1000,
  overwrite = FALSE,
  results_source = c("local", "release"),
  release = NULL,
  replacement_source = NULL,
  ...
)
```

## Arguments

- dgm_name:

  Character string specifying the DGM name

- measure_name:

  Name of the measure to compute (e.g., "bias", "mse")

- method:

  Character vector of method names

- method_setting:

  Character vector of method settings, must be same length as method

- conditions:

  Data frame of conditions from dgm_conditions(). If NULL, the selected
  release's conditions on the current interface scale are used when
  `results_source = "release"` and `dgm_conditions(dgm_name)` otherwise.
  With local results and release replacements the package's conditions
  are used, and the release replacement results must cover each of them
  (missing repetitions are an error).

- measure_fun:

  Function to compute the measure

- measure_mcse_fun:

  Function to compute the MCSE for the measure

- power_test_type:

  Character vector specifying the test type for power computation:
  "p_value" (default), "bayes_factor", or "ci" for each method. The "ci"
  option is intended for methods reporting only confidence intervals and
  rejects H0 if the confidence interval excludes zero. If a single value
  is provided, it is repeated for all methods.

- estimate_col:

  Character string specifying the column name containing parameter
  estimates. Default is "estimate"

- true_effect_col:

  Character string specifying the column name in conditions data frame
  containing true effect sizes. Default is "mean_effect"

- ci_lower_col:

  Character string specifying the column name containing lower
  confidence interval bounds. Default is "ci_lower"

- ci_upper_col:

  Character string specifying the column name containing upper
  confidence interval bounds. Default is "ci_upper"

- p_value_col:

  Character string specifying the column name containing p-values.
  Default is "p_value"

- bf_col:

  Character string specifying the column name containing Bayes factors.
  Default is "BF"

- convergence_col:

  Character string specifying the column name containing convergence
  indicators. Default is "convergence"

- power_threshold_p_value:

  Numeric threshold for power computation with p-values. Default is 0.05
  (reject H0 if p \< 0.05).

- power_threshold_bayes_factor:

  Numeric threshold for power computation with Bayes factors. Default is
  10 (reject H0 if BF \> 10)

- method_replacements:

  Named list of replacement method specifications. Each element should
  be named with the "method-method_setting" combination (e.g.,
  "RMA-default") and contain a named list with:

  - `method`: Character vector of replacement method names

  - `method_setting`: Character vector of replacement method settings
    (same length as methods)

  - `power_test_type`: Optional character vector of power test types for
    each replacement method (same length as methods). If not specified,
    uses the main power_test_type parameter

  If multiple elements are specified within the vectors, these
  replacements are applied consecutively in case the previous
  replacements also failed to converge. A method without an entry is
  scored without replacement. Defaults to `NULL`, i.e., omitting
  repetitions without converged results on method-by-method basis.

- n_repetitions:

  Number of repetitions in each condition. Used to verify that the
  results contain all repetitions (an error is thrown if any repetition
  is missing) and for method replacement. Defaults to `1000`.

- overwrite:

  Logical indicating whether to overwrite existing results. If FALSE
  (default), will skip computation for method-measure combinations that
  already exist

- results_source:

  Where the results of the computed methods come from: "local" (default)
  reads unpublished outputs under resources_directory/DGM/results;
  "release" reads verified results of a published benchmark release (see
  download_dgm_results()).

- release:

  Benchmark release identifier or catalog, passed to the result reader
  whenever either source is "release". It is ignored, with a warning,
  when both `results_source` and `replacement_source` are "local".

- replacement_source:

  Where the results of the replacement methods in `method_replacements`
  come from: "local" or "release". NULL (default) uses `results_source`.
  Use `replacement_source = "release"` to replace a new method's
  failures with published results of established methods.

- ...:

  Additional arguments passed to measure functions

## Value

TRUE upon successfully computation of the results file

## Details

True effects are used as supplied and must be on the scale of the
estimates. For archived fits,
[`benchmark_conditions()`](https://fbartos.github.io/PublicationBiasBenchmark/reference/benchmark_catalog.md)
supplies the conditions on the current simulation interface scale.
Likelihood-ratio matching uses zero in the selected true-effect column
to identify the null. The likelihood ratios count the test decisions of
the converged fits in both the alternative and its matched null
condition.

With `method_replacements`, a repetition is replaced when its fit did
not converge or lacks a value the measure needs: the estimate, both
interval bounds for coverage, mean CI width and interval score, or the
test decision for power and the likelihood ratios (also in the matched
null condition). Without replacements, such fits are omitted.
