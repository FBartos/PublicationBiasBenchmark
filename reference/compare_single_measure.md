# Compare method with a Single Measure for a DGM

This function provides pairwise comparison of method for Data-Generating
Mechanisms (DGMs). It compares method performance on a
condition-by-condition basis using estimates. For each pair of method,
if method A has an estimate closer to the true value than method B, it
gets a score of 1, if further it gets 0, and if equal it gets 0.5.

## Usage

``` r
compare_single_measure(
  dgm_name,
  measure_name,
  method,
  method_setting,
  conditions,
  estimate_col = "estimate",
  true_effect_col = "mean_effect",
  convergence_col = "convergence",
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

- estimate_col:

  Character string specifying the column name containing parameter
  estimates. Default is "estimate"

- true_effect_col:

  Character string specifying the column name in conditions data frame
  containing true effect sizes. Default is "mean_effect"

- convergence_col:

  Character string specifying the column name containing convergence
  indicators. Default is "convergence"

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

Data frame with pairwise comparison scores in long format (method_a,
method_b, score)

## Details

True effects are used as supplied and must be on the scale of the
estimates. For archived fits,
[`benchmark_conditions()`](https://fbartos.github.io/PublicationBiasBenchmark/reference/benchmark_catalog.md)
supplies the conditions on the current simulation interface scale.
