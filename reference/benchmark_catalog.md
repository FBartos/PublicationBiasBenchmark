# Inspect Benchmark Releases and Resources

Benchmark releases are complete catalogs of immutable files. Public
downloads do not require a Zenodo token. A package release pins its
default catalog; another release or a local catalog can be selected
explicitly. Parsed catalogs are reused by content hash; cached bytes are
verified before use.

## Usage

``` r
list_benchmark_releases()

benchmark_catalog(release = NULL)

benchmark_conditions(dgm_name, release = NULL)

list_benchmark_resources(
  release = NULL,
  dgm_name = NULL,
  kind = NULL,
  method = NULL,
  method_setting = NULL
)
```

## Arguments

- release:

  Benchmark release identifier, path to a catalog JSON file, or a
  catalog list. NULL uses the benchmark_release package option.

- dgm_name:

  DGM name (optional when listing resources).

- kind:

  Optional resource kind: data, results, measures, pairwise, metadata,
  or archive.

- method:

  Optional method name(s).

- method_setting:

  Optional method setting(s).

## Value

list_benchmark_releases returns a data frame. benchmark_catalog returns
a validated list; list_benchmark_resources returns a data frame of file
references. benchmark_conditions returns the release's conditions on the
scale used by the current simulation interface.

## Details

The Carter2019 condition tables in releases 2026.1 and 2026.2 have the
original swapped `bias` and `QRP` labels. `benchmark_conditions()` warns
when it returns this table. For the legacy Stanley2017 table, it returns
the binary `mean_effect` on the log-odds-ratio scale and heterogeneity
in log odds ratio units at the 10% control risk. The raw settings remain
in `benchmark_catalog(release)$conditions`. The published measures are
preserved as part of the original release.
