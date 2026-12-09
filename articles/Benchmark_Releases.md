# Benchmark Releases

``` r

library(PublicationBiasBenchmark)
```

The simulated datasets, raw results, and performance measures of the
benchmark are stored on
[Zenodo](https://zenodo.org/communities/publicationbiasbenchmark/) and
published in releases. A release is a fixed snapshot of the whole
benchmark: once published, it never changes. When new methods are added
or an error is corrected, a new release is published and the older ones
remain available. Any analysis based on a given release can therefore be
reproduced exactly.

The Carter2019 condition labels in releases 2026.1 and 2026.2
interchange publication selection (`bias`) and questionable research
practices (`QRP`).
[`benchmark_conditions()`](https://fbartos.github.io/PublicationBiasBenchmark/reference/benchmark_catalog.md)
warns when it returns these labels. Release 2026.3 corrects the labels;
it retains each condition ID and the associated datasets.

The binary Stanley2017 condition tables in those releases stored
`mean_effect` as a risk difference and `effect_heterogeneity` as a
probability-scale standard deviation.
[`benchmark_conditions()`](https://fbartos.github.io/PublicationBiasBenchmark/reference/benchmark_catalog.md)
presents the corresponding nominal log odds ratios and reference
heterogeneity at the 10% control risk. The original settings remain in
`benchmark_catalog(release)$conditions`. The measures archived in those
releases retain the original scoring. Release 2026.3 stores the log odds
ratio settings and measures scored against them.

## Which Release Am I Using?

Each version of the package uses a default release, usually the latest
one at the time the package version was released. All download and
retrieve functions use this default unless you select another release.
You can list the available releases with
[`list_benchmark_releases()`](https://fbartos.github.io/PublicationBiasBenchmark/reference/benchmark_catalog.md):

``` r

list_benchmark_releases()
```

## Using a Specific Release

To keep working with the same data after a package update, select the
release explicitly, either in each call:

``` r

download_dgm_measures("Stanley2017", release = "2026.2")
retrieve_dgm_measures("Stanley2017", release = "2026.2")
```

or once for the whole session:

``` r

PublicationBiasBenchmark.options(benchmark_release = "2026.2")
```

Downloaded files are checked against the release and stored in your
resources directory. Files that are the same in several releases are
downloaded only once. To free disk space,
[`prune_benchmark_archives()`](https://fbartos.github.io/PublicationBiasBenchmark/reference/prune_benchmark_archives.md)
removes downloaded ZIP files whose contents have already been extracted
(run it with `dry_run = FALSE`).

## Citing a Release

Every release has its own DOI (the `doi` column of
[`list_benchmark_releases()`](https://fbartos.github.io/PublicationBiasBenchmark/reference/benchmark_catalog.md)).
Cite the DOI of the release you used, together with the package
(`citation("PublicationBiasBenchmark")`).

## Release History

| Release | Changes |
|----|----|
| [2026.3](https://doi.org/10.5281/zenodo.25010084) | Corrects the Carter2019 condition labels and the Stanley2017 log odds ratio settings. Replaces the fits of original p-uniform, AK, WLS, PET, PEESE, PET-PEESE, WAAP-WLS, and WILS with corrected p-values, confidence intervals, PET-PEESE choices, and WILS failures (see the package NEWS for version 0.5.0), and recomputes all performance measures. Datasets and the fits of the other methods are identical to 2026.2. |
| [2026.2](https://doi.org/10.5281/zenodo.23121978) | Corrects 11 replacement-measure tables (AK, MAN, MMPH, and RTMA) that contained missing values because of a bug in combining results. All other files are identical to 2026.1. |
| [2026.1](https://doi.org/10.5281/zenodo.23070787) | The original benchmark, moved from OSF to Zenodo. |

## How Are New Releases Made?

New methods are contributed together with their computed results (see
[Computing Method
Results](https://fbartos.github.io/PublicationBiasBenchmark/articles/Computing_Method_Results.md)).
The package maintainers then compute the measures, publish a new release
containing the new files, and make it the default in the next package
version. Files that did not change are carried over unchanged, so
results that are already published stay exactly the same. The maintainer
workflow is described in
[`RELEASING.md`](https://github.com/FBartos/PublicationBiasBenchmark/blob/master/.github/RELEASING.md)
in the GitHub repository.
