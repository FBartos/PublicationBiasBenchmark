legacy_stanley_conditions <- function() {
  conditions <- dgm_conditions("Stanley2017")
  binary <- conditions$environment == "logOR"
  preset <- match(conditions$mean_effect[binary], .stanley2017_binary_effects$log_or)
  conditions$mean_effect[binary] <- .stanley2017_binary_effects$risk_difference[preset]
  conditions$effect_heterogeneity[binary] <- 0.09 * conditions$effect_heterogeneity[binary]
  conditions
}

test_that("Stanley exposes nominal log odds ratios with the original seeded generator", {
  corrected <- dgm_conditions("Stanley2017")
  legacy <- legacy_stanley_conditions()
  preset <- .stanley2017_binary_effects
  expect_equal(preset$log_or, stats::qlogis(0.10 + preset$risk_difference) - stats::qlogis(0.10))
  expect_identical(vapply(preset$log_or, .stanley2017_risk_difference, numeric(1)), preset$risk_difference)
  expect_equal(.stanley2017_risk_difference(0.03), stats::plogis(stats::qlogis(0.10) + 0.03) - 0.10)
  expect_identical(unique(corrected$effect_heterogeneity[corrected$environment == "logOR"]), 0.006 / 0.09)
  expect_identical(unique(legacy$effect_heterogeneity[legacy$environment == "logOR"]), 0.006)
  expect_identical(.condition_table_hash(legacy, "Stanley2017"), .condition_metadata_relabels$Stanley2017$from_sha256)
  expect_identical(.condition_table_hash(corrected, "Stanley2017"), .condition_metadata_relabels$Stanley2017$to_sha256)

  ids <- 151:156
  archived_run <- withr::with_seed(4, lapply(ids, function(id) {
    settings <- legacy[legacy$condition_id == id, ]
    study <- .HongAndReed2021_Stanley2017_MetaStudy_LogOR(
      settings$mean_effect, settings$effect_heterogeneity, settings$n_studies,
      settings$bias, settings$sample_sizes[[1]]
    )
    list(data = data.frame(yi = study[, "EstimatedLogOR"], sei = study[, "StdErrLogOR"],
                           ni = study[, "PrimaryStudyOBS"] * 2, es_type = "logOR"),
         rng = .Random.seed)
  }))
  current_run <- withr::with_seed(4, lapply(ids, function(id) {
    data <- simulate_dgm("Stanley2017", id)
    list(data = data, rng = .Random.seed)
  }))
  expect_identical(current_run, archived_run)
})

test_that("Stanley legacy releases are adapted on read and preserve their raw conditions", {
  corrected <- dgm_conditions("Stanley2017")
  legacy <- legacy_stanley_conditions()
  catalog <- list(conditions = list(Stanley2017 = legacy))
  expect_identical(.catalog_conditions(catalog, "Stanley2017"), legacy)
  expect_identical(.release_conditions(catalog, "Stanley2017"), corrected)
  catalog$conditions$Stanley2017 <- corrected
  expect_identical(.release_conditions(catalog, "Stanley2017"), corrected)
})

test_that("archived Stanley fits reach both evaluators with log odds ratio targets", {
  root <- withr::local_tempdir()
  legacy <- legacy_stanley_conditions()
  corrected <- dgm_conditions("Stanley2017")
  local_mocked_bindings(
    .get_path = function() root,
    benchmark_catalog = function(release = NULL) list(conditions = list(Stanley2017 = legacy)),
    retrieve_dgm_results = function(dgm_name, method, method_setting, ...) {
      estimate <- if (method == "A") corrected$mean_effect else legacy$mean_effect
      data.frame(method = method, method_setting = method_setting,
                 condition_id = rep(corrected$condition_id, each = 2L), repetition_id = 1:2,
                 estimate = rep(estimate, each = 2L), ci_lower = rep(estimate - 0.001, each = 2L),
                 ci_upper = rep(estimate + 0.001, each = 2L), p_value = c(0.01, 0.5), convergence = TRUE)
    }
  )
  compute_measures("Stanley2017", "A", "default", measures = c("coverage", "positive_likelihood_ratio"),
                   results_source = "release", n_repetitions = 2, verbose = FALSE)
  coverage <- read.csv(file.path(root, "Stanley2017", "measures", "coverage.csv"))
  expect_equal(coverage$coverage, rep(1, nrow(corrected)))
  lr <- read.csv(file.path(root, "Stanley2017", "measures", "positive_likelihood_ratio.csv"))
  binary_nonzero <- corrected$condition_id[corrected$environment == "logOR" & corrected$mean_effect != 0]
  expect_length(binary_nonzero, 36L)
  expect_equal(lr$positive_likelihood_ratio[match(binary_nonzero, lr$condition_id)], rep(0, 36L))

  comparisons <- compare_measures("Stanley2017", c("A", "B"), rep("default", 2),
                                  results_source = "release", n_repetitions = 2, verbose = FALSE)
  comparison <- comparisons$estimate_comparison[comparisons$estimate_comparison$condition_id == 165, ]
  expect_equal(comparison$score, as.numeric(comparison$method_a == "A-default"))
})

test_that("Stanley relabeling requires matching, full-precision metadata and recomputed measures", {
  root <- withr::local_tempdir()
  corrected <- dgm_conditions("Stanley2017")
  legacy <- legacy_stanley_conditions()
  csv_id <- "Stanley2017/metadata/canonical-conditions.csv"
  asset <- function(table, filename) {
    table$mean_effect <- sprintf("%.17g", table$mean_effect)
    table$effect_heterogeneity <- sprintf("%.17g", table$effect_heterogeneity)
    table$sample_sizes <- vapply(table$sample_sizes, function(sizes) {
      as.character(jsonlite::toJSON(sizes))
    }, character(1))
    path <- file.path(root, filename)
    utils::write.csv(table, path, row.names = FALSE)
    benchmark_resource(path, "Stanley2017", "metadata", id = csv_id)
  }
  old_csv <- asset(legacy, "legacy.csv")
  new_csv <- asset(corrected, "corrected.csv")
  old_score <- test_resource(root, "scores.csv", kind = "measures", dgm = "Stanley2017")
  base <- test_catalog(list(old_csv, old_score), release = "2026.2")
  base$conditions <- list(Stanley2017 = legacy)
  base$source_commit <- "5dfb486"
  local_mocked_bindings(.plan_archive_release = function(catalog, ...) catalog)
  plan <- function(files = list(new_csv, old_score), replace = c(csv_id, old_score$id), conditions = corrected) {
    plan_benchmark_release("test.stanley", files, conditions = list(Stanley2017 = conditions),
                           previous = base, replace = replace, source_commit = strrep("a", 40L),
                           metadata = list(), state_directory = file.path(root, "plan"))
  }
  expect_error(plan(files = list(new_csv), replace = csv_id), "Supply the recomputed Stanley2017 measures")
  expect_error(plan(files = list(old_csv, old_score)), "must match the frozen condition table")
  expect_error(plan(conditions = corrected[rev(seq_len(nrow(corrected))), ]), "Existing frozen condition")
  catalog <- plan()
  catalog$archives <- list(list(id = "fixture", dgm = "Stanley2017", record_id = "0"))
  expect_identical(catalog$condition_metadata_corrections$Stanley2017$to_sha256,
                   .condition_metadata_relabels$Stanley2017$to_sha256)
  for (column in c("mean_effect", "effect_heterogeneity")) {
    rounded <- corrected
    binary <- rounded$environment == "logOR"
    rounded[[column]][binary] <- signif(rounded[[column]][binary], 15L)
    expect_error(plan(conditions = rounded), "Existing frozen condition")
    staged <- catalog
    staged$conditions$Stanley2017 <- rounded
    expect_error(.check_frozen_conditions(catalog, staged$conditions), "Existing frozen condition")
    expect_error(.check_staged_catalog(list(catalog = catalog), staged), "does not describe this plan")
    rounded_csv <- asset(rounded, paste0("rounded-", column, ".csv"))
    expect_error(plan(files = list(rounded_csv, old_score)), "must match the frozen condition table")
  }

  path <- file.path(root, "release.json")
  .write_catalog_file(path, .strip_local_paths(catalog))
  round_trip <- benchmark_catalog(path)
  binary_parameters <- c("mean_effect", "effect_heterogeneity")
  expect_identical(.catalog_conditions(round_trip, "Stanley2017")[binary_parameters], corrected[binary_parameters])
  expect_no_error(.check_staged_catalog(list(catalog = catalog), round_trip))
})
