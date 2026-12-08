legacy_carter_conditions <- function() {
  corrected <- dgm_conditions("Carter2019")
  legacy <- corrected
  legacy$bias <- corrected$QRP
  legacy$QRP <- corrected$bias
  legacy
}

test_that("Carter condition IDs keep their original simulator settings", {
  legacy <- legacy_carter_conditions()
  expect_identical(.condition_table_hash(legacy, "Carter2019"), .condition_metadata_relabels$Carter2019$from_sha256)
  expect_identical(.condition_table_hash(dgm_conditions("Carter2019"), "Carter2019"),
                   .condition_metadata_relabels$Carter2019$to_sha256)
  calls <- list()
  local_mocked_bindings(
    .HongAndReed2021_Carter2019_simMA = function(k, delta, tau, qrpEnv, censorFunc) {
      calls[[length(calls) + 1L]] <<- list(k, delta, tau, qrpEnv, censorFunc)
      cbind(d = 0, se = 1, N = 20)
    }
  )
  for (id in legacy$condition_id)
    simulate_dgm("Carter2019", id)
  expected <- lapply(legacy$condition_id, function(id) {
    unname(as.list(legacy[id, c("n_studies", "mean_effect", "effect_heterogeneity", "bias", "QRP")]))
  })
  expect_identical(calls, expected)

  settings <- as.list(legacy[1, ])
  settings$QRP <- "low"
  expect_no_error(simulate_dgm("Carter2019", settings))
  expect_identical(tail(calls, 1)[[1]][4:5], list("low", "none"))
  settings$bias <- "low"
  expect_error(simulate_dgm("Carter2019", settings), "'bias' must be a string")
})

test_that("only the exact legacy Carter label correction is allowed", {
  corrected <- dgm_conditions("Carter2019")
  legacy <- legacy_carter_conditions()
  catalog_conditions <- function(x) list(Carter2019 = x)
  check <- function(old, new) .check_frozen_conditions(list(conditions = catalog_conditions(old)),
                                                       catalog_conditions(new))
  expect_identical(check(legacy, corrected)$Carter2019, .condition_metadata_relabels$Carter2019)
  expect_length(check(corrected, corrected), 0)
  expect_error(check(corrected, legacy), "Existing frozen condition")
  expect_error(check(legacy, corrected[nrow(corrected):1, ]), "Existing frozen condition")
  reverse_rows <- rev(seq_len(nrow(legacy)))
  expect_identical(check(legacy[reverse_rows, ], corrected[reverse_rows, ])$Carter2019,
                   .condition_metadata_relabels$Carter2019)
  partial <- legacy
  partial[20, c("bias", "QRP")] <- corrected[20, c("bias", "QRP")]
  expect_error(check(legacy, partial), "Existing frozen condition")
  changed <- corrected
  changed$n_studies[20] <- 11
  expect_error(check(legacy, changed), "Existing frozen condition")
})

test_that("Carter condition checksums do not depend on locale collation", {
  original <- Sys.getlocale("LC_COLLATE")
  withr::defer(invisible(Sys.setlocale("LC_COLLATE", original)))
  corrected <- dgm_conditions("Carter2019")
  for (locale in c("C", "en_US.UTF-8", "English_United States.utf8")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_COLLATE", locale)))) {
      expect_identical(.condition_table_hash(corrected, "Carter2019"), .condition_metadata_relabels$Carter2019$to_sha256)
      expect_identical(.condition_table_hash(legacy_carter_conditions(), "Carter2019"),
                       .condition_metadata_relabels$Carter2019$from_sha256)
    }
  }
})

test_that("Carter relabeling updates the canonical CSV and release provenance together", {
  root <- withr::local_tempdir()
  corrected <- dgm_conditions("Carter2019")
  legacy <- legacy_carter_conditions()
  csv_id <- "Carter2019/metadata/canonical-conditions.csv"
  asset <- function(conditions, path) {
    utils::write.csv(conditions, path, row.names = FALSE)
    benchmark_resource(path, "Carter2019", "metadata", id = csv_id)
  }
  old_csv <- asset(legacy, file.path(root, "legacy.csv"))
  corrected_csv <- asset(corrected, file.path(root, "corrected.csv"))
  reordered_csv <- asset(corrected[rev(seq_len(nrow(corrected))), ], file.path(root, "reordered.csv"))
  base <- test_catalog(list(old_csv), release = "2026.2")
  base$conditions <- list(Carter2019 = legacy)
  base$source_commit <- "5dfb486"
  new_commit <- strrep("a", 40)
  local_mocked_bindings(.plan_archive_release = function(catalog, ...) catalog)
  plan <- function(files = list(corrected_csv), replace = csv_id, source_commit = new_commit,
                   previous = base, release = "test.corrected", conditions = corrected) {
    plan_benchmark_release(release, files, conditions = list(Carter2019 = conditions),
                           previous = previous, replace = replace, source_commit = source_commit,
                           metadata = list(), state_directory = file.path(root, "plan"))
  }
  expect_error(plan(source_commit = NULL), "Supply the corrected Carter2019 source_commit")
  expect_error(plan(source_commit = "TBD"), "as a full Git SHA")
  expect_error(plan(source_commit = "5dfb486baf4ba79de6d5da00c3249359fa7129fa"), "as a full Git SHA")
  expect_error(plan(files = list()), "Replace the Carter2019 canonical-conditions.csv")
  expect_error(plan(files = list(old_csv)), "must match the frozen condition table")
  expect_error(plan(files = list(reordered_csv)), "must match the frozen condition table")
  expect_error(plan(conditions = legacy), "must match the frozen condition table")
  newer <- plan()
  expect_identical(newer$source_commit, new_commit)
  expect_identical(newer$condition_metadata_corrections$Carter2019,
                   c(.condition_metadata_relabels$Carter2019, list(release = "test.corrected")))
  expect_identical(newer$assets[[1]]$sha256, corrected_csv$sha256)
  expect_warning(old_table <- benchmark_conditions("Carter2019", base), "original swapped")
  expect_identical(old_table, legacy)
  reordered <- base
  reordered$conditions$Carter2019 <- legacy[rev(seq_len(nrow(legacy))), ]
  expect_warning(benchmark_conditions("Carter2019", reordered), "original swapped")
  expect_no_warning(new_table <- benchmark_conditions("Carter2019", newer))
  expect_identical(new_table, corrected)

  next_release <- plan(files = list(), replace = character(), source_commit = NULL,
                       previous = newer, release = "test.later")
  expect_identical(next_release$condition_metadata_corrections, newer$condition_metadata_corrections)
  expect_error(plan(files = list(old_csv), previous = newer, release = "test.later"),
               "must match the frozen condition table")
})
