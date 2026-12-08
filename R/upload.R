#' @title Describe a File for a Benchmark Release
#' @description Files remain separate for distributed jobs. Each results or
#' measures file must contain only its declared DGM, method and setting. Checksums
#' describe the exact bytes; package_version describes generation, not migration.
#' @param path Local file path.
#' @param dgm_name DGM name.
#' @param kind data, results, measures, pairwise, metadata, or archive.
#' @param method Method identifier for results/measures.
#' @param method_setting Method setting identifier.
#' @param condition_ids Conditions covered by the file.
#' @param package_version Producing package version; NULL when historically unknown.
#' @param replacement Whether the file contains replacement measures.
#' @param measures Measures present in a wide measures file.
#' @param id Stable logical shard identifier; defaults to DGM/kind/basename.
#' @param dependencies Optional IDs of input assets used to compute this asset.
#' @return A file descriptor for plan_benchmark_release.
#' @keywords internal
benchmark_resource <- function(path, dgm_name, kind, method = NULL, method_setting = NULL,
                               condition_ids = NULL, package_version = NULL, replacement = FALSE,
                               measures = NULL, id = NULL, dependencies = NULL) {
  if (!file.exists(path) || dir.exists(path)) stop("Resource file does not exist.", call. = FALSE)
  if (is.null(id)) id <- paste(dgm_name, kind, basename(path), sep = "/")
  asset <- list(id = id, dgm = dgm_name, kind = kind, filename = basename(path),
                size = as.numeric(file.info(path)$size),
                sha256 = digest::digest(file = path, algo = "sha256", serialize = FALSE),
                md5 = unname(tools::md5sum(path)), record_id = "0", method = method,
                method_setting = method_setting, condition_ids = as.list(condition_ids),
                package_version = package_version, replacement = replacement,
                measures = as.list(measures), dependencies = as.list(dependencies), dependencies_explicit = !is.null(dependencies),
                local_path = normalizePath(path, winslash = "/"))
  if (kind == "data") {
    data <- .read_resource_csv(path)
    if (!"repetition_id" %in% names(data) || !length(condition_ids))
      stop("Dataset files need repetition IDs and declared conditions.", call. = FALSE)
    if (!"condition_id" %in% names(data)) {
      if (length(condition_ids) != 1L) stop("A dataset without condition_id must cover one condition.", call. = FALSE)
      data$condition_id <- condition_ids
    }
    if (!setequal(unique(data$condition_id), condition_ids)) stop("Dataset conditions do not match their declaration.", call. = FALSE)
    asset$rows <- nrow(data)
    asset$coverage <- lapply(condition_ids, function(condition) {
      ids <- unique(data$repetition_id[data$condition_id == condition])
      list(condition_id = condition, repetitions = length(ids), ranges = .repetition_ranges(ids))
    })
  } else if (kind == "pairwise") {
    data <- .read_resource_csv(path)
    .reject_duplicate_keys(data, c("method_a", "method_b", "condition_id"), "pairwise")
    if (!nrow(data)) stop("Pairwise tables must contain rows.", call. = FALSE)
    asset$condition_ids <- as.list(sort(unique(data$condition_id)))
    asset$rows <- nrow(data); asset$measure <- "pairwise"
  } else if (kind %in% c("results", "measures")) {
    data <- .validate_resource_rows(asset)
    asset$condition_ids <- as.list(sort(unique(data$condition_id)))
    asset$rows <- nrow(data)
    if (kind == "results") asset$coverage <- lapply(sort(unique(data$condition_id)), function(condition) {
      ids <- data$repetition_id[data$condition_id == condition]
      list(condition_id = condition, repetitions = length(ids), ranges = .repetition_ranges(ids))
    })
  }
  asset
}

.validate_resource_rows <- function(asset) {
  data <- .read_resource_csv(asset$local_path)
  if (!all(c("method", "method_setting", "condition_id") %in% names(data)) ||
      !.scalar_string(asset$method) || !.scalar_string(asset$method_setting) || !nrow(data) ||
      anyNA(data[c("method", "method_setting", "condition_id")]) ||
      !all(data$method == asset$method) || !all(data$method_setting == asset$method_setting))
    stop("Resource contents do not match their declared method and setting.", call. = FALSE)
  keys <- c("method", "method_setting", "condition_id")
  if (asset$kind == "results") keys <- c(keys, "repetition_id")
  .reject_duplicate_keys(data, keys, asset$kind)
  data
}

.repetition_ranges <- function(ids) {
  ids <- sort(unique(ids))
  if (!length(ids) || anyNA(ids) || any(ids < 1 | ids %% 1 != 0)) stop("Invalid repetition IDs.", call. = FALSE)
  starts <- c(1L, which(diff(ids) != 1) + 1L)
  ends <- c(starts[-1L] - 1L, length(ids))
  lapply(seq_along(starts), function(i) list(start = ids[starts[i]], end = ids[ends[i]]))
}

# Return the metadata corrections applied to frozen conditions. Existing
# definitions must match unless an exact, pinned correction is allowed.
.check_frozen_conditions <- function(base, conditions) {
  corrections <- list()
  if (is.null(base)) return(invisible(corrections))
  for (dgm in names(base$conditions)) {
    if (!length(conditions[[dgm]]))
      stop("Frozen conditions for published DGM '", dgm, "' are missing.", call. = FALSE)
    old <- .catalog_conditions(base, dgm)
    current <- .catalog_conditions(list(conditions = conditions), dgm)
    # Columns first: a supplied table without condition_id (or with other columns)
    # changes the definitions; it is not a set of new conditions.
    if (!setequal(names(old), names(current)))
      stop("Existing frozen condition definitions cannot change between releases.", call. = FALSE)
    index <- match(old$condition_id, current$condition_id)
    if (nrow(old) != nrow(current) || anyNA(index))
      stop("New conditions are not allowed for a published DGM; create a new DGM.", call. = FALSE)
    if (identical(jsonlite::toJSON(old, dataframe = "rows", digits = 17L),
                  jsonlite::toJSON(current[index, names(old), drop = FALSE], dataframe = "rows", digits = 17L)))
      next
    relabel <- .condition_metadata_relabels[[dgm]]
    if (!is.null(relabel) &&
        identical(index, seq_len(nrow(old))) &&
        identical(.condition_table_hash(old, dgm), relabel$from_sha256) &&
        identical(.condition_table_hash(current, dgm), relabel$to_sha256)) {
      corrections[[dgm]] <- relabel
      next
    }
    stop("Existing frozen condition definitions cannot change between releases.", call. = FALSE)
  }
  invisible(corrections)
}

.validate_plan_coverage <- function(assets) {
  results <- Filter(function(x) x$kind %in% c("data", "results"), assets)
  groups <- split(results, vapply(results, function(x) .method_key(.method_key(x$dgm, x$kind),
    if (is.null(x$method)) "" else .method_key(x$method, x$method_setting)), character(1)))
  for (group in groups) {
    spans <- list()
    for (asset in group) for (condition in asset$coverage) {
      if (!length(condition$ranges)) stop("Data and result shards need explicit repetition coverage.", call. = FALSE)
      for (range in condition$ranges) spans[[length(spans) + 1L]] <- data.frame(
        condition = condition$condition_id, start = range$start, end = range$end, shard = asset$id)
    }
    if (!length(spans)) stop("Data and result shards need explicit repetition coverage.", call. = FALSE)
    for (spans in split(do.call(rbind, spans), do.call(rbind, spans)$condition)) {
      spans <- spans[order(spans$start), , drop = FALSE]
      if (nrow(spans) > 1L && any(spans$start[-1L] <= cummax(spans$end)[-nrow(spans)]))
        stop("Overlapping data or result shards in the proposed release.", call. = FALSE)
    }
  }
  measures <- Filter(function(x) x$kind == "measures", assets)
  groups <- split(measures, vapply(measures, function(x)
    .method_key(.method_key(x$dgm, x$method), .method_key(x$method_setting, isTRUE(x$replacement))), character(1)))
  for (group in groups) {
    ids <- unlist(lapply(group, `[[`, "condition_ids"))
    if (anyDuplicated(ids)) stop("Overlapping measure shards in the proposed release.", call. = FALSE)
  }
  invisible(TRUE)
}

#' @title Plan, Stage, and Publish a Cumulative Benchmark Release
#' @description A plan combines unchanged references from a previous catalog with
#' new files. Changing an existing shard requires listing its ID in replace.
#' Archive publication builds complete changed download units, imports unchanged
#' ZIPs into native storage versions and continues the native catalog family.
#' Publication makes the complete catalog available after anonymous access and
#' size checks of every advertised archive, payload/member checks of the archives
#' it uploaded, and native rights, DOI relationship and accepted community checks
#' have passed.
#' @param release New benchmark release identifier.
#' @param files List of descriptors returned by benchmark_resource.
#' @param conditions Named list of frozen DGM condition data frames.
#' @param previous Previous release identifier or catalog, or NULL for the baseline.
#' @param replace IDs of existing shards intentionally replaced.
#' @param metadata Zenodo-native metadata list including creators and rights (license IDs).
#' @param state_directory Directory for resumable publication state, outside Git.
#' @param max_files Maximum uploaded files per component record (at most 100).
#' @param max_bytes Maximum component size (at most 50 billion bytes).
#' @param sandbox Use sandbox.zenodo.org and a separate sandbox token.
#' @param package_version Package version assembling the release (generation stamps remain per file).
#' @param source_commit Source commit for the frozen DGM definitions.
#' @param provenance Optional source archive metadata stored in the catalog.
#' @param community Community slug or UUID. Required for archive publication.
#' @param catalog_record_id Existing catalog family version ID, required to consolidate a schema-1 release.
#' @param catalog_concept_doi Existing catalog family concept DOI.
#' @param max_archive_bytes Uncompressed ZIP cap, at most 2,000,000,000 bytes.
#' @param plan Release plan.
#' @param token Zenodo token; defaults to ZENODO_TOKEN (ZENODO_SANDBOX_TOKEN for sandbox).
#' @param confirm Required to publish: the release identifier of the plan, repeated
#' explicitly. Publishing is irreversible.
#' @return plan_benchmark_release returns a plan; staging returns the staged catalog;
#' publication returns a registry entry including the catalog's version DOI and hash.
#' @details These functions are maintainer-only and not exported; call them as
#' `PublicationBiasBenchmark:::plan_benchmark_release()` (see `.github/RELEASING.md`
#' in the GitHub repository). Staging and publishing first check that the token's account
#' is an owner or manager of the benchmark community (the gate), take an exclusive
#' lock on the state directory and bind the state to the plan. The gate protects
#' this package's entry points; it is not a security boundary for Zenodo itself.
#' For the Carter2019 and Stanley2017 metadata corrections, supply the corrected
#' conditions and the matching replacement \code{canonical-conditions.csv}.
#' Supply the full Git SHA defining the corrected conditions as
#' \code{source_commit}. A Stanley2017 correction also requires the recomputed
#' measure tables. The catalog records the condition corrections.
#' @name publish_benchmark_release
#' @keywords internal
NULL

#' @rdname publish_benchmark_release
plan_benchmark_release <- function(release, files, conditions = NULL, previous = NULL,
                                   replace = character(), metadata, state_directory,
                                   max_files = 100L, max_bytes = 50e9, sandbox = FALSE,
                                   package_version = as.character(utils::packageVersion("PublicationBiasBenchmark")),
                                   source_commit = NULL, provenance = NULL,
                                   community = "publicationbiasbenchmark", catalog_record_id = NULL,
                                   catalog_concept_doi = NULL, max_archive_bytes = .archive_byte_limit) {
  if (!.scalar_string(release) || !grepl("^[A-Za-z0-9._-]+$", release)) stop("Invalid release identifier.", call. = FALSE)
  if (!is.null(metadata$licenses) || !is.null(metadata$license))
    stop("Zenodo-native license metadata belongs in metadata$rights, not license or licenses.", call. = FALSE)
  if (max_files < 1 || max_files > 100 || max_files %% 1 || max_bytes <= 0 || max_bytes > 50e9)
    stop("Packing limits exceed the default Zenodo quota.", call. = FALSE)
  base <- if (is.null(previous)) NULL else benchmark_catalog(previous)
  if (is.null(provenance) && !is.null(base)) provenance <- base$provenance
  if (anyDuplicated(vapply(files, `[[`, character(1), "id"))) stop("Duplicate input shard IDs.", call. = FALSE)
  if (!is.null(base) && identical(base$release, release)) stop("A new release needs a new identifier.", call. = FALSE)
  if (!is.null(base) && !identical(isTRUE(base$sandbox), sandbox)) stop("Cannot mix sandbox and production records.", call. = FALSE)
  assets <- if (is.null(base)) list() else base$assets
  for (file in files) {
    old <- which(vapply(assets, function(x) identical(x$id, file$id), logical(1)))
    if (length(old)) {
      if (!identical(assets[[old]]$dgm, file$dgm) || !identical(assets[[old]]$kind, file$kind))
        stop("A logical asset cannot change its DGM or resource kind.", call. = FALSE)
      if (identical(assets[[old]]$sha256, file$sha256)) {
        if (file$id %in% replace) {
          if (!.file_verified(file$local_path, file$sha256, file$size, file$md5)) stop("Unverified local file: ", file$filename, call. = FALSE)
          # Recomputed outputs can legitimately be byte-identical. Keep their
          # immutable member name/cache identity, but record actual new inputs
          # and the explicitly supplied producing version.
          assets[[old]]$dependencies <- file$dependencies
          assets[[old]]$dependencies_explicit <- file$dependencies_explicit
          assets[[old]]$package_version <- file$package_version
          assets[[old]]$local_path <- file$local_path
        }
        next
      }
      if (!file$id %in% replace) stop("Explicit replacement required for shard '", file$id, "'.", call. = FALSE)
      assets <- assets[-old]
    }
    if (!.file_verified(file$local_path, file$sha256, file$size, file$md5)) stop("Unverified local file: ", file$filename, call. = FALSE)
    assets[[length(assets) + 1L]] <- file
  }
  if (is.null(conditions)) conditions <- base$conditions
  corrections <- .check_frozen_conditions(base, conditions)
  condition_metadata_corrections <- base$condition_metadata_corrections
  if (length(corrections)) {
    if (!.scalar_string(source_commit) || !grepl("^[0-9a-f]{40}$", source_commit) ||
        (.scalar_string(base$source_commit) && startsWith(source_commit, base$source_commit)))
      stop("Supply the corrected ", paste(names(corrections), collapse = " and "),
           " source_commit as a full Git SHA.", call. = FALSE)
    for (dgm in names(corrections))
      condition_metadata_corrections[[dgm]] <- c(corrections[[dgm]], list(release = release))
  }
  for (dgm in names(.condition_metadata_relabels)) {
    csv_id <- paste0(dgm, "/metadata/canonical-conditions.csv")
    csv <- Filter(function(file) identical(file$id, csv_id), files)
    if (!is.null(corrections[[dgm]]) && (!csv_id %in% replace || !length(csv)))
      stop("Replace the ", dgm, " canonical-conditions.csv when correcting the frozen conditions.", call. = FALSE)
    if (length(csv)) {
      frozen <- .catalog_conditions(list(conditions = conditions), dgm)
      csv_conditions <- .read_resource_csv(csv[[1]]$local_path)
      for (column in intersect(names(frozen)[vapply(frozen, is.list, logical(1))], names(csv_conditions)))
        csv_conditions[[column]] <- lapply(csv_conditions[[column]], jsonlite::fromJSON)
      index <- match(frozen$condition_id, csv_conditions$condition_id)
      if (!identical(index, seq_len(nrow(frozen))) ||
          !identical(.condition_table_hash(csv_conditions, dgm), .condition_table_hash(frozen, dgm)))
        stop("The ", dgm, " canonical-conditions.csv must match the frozen condition table.", call. = FALSE)
    }
  }
  if (!is.null(corrections$Stanley2017)) {
    scores <- Filter(function(asset) asset$dgm == "Stanley2017" && asset$kind %in% c("measures", "pairwise"),
                     base$assets)
    score_ids <- vapply(scores, `[[`, character(1), "id")
    if (!all(score_ids %in% intersect(replace, vapply(files, `[[`, character(1), "id"))))
      stop("Supply the recomputed Stanley2017 measures with explicit replacements.", call. = FALSE)
  }
  if (is.null(source_commit) && !is.null(base)) source_commit <- base$source_commit
  catalog <- list(schema_version = 1L, release = release, sandbox = sandbox,
                   previous_release = if (is.null(base)) NULL else base$release,
                   package_version = package_version,
                   source_commit = source_commit,
                   provenance = provenance,
                   conditions = conditions, assets = assets)
  catalog$condition_metadata_corrections <- condition_metadata_corrections
  .validate_catalog(catalog)
  .validate_plan_coverage(assets)
  if (!.scalar_string(community)) stop("Publication requires a community slug or UUID.", call. = FALSE)
  # Every read and write of the state directory (archive building, plan.rds)
  # happens under the publication lock. Planning is the one step that creates
  # the state directory.
  .with_publication_lock(state_directory, function()
    .plan_archive_release(catalog, base, files, replace, metadata, state_directory,
      max_files, max_bytes, community, catalog_record_id, catalog_concept_doi, max_archive_bytes),
    create = TRUE)
}

.zenodo_site <- function(sandbox) paste0("https://", if (sandbox) "sandbox." else "", "zenodo.org")
.zenodo_base <- function(sandbox) paste0(.zenodo_site(sandbox), "/api")
.publication_token <- function(plan, token) {
  if (is.null(token)) token <- Sys.getenv(if (plan$sandbox) "ZENODO_SANDBOX_TOKEN" else "ZENODO_TOKEN")
  if (!.scalar_string(token)) stop("The required Zenodo token is not configured.", call. = FALSE)
  token
}

.zenodo_request <- function(method, path, token, sandbox = FALSE, body = NULL) {
  url <- paste0(.zenodo_base(sandbox), "/", path)
  # Record metadata has a native representation; file endpoints only accept JSON.
  accept <- if (grepl("^(user/)?records(/[0-9]+(/draft|/versions/latest)?)?(\\?|$)", path)) "application/vnd.inveniordm.v1+json" else "application/json"
  # A NULL token sends an anonymous request (public-access checks).
  headers <- if (is.null(token)) httr::add_headers(Accept = accept) else
    httr::add_headers(Authorization = paste("Bearer", token), Accept = accept)
  for (attempt in seq_len(5L)) {
    response <- httr::VERB(method, url, headers, body = body, encode = "json", httr::timeout(180))
    status <- httr::status_code(response)
    # A rate-limited mutation was rejected; other uncertain mutations use state.
    retry <- status == 429L || (method == "GET" && status %in% c(500L, 502L, 503L, 504L))
    if (!retry || attempt == 5L) break
    Sys.sleep(.zenodo_retry_delay(httr::headers(response), status, attempt))
  }
  status <- httr::status_code(response)
  if (status >= 400) {
    # Do not print request objects: they contain the authorization header.
    detail <- try(httr::content(response, as = "parsed", type = "application/json", encoding = "UTF-8"), silent = TRUE)
    message <- if (is.list(detail) && .scalar_string(detail$message)) detail$message else "request rejected"
    stop(structure(list(message = paste0("Zenodo ", method, " ", path, " failed (HTTP ", status, "): ", message),
                        call = NULL, status = status, errors = if (is.list(detail)) detail$errors else NULL),
                   class = c("zenodo_http_error", "error", "condition")))
  }
  if (status == 204) return(invisible(NULL))
  httr::content(response, as = "parsed", type = "application/json", encoding = "UTF-8")
}

.zenodo_retry_delay <- function(headers, status, attempt) {
  if (status == 429L) {
    delay <- suppressWarnings(as.numeric(headers[["retry-after"]]))
    if (length(delay) == 1L && is.finite(delay) && delay >= 0) return(delay)
    reset <- suppressWarnings(as.numeric(headers[["x-ratelimit-reset"]]))
    if (length(reset) == 1L && is.finite(reset) && reset > as.numeric(Sys.time()))
      return(reset - as.numeric(Sys.time()) + 1)
    return(60)
  }
  min(30, 2^(attempt - 1L))
}

.record_is_published <- function(plan, record_id, token) {
  record <- tryCatch(.zenodo_request("GET", paste0("records/", record_id), token, plan$sandbox),
                     zenodo_http_error = function(error) { if (error$status == 404L) NULL else stop(error) })
  !is.null(record) && (isTRUE(record$is_published) || identical(record$status, "published") || identical(record$state, "done"))
}

.publish_record <- function(plan, record_id, token) {
  if (!.record_is_published(plan, record_id, token))
    .zenodo_request("POST", paste0("records/", record_id, "/draft/actions/publish"), token, plan$sandbox)
  invisible(TRUE)
}

.verify_record_rights <- function(record, metadata) {
  for (expected in metadata$rights) {
    retained <- vapply(record$metadata$rights, function(right) {
      if (!is.null(expected$id)) identical(right$id, expected$id) else identical(right$title, expected$title)
    }, logical(1))
    if (!any(retained)) stop("Zenodo did not retain the requested license metadata.", call. = FALSE)
  }
  invisible(TRUE)
}

.create_component_record <- function(plan, title, description, token) {
  metadata <- plan$metadata
  if (!length(metadata$rights)) stop("Include a license in metadata$rights before staging a release.", call. = FALSE)
  # Recover a draft after a lost create response instead of creating duplicates.
  query <- utils::URLencode(paste0('metadata.title:"', title, '"'), reserved = TRUE)
  existing <- .zenodo_request("GET", paste0("user/records?q=", query, "&size=100"), token, plan$sandbox)
  matches <- Filter(function(x) identical(x$metadata$title, title), existing$hits$hits)
  if (length(matches) > 1L) stop("Multiple records match this publication batch.", call. = FALSE)
  if (length(matches)) {
    id <- as.character(matches[[1]]$id)
    record <- tryCatch(.zenodo_request("GET", paste0("records/", id, "/draft"), token, plan$sandbox),
      zenodo_http_error = function(error) {
        if (error$status == 404L) .zenodo_request("GET", paste0("records/", id), token, plan$sandbox) else stop(error)
      })
    .verify_record_rights(record, metadata)
    return(id)
  }
  metadata$title <- title; metadata$description <- description
  metadata$version <- plan$catalog$release
  metadata$resource_type <- list(id = "dataset")
  if (is.null(metadata$publisher)) metadata$publisher <- "Zenodo"
  if (is.null(metadata$publication_date)) metadata$publication_date <- as.character(Sys.Date())
  draft <- .zenodo_request("POST", "records", token, plan$sandbox,
                           list(metadata = metadata, access = list(record = "public", files = "public"),
                                files = list(enabled = TRUE)))
  .verify_record_rights(draft, metadata)
  as.character(draft$id)
}

.zenodo_upload <- function(path, record_id, filename, token, sandbox) {
  url <- paste0(.zenodo_base(sandbox), "/records/", record_id, "/draft/files/",
                 utils::URLencode(filename, reserved = TRUE), "/content")
  stream <- file(path, "rb"); on.exit(close(stream), add = TRUE)
  for (attempt in seq_len(5L)) {
    seek(stream, 0, origin = "start")
    handle <- curl::new_handle(upload = TRUE, customrequest = "PUT", infilesize = file.info(path)$size,
                               readfunction = function(n) readBin(stream, "raw", n = n),
                               connecttimeout = 30, low_speed_limit = 1, low_speed_time = 180)
    curl::handle_setheaders(handle, Authorization = paste("Bearer", token), `Content-Type` = "application/octet-stream")
    response <- curl::curl_fetch_memory(url, handle)
    if (response$status_code != 429L || attempt == 5L) break
    Sys.sleep(.zenodo_retry_delay(curl::parse_headers_list(response$headers), 429L, attempt))
  }
  if (response$status_code >= 400)
    stop(structure(list(message = paste0("Zenodo file upload failed (HTTP ", response$status_code, ")."),
                        call = NULL, status = response$status_code), class = c("zenodo_http_error", "error", "condition")))
  invisible(TRUE)
}

.stage_file <- function(plan, record_id, asset, token) {
  .stage_files(plan, record_id, list(asset), token)
}

.stage_files <- function(plan, record_id, assets, token) {
  files <- .zenodo_request("GET", paste0("records/", record_id, "/draft/files"), token, plan$sandbox)
  pending <- Filter(function(asset) {
    entry <- .zenodo_file_entry(files, asset$filename)
    if (.zenodo_entry_verified(entry, asset)) return(FALSE)
    if (!is.null(entry) && !identical(entry$status, "pending"))
      stop("Existing draft file differs; refusing to overwrite it.", call. = FALSE)
    if (!.file_verified(asset$local_path, asset$sha256, asset$size, asset$md5))
      stop("Local staged file changed.", call. = FALSE)
    TRUE
  }, assets)
  # Pending bytes that differ from the planned file may belong to somebody else and are never
  # deleted automatically: stop before initializing or uploading any file of this record. (The
  # caller may already have updated the draft's metadata and removed superseded imports.)
  for (asset in pending) {
    entry <- .zenodo_file_entry(files, asset$filename)
    if (!is.null(entry) && !.zenodo_entry_bytes_verified(entry, asset) && (!is.null(entry$size) || !is.null(entry$checksum)))
      stop("Draft file '", asset$filename, "' of record ", record_id, " is pending with uploaded bytes that do not match ",
           "the planned file. Inspect the draft (", .zenodo_site(plan$sandbox), "/uploads/", record_id,
           ") and delete that file there if it is safe, then re-run; pending files are never deleted by the package.", call. = FALSE)
  }
  # Initialize a record's new files together; completed files remain untouched.
  initialize <- Filter(function(asset) is.null(.zenodo_file_entry(files, asset$filename)), pending)
  if (length(initialize))
    .zenodo_request("POST", paste0("records/", record_id, "/draft/files"), token, plan$sandbox,
                    lapply(initialize, function(asset) list(key = asset$filename)))
  for (asset in pending) {
    # Empty pending keys are reusable; an upload whose response was lost can be
    # committed directly when its stored bytes already match the planned file.
    if (!.zenodo_entry_bytes_verified(.zenodo_file_entry(files, asset$filename), asset))
      .zenodo_upload(asset$local_path, record_id, asset$filename, token, plan$sandbox)
    entry <- .zenodo_request("POST", paste0("records/", record_id, "/draft/files/",
                             utils::URLencode(asset$filename, reserved = TRUE), "/commit"), token, plan$sandbox)
    if (!.zenodo_entry_verified(entry, asset))
      stop("Zenodo uploaded-file verification failed.", call. = FALSE)
    message("Staged ", paste(c(asset$dgm, asset$kind, asset$filename), collapse = "/"))
  }
  invisible(TRUE)
}

.zenodo_file_entry <- function(files, filename) {
  entry <- files$entries[[filename]]
  if (!is.null(entry)) return(entry)
  matches <- Filter(function(x) identical(x$key, filename), files$entries)
  if (length(matches) > 1L) stop("Duplicate files in the Zenodo response.", call. = FALSE)
  if (length(matches)) matches[[1]] else NULL
}

.zenodo_entry_verified <- function(entry, asset) {
  !is.null(entry) && identical(entry$status, "completed") && .zenodo_entry_bytes_verified(entry, asset)
}

.zenodo_entry_bytes_verified <- function(entry, asset) {
  !is.null(entry) && identical(entry$checksum, paste0("md5:", asset$md5)) &&
    is.numeric(entry$size) && length(entry$size) == 1L && !is.na(entry$size) && entry$size == asset$size
}

# Releases are always ZIP archives (schema 2). A plan of the removed direct-file
# publisher is refused before anything else happens (no token, lock or request).
.require_archive_plan <- function(plan) {
  if (!identical(plan$catalog$schema_version, 2L))
    stop("This plan was made for the removed direct-file publisher; re-plan with this package version.", call. = FALSE)
  invisible(TRUE)
}

#' @rdname publish_benchmark_release
stage_benchmark_release <- function(plan, token = NULL) {
  .require_archive_plan(plan)
  .publication_session(plan, token, .release_roles, fn = function(token, community_id)
    .stage_archive_release(plan, token, community_id))
}

#' @rdname publish_benchmark_release
verify_benchmark_release <- function(plan, token = NULL) {
  .require_archive_plan(plan)
  .verify_archive_release(plan, token)
}

#' @rdname publish_benchmark_release
publish_benchmark_release <- function(plan, token = NULL, confirm = NULL) {
  .require_archive_plan(plan)
  .publication_session(plan, token, .release_roles, confirm = confirm, require_confirm = TRUE,
    fn = function(token, community_id) .publish_archive_release(plan, token, community_id))
}
