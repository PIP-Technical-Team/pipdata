pd_engine_feedback <- function(release, paths = character(), preview = NULL) {
  n <- length(paths)
  data.table::data.table(release_id = rep(release, n), path = paths,
    preview_decision = if (is.null(preview)) rep(NA_character_, n) else preview,
    status = rep(NA_character_, n), reason = rep(NA_character_, n),
    version_id = rep(NA_character_, n), request_id = rep(NA_character_, n),
    receipt_id = rep(NA_character_, n), outcome_id = rep(NA_character_, n),
    failure_class = rep(NA_character_, n), governing_failure_id = rep(NA_character_, n),
    message = rep(NA_character_, n), attempted = rep(FALSE, n))
}

pd_engine_guard <- function(bundle, lease, frozen) {
  resolved <- pd_engine_path(lease$path, bundle$context$canonical_root)
  if (!identical(tolower(resolved), tolower(as.character(lease$path)))) rlang::abort("Lease path changed.")
  pd_lease_assert(lease)
  root <- as.character(fs::path_real(bundle$context$canonical_root))
  if (!identical(tolower(root), tolower(bundle$context$canonical_root)) ||
      !identical(stamp::st_alias_list(), frozen$aliases) ||
      !identical(stamp::st_opts(.get = TRUE), frozen$stamp) ||
      !identical(options(), frozen$options) ||
      !identical(pd_engine_digest(bundle$context), frozen$context)) {
    rlang::abort("Engine root/context/options invariant changed.",
                  class = "pipdata_engine_integrity_error")
  }
  for (node in bundle$nodes) {
    proof <- node$proof
    if (!identical(environment(proof$calculation), proof$environment) ||
        !identical(parent.env(proof$environment), baseenv()) ||
        !environmentIsLocked(proof$environment) ||
        !identical(pd_engine_components(proof), node$request$components)) {
      rlang::abort("Frozen callback proof changed.",
                    class = "pipdata_engine_integrity_error")
    }
  }
  invisible(NULL)
}

pd_engine_outcome <- function(path, id, alias, root, max_records = 1000L) {
  seen <- character()
  latest <- NULL
  for (i in seq_len(max_records)) {
    if (!pd_engine_string(id) || id %in% seen) rlang::abort("Malformed/cyclic exact outcome history.")
    seen <- c(seen, id)
    info <- stamp::st_execution_info(path, receipt_id = id, alias = alias)
    record <- info$outcome
    if (!is.list(record) || !identical(record$id, id) ||
        !identical(record$request$path, path) ||
        !identical(tolower(record$artifact$root), tolower(root))) {
      rlang::abort("Missing or cross-artifact exact outcome proof.")
    }
    if (is.null(latest)) latest <- record
    if (!identical(record$outcome, "blocked")) {
      failed <- record$outcome %in% c("failed_deterministic", "failed_external", "failed_unknown")
      return(list(class = latest$failure$class %||% NA_character_,
        governing = if (failed) record$id else NA_character_))
    }
    if (is.null(record$previous_id)) {
      return(list(class = record$failure$class, governing = NA_character_))
    }
    id <- record$previous_id
  }
  rlang::abort("Exact outcome history exceeds its bounded lookup limit.")
}

pd_engine_run <- function(recipes, verbose = FALSE) {
  pd_engine_require_capabilities()
  bundle <- pd_engine_prepare(recipes)
  context <- bundle$context
  feedback <- pd_engine_feedback(context$release)
  if (!length(bundle$nodes)) return(feedback)
  lease_root <- pd_engine_path(fs::path(context$canonical_root,
    ".pipdata-engine-state"), context$canonical_root)
  pd_engine_path(fs::path(lease_root, "dependency-manifest", context$scope_id,
                         "writer.lease", "owner.rds"), context$canonical_root)
  lease <- pd_lease_acquire(context, root = lease_root)
  cleanup_attempted <- FALSE
  on.exit({
    if (!cleanup_attempted) {
      pd_lease_assert(lease)
      pd_lease_release(lease)
    }
  }, add = TRUE)
  state <- new.env(parent = emptyenv())
  state$latched <- NULL
  state$causes <- list()
  state$cancellation <- NULL
  state$attempted <- stats::setNames(rep(FALSE, length(bundle$paths)), bundle$paths)
  frozen <- list(options = options(), aliases = stamp::st_alias_list(),
    stamp = stamp::st_opts(.get = TRUE), context = pd_engine_digest(context))
  check <- function() {
    if (!is.null(state$cancellation)) stop(state$cancellation)
    if (!is.null(state$latched)) rlang::abort("Engine integrity guard is latched.")
    tryCatch(pd_engine_guard(bundle, lease, frozen), error = function(e) {
      state$latched <- e
      rlang::cnd_signal(e)
    })
  }
  callback <- function(path, parents) {
    check()
    index <- match(path, bundle$paths)
    if (is.na(index)) rlang::abort("Stamp invoked an undeclared callback.")
    state$attempted[[path]] <- TRUE
    node <- bundle$nodes[[index]]
    node$proof$access$parents <- parents
    primary <- NULL
    post <- NULL
    value <- tryCatch(tryCatch(node$proof$calculation(path, parents),
      error = function(e) { primary <<- e; NULL },
      interrupt = function(e) { primary <<- e; NULL }), finally = {
        node$proof$access$parents <- list()
        post <- tryCatch({ check(); NULL }, error = identity)
      })
    if (!is.null(primary)) state$causes <- c(state$causes, list(primary))
    if (!is.null(primary) && pd_is_pipeline_cancellation(primary)) {
      state$cancellation <- primary
    }
    if (inherits(primary, "interrupt")) stop(primary)
    if (!is.null(post)) rlang::cnd_signal(post)
    if (!is.null(primary)) rlang::cnd_signal(primary)
    if (!pd_engine_names(value) || sum(names(value) == "x") != 1L ||
        any(!names(value) %in% c("x", "metadata", "format", "code", "code_label"))) {
      rlang::abort("Builder must return exactly one named x and allowed metadata.")
    }
    if (!is.null(value$format) && !identical(value$format, node$request$format)) {
      rlang::abort("Builder format conflicts with requested format.")
    }
    value$format <- node$request$format
    metadata <- value$metadata %||% list()
    if (!pd_engine_names(metadata)) rlang::abort("Builder metadata must be a named list.")
    semantic_names <- names(node$request$semantic_schema)
    supplied <- intersect(names(metadata), semantic_names)
    for (name in supplied) {
      if (!name %in% names(node$request$semantic) ||
          !identical(metadata[[name]], node$request$semantic[[name]])) {
        rlang::abort("Builder semantic metadata contradicts declared request.")
      }
    }
    value$metadata <- c(node$request$semantic,
      metadata[setdiff(names(metadata), names(node$request$semantic))])
    return(value)
  }
  primary <- tryCatch({
    check()
    requests <- lapply(bundle$nodes, function(node) node$request)
    plan <- stamp::st_plan_rebuild(bundle$paths, include_targets = TRUE,
                                    requests = requests)
    feedback <- pd_engine_feedback(context$release, plan$path, plan$decision)
    check()
    result <- stamp::st_rebuild(plan, rebuild_fun = callback)
    index <- match(feedback$path, result$path)
    if (nrow(result) != nrow(feedback) || anyNA(index) || anyDuplicated(result$path)) {
      rlang::abort("Incomplete stamp execution accounting.")
    }
    for (name in c("status", "reason", "version_id", "request_id", "receipt_id", "outcome_id")) {
      data.table::set(feedback, j = name, value = as.character(result[[name]][index]))
    }
    data.table::set(feedback, j = "message", value = result$msg[index])
    data.table::set(feedback, j = "attempted", value = unname(state$attempted[feedback$path]))
    if (any(result$reason %in% c("publication_failed", "invalid_state"))) {
      state$latched <- simpleError("Stamp reported publication_failed/invalid_state.")
    }
    for (i in seq_len(nrow(feedback))) {
      path <- feedback$path[[i]]
      id <- feedback$outcome_id[[i]]
      if (!is.na(id)) {
        outcome <- pd_engine_outcome(path, id, bundle$alias, context$canonical_root)
        data.table::set(feedback, i, "failure_class", outcome$class)
        data.table::set(feedback, i, "governing_failure_id", outcome$governing)
      }
      if (feedback$status[[i]] %in% c("built", "unchanged", "skipped")) {
        receipt <- feedback$receipt_id[[i]]
        pin <- feedback$version_id[[i]]
        if (!pd_engine_string(receipt) || !pd_engine_string(pin)) {
          rlang::abort("Success without required exact output/receipt proof.")
        }
        info <- stamp::st_execution_info(path, receipt_id = receipt, alias = bundle$alias)
        node <- bundle$nodes[[match(path, bundle$paths)]]
        metadata <- pipload::pip_read(path, format = node$request$format,
          version = pin, alias = bundle$alias, verbose = FALSE, metadata_only = TRUE)
        if (!identical(info$state, "success") || !identical(info$version_id, pin) ||
            !identical(info$receipt$request_id, feedback$request_id[[i]]) ||
            !is.list(metadata) || !identical(metadata$format, node$request$format)) {
          rlang::abort("Inconsistent exact receipt or same-pin metadata.")
        }
      }
    }
    check()
    NULL
  }, error = identity, interrupt = identity)
  if (nrow(feedback)) data.table::set(feedback, j = "attempted",
    value = unname(state$attempted[feedback$path]))
  # Cleanup cannot replace cancellation or erase actual feedback/primary causes.
  cleanup <- tryCatch({ pd_lease_assert(lease); pd_lease_release(lease); NULL },
                       error = identity, interrupt = identity)
  cleanup_attempted <- TRUE
  if (!is.null(state$cancellation)) primary <- state$cancellation
  if (!is.null(primary) && pd_is_pipeline_cancellation(primary)) {
    primary$feedback <- feedback
    primary$secondary <- c(state$causes, list(state$latched, cleanup))
    stop(primary)
  }
  if (!is.null(state$latched) || !is.null(cleanup) ||
      (!is.null(primary) && nrow(feedback))) {
    rlang::abort("Engine integrity validation failed; inspect actual feedback.",
      class = "pipdata_engine_integrity_error", feedback = feedback,
      parent = primary %||% state$latched %||% cleanup,
      causes = c(state$causes, list(state$latched, cleanup)))
  }
  if (!is.null(primary)) rlang::cnd_signal(primary)
  if (verbose) cli::cli_inform("Stamp returned {nrow(feedback)} engine outcomes.")
  return(feedback[])
}

.filter_completed_dlw_validation_inventory <- function(inv) {
  if (!is.data.frame(inv)) {
    .abort_dlw_validation_inventory_schema(
      "The completed validation inventory must be tabular."
    )
  }
  completed <- .normalize_dlw_validation_inventory(
    inv,
    allow_schema_light_empty = TRUE
  )
  completed <- unique(completed)
  if (anyDuplicated(completed$survey_id)) {
    .abort_dlw_validation_inventory_schema(
      "Completed validation inventory contains duplicate survey IDs."
    )
  }
  # The newest version is chosen among all the files that were checked, valid
  # or not, as last_ver_inv() does on the older route. When the newest
  # version of a survey and module is not valid, an older valid version does
  # not take its place.
  completed <- pd_newest_survey_versions(completed)
  completed <- completed[status == "valid" & data_available == "Yes"]
  completed[]
}

# Keep the newest version of each survey and module: the highest master
# version, then the highest alternative version (for example V01_M_V06_A is
# master version 1, alternative version 6). The name of a cleaned output has
# no version in it, so two versions of one survey and module would write the
# same output. This is the rule of last_ver_inv() on the older route.
pd_newest_survey_versions <- function(inv) {
  if (!nrow(inv)) {
    return(inv)
  }
  # "V06" and "v06" are the same version: compare the number, not the text.
  version_number <- function(version) {
    suppressWarnings(as.integer(gsub("[^0-9]", "", version)))
  }
  versions <- data.table::data.table(
    row = seq_len(nrow(inv)),
    country_code = toupper(inv$country_code),
    surveyid_year = inv$surveyid_year,
    survey_acronym = toupper(inv$survey_acronym),
    module = toupper(inv$module),
    tool = toupper(inv$tool),
    master_version = version_number(inv$vermast),
    alternative_version = version_number(inv$veralt)
  )
  if (anyNA(versions$master_version) || anyNA(versions$alternative_version)) {
    .abort_dlw_validation_inventory_schema(
      "Validation inventory versions must contain a number, for example V01."
    )
  }
  survey_module <- c(
    "country_code", "surveyid_year", "survey_acronym", "module", "tool"
  )
  versions <- versions[
    ,
    .SD[master_version == max(master_version)],
    by = survey_module
  ]
  versions <- versions[
    ,
    .SD[alternative_version == max(alternative_version)],
    by = survey_module
  ]
  return(inv[sort(versions$row)])
}

pd_freeze_aux_snapshot <- function(measures, verbose = FALSE) {
  catalog <- data.table::as.data.table(stamp::st_catalog_query(alias = "aux"))
  if (!nrow(catalog)) {
    rlang::abort("Auxiliary catalog is empty.",
                 class = "pipdata_dependency_aux_missing")
  }
  catalog[, measure := tolower(fs::path_ext_remove(fs::path_file(path)))]
  data.table::setorder(catalog, measure, -created_at, path)
  rows <- catalog[measure %in% measures, .SD[1L], by = measure]
  if (!setequal(rows$measure, measures)) {
    rlang::abort("One or more requested auxiliary artifacts are absent.",
                 class = "pipdata_dependency_aux_missing")
  }
  objects <- lapply(seq_len(nrow(rows)), function(i) {
    object <- pipload::load_aux_data(rows$measure[i],
                                     version = rows$version_id[i],
                                     ppp_defaults = FALSE,
                                     verbose = verbose)
    if (!identical(stamp::st_hash_obj(object), rows$content_hash[i])) {
      rlang::abort("Pinned auxiliary artifact failed hash verification.",
                   class = "pipdata_dependency_aux_drift")
    }
    object
  })
  names(objects) <- rows$measure
  list(catalog = rows, objects = objects)
}

pd_build_dependency_snapshot <- function(
  inv,
  master,
  context,
  measures = c("pfw", "cpi", "ppp", "pop", "gdp", "pce"),
  metadata_measures = c("cpi", "ppp", "pop"),
  verbose = FALSE,
  aux = NULL,
  catalogs = NULL,
  fingerprints = NULL,
  scope_surveys = NULL,
  clean_only = FALSE
) {
  if (is.null(aux)) {
    aux <- pd_freeze_aux_snapshot(measures, verbose)
  }
  if (is.null(catalogs)) {
    aliases <- c(.PD_CLEAN_STORES, "pip_meta", "pip_deflated", "pip_inv")
    catalogs <- lapply(aliases, function(alias) {
      data.table::as.data.table(stamp::st_catalog_query(alias = alias))
    })
    names(catalogs) <- aliases
  }
  if (is.null(fingerprints)) {
    fingerprints <- pd_code_fingerprints()
  }
  aux$indexes <- pd_build_aux_projection_indexes(aux$objects)
  snapshot <- list(
    context = context,
    inventory = data.table::copy(data.table::as.data.table(inv)),
    master = data.table::copy(data.table::as.data.table(master)),
    measures = unique(tolower(measures)),
    metadata_measures = unique(tolower(metadata_measures)),
    aux = aux,
    catalogs = catalogs,
    fingerprints = fingerprints,
    captured_at = format(Sys.time(), tz = "UTC", usetz = TRUE)
  )
  # Without a scope the facts of every survey are computed.
  if (!is.null(scope_surveys)) {
    snapshot$scope_surveys <- scope_surveys
  }
  # A clean-only run plans the clean stage only (see pd_snapshot_current()).
  if (isTRUE(clean_only)) {
    snapshot$clean_only <- TRUE
  }
  snapshot$current <- pd_snapshot_current(snapshot)
  return(snapshot)
}

pd_canonical_snapshot_value <- function(x) {
  if (inherits(x, "POSIXt")) {
    return(format(x, "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC"))
  }
  if (is.factor(x)) {
    return(as.character(x))
  }
  if (is.environment(x) || inherits(x, "externalptr")) {
    return(NULL)
  }
  if (is.data.frame(x)) {
    return(pd_canonical_snapshot_table(x))
  }
  if (is.list(x)) {
    if (!is.null(names(x))) {
      x <- x[order(names(x))]
    }
    return(lapply(x, pd_canonical_snapshot_value))
  }
  if (!is.null(names(x))) {
    x <- x[order(names(x))]
  }
  return(x)
}

pd_canonical_snapshot_table <- function(x) {
  dt <- data.table::as.data.table(data.table::copy(x))
  if (!ncol(dt)) {
    return(list(columns = character(), data = list()))
  }
  data.table::setcolorder(dt, sort(names(dt)))
  for (column in names(dt)) {
    values <- dt[[column]]
    if (inherits(values, "POSIXt")) {
      data.table::set(
        dt,
        j = column,
        value = format(values, "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC")
      )
    } else if (is.factor(values)) {
      data.table::set(dt, j = column, value = as.character(values))
    } else if (is.list(values)) {
      hashes <- vapply(values, function(value) {
        pd_hash_object(pd_canonical_snapshot_value(value))
      }, character(1))
      data.table::set(dt, j = column, value = hashes)
    }
  }
  if (nrow(dt)) {
    data.table::setorderv(dt, names(dt), na.last = TRUE)
  }
  return(list(columns = names(dt), data = as.list(dt)))
}

pd_snapshot_manifest_identity <- function(manifest, context) {
  if (inherits(manifest, "pipdata_manifest_absent")) {
    return(list(absent = TRUE, scope_id = context$scope_id))
  }
  identity <- attr(manifest, "manifest_identity")
  if (!is.null(identity)) {
    return(pd_canonical_snapshot_value(identity))
  }
  tables <- lapply(manifest, function(value) {
    if (is.data.frame(value)) {
      return(pd_canonical_snapshot_table(value))
    }
    pd_canonical_snapshot_value(value)
  })
  return(list(in_memory_manifest = pd_hash_object(tables)))
}

pd_snapshot_identity <- function(snapshot, manifest) {
  current <- data.table::as.data.table(
    data.table::copy(snapshot$current %||% data.table::data.table())
  )
  aux_columns <- intersect(c("stage", "entity_id", "aux_hashes"), names(current))
  aux_hashes <- if (length(aux_columns)) {
    current[, ..aux_columns]
  } else {
    data.table::data.table()
  }
  current_columns <- names(current)[!vapply(current, is.list, logical(1))]
  current_facts <- current[, ..current_columns]
  catalogs <- snapshot$catalogs %||% list()
  if (length(catalogs)) {
    catalog_names <- names(catalogs) %||% as.character(seq_along(catalogs))
    catalogs <- catalogs[order(catalog_names)]
  }
  canonical_catalogs <- lapply(catalogs, pd_canonical_snapshot_table)
  fingerprints <- pd_canonical_snapshot_value(
    snapshot$fingerprints %||% list()
  )
  payload <- list(
    manifest = pd_snapshot_manifest_identity(manifest, snapshot$context),
    aux_catalog = pd_canonical_snapshot_table(
      snapshot$aux$catalog %||% data.table::data.table()
    ),
    catalogs = canonical_catalogs,
    inventory = pd_canonical_snapshot_table(snapshot$inventory),
    master = pd_canonical_snapshot_table(snapshot$master),
    auxiliary_components = pd_canonical_snapshot_table(aux_hashes),
    current = pd_canonical_snapshot_table(current_facts),
    facts = pd_canonical_snapshot_table(
      snapshot$facts %||% data.table::data.table()
    ),
    fingerprints = fingerprints
  )
  return(pd_hash_object(payload))
}

# Country of a survey: the first part of its ID, before the first "_".
pd_survey_country <- function(survey_id) {
  toupper(sub("_.*$", "", survey_id))
}

# Surveys that the shared survey list (master inventory) holds and the
# completed validation of this run does not. They were processed in an
# earlier run or release and are not validated now.
#
# A run works with what is available, so these surveys never stop it. Their
# stored files and their rows in the shared list stay as they are; the caller
# reports them. With `countries`, only surveys of those countries are listed.
pd_surveys_not_validated <- function(inv, master, countries = NULL) {
  inv <- data.table::as.data.table(data.table::copy(inv))
  master <- data.table::as.data.table(data.table::copy(master))
  if (!nrow(master)) {
    return(character())
  }
  if (!"survey_id" %in% names(inv) || !"survey_id" %in% names(master)) {
    rlang::abort(
      "Listing surveys that are not validated requires survey IDs in both inventories.",
      class = "pipdata_dependency_facts_invalid"
    )
  }
  completed_surveys <- unique(inv$survey_id[!is.na(inv$survey_id)])
  prior_surveys <- unique(master$survey_id[!is.na(master$survey_id)])
  not_validated <- sort(setdiff(prior_surveys, completed_surveys))
  if (!is.null(countries)) {
    not_validated <- not_validated[
      pd_survey_country(not_validated) %in% countries
    ]
  }
  return(not_validated)
}

pd_prepare_dependency_facts <- function(
  inv,
  master,
  context = pd_dependency_context(),
  manifest = NULL,
  measures = c("pfw", "cpi", "ppp", "pop", "gdp", "pce"),
  metadata_measures = c("cpi", "ppp", "pop"),
  verbose = FALSE,
  aux = NULL,
  catalogs = NULL,
  fingerprints = NULL,
  scope_surveys = NULL,
  clean_only = FALSE
) {
  if (!is.list(context) || !is.character(context$scope_id) ||
      length(context$scope_id) != 1L || is.na(context$scope_id) ||
      !nzchar(context$scope_id)) {
    rlang::abort(
      "A valid dependency context is required.",
      class = "pipdata_dependency_context_error"
    )
  }
  if (!is.data.frame(master)) {
    rlang::abort(
      "The master inventory must be tabular.",
      class = "pipdata_dependency_facts_invalid"
    )
  }
  inv <- .filter_completed_dlw_validation_inventory(inv)
  master <- data.table::as.data.table(data.table::copy(master))
  if (is.null(manifest)) {
    manifest <- pd_manifest_read(context, allow_absent = TRUE)
  }
  if (!inherits(manifest, "pipdata_manifest_absent")) {
    pd_validate_manifest(manifest, context)
  }
  snapshot <- pd_build_dependency_snapshot(
    inv = inv,
    master = master,
    context = context,
    measures = measures,
    metadata_measures = metadata_measures,
    verbose = verbose,
    aux = aux,
    catalogs = catalogs,
    fingerprints = fingerprints,
    scope_surveys = scope_surveys,
    clean_only = clean_only
  )
  snapshot$facts <- pd_snapshot_facts(snapshot, manifest)
  snapshot$snapshot_identity <- pd_snapshot_identity(snapshot, manifest)
  return(list(context = context, manifest = manifest, snapshot = snapshot))
}

pd_refresh_execution_facts <- function(
  execution,
  master,
  force = FALSE,
  force_surveys = NULL,
  bootstrap = FALSE,
  bootstrap_entities = NULL,
  verbose = FALSE,
  strict_bootstrap_selectors = FALSE,
  scope_surveys = NULL
) {
  pd_assert_execution_refresh_fence(execution)
  snapshot <- pd_build_dependency_snapshot(
    inv = execution$snapshot$inventory,
    master = master,
    context = execution$context,
    measures = execution$snapshot$measures,
    metadata_measures = execution$snapshot$metadata_measures,
    verbose = verbose,
    aux = execution$snapshot$aux,
    fingerprints = execution$snapshot$fingerprints,
    scope_surveys = scope_surveys,
    clean_only = isTRUE(execution$snapshot$clean_only)
  )
  snapshot$facts <- pd_snapshot_facts(snapshot, execution$manifest)
  snapshot$snapshot_identity <- pd_snapshot_identity(
    snapshot, execution$manifest
  )
  plan <- pd_dependency_plan(
    snapshot$inventory,
    snapshot$master,
    execution$manifest,
    execution$context,
    snapshot$fingerprints,
    force,
    force_surveys,
    snapshot = snapshot
  )
  execution$snapshot <- snapshot
  execution$plan <- pd_assert_bootstrap(
    plan,
    bootstrap,
    bootstrap_entities,
    strict_selectors = strict_bootstrap_selectors,
    scope_surveys = scope_surveys
  )
  return(execution)
}

pd_catalog_receipt <- function(catalog, artifact) {
  catalog <- data.table::as.data.table(catalog)
  if (!nrow(catalog) || !all(c("path", "version_id", "content_hash") %in% names(catalog))) {
    return(list(version_id = NA_character_, content_hash = NA_character_, path = NA_character_))
  }
  rows <- catalog[toupper(fs::path_ext_remove(fs::path_file(path))) == toupper(artifact)]
  if (!nrow(rows)) return(list(version_id = NA_character_, content_hash = NA_character_, path = NA_character_))
  if ("created_at" %in% names(rows)) data.table::setorder(rows, -created_at, path)
  as.list(rows[1L, .(version_id, content_hash, path)])
}

pd_deflate_current_receipt <- function(receipt, master_row) {
  current <- isTRUE(master_row$deflated) && pd_receipt_matches_pointer(
    receipt, master_row, "version_id_deflated", "content_hash_deflated"
  )
  if (current) return(receipt)
  pd_missing_catalog_receipt()
}

pd_missing_catalog_receipt <- function() {
  list(
    version_id = NA_character_, content_hash = NA_character_,
    path = NA_character_
  )
}

pd_receipt_matches_pointer <- function(receipt, master_row, version_field,
                                       hash_field) {
  row <- as.list(master_row)
  required <- c(version_field, hash_field)
  all(required %in% names(row)) &&
    all(vapply(row[required], function(value) {
      is.character(value) && length(value) == 1L && !is.na(value) &&
        nzchar(value)
    }, logical(1L))) &&
    identical(receipt$version_id, row[[version_field]]) &&
    identical(receipt$content_hash, row[[hash_field]])
}

pd_metadata_current_receipt <- function(receipt, master_row) {
  if (pd_receipt_matches_pointer(
    receipt, master_row, "version_id_metadata", "content_hash_metadata"
  )) {
    return(receipt)
  }
  pd_missing_catalog_receipt()
}

pd_clean_current_receipts <- function(receipts, master, survey_id,
                                      expected_pip_ids) {
  receipts <- data.table::as.data.table(data.table::copy(receipts))
  master <- data.table::as.data.table(data.table::copy(master))
  expected <- sort(as.character(expected_pip_ids))
  selected_survey <- survey_id
  rows <- master[
    master$survey_id == selected_survey & master$pip_id %in% expected
  ]
  if (!length(expected) || nrow(rows) != length(expected) ||
      anyDuplicated(rows$pip_id) ||
      !identical(sort(rows$pip_id), expected) ||
      nrow(receipts) != length(expected) || anyDuplicated(receipts$pip_id) ||
      !identical(sort(receipts$pip_id), expected)) {
    return(FALSE)
  }
  rows <- rows[match(expected, pip_id)]
  receipts <- receipts[match(expected, pip_id)]
  return(all(vapply(seq_along(expected), function(i) {
    pd_receipt_matches_pointer(
      as.list(receipts[i]), as.list(rows[i]),
      "version_id_data", "content_hash_data"
    )
  }, logical(1L))))
}

pd_entity_aux_hash <- function(snapshot, row, measures) {
  projections <- lapply(measures, function(measure) {
    aux <- snapshot$aux$objects[[measure]]
    country <- row$country_code %||% row$country %||% substr(row$pip_id %||% "", 1L, 3L)
    year <- row$year %||% suppressWarnings(as.integer(strsplit(row$pip_id %||% "", "_")[[1L]][2L]))
    tryCatch(pd_select_aux(aux, measure, country, year,
                           row$survey_acronym %||% NULL,
                           row$reporting_level %||% NULL)$hash,
             error = function(e) pd_hash_object(aux))
  })
  stats::setNames(unlist(projections), measures)
}

pd_entity_aux_projection <- function(snapshot, row, measures) {
  projections <- lapply(measures, function(measure) {
    aux <- snapshot$aux$objects[[measure]]
    country <- row$country_code %||% row$country %||%
      substr(row$pip_id %||% "", 1L, 3L)
    year <- row$year %||%
      suppressWarnings(as.integer(strsplit(row$pip_id %||% "", "_")[[1L]][2L]))
    pd_select_aux(aux, measure, country, year,
                  row$survey_acronym %||% NULL,
                  row$reporting_level %||% NULL)$data
  })
  stats::setNames(projections, measures)
}

pd_snapshot_current <- function(snapshot) {
  rows <- list()
  fingerprints <- snapshot$fingerprints$summary
  code_hash <- function(stage) {
    fingerprints$hash[match(stage, fingerprints$stage)]
  }
  requested <- snapshot$measures %||%
    c("pfw", "cpi", "ppp", "pop", "gdp", "pce")
  inv <- snapshot$inventory
  for (i in seq_len(nrow(inv))) {
    row <- inv[i]
    entity <- row$survey_id[[1L]]
    state <- pd_entity_plan_state(snapshot, row, "clean", "pfw")
    expected <- state$expected_pip_ids
    receipts <- data.table::rbindlist(lapply(expected, function(id) {
      store <- pd_clean_store(id)
      receipt <- pd_catalog_receipt(snapshot$catalogs[[store]], id)
      data.table::data.table(
        pip_id = id, alias = store, artifact = id, path = receipt$path,
        version_id = receipt$version_id, content_hash = receipt$content_hash,
        success = !anyNA(unlist(receipt)) &&
          all(nzchar(unlist(receipt)))
      )
    }), fill = TRUE)
    receipt_set <- tryCatch(
      pd_clean_receipt_set(receipts, expected),
      error = function(e) list(
        receipts = receipts, output_version_id = NA_character_,
        output_hash = NA_character_
      )
    )
    if (!pd_clean_current_receipts(
      receipts, snapshot$master, entity, expected
    )) {
      receipt_set$output_version_id <- NA_character_
      receipt_set$output_hash <- NA_character_
    }
    rows[[length(rows) + 1L]] <- data.table::data.table(
      stage = "clean", entity_id = entity, survey_id = entity,
      pip_id = NA_character_, input_hash = state$input_hash,
      legacy_input_hash = state$legacy_input_hash,
      legacy_input_version = state$legacy_input_version,
      code_hash = code_hash("clean"),
      output_version_id = receipt_set$output_version_id,
      output_hash = receipt_set$output_hash,
      expected_outputs = list(expected), expected_pip_ids = list(expected),
      output_receipts = list(receipt_set$receipts),
      input_rows = list(state$input_rows),
      input_error = state$input_error
    )
  }
  clean_current <- if (length(rows)) {
    data.table::rbindlist(rows, fill = TRUE)
  } else {
    data.table::data.table()
  }
  master <- snapshot$master
  # With a scope, the facts of the surveys outside it are not computed. They
  # have no work planned, and a survey outside the scope that cannot match
  # its inputs (for example no PCE value for its year) must not stop the run.
  if (!is.null(snapshot$scope_surveys) && nrow(master)) {
    master <- master[survey_id %in% snapshot$scope_surveys]
  }
  # A clean-only run has no metadata or deflate work, so it computes no facts
  # for those stages: they need CPI, PPP and population values, which a
  # clean-only run does not load. Without this, a rerun stopped in planning
  # as soon as one survey had been cleaned before.
  if (isTRUE(snapshot$clean_only)) {
    master <- master[0L]
  }
  for (i in seq_len(nrow(master))) {
    row <- master[i]
    for (stage in c("metadata", "deflate")) {
      selected_stage <- stage
      row_list <- as.list(row)
      measures <- if (selected_stage == "metadata") {
        intersect(c("cpi", "ppp", "pop", "gdp", "pce"), requested)
      } else {
        intersect(c("cpi", "ppp", "pop"), requested)
      }
      upstream_fields <- if (selected_stage == "metadata") {
        c("version_id_data", "content_hash_data")
      } else {
        c(
          "version_id_data", "content_hash_data",
          "version_id_metadata", "content_hash_metadata"
        )
      }
      exact_upstream <- all(upstream_fields %in% names(row)) &&
        all(vapply(upstream_fields, function(field) {
          value <- row[[field]][[1L]]
          is.character(value) && !is.na(value) && nzchar(value)
        }, logical(1)))
      accepted_outputs <- if (nrow(clean_current)) {
        clean_current[
          stage == "clean" & survey_id == row_list$survey_id,
          expected_pip_ids
        ]
      } else {
        list()
      }
      removed_forecast <- length(accepted_outputs) == 1L &&
        !row_list$pip_id %in% accepted_outputs[[1L]]
      state <- if (exact_upstream && !removed_forecast) {
        pd_entity_plan_state(snapshot, row, selected_stage, measures)
      } else {
        pd_empty_input_state()
      }
      receipt <- pd_catalog_receipt(
        snapshot$catalogs[[
          if (selected_stage == "metadata") "pip_meta" else "pip_deflated"
        ]],
        row_list$pip_id
      )
      if (identical(selected_stage, "deflate")) {
        receipt <- pd_deflate_current_receipt(receipt, row_list)
      } else {
        receipt <- pd_metadata_current_receipt(receipt, row_list)
      }
      rows[[length(rows) + 1L]] <- data.table::data.table(
        stage = selected_stage,
        entity_id = row_list$pip_id, survey_id = row_list$survey_id,
        pip_id = row_list$pip_id, input_hash = state$input_hash,
        legacy_input_hash = state$legacy_input_hash,
        legacy_input_version = state$legacy_input_version,
        code_hash = code_hash(selected_stage),
        output_version_id = receipt$version_id,
        output_hash = receipt$content_hash,
        expected_outputs = list(row_list$pip_id),
        output_receipts = list(list(receipt)),
        aux_projection = list(state$aux_projection),
        data_version_id = row_list$version_id_data %||% NA_character_,
        data_hash = row_list$content_hash_data %||% NA_character_,
        metadata_version_id = row_list$version_id_metadata %||% NA_character_,
        metadata_hash = row_list$content_hash_metadata %||% NA_character_,
        input_rows = list(state$input_rows),
        input_error = state$input_error
      )
    }
  }
  return(data.table::rbindlist(rows, fill = TRUE))
}

pd_snapshot_facts <- function(snapshot, manifest) {
  current <- snapshot$current
  if (!nrow(current) || inherits(manifest, "pipdata_manifest_absent")) {
    return(data.table::data.table())
  }
  records <- manifest$records
  facts <- pd_empty_reasons()
  facts[, `:=`(survey_id = character(), pip_id = character())]
  data.table::setcolorder(
    facts,
    c("stage", "entity_id", "survey_id", "pip_id", "reason", "input",
      "old", "new")
  )
  fact_rows <- list()
  add_fact <- function(row, reason, input, old, new) {
    fact_rows[[length(fact_rows) + 1L]] <<- data.table::data.table(
      stage = row$stage[[1L]], entity_id = row$entity_id[[1L]],
      survey_id = row$survey_id[[1L]], pip_id = row$pip_id[[1L]],
      reason = reason, input = input,
      old = as.character(old), new = as.character(new)
    )
  }
  stage_code_reason <- function(stage) {
    paste0(stage, "_code_changed")
  }
  for (i in seq_len(nrow(current))) {
    row <- current[i]
    prior_record <- records[
      stage == row$stage[[1L]] & entity_id == row$entity_id[[1L]]
    ]
    if (nrow(prior_record) != 1L) {
      has_output <- !is.na(row$output_version_id[[1L]]) &&
        nzchar(row$output_version_id[[1L]]) &&
        !is.na(row$output_hash[[1L]]) && nzchar(row$output_hash[[1L]])
      add_fact(
        row,
        if (has_output) "unknown_provenance" else "new_entity",
        "manifest", NA_character_, row$input_hash[[1L]]
      )
      next
    }
    if (is.na(row$output_hash[[1L]]) ||
        is.na(row$output_version_id[[1L]])) {
      add_fact(
        row, "output_missing", "output", prior_record$output_hash[[1L]],
        row$output_hash[[1L]]
      )
    } else if (!identical(
      prior_record$output_hash[[1L]], row$output_hash[[1L]]
    ) || !identical(
      prior_record$output_version_id[[1L]], row$output_version_id[[1L]]
    )) {
      add_fact(
        row, "output_drift", "output", prior_record$output_hash[[1L]],
        row$output_hash[[1L]]
      )
    }

    prior_inputs <- manifest$inputs[
      stage == row$stage[[1L]] & entity_id == row$entity_id[[1L]]
    ]
    named_prior <- prior_inputs[name != "canonical"]
    if (!nrow(named_prior)) {
      old_hash <- prior_inputs[name == "canonical", content_hash][1L]
      old_version <- prior_inputs[name == "canonical", version_id][1L]
      new_hash <- row$legacy_input_hash[[1L]]
      new_version <- if ("legacy_input_version" %in% names(row)) {
        row$legacy_input_version[[1L]]
      } else {
        old_version
      }
      if (!identical(prior_record$input_hash[[1L]], new_hash) ||
          !identical(old_hash, new_hash) ||
          !identical(old_version, new_version)) {
        add_fact(
          row, "legacy_input_changed", "canonical",
          paste(old_version, prior_record$input_hash[[1L]], sep = ":"),
          paste(new_version, new_hash, sep = ":")
        )
      }
    } else {
      current_inputs <- row$input_rows[[1L]][name != "canonical"]
      comparison <- merge(
        named_prior[, .(name, version_id_old = version_id,
                        content_hash_old = content_hash)],
        current_inputs[, .(name, version_id_new = version_id,
                           content_hash_new = content_hash)],
        by = "name", all = TRUE
      )
      semantic_component <- comparison$name == "pfw" |
        grepl("^aux_", comparison$name)
      changed <- comparison[
        is.na(content_hash_old) | is.na(content_hash_new) |
          content_hash_old != content_hash_new |
          (!semantic_component & (
            is.na(version_id_old) | is.na(version_id_new) |
              version_id_old != version_id_new
          ))
      ]
      for (j in seq_len(nrow(changed))) {
        old <- if (!is.na(changed$version_id_old[[j]]) &&
                   !is.na(changed$version_id_new[[j]]) &&
                   identical(changed$version_id_old[[j]],
                             changed$version_id_new[[j]])) {
          changed$content_hash_old[[j]]
        } else {
          paste(changed$version_id_old[[j]],
                changed$content_hash_old[[j]], sep = ":")
        }
        new <- if (!is.na(changed$version_id_old[[j]]) &&
                   !is.na(changed$version_id_new[[j]]) &&
                   identical(changed$version_id_old[[j]],
                             changed$version_id_new[[j]])) {
          changed$content_hash_new[[j]]
        } else {
          paste(changed$version_id_new[[j]],
                changed$content_hash_new[[j]], sep = ":")
        }
        add_fact(
          row,
          pd_input_change_reason(row$stage[[1L]], changed$name[[j]]),
          changed$name[[j]], old, new
        )
      }
    }

    # A partial run can replace the stage components for other files.
    # Only this file's record tells us whether its code changed.
    if (identical(prior_record$code_hash[[1L]], row$code_hash[[1L]])) {
      next
    }

    # The rows are chosen by position. `table[stage == x]` would leave a
    # search index on the stored table, and pd_revalidate_snapshot() compares
    # the snapshot's fingerprints exactly: with an index on them, a run that
    # starts from an earlier record stops with "code fingerprint changed".
    old_components <- manifest$fingerprints[
      which(manifest$fingerprints[["stage"]] == row$stage[[1L]])
    ]
    new_components <- snapshot$fingerprints$components[
      which(snapshot$fingerprints$components[["stage"]] == row$stage[[1L]])
    ]
    if (nrow(old_components)) {
      component_compare <- merge(
        old_components[, .(component, hash_old = hash)],
        new_components[, .(component, hash_new = hash)],
        by = "component", all = TRUE
      )
      changed_components <- component_compare[
        is.na(hash_old) | is.na(hash_new) | hash_old != hash_new
      ]
      for (j in seq_len(nrow(changed_components))) {
        reason <- if (identical(
          changed_components$component[[j]], "recode_spec.yml"
        )) {
          "recode_spec_changed"
        } else {
          stage_code_reason(row$stage[[1L]])
        }
        add_fact(
          row, reason, changed_components$component[[j]],
          changed_components$hash_old[[j]], changed_components$hash_new[[j]]
        )
      }
    }
    if (!nrow(old_components) || !nrow(changed_components)) {
      add_fact(
        row, stage_code_reason(row$stage[[1L]]), "code",
        prior_record$code_hash[[1L]], row$code_hash[[1L]]
      )
    }
  }
  if (length(fact_rows)) {
    facts <- data.table::rbindlist(
      c(list(facts), fact_rows), use.names = TRUE, fill = TRUE
    )
  }
  facts <- unique(facts)
  data.table::setorder(facts, stage, entity_id, reason, input)
  return(facts)
}

pd_revalidate_snapshot <- function(snapshot, advanced_receipts = NULL) {
  if (!identical(pd_dependency_context(), snapshot$context) ||
      !identical(pd_code_fingerprints(), snapshot$fingerprints)) {
    rlang::abort("The execution context or code fingerprint changed.",
                 class = "pipdata_dependency_snapshot_stale")
  }
  expected <- c(list(aux = snapshot$aux$catalog), snapshot$catalogs)
  advanced <- data.table::as.data.table(data.table::copy(
    advanced_receipts %||% data.table::data.table()
  ))
  has_advanced_paths <- all(c("alias", "path") %in% names(advanced))
  for (alias in names(expected)) {
    rows <- data.table::as.data.table(expected[[alias]])
    current <- data.table::as.data.table(stamp::st_catalog_query(alias = alias))
    if (!nrow(rows)) next
    # The receipt of a file saved in this run names the file by its address
    # on this machine. The catalog can hold another spelling of the same
    # address, so the two are matched by pd_catalog_path(), once per store.
    saved_paths <- if (has_advanced_paths) {
      advanced$path[advanced$alias %in% alias]
    } else {
      character()
    }
    saved_catalog_paths <- pd_catalog_path(saved_paths, rows$path)
    # Most rows are found as they are, all at once. Only the others are
    # looked at one by one: this run may have saved them.
    file_key <- function(x) paste(x$path, x$version_id, x$content_hash)
    current_keys <- file_key(current)
    unchanged <- file_key(rows) %in%
      setdiff(current_keys, current_keys[duplicated(current_keys)])
    for (i in which(!unchanged)) {
      row <- rows[i]
      exact <- current[
        path == row$path & version_id == row$version_id &
          content_hash == row$content_hash
      ]
      saved_path <- saved_paths[saved_catalog_paths %in% row$path]
      advanced_path <- length(saved_path) > 0L
      if (nrow(exact) != 1L && advanced_path) {
        versions <- tryCatch(
          stamp::st_versions(saved_path[[1L]], alias = alias),
          error = function(cnd) NULL
        )
        if (!is.null(versions)) {
          exact <- versions[
            version_id == row$version_id & content_hash == row$content_hash
          ]
        }
      }
      if (nrow(exact) != 1L) {
        rlang::abort("A frozen catalog row is no longer exact.",
                     class = "pipdata_dependency_snapshot_stale")
      }
    }
  }
  invisible(snapshot)
}

# The address under which a store catalog knows a saved file.
#
# A store records the address of a file as it was written the first time, for
# example "\\\\server/pip/.../surveys/col_2018_geih_inc_all.qs2" from Windows.
# A save reports the address on the machine that saves, for example
# "/Volumes/pip/.../surveys/COL_2018_GEIH_INC_ALL.qs2" on a Mac. Both name the
# same file. Compared as text they differ, and a run from a second machine
# stopped right after its first save.
#
# Two addresses are taken as the same file when their last folder and file
# name agree, whatever the letter case and the separators. Returns `path`
# unchanged when the catalog has that exact address, or when it has no single
# file that agrees.
pd_catalog_path <- function(path, catalog_paths) {
  # Last folder and file name, lower case, with "/" as the only separator.
  place_in_store <- function(address) {
    address <- tolower(gsub("\\\\", "/", as.character(address)))
    sub("^.*/([^/]+/[^/]+)$", "\\1", address)
  }
  path <- as.character(path)
  catalog_paths <- unique(as.character(catalog_paths))
  catalog_places <- place_in_store(catalog_paths)
  vapply(path, function(one) {
    if (is.na(one) || one %in% catalog_paths) {
      return(one)
    }
    same_file <- catalog_paths[catalog_places == place_in_store(one)]
    if (length(same_file) == 1L) same_file else one
  }, character(1), USE.NAMES = FALSE)
}

pd_advance_execution_state <- function(execution, master, receipts) {
  if (is.null(execution$snapshot)) {
    return(execution)
  }
  snapshot <- execution$snapshot
  snapshot$master <- data.table::copy(data.table::as.data.table(master))
  catalogs <- snapshot$catalogs %||% list()
  receipts <- data.table::as.data.table(data.table::copy(receipts))
  required <- c("alias", "path", "version_id", "content_hash", "success")
  if (all(required %in% names(receipts)) && nrow(receipts)) {
    receipts <- receipts[
      success %in% TRUE & !is.na(alias) & nzchar(alias) &
        !is.na(path) & nzchar(path)
    ]
    for (alias in intersect(unique(receipts$alias), names(catalogs))) {
      selected_alias <- alias
      incoming <- unique(receipts[
        receipts$alias == selected_alias,
        .(path, version_id, content_hash)
      ], by = "path")
      catalog <- data.table::as.data.table(data.table::copy(
        catalogs[[selected_alias]]
      ))
      if ("path" %in% names(catalog)) {
        # Keep the catalog's own spelling of the address of a saved file, so
        # the frozen row is replaced and later checks compare like with like.
        incoming[, path := pd_catalog_path(path, catalog$path)]
        catalog <- catalog[!path %in% incoming$path]
      } else {
        catalog <- data.table::data.table()
      }
      catalogs[[selected_alias]] <- data.table::rbindlist(
        list(catalog, incoming), use.names = TRUE, fill = TRUE
      )
      data.table::setorder(catalogs[[selected_alias]], path)
    }
  }
  snapshot$catalogs <- catalogs
  execution$snapshot <- snapshot
  return(execution)
}

# The state to compare with after an action failed.
#
# A save can fail after the file was written. The store then shows a file
# that this run knows and did not record, and the next full check would take
# it for someone else's change and stop the run. So what the store shows now
# for the files of the failed action becomes the known state. The shared list
# does not point to them, and the next run makes them again.
pd_refreeze_failed_outputs <- function(execution, action) {
  stage <- action$stage[[1L]]
  artifacts <- if (identical(stage, "clean")) {
    as.character(unlist(action$expected_pip_ids))
  } else {
    as.character(action$pip_id[[1L]])
  }
  artifacts <- toupper(artifacts[!is.na(artifacts)])
  stores <- switch(
    stage,
    clean = unique(pd_clean_store(artifacts)),
    metadata = "pip_meta",
    deflate = "pip_deflated"
  )
  artifact_of <- function(catalog) {
    toupper(fs::path_ext_remove(fs::path_file(catalog$path)))
  }
  for (store in intersect(stores, names(execution$snapshot$catalogs))) {
    known <- data.table::as.data.table(execution$snapshot$catalogs[[store]])
    current <- data.table::as.data.table(
      stamp::st_catalog_query(alias = store)
    )
    if (!"path" %in% names(current)) next
    current <- current[which(artifact_of(current) %in% artifacts)]
    if ("path" %in% names(known)) {
      known <- known[which(!artifact_of(known) %in% artifacts)]
    }
    known <- data.table::rbindlist(
      list(known, current), use.names = TRUE, fill = TRUE
    )
    if (nrow(known)) data.table::setorder(known, path)
    execution$snapshot$catalogs[[store]] <- known
  }
  return(execution)
}

pd_prepare_execution <- function(inv, master, context = pd_dependency_context(),
                                 advisory_plan = NULL, bootstrap = FALSE,
                                  bootstrap_entities = NULL, force = FALSE,
                                   force_surveys = NULL, verbose = FALSE,
                                   measures = c(
                                     "pfw", "cpi", "ppp", "pop", "gdp", "pce"
                                   ),
                                   metadata_measures = setdiff(
                                     measures, "pfw"
                                   )) {
  # With a validated list, the work list covers the surveys validated now.
  # A caller that plans from the shared survey list alone passes a table
  # without columns, and nothing is scoped.
  scope_surveys <- if (is.data.frame(inv) && ncol(inv) > 0L) {
    .filter_completed_dlw_validation_inventory(inv)$survey_id
  } else {
    NULL
  }
  prepare_plan <- function() {
    prepared <- pd_prepare_dependency_facts(
      inv = inv,
      master = master,
      context = context,
      measures = measures,
      metadata_measures = metadata_measures,
      verbose = verbose,
      scope_surveys = scope_surveys
    )
    snapshot <- prepared$snapshot
    plan <- pd_dependency_plan(
      snapshot$inventory,
      snapshot$master,
      prepared$manifest,
      prepared$context,
      snapshot$fingerprints,
      force,
      force_surveys,
      snapshot = snapshot
    )
    plan <- pd_assert_bootstrap(
      plan,
      bootstrap,
      bootstrap_entities,
      scope_surveys = scope_surveys
    )
    list(prepared = prepared, plan = plan)
  }
  prepare_plan()
  if (!is.null(advisory_plan)) {
    pd_validate_plan(advisory_plan)
  }
  lease <- pd_lease_acquire(context)
  execution <- tryCatch(
    pd_prepare_execution_locked(
      inv = inv,
      master = master,
      context = context,
      lease = lease,
      bootstrap = bootstrap,
      bootstrap_entities = bootstrap_entities,
      force = force,
      force_surveys = force_surveys,
      verbose = verbose,
      measures = measures,
      metadata_measures = metadata_measures,
      scope_surveys = scope_surveys
    ),
    error = function(cnd) {
      try(pd_lease_release(lease), silent = TRUE)
      rlang::cnd_signal(cnd)
    }
  )
  return(execution)
}

pd_assert_execution_refresh_fence <- function(execution) {
  if (is.null(execution$snapshot$context)) {
    pd_assert_execution_fence(execution)
    return(invisible(execution))
  }
  pd_lease_assert(execution$lease)
  if (!identical(pd_dependency_context(), execution$snapshot$context) ||
      !identical(pd_code_fingerprints(), execution$snapshot$fingerprints)) {
    rlang::abort(
      "The execution context or code fingerprint changed.",
      class = "pipdata_dependency_snapshot_stale"
    )
  }
  current <- pd_manifest_read(execution$context, allow_absent = TRUE)
  identity <- if (inherits(current, "pipdata_manifest_absent")) {
    NULL
  } else {
    attr(current, "manifest_identity")
  }
  if (!identical(identity, execution$manifest_identity)) {
    rlang::abort(
      "Manifest parent changed before fact refresh.",
      class = "pipdata_manifest_parent_changed"
    )
  }
  invisible(execution)
}

pd_prepare_execution_locked <- function(
  inv,
  master,
  context,
  lease,
  bootstrap = FALSE,
  bootstrap_entities = NULL,
  force = FALSE,
  force_surveys = NULL,
  verbose = FALSE,
  measures = c("pfw", "cpi", "ppp", "pop", "gdp", "pce"),
  metadata_measures = c("cpi", "ppp", "pop"),
  strict_bootstrap_selectors = FALSE,
  scope_surveys = NULL,
  clean_only = FALSE
) {
  prepared <- pd_prepare_dependency_facts(
    inv = inv,
    master = master,
    context = context,
    measures = measures,
    metadata_measures = metadata_measures,
    verbose = verbose,
    scope_surveys = scope_surveys,
    clean_only = clean_only
  )
  snapshot <- prepared$snapshot
  plan <- pd_dependency_plan(
    snapshot$inventory,
    snapshot$master,
    prepared$manifest,
    prepared$context,
    snapshot$fingerprints,
    force,
    force_surveys,
    snapshot = snapshot
  )
  plan <- pd_assert_bootstrap(
    plan,
    bootstrap,
    bootstrap_entities,
    strict_selectors = strict_bootstrap_selectors,
    scope_surveys = scope_surveys
  )
  manifest <- prepared$manifest
  if (inherits(manifest, "pipdata_manifest_absent")) {
    manifest <- pd_empty_manifest(context)
  }
  return(list(context = context, snapshot = prepared$snapshot,
       plan = plan,
       manifest = manifest,
       manifest_identity = if (inherits(manifest, "pipdata_manifest_absent")) {
         NULL
        } else attr(manifest, "manifest_identity"),
       lease = lease))
}

# The full check: this run still holds the lock and its record, and the code,
# the auxiliary data and the stores are what the run was planned with. It asks
# every store for its list, so it runs once per checkpoint, not at each save.
pd_assert_execution_fence <- function(execution, advanced_receipts = NULL) {
  pd_assert_write_allowed(execution)
  pd_revalidate_snapshot(execution$snapshot, advanced_receipts)
  invisible(execution)
}

# The check at each save: the lock is still held and the run's record is still
# the newest. Another run would have to break one of the two to write.
pd_assert_write_allowed <- function(
  execution,
  root = getOption("pipdata.dependency_manifest_path")
) {
  pd_lease_assert(execution$lease)
  if (!is.null(execution$context) &&
      !pd_manifest_is_current(
        execution$context, execution$manifest_identity, root
      )) {
    rlang::abort("Manifest parent changed at the write boundary.",
                 class = "pipdata_manifest_parent_changed")
  }
  invisible(execution)
}

# How many surveys to work on at the same time (option `pipdata.workers`).
# Windows cannot copy a running R session, so there it is always one.
pd_workers <- function() {
  workers <- as.integer(getOption("pipdata.workers", 1L))
  if (identical(.Platform$OS.type, "windows") || is.na(workers)) {
    return(1L)
  }
  return(max(1L, workers))
}

# Stores of the survey files: what the three steps read and write.
.PD_SURVEY_STORES <- c("pip_pc", "pip_tm", "pip_meta", "pip_deflated")

# Work on every unit and record the results a group at a time.
#
# `prepare(unit)` reads, calculates and saves the files of one survey;
# `worker(unit, prepared)` records its result in this session. With several
# workers, copies of this session run `prepare()` for a group of surveys at
# once and this session, alone, writes the lists of files. With one worker,
# `prepare()` runs when `worker()` first uses its result.
pd_run_checkpoint_batches <- function(units, worker, checkpoint,
                                      checkpoint_n = getOption("pipdata.manifest_checkpoint_n", 25L),
                                      checkpoint_seconds = getOption("pipdata.manifest_checkpoint_seconds", 60),
                                      clock = Sys.time,
                                      prepare = NULL,
                                      workers = pd_workers()) {
  has_current_action <- vapply(units, function(unit) {
    action <- if (is.data.frame(unit) && "action" %in% names(unit)) {
      unit$action
    } else if (is.list(unit) && "action" %in% names(unit)) {
      unit[["action"]]
    } else {
      character()
    }
    any(as.character(action) == "none", na.rm = TRUE)
  }, logical(1L))
  if (any(has_current_action)) {
    rlang::abort(
      "Current dependency nodes cannot be dispatched to workers.",
      class = "pipdata_dependency_action_not_runnable"
    )
  }

  if (!is.null(prepare) && workers > 1L && length(units) > 1L) {
    groups <- split(units, ceiling(seq_along(units) / checkpoint_n))
    for (group in groups) {
      prepared <- pd_prepare_group(group, prepare, workers)
      pending <- list()
      for (i in seq_along(group)) {
        result <- worker(
          group[[i]], pd_prepared_result(prepared[[i]], group[[i]])
        )
        if (!is.null(result) && isTRUE(result$success)) {
          pending[[length(pending) + 1L]] <- result
        }
      }
      if (length(pending)) {
        checkpoint(pending)
      }
    }
    return(invisible(NULL))
  }

  pending <- list()
  last <- clock()
  for (i in seq_along(units)) {
    result <- if (is.null(prepare)) {
      worker(units[[i]])
    } else {
      worker(units[[i]], prepare(units[[i]]))
    }
    if (!is.null(result) && isTRUE(result$success)) pending[[length(pending) + 1L]] <- result
    elapsed <- as.numeric(difftime(clock(), last, units = "secs"))
    if (length(pending) &&
        (length(pending) >= checkpoint_n || elapsed >= checkpoint_seconds)) {
      checkpoint(pending)
      pending <- list()
      last <- clock()
    }
  }
  if (length(pending)) checkpoint(pending)
  invisible(NULL)
}

# Run `prepare()` for a group of units in copies of this session. The files
# they save are listed once, here, when all have ended.
pd_prepare_group <- function(units, prepare, workers) {
  stamp::st_batch_start(.PD_SURVEY_STORES)
  entries <- list()
  on.exit(stamp::st_batch_finish(entries), add = TRUE)

  prepared <- suppressWarnings(parallel::mclapply(
    units,
    pd_prepare_one,
    prepare = prepare,
    mc.cores = workers,
    mc.preschedule = FALSE
  ))
  # A process that was killed leaves no list behind.
  prepared <- lapply(prepared, function(one) if (is.list(one)) one)

  entries <- unlist(lapply(prepared, `[[`, "entries"), recursive = FALSE)
  for (one in prepared) {
    pd_log_replay(one$log)
  }

  return(prepared)
}

# In a copy of the session: one unit's result, with what the main session has
# to add to the lists of files and to the log.
pd_prepare_one <- function(unit, prepare) {
  log_rows <- pd_log_count()
  started_at <- Sys.time()
  value <- tryCatch(
    list(result = prepare(unit)),
    error = function(cnd) {
      cnd$trace <- NULL
      list(error = cnd)
    }
  )
  value$started_at <- started_at
  value$entries <- stamp::st_batch_take()
  value$log <- pd_log_since(log_rows)

  return(value)
}

# Result of one prepared unit. An error in it stops the run here, in the main
# session, as it does with one worker.
pd_prepared_result <- function(prepared, unit) {
  if (!is.null(prepared$error)) {
    rlang::cnd_signal(prepared$error)
  }
  result <- prepared$result
  if (is.null(result)) {
    result <- list(
      success = FALSE,
      condition = new_stage_condition_record(
        severity = "error",
        code = "pipdata_worker_ended",
        message = "The process working on this survey ended without a result.",
        stage = unit$stage[[1L]],
        entity_id = unit$entity_id[[1L]],
        survey_id = unit$survey_id[[1L]],
        pip_id = unit$pip_id[[1L]],
        operation = "worker",
        recoverable = TRUE
      )
    )
  }
  attr(result, "started_at") <- prepared$started_at

  return(result)
}
