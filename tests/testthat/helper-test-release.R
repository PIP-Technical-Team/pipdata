test_release_build <- function(name, registry = NULL, welfare_scale = 1) {
  isolation <- upstream_acceptance_fixture(phase1 = TRUE,
                                           store_parent = registry)
  if (is.null(registry)) registry <- isolation$stores
  registry <- normalizePath(registry, winslash = "/")
  # The catalog alias used on reopen is already initialized before capture.
  stamp::st_init(registry, alias = "test_release_registry", verbose = FALSE)
  withr::local_options(list(pipload.test_release_root = registry))

  aux <- upstream_phase1_aux()
  dlw <- upstream_phase1_dlw(welfare_scale = welfare_scale)
  raw_id <- dlw$ids[[1L]]
  pip_id <- "ZXA_2012_SYNPHASE_INC_GPWG"
  expected_inputs <- c("dlw", "cpi", "ppp", "pfw", "country_list", "pop", "gdp",
                       "pce", "clean", "metadata")
  expect_identical(pipdata::pipdata_get_gmd(verbose = FALSE)$outcome, "success")
  valid <- pipdata::pipdata_validate_gmd(verbose = FALSE)
  expect_identical(valid$inventory$status, "valid")
  clean <- pipdata::pd_process_data(inv = valid$inventory, bootstrap = TRUE,
                                    verbose = FALSE)
  expect_identical(clean$pip_id, pip_id)
  root <- as.character(fs::path_real(stamp::st_alias_get("pip_deflated")$root))
  outputs <- stats::setNames(file.path(root, paste0(pip_id, c(".rds", "-mean.rds"))),
                              c("adjusted", "mean"))
  if (.Platform$OS.type == "windows") outputs[] <- tolower(outputs)
  context <- pd_dependency_context(release = isolation$release, identity = "TEST",
    main_dir = isolation$stores, namespace = isolation$scope)
  manifest <- pd_manifest_read(context, allow_absent = FALSE)
  inputs <- c(list(dlw = dlw$transport$pins[[raw_id]]), aux, list(
    clean = pd_committed_output_receipt(manifest, "clean", raw_id, pip_id),
    metadata = pd_committed_output_receipt(manifest, "metadata", pip_id, pip_id)
  ))
  inputs <- lapply(names(inputs) |> stats::setNames(names(inputs)), function(id) {
    list(path = inputs[[id]]$path, version_id = inputs[[id]]$version_id,
         alias = switch(id, dlw = "dlw", clean = "pip", metadata = "pip_meta", "aux"))
  })
  rows <- manifest$inputs
  expected_parents <- stats::setNames(rep(list(character()), length(expected_inputs)),
                                      expected_inputs)
  expected_parents$clean <- c("dlw", "pfw")
  expected_parents$metadata <- c("cpi", "gdp", "pce", "pop", "ppp", "clean")
  expected_parents$adjusted <- c("clean", "metadata", "pfw")
  expected_parents$mean <- "adjusted"
  for (stage_name in c("clean", "metadata")) {
    source <- rows[rows$stage == stage_name & rows$name != "canonical", ]
    ids <- sub("^aux_", "", source$name)
    ids[ids == "clean_data"] <- "clean"
    expect_setequal(ids, expected_parents[[stage_name]])
    expect_identical(unname(vapply(inputs[ids], `[[`, "", "version_id")),
                     source$version_id)
    inputs[[stage_name]]$parents <- ids
  }
  expect_setequal(names(inputs), expected_inputs)
  expected_values <- lapply(inputs, function(x) {
    stamp::st_load_version(x$path, x$version_id, alias = x$alias, verbose = FALSE)
  })
  calculation <- upstream_phase1_adjust(isolation, pip_id, raw_id, aux,
    include_mean = TRUE, release = name,
    test_release = list(inputs = inputs, outputs = outputs))
  result <- calculation$result
  expect_identical(result$status, rep("built", 2L), info = format(result))
  for (id in names(outputs)) {
    pin <- result$version_id[[match(outputs[[id]], result$path)]]
    expected_values[[id]] <- stamp::st_load_version(outputs[[id]], pin,
      alias = "pip_deflated", verbose = FALSE)
  }
  record <- attr(result, "test_release", exact = TRUE)
  expect_setequal(names(record$members), c(expected_inputs, "adjusted", "mean"))
  test_release_expect_parents(record, expected_parents)
  expected_pins <- c(vapply(inputs, `[[`, "", "version_id"),
    stats::setNames(result$version_id[match(outputs, result$path)], names(outputs)))
  expect_identical(vapply(record$members[names(expected_pins)], `[[`, "", "version_id"),
                   expected_pins)
  return(list(root = registry, record = record, expected_values = expected_values,
              expected_parents = expected_parents))
}

test_release_expect_parents <- function(record, expected) {
  expect_setequal(names(record$members), names(expected))
  for (id in names(expected)) {
    expect_identical(sort(record$members[[id]]$parents), sort(expected[[id]]), info = id)
  }
}

test_release_observer <- function(env = parent.frame()) {
  events <- new.env(parent = emptyenv())
  events$clean <- events$metadata <- events$recipes <- character()
  events$plans <- list()
  clean <- pd_execute_clean
  refresh <- pd_metadata_refresh
  rebuild <- stamp::st_rebuild
  plan_rebuild <- stamp::st_plan_rebuild
  testthat::local_mocked_bindings(
    pd_execute_clean = function(action, ...) {
      events$clean <- c(events$clean, action$survey_id[[1L]])
      clean(action, ...)
    },
    pd_metadata_refresh = function(metadata, aux_projection, pip_id, ...) {
      events$metadata <- c(events$metadata, pip_id)
      refresh(metadata, aux_projection, pip_id, ...)
    }, .package = "pipdata", .env = env
  )
  testthat::local_mocked_bindings(
    st_plan_rebuild = function(targets, depth = Inf, include_targets = FALSE,
                               mode = c("propagate", "strict"), requests = NULL) {
      events$plans <- c(events$plans, list(targets))
      plan_rebuild(targets, depth = depth, include_targets = include_targets,
                   mode = mode, requests = requests)
    },
    st_rebuild = function(plan, rebuild_fun, ...) {
      rebuild(plan, function(path, parents) {
        events$recipes <- c(events$recipes, path)
        rebuild_fun(path, parents)
      }, ...)
    }, .package = "stamp", .env = env
  )
  return(events)
}

test_release_counts <- function(events, survey, product, outputs) {
  return(c(clean = sum(events$clean == survey),
           metadata = sum(events$metadata == product),
           adjusted = sum(events$recipes == outputs[["adjusted"]]),
           mean = sum(events$recipes == outputs[["mean"]])))
}

test_release_survey_inputs <- function(transport, aux, manifest, survey, product) {
  records <- c(list(dlw = transport$pins[[survey]]), aux, list(
    clean = pd_committed_output_receipt(manifest, "clean", survey, product),
    metadata = pd_committed_output_receipt(manifest, "metadata", product, product)
  ))
  inputs <- lapply(stats::setNames(names(records), names(records)), function(id) {
    list(path = records[[id]]$path, version_id = records[[id]]$version_id,
         alias = switch(id, dlw = "dlw", clean = "pip", metadata = "pip_meta", "aux"))
  })
  expected <- list(clean = c("dlw", "pfw"),
                   metadata = c("cpi", "gdp", "pce", "pop", "ppp", "clean"))
  for (stage_name in names(expected)) {
    entity <- if (stage_name == "clean") survey else product
    rows <- manifest$inputs
    pins <- rows[rows$stage == stage_name & rows$entity_id == entity &
                   rows$name != "canonical", ]
    members <- sub("^aux_", "", pins$name)
    members[members == "clean_data"] <- "clean"
    expect_setequal(members, expected[[stage_name]])
    expect_identical(unname(vapply(inputs[members], `[[`, "", "version_id")),
                     pins$version_id)
    inputs[[stage_name]]$parents <- members
  }
  return(inputs)
}

test_release_snapshot <- function(root) {
  paths <- sort(as.character(fs::dir_ls(root, recurse = TRUE, all = TRUE)))
  info <- file.info(paths)
  hashes <- tools::md5sum(paths[!info$isdir])
  stopifnot(!anyNA(info$isdir), !anyNA(info$mtime), !anyNA(hashes))
  return(list(paths = paths, type = info$isdir, time = info$mtime, hashes = hashes))
}

test_release_read_child <- function(root, name, scratch, observed) {
  destination <- tempfile("named-result-", tmpdir = scratch)
  script <- tempfile("named-reader-", tmpdir = scratch, fileext = ".R")
  writeLines(c(
    "args <- commandArgs(TRUE)",
    "options(pipload.test_release_root = args[[1L]])",
    "counts <- new.env(parent = emptyenv()); counts$n <- 0L",
    "rebuild <- stamp::st_rebuild",
    "scope <- new.env()",
    "testthat::local_mocked_bindings(st_rebuild = function(plan, rebuild_fun, ...) {",
    "  rebuild(plan, function(path, parents) {",
    "    counts$n <- counts$n + 1L",
    "    rebuild_fun(path, parents)",
    "  }, ...)",
    "}, .package = 'stamp', .env = scope)",
    "probe <- tempfile(tmpdir = dirname(args[[3L]]))",
    "stopifnot(dir.create(probe)); probe <- normalizePath(probe, winslash = '/')",
    "stamp::st_init(probe, alias = 'default', verbose = FALSE)",
    "options(pipdata.engine_test_root = probe)",
    "node <- list(path = 'probe.rds', parents = list(), format = 'rds',",
    "  calculation = function(path, parents) list(x = 1L), helpers = list(),",
    "  constants = list(), semantic_schema = NULL, semantic = list())",
    "probe_result <- pipdata::pd_run_pipeline(recipes = list(context = list(",
    "  root = probe, release = 'synthetic-control', identity = 'TEST'),",
    "  nodes = list(node)), verbose = FALSE)",
    "stopifnot(probe_result$status == 'built', counts$n == 1L)",
    "counts$n <- 0L",
    "result <- tryCatch(pipload::pip_read_test_release(args[[2L]]),",
    "  error = function(e) list(error = conditionMessage(e), class = class(e)))",
    "packages <- lapply(c('pipload','pipdata','stamp','pipster'), function(p) list(",
    "  path = getNamespaceInfo(loadNamespace(p), 'path'),",
    "  version = as.character(utils::packageVersion(p))))",
    "saveRDS(list(result = result, calls = counts$n, packages = packages,",
    "  pid = Sys.getpid()), args[[3L]])"
  ), script)
  program <- file.path(R.home("bin"), "Rscript")
  args <- c("--vanilla", script, root, name, destination)
  # The installed child inherits the offline and write limits of the runner.
  output <- system2(program, shQuote(args),
    stdout = TRUE, stderr = TRUE, timeout = 90L)
  if (!is.null(attr(output, "status")) || !file.exists(destination)) {
    rlang::abort(paste(c("Fresh named release reader failed:", output), collapse = "\n"))
  }
  child <- readRDS(destination)
  expect_false(identical(child$pid, Sys.getpid()))
  expect_identical(child$calls, 0L)
  observed$calls <- c(observed$calls, child$calls)
  for (i in seq_along(child$packages)) {
    package <- c("pipload", "pipdata", "stamp", "pipster")[[i]]
    expect_identical(child$packages[[i]]$path,
                     getNamespaceInfo(loadNamespace(package), "path"))
    expect_identical(child$packages[[i]]$version,
                     as.character(utils::packageVersion(package)))
  }
  return(child$result)
}
