test_that("only a complete build can register an unused TEST name", {
  root <- upstream_phase1_preflight()
  store <- as.character(fs::path_real(withr::local_tempdir(tmpdir = root)))
  output <- as.character(fs::path(fs::dir_create(fs::path(store, "calculated"))))
  stamp::st_init(store, alias = "default", verbose = FALSE)
  stamp::st_init(output, alias = "release_writer_outputs", verbose = FALSE)
  withr::local_options(list(pipload.test_release_root = store,
                            pipdata.engine_test_root = output,
                            pipdata.engine_test_input_root = store))
  prior <- stamp::st_opts("store_file_hash", .get = TRUE)
  withr::defer(stamp::st_opts(store_file_hash = prior))
  stamp::st_opts(store_file_hash = TRUE)
  name <- "20261206_2017_01_01_TEST"
  node <- list(path = "mean.rds", parents = list(),
    calculation = function(path, parents) list(x = list(mean = 6)),
    helpers = list(), constants = list(), semantic_schema = NULL,
    semantic = list(), format = "rds")
  recipes <- list(context = list(identity = "TEST", release = name, root = output),
                  nodes = list(node))
  outputs <- c(mean = file.path(output, node$path))
  record_file <- file.path(store, "test-releases", name, "members.rds")
  recipes$test_release <- list(inputs = list(), outputs = outputs)
  partial <- recipes
  partial$nodes[[2L]] <- node
  partial$nodes[[2L]]$path <- "unlisted.rds"
  expect_error(pipdata::pd_run_pipeline(recipes = partial, verbose = FALSE),
               "name every output")
  failed <- recipes
  failed$context$release <- "20261207_2017_01_01_TEST"
  failed$nodes[[1L]]$path <- "failed.rds"
  failed$nodes[[1L]]$calculation <- function(path, parents) list(x = 1L / "bad")
  failed$test_release$outputs <- c(mean = file.path(output, "failed.rds"))
  feedback <- pipdata::pd_run_pipeline(recipes = failed, verbose = FALSE)
  expect_identical(feedback$status, "failed")
  expect_null(attr(feedback, "test_release", exact = TRUE))
  expect_false(dir.exists(file.path(store, "test-releases", failed$context$release)))
  expect_false(file.exists(record_file))

  result <- pipdata::pd_run_pipeline(recipes = recipes, verbose = FALSE)
  record <- attr(result, "test_release", exact = TRUE)
  expect_false(is.null(record))
  expect_identical(record, readRDS(record_file))
  expect_identical(record$members$mean, list(path = "calculated/mean.rds",
    version_id = result$version_id[[1L]], parents = character(),
    file_hash = stamp::st_read_sidecar("mean.rds", alias = "release_writer_outputs",
                                       version_id = result$version_id[[1L]])$file_hash))
  frozen <- test_release_snapshot(store)
  expect_identical(pipload::pip_read_test_release(name)$values$mean, list(mean = 6))
  expect_identical(test_release_snapshot(store), frozen)
  expect_error(pipdata::pd_run_pipeline(recipes = recipes, verbose = FALSE),
               "already exists")
  expect_identical(readRDS(record_file), record)
  expect_identical(test_release_snapshot(store), frozen)
})

test_that("fresh readers use only the named release in an independent TEST copy", {
  scratch <- upstream_phase1_preflight()
  first <- "20261206_2017_01_01_TEST"
  later <- "20261207_2017_01_01_TEST"
  a <- test_release_build(first)
  original <- test_release_snapshot(a$root)
  both <- tempfile("named-both-", tmpdir = scratch)
  fs::dir_copy(a$root, both)
  b <- test_release_build(later, registry = both, welfare_scale = 2)
  stamp::st_init(both, alias = "release_decoy_copy", verbose = FALSE)
  pin <- a$record$members$mean
  decoy <- pipload::pip_write(b$expected_values$mean, pin$path, format = "rds",
                              alias = "release_decoy_copy", verbose = FALSE)
  expect_false(identical(decoy$version_id, pin$version_id))
  expect_identical(stamp::st_latest(pin$path, alias = "release_decoy_copy"),
                   decoy$version_id)
  expect_identical(stamp::st_load_version(pin$path, decoy$version_id,
    alias = "release_decoy_copy", verbose = FALSE), list(mean = 12))

  observed <- new.env(parent = emptyenv())
  observed$calls <- integer()
  frozen <- test_release_snapshot(both)
  read_a <- test_release_read_child(both, first, scratch, observed)
  expect_identical(test_release_snapshot(both), frozen)
  read_b <- test_release_read_child(both, later, scratch, observed)
  expect_identical(test_release_snapshot(both), frozen)
  expect_identical(read_a[names(a$record)], a$record)
  expect_identical(read_b[names(b$record)], b$record)
  test_release_expect_parents(read_a, a$expected_parents)
  test_release_expect_parents(read_b, b$expected_parents)
  expect_equal(read_a$values, a$expected_values)
  expect_equal(read_b$values, b$expected_values)
  expect_identical(read_a$values$mean, list(mean = 6))
  expect_identical(read_b$values$mean, list(mean = 12))
  expect_equal(read_a$values$adjusted$welfare_2017, c(2, 8))
  expect_equal(read_b$values$adjusted$welfare_2017, c(4, 16))
  expect_false(identical(a$record$members$dlw$version_id,
                         b$record$members$dlw$version_id))
  absent <- test_release_read_child(both, "20261208_2017_01_01_TEST", scratch, observed)
  expect_match(absent$error, "20261208_2017_01_01_TEST", fixed = TRUE)
  expect_identical(test_release_snapshot(both), frozen)

  damage <- tempfile("named-damage-", tmpdir = scratch)
  fs::dir_copy(both, damage)
  stamp::st_init(damage, alias = "release_damage_copy", verbose = FALSE)
  victim <- file.path(damage, pin$path, "versions", pin$version_id, "artifact")
  expect_true(file.exists(victim))
  expect_true(file.remove(victim))
  expect_identical(stamp::st_load_version(pin$path, decoy$version_id,
    alias = "release_damage_copy", verbose = FALSE), list(mean = 12))
  damaged <- test_release_snapshot(damage)
  missing <- test_release_read_child(damage, first, scratch, observed)
  expect_match(missing$error, "mean", fixed = TRUE)
  expect_match(missing$error, pin$version_id, fixed = TRUE)
  expect_identical(test_release_snapshot(damage), damaged)
  expect_identical(test_release_read_child(damage, later, scratch, observed), read_b)
  expect_identical(test_release_snapshot(damage), damaged)
  expect_identical(test_release_snapshot(both), frozen)
  expect_identical(test_release_snapshot(a$root), original)
  expect_identical(observed$calls, rep(0L, 5L))

  output <- getOption("pipdata.test_release_evidence")
  if (!is.null(output)) {
    output <- pd_engine_path(output, scratch)
    saveRDS(list(names = c(first, later), means = c(6, 12),
      members = lapply(list(a$record, b$record), `[[`, "members"),
      reader_calls = observed$calls, removed_version = pin$version_id,
      newer_version = decoy$version_id), output)
  }
})

test_that("Phase 4: changing one DLW source rebuilds only its survey", {
  skip_if(Sys.getenv("PIPDATA_TWO_SURVEY_CHILD") != "1",
          "Requires the confined two-survey runner")
  scratch <- upstream_phase1_preflight()
  isolation <- upstream_acceptance_fixture(phase1 = TRUE, strict_paths = TRUE)
  withr::local_options(list(pipload.test_release_root = isolation$stores))
  aux <- upstream_phase1_aux(second_acronym = "SYNPAIR", second_cpi = 2)
  dlw <- upstream_phase1_dlw(second_welfare_scale = 2)
  transport <- dlw$transport
  surveys <- dlw$ids
  products <- c("ZXA_2012_SYNPHASE_INC_GPWG", "ZXA_2013_SYNPAIR_INC_GPWG")
  releases <- c("20261207_2017_01_01_TEST", "20261208_2017_01_01_TEST")
  root <- as.character(fs::path_real(stamp::st_alias_get("pip_deflated")$root))
  outputs <- lapply(products, function(product) {
    paths <- file.path(root, paste0(product, c(".rds", "-mean.rds")))
    if (.Platform$OS.type == "windows") paths <- tolower(paths)
    return(stats::setNames(paths, c("adjusted", "mean")))
  })
  context <- pd_dependency_context(release = isolation$release, identity = "TEST",
    main_dir = isolation$stores, namespace = isolation$scope)
  events <- test_release_observer()
  submit_upstream <- function(bootstrap) {
    expected_work <- if (bootstrap) 2L else 1L
    acquired <- pipdata::pipdata_get_gmd(verbose = FALSE)
    expect_identical(acquired$outcome, "success")
    expect_equal(acquired$summary$n_total, expected_work)
    validation <- pipdata::pipdata_validate_gmd(verbose = FALSE)
    expect_equal(validation$summary$n_total, expected_work)
    validated <- validation$inventory
    expect_setequal(validated$survey_id, surveys)
    expect_identical(validated$status, rep("valid", 2L))
    cleaned <- pipdata::pd_process_data(inv = validated, bootstrap = bootstrap,
                                        verbose = FALSE)
    expect_setequal(cleaned$pip_id, products)
    return(pd_manifest_read(context, allow_absent = FALSE))
  }
  capture_counts <- function() {
    result <- vapply(seq_along(surveys), function(i) {
      test_release_counts(events, surveys[[i]], products[[i]], outputs[[i]])
    }, c(clean = 0L, metadata = 0L, adjusted = 0L, mean = 0L))
    colnames(result) <- products
    expect_identical(sum(result),
      length(events$clean) + length(events$metadata) + length(events$recipes))
    return(result)
  }

  manifest <- submit_upstream(bootstrap = TRUE)
  records <- lapply(seq_along(surveys), function(i) {
    inputs <- test_release_survey_inputs(transport, aux, manifest,
                                          surveys[[i]], products[[i]])
    result <- upstream_phase1_adjust(isolation, products[[i]], surveys[[i]], aux,
      include_mean = TRUE, release = releases[[i]],
      test_release = list(inputs = inputs, outputs = outputs[[i]]))$result
    expect_identical(result$status, rep("built", 2L))
    record <- attr(result, "test_release", exact = TRUE)
    expected_pins <- c(vapply(inputs, `[[`, "", "version_id"),
      stats::setNames(result$version_id[match(outputs[[i]], result$path)],
                      names(outputs[[i]])))
    expect_identical(vapply(record$members, `[[`, "", "version_id"), expected_pins)
    parents <- lapply(inputs, function(x) x$parents %||% character())
    parents$adjusted <- c("clean", "metadata", "pfw")
    parents$mean <- "adjusted"
    test_release_expect_parents(record, parents)
    values <- lapply(inputs, function(x) {
      stamp::st_load_version(x$path, x$version_id, alias = x$alias, verbose = FALSE)
    })
    for (id in names(outputs[[i]])) {
      values[[id]] <- stamp::st_load_version(outputs[[i]][[id]], expected_pins[[id]],
        alias = "pip_deflated", verbose = FALSE)
    }
    return(list(record = record, values = values))
  })
  baseline_counts <- capture_counts()
  expect_identical(unname(baseline_counts), matrix(1L, nrow = 4L, ncol = 2L))
  expect_setequal(transport$requests, paste0(surveys, ".dta"))
  expect_length(transport$requests, 2L)

  readers <- new.env(parent = emptyenv())
  readers$calls <- integer()
  baseline <- lapply(seq_along(releases), function(i) {
    snapshot <- test_release_snapshot(isolation$stores)
    read <- test_release_read_child(isolation$stores, releases[[i]], scratch, readers)
    expect_identical(read[names(records[[i]]$record)], records[[i]]$record)
    expect_equal(read$values, records[[i]]$values, tolerance = 0)
    expect_identical(test_release_snapshot(isolation$stores), snapshot)
    return(read)
  })
  # Annual welfare / 365 / CPI (4, 2) / PPP 2; weights (1, 2).
  # A starts at (2 + 2 * 8) / 3 = 6; B starts at (8 + 2 * 32) / 3 = 24.
  expect_equal(baseline[[1L]]$values$adjusted$welfare_2017, c(2, 8), tolerance = 0)
  expect_equal(baseline[[2L]]$values$adjusted$welfare_2017, c(8, 32), tolerance = 0)
  expect_identical(lapply(baseline, function(x) x$values$mean$mean), list(6, 24))
  baseline_values <- lapply(baseline, function(x) {
    list(welfare = x$values$adjusted$welfare_2017,
         weight = x$values$adjusted$weight, mean = x$values$mean$mean)
  })
  expected_counts <- cbind(c(1L, 1L, 1L, 1L), c(0L, 0L, 0L, 0L))
  expected_welfare <- list(c(3, 12), c(8, 32))
  expected_means <- c(9, 24)
  control_paths <- vapply(records[[2L]]$record$members[c("dlw", "clean", "metadata",
    "adjusted", "mean")], function(x) file.path(isolation$stores, x$path), "")
  release_paths <- file.path(isolation$stores, "test-releases", releases)
  original_versions <- vapply(records[[1L]]$record$members, function(x) {
    file.path(isolation$stores, x$path, "versions", x$version_id)
  }, "")
  preserved_paths <- c(control_paths, release_paths, original_versions)
  preserved <- lapply(preserved_paths, test_release_snapshot)

  # Change only the first download's welfare fields and its catalog checksum.
  changed <- data.table::copy(transport$raw[[1L]])
  changed[, `:=`(welfare = c(8760, 35040), welfshprosperity = c(8760, 35040))]
  transport$raw[[1L]] <- changed
  transport$catalog[FileName == paste0(surveys[[1L]], ".dta"), Checksum := "phase4-a-edit"]
  old_raw <- lapply(transport$pins[surveys], `[[`, "version_id")
  transport$requests <- character()
  events$clean <- events$metadata <- events$recipes <- character()
  events$plans <- list()
  manifest <- submit_upstream(bootstrap = FALSE)
  new_raw <- lapply(transport$pins[surveys], `[[`, "version_id")
  expect_identical(transport$requests, paste0(surveys[[1L]], ".dta"))
  expect_false(identical(new_raw[[1L]], old_raw[[1L]]))
  expect_identical(new_raw[[2L]], old_raw[[2L]])
  nodes <- lapply(seq_along(surveys), function(i) {
    upstream_phase1_adjust(isolation, products[[i]], surveys[[i]], aux,
      include_mean = TRUE, prepare_only = TRUE)
  })
  withr::local_options(list(pipdata.engine_test_root = root,
    pipdata.engine_test_input_root = as.character(fs::path_real(isolation$stores))))
  result <- pipdata::pd_run_pipeline(recipes = list(
    context = list(root = root, release = releases[[1L]], identity = "TEST"),
    nodes = unlist(nodes, recursive = FALSE)), verbose = FALSE)
  expect_length(events$plans, 1L)
  expect_identical(sort(events$plans[[1L]]), sort(unlist(outputs, use.names = FALSE)))
  replay <- lapply(outputs, function(paths) {
    result[match(paths, result$path), ]
  })
  expect_identical(replay[[1L]]$status, rep("built", 2L))
  expect_identical(replay[[2L]]$status, rep("skipped", 2L))
  observed_counts <- capture_counts()
  expect_identical(unname(observed_counts), expected_counts)
  expect_identical(lapply(preserved_paths, test_release_snapshot), preserved)

  pins <- vector("list", length(surveys))
  observed <- vector("list", length(surveys))
  for (i in seq_along(surveys)) {
    inputs <- test_release_survey_inputs(transport, aux, manifest,
                                          surveys[[i]], products[[i]])
    result <- replay[[i]]
    pins[[i]] <- c(vapply(inputs, `[[`, "", "version_id"),
      stats::setNames(result$version_id[match(outputs[[i]], result$path)],
                      names(outputs[[i]])))
    old <- vapply(records[[i]]$record$members[names(pins[[i]])], `[[`, "", "version_id")
    # The metadata refresh is counted, but its saved values do not change.
    expected_changes <- if (i == 1L) c("dlw", "clean", "adjusted", "mean") else character()
    expect_setequal(names(old)[old != pins[[i]]], expected_changes)
    actual <- if (i == 2L) lapply(inputs, function(x) {
      stamp::st_load_version(x$path, x$version_id, alias = x$alias, verbose = FALSE)
    }) else list()
    actual$adjusted <- stamp::st_load_version(outputs[[i]][["adjusted"]],
      pins[[i]][["adjusted"]], alias = "pip_deflated", verbose = FALSE)
    actual$mean <- stamp::st_load_version(outputs[[i]][["mean"]],
      pins[[i]][["mean"]], alias = "pip_deflated", verbose = FALSE)
    expect_equal(actual$adjusted$welfare_2017, expected_welfare[[i]], tolerance = 0)
    expect_equal(actual$adjusted$weight, c(1, 2), tolerance = 0)
    expect_identical(actual$mean$mean, expected_means[[i]])
    observed[[i]] <- list(welfare = actual$adjusted$welfare_2017,
                          weight = actual$adjusted$weight, mean = actual$mean$mean)
    if (i == 2L) expect_equal(actual, baseline[[i]]$values[names(actual)], tolerance = 0)
    snapshot <- test_release_snapshot(isolation$stores)
    reopened <- test_release_read_child(isolation$stores, releases[[i]], scratch, readers)
    expect_equal(reopened, baseline[[i]], tolerance = 0)
    expect_identical(test_release_snapshot(isolation$stores), snapshot)
  }
  expect_identical(readers$calls, integer(4L))
  evidence <- getOption("pipdata.test_release_evidence")
  if (!is.null(evidence)) {
    path <- pd_engine_path("two-survey-evidence.rds", scratch)
    saveRDS(list(releases = releases,
      before = lapply(records, function(x) x$record$members),
      baseline_values = stats::setNames(baseline_values, products),
      after_pins = pins, baseline_calls = baseline_counts,
      replay_calls = observed_counts, replay_downloads = transport$requests,
      expected = list(welfare = expected_welfare, mean = expected_means),
      observed = stats::setNames(observed, products), reader_calls = readers$calls), path)
  }
})
