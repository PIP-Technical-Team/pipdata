# Several surveys at the same time: copies of the session calculate and save,
# the main session records.

# A store name can be used once per session, so the tests share these stores
# and each one uses its own survey names.
stores_root <- withr::local_tempdir(.local_envir = testthat::teardown_env())
old_stamp_opts <- stamp::st_opts_get()
withr::defer(
  suppressMessages(do.call(stamp::st_opts, old_stamp_opts)),
  envir = testthat::teardown_env()
)
for (alias in .PD_SURVEY_STORES) {
  stamp::st_init(fs::path(stores_root, alias), alias = alias, verbose = FALSE)
}

parallel_units <- function(ids) {
  lapply(ids, function(id) {
    data.table::data.table(
      stage = "metadata", entity_id = id, survey_id = id, pip_id = id,
      action = "refresh_metadata"
    )
  })
}

test_that("copies save the files and the main session lists them all", {
  skip_on_os("windows")
  pipfun::log_init("pipdata_log", overwrite = TRUE)
  ids <- sprintf("S%d", 1:5)
  main <- Sys.getpid()
  checkpoints <- list()
  listed <- integer()

  pd_run_checkpoint_batches(
    parallel_units(ids),
    prepare = function(unit) {
      pd_log_clean_save(unit$pip_id, "pip_meta", "v")
      receipt <- pd_save_receipt(
        data.table::data.table(x = unit$pip_id), unit$pip_id, "pip_meta"
      )
      c(list(id = unit$pip_id, pid = Sys.getpid()), receipt)
    },
    worker = function(unit, result) result,
    checkpoint = function(results) {
      checkpoints[[length(checkpoints) + 1L]] <<- results
      listed <<- c(listed, nrow(stamp::st_catalog_query("pip_meta")))
    },
    checkpoint_n = 3L,
    workers = 2L
  )

  results <- unlist(checkpoints, recursive = FALSE)
  expect_identical(lengths(checkpoints), c(3L, 2L))
  expect_identical(vapply(results, `[[`, "", "id"), ids)
  expect_false(main %in% vapply(results, `[[`, 1L, "pid"))
  # Every file is in the store's list before its checkpoint.
  expect_identical(listed, c(3L, 5L))
  expect_no_error(pd_revalidate_receipts(
    data.table::rbindlist(results, fill = TRUE)
  ))
  # The log rows of the copies are in the log of the main session.
  expect_identical(nrow(pipfun::log_get("pipdata_log")), 5L)
})

test_that("a copy that dies is a failure of its survey only", {
  skip_on_os("windows")
  seen <- list()

  pd_run_checkpoint_batches(
    parallel_units(c("S1", "S2", "S3")),
    prepare = function(unit) {
      if (unit$pip_id == "S2") {
        tools::pskill(Sys.getpid(), tools::SIGKILL)
      }
      list(success = TRUE, id = unit$pip_id)
    },
    worker = function(unit, result) {
      seen[[unit$pip_id]] <<- result
      result
    },
    checkpoint = function(results) NULL,
    workers = 2L
  )

  expect_true(seen$S1$success)
  expect_true(seen$S3$success)
  expect_false(seen$S2$success)
  expect_identical(seen$S2$condition$code, "pipdata_worker_ended")
  expect_identical(seen$S2$condition$pip_id, "S2")
})

test_that("a failure of the run in a copy stops the run", {
  skip_on_os("windows")

  expect_error(
    pd_run_checkpoint_batches(
      parallel_units(c("S1", "S2")),
      prepare = function(unit) {
        rlang::abort("lock lost", class = "pipdata_manifest_lease_lost")
      },
      worker = function(unit, result) result,
      checkpoint = function(results) NULL,
      workers = 2L
    ),
    class = "pipdata_manifest_lease_lost"
  )
  # The batch is closed: the next save is listed at once.
  listed <- nrow(stamp::st_catalog_query("pip_meta"))
  pd_save_receipt(data.table::data.table(x = 1), "S9", "pip_meta")
  expect_identical(nrow(stamp::st_catalog_query("pip_meta")), listed + 1L)
})

test_that("Windows and an unset option mean one survey at a time", {
  withr::local_options(pipdata.workers = NULL)
  expect_identical(pd_workers(), 1L)
  withr::local_options(pipdata.workers = 0L)
  expect_identical(pd_workers(), 1L)
})

test_that("pd_lapply keeps the order, lists the files and shows a dead copy", {
  skip_on_os("windows")
  before <- nrow(stamp::st_catalog_query("pip_tm"))

  results <- pd_lapply(
    1:5,
    function(i) {
      if (i == 4L) {
        tools::pskill(Sys.getpid(), tools::SIGKILL)
      }
      pd_save_receipt(data.table::data.table(x = i), sprintf("T%d", i), "pip_tm")
      i
    },
    stores = "pip_tm",
    workers = 2L,
    every = 2L
  )

  expect_identical(results, list(1L, 2L, 3L, NULL, 5L))
  expect_identical(nrow(stamp::st_catalog_query("pip_tm")), before + 4L)
  # With one worker it is lapply().
  expect_identical(
    pd_lapply(1:2, function(i) Sys.getpid(), stores = "pip_tm", workers = 1L),
    list(Sys.getpid(), Sys.getpid())
  )
})

test_that("the surveys of a group that failed are taken out in one write", {
  for (workers in c(1L, 2L)) {
    if (workers > 1L) {
      skip_on_os("windows")
    }
    failed <- list()
    saved <- list()
    pd_run_checkpoint_batches(
      as.list(1:7),
      worker = function(unit, result) result,
      prepare = function(unit) list(success = unit %% 3L != 0L, unit = unit),
      checkpoint = function(results) {
        saved[[length(saved) + 1L]] <<- vapply(results, `[[`, 1L, "unit")
      },
      checkpoint_n = 4L,
      checkpoint_seconds = Inf,
      workers = workers,
      record_failures = function(units) {
        failed[[length(failed) + 1L]] <<- unlist(units)
      }
    )
    expect_identical(failed, list(3L, 6L))
    expect_identical(saved, list(c(1L, 2L, 4L), c(5L, 7L)))
  }
})

test_that("several failed actions leave the shared lists together", {
  ids <- c("AAA_2000_X_INC_GPWG", "BBB_2000_X_INC_GPWG", "CCC_2000_X_INC_GPWG")
  master <- data.table::data.table(
    pip_id = ids, survey_id = sub("_GPWG", "", ids),
    version_id_deflated = c("a", "b", "c"),
    content_hash_deflated = c("ha", "hb", "hc"), deflated = TRUE
  )
  action <- data.table::data.table(
    stage = "deflate", entity_id = ids[1:2], pip_id = ids[1:2],
    survey_id = sub("_GPWG", "", ids[1:2])
  )
  writes <- character()
  writer <- function(name) function(candidate, lease) {
    writes <<- c(writes, name)
    list(success = TRUE, version_id = "v1")
  }
  testthat::local_mocked_bindings(
    pd_assert_write_allowed = function(...) invisible(NULL),
    pd_advance_execution_state = function(execution, ...) execution,
    .package = "pipdata"
  )
  out <- pd_persist_failed_invalidation(
    list(lease = list()), master, action, writer("release"), writer("master")
  )
  expect_identical(writes, c("release", "master"))
  expect_identical(out$candidate$version_id_deflated, c(NA, NA, "c"))
  expect_identical(out$candidate$deflated, c(FALSE, FALSE, TRUE))
})
