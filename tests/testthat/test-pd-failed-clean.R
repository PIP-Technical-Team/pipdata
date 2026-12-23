test_that("a failed replacement clears both lists, even after interruption", {
  root <- withr::local_tempdir()
  stores <- paste0(c("release", "master", "data"), basename(root))
  for (store in stores) {
    stamp::st_init(file.path(root, store), alias = store, verbose = FALSE)
  }
  lease <- pd_lease_acquire(list(scope_id = "failed"), root, run_id = "retry")
  withr::defer(pd_lease_release(lease))
  release <- pd_inventory_writer(stores[1], "pip_release_inventory")
  master <- pd_inventory_writer(stores[2], "pip_master_inventory")
  read_list <- function(i, version = 0) {
    id <- c("pip_release_inventory", "pip_master_inventory")[i]
    pipload::pip_read(id, version = version, alias = stores[i], verbose = FALSE)
  }

  # The new file expects income only. Consumption from the old file must
  # also disappear, while another module, year, acronym and country stay.
  ids <- c(
    "AAA_2020_X_INC_GPWG", "AAA_2020_X_CON_GPWG", "AAA_2020_X_INC_ALL",
    "AAA_2021_X_INC_GPWG", "AAA_2020_Y_INC_GPWG", "BBB_2020_X_INC_GPWG"
  )
  saved <- pd_save_receipt(1L, ids[1], stores[3])
  old <- data.table::data.table(
    pip_id = ids, survey_id = sub("_(INC|CON)_", "_V01_M_V01_A_GMD_", ids),
    version_id_data = saved$version_id, content_hash_data = saved$content_hash,
    version_id_metadata = "m", content_hash_metadata = "hm",
    version_id_deflated = "d", content_hash_deflated = "hd", deflated = TRUE,
    latest_release_version_id = NA_character_
  )
  old_release <- release(old, lease)
  old[, latest_release_version_id := old_release$version_id]
  old_master <- master(old, lease)
  expect_true(old_release$success && old_master$success)
  failed <- data.table::data.table(
    stage = "clean", survey_id = "AAA_2020_X_V02_M_V03_A_GMD_GPWG",
    expected_pip_ids = list(ids[1])
  )
  retry <- function(writer) {
    pd_persist_failed_invalidation(
      list(lease = lease, snapshot = list(catalogs = list())),
      read_list(2), failed, release, writer
    )
  }
  fields <- grep("^(version_id|content_hash)_", names(old), value = TRUE)
  check_list <- function(x) {
    expect_true(all(is.na(x[1:2, ..fields])))
    expect_identical(x$deflated, c(FALSE, FALSE, rep(TRUE, 4)))
    keep <- setdiff(names(old), "latest_release_version_id")
    expect_equal(x[3:6, ..keep], old[3:6, ..keep])
  }

  expect_error(retry(function(...) stop("interrupted")), "interrupted")
  check_list(read_list(1))
  expect_equal(read_list(2), old)
  completed <- retry(master)
  check_list(read_list(1))
  check_list(read_list(2))
  expect_identical(
    unique(read_list(2)$latest_release_version_id),
    completed$release_receipt$version_id
  )

  # A new run still sees the saved file but cannot reuse it.
  next_run <- retry(master)
  expect_null(next_run$release_receipt)
  expect_null(next_run$master_receipt)
  previous <- old[1:2, .(
    pip_id, version_id = version_id_data, content_hash = content_hash_data
  )]
  expect_false(pd_clean_current_receipts(
    previous, next_run$candidate, old$survey_id[1], ids[1:2]
  ))
  expect_equal(read_list(2, old_master$version_id), old)
  expect_identical(
    pipload::pip_read(
      ids[1], version = saved$version_id, alias = stores[3], verbose = FALSE
    ),
    1L
  )
})
