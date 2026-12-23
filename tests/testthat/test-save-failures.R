test_that("ordinary and batch copy failures cannot claim an older version", {
  logged <- character()
  local_mocked_bindings(
    log_add = function(event, message, ...) {
      if (event == "error") logged <<- c(logged, message)
    },
    .package = "pipfun"
  )
  for (batch in c(FALSE, TRUE)) {
    root <- withr::local_tempdir()
    store <- basename(root)
    stamp::st_init(root, alias = store, verbose = FALSE)
    first <- pd_save_receipt(1L, "file", store)
    expect_true(first$success)
    skip <- pd_save_receipt(1L, "file", store)
    expect_true(skip$success && skip$skipped)
    expect_identical(skip$version_id, first$version_id)
    expect_true(pd_save_receipt(2L, "file", store)$success)

    if (batch) stamp::st_batch_start(store)
    local({
      # Only the copy into version history fails. The older 1 still exists.
      local_mocked_bindings(
        .st_copy_file = function(...) stop("copy failed"),
        .package = "stamp"
      )
      receipt <- pd_save_receipt(1L, "file", store)
      expect_false(receipt$success)
      expect_false(receipt$skipped)
      expect_true(is.na(receipt$version_id))
      expect_match(receipt$error, "copy failed")
      expect_null(save_pip_data(list(other = 3L), store, FALSE)$other)
    })
    if (batch) stamp::st_batch_finish()
  }
  expect_identical(logged, rep("copy failed", 2L))
})

test_that("a refusal or an unexplained missing version never consults history", {
  reads <- 0L
  local_mocked_bindings(
    pip_write = function(x, ...) {
      switch(x,
        list(path = "x", error = "refused", skipped = TRUE, version_id = "v"),
        list(path = "x"),
        list(path = "x", version_id = ""),
        list(path = "x", version_id = NA_character_)
      )
    },
    .package = "pipload"
  )
  local_mocked_bindings(
    st_versions = function(...) {
      reads <<- reads + 1L
      NULL
    },
    .package = "stamp"
  )
  for (x in 1:4) {
    receipt <- pd_save_receipt(x, "x", "store")
    expect_false(receipt$success)
    expect_false(receipt$skipped)
    expect_true(is.na(receipt$version_id))
    expect_true(nzchar(receipt$error))
  }
  expect_identical(reads, 0L)
})
