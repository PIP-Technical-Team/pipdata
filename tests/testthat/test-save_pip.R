test_that("typed receipt rejects write failures", {
  local_mocked_bindings(
    pip_write = function(...) stop("write failed"), .package = "pipload"
  )
  local_mocked_bindings(st_hash_obj = function(x, method) "h", .package = "stamp")
  receipt <- pd_save_receipt(data.frame(x = 1), "id", "pip")
  expect_false(receipt$success)
  expect_match(receipt$error, "write failed")
})

test_that("typed receipt accepts one exact stamp row", {
  local_mocked_bindings(
    pip_write = function(...) list(path = "artifact.qs2", version_id = "v1",
                                   metadata = list(content_hash = "h")),
    .package = "pipload"
  )
  local_mocked_bindings(
    st_hash_obj = function(x, method) "h",
    st_versions = function(path, alias) data.table::data.table(
      version_id = "v1", content_hash = "h"
    ),
    .package = "stamp"
  )
  receipt <- pd_save_receipt(data.frame(x = 1), "id", "pip")
  expect_true(receipt$success)
  expect_identical(receipt$version_id, "v1")
})

test_that("receipt revalidation rejects ambiguous exact history", {
  receipt <- list(
    alias = "pip", artifact = "p", path = "p.qs2",
    version_id = "v1", content_hash = "h1", success = TRUE
  )
  local_mocked_bindings(
    st_versions = function(path, alias) data.table::data.table(
      version_id = c("v1", "v1"), content_hash = c("h1", "h1")
    ),
    .package = "stamp"
  )
  expect_error(pd_revalidate_receipt(receipt), class = "pipdata_receipt_stale")
})

test_that("typed receipt keeps the reason stamp gives for a failed save", {
  local_mocked_bindings(
    pip_write = function(...) {
      list(
        path = "artifact.qs2", metadata = NULL, version_id = NULL,
        error = "[EACCES] Failed to move: permission denied"
      )
    },
    .package = "pipload"
  )
  local_mocked_bindings(
    st_hash_obj = function(x, method) "h",
    st_versions = function(...) NULL,
    .package = "stamp"
  )

  receipt <- pd_save_receipt(1, "artifact", "pip")

  expect_false(receipt$success)
  expect_identical(
    receipt$error, "[EACCES] Failed to move: permission denied"
  )
})

test_that("failed-save message lists each reason once", {
  expect_identical(
    pd_receipt_failure_message("Not saved.", c("a", NA, "a", "", "b")),
    "Not saved. a b"
  )
  expect_identical(pd_receipt_failure_message("Not saved."), "Not saved.")
})
