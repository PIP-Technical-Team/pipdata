test_that("installation backs up the original and checks the staged file", {
  root <- withr::local_tempdir()
  source <- file.path(root, "survey.parquet")
  candidate <- file.path(root, "candidate.parquet")
  backup <- file.path(root, "backup", "survey.parquet")
  dir.create(dirname(backup))
  writeLines("original", source)
  writeLines("corrected", candidate)
  hash <- unname(tools::md5sum(source))
  .install_migrated_file(source, candidate, backup, hash)
  expect_identical(readLines(source), "corrected")
  expect_identical(readLines(backup), "original")
})

test_that("installation refuses a changed source and preserves the backup", {
  root <- withr::local_tempdir()
  source <- file.path(root, "survey.parquet")
  candidate <- file.path(root, "candidate.parquet")
  backup <- file.path(root, "backup.parquet")
  writeLines("original", source)
  writeLines("corrected", candidate)
  hash <- unname(tools::md5sum(source))
  writeLines("changed", source)
  expect_error(.install_migrated_file(source, candidate, backup, hash), "changed")
  expect_identical(readLines(source), "changed")
  expect_false(file.exists(backup))
})

test_that("failed installation restores the original", {
  root <- withr::local_tempdir()
  source <- file.path(root, "survey.parquet")
  candidate <- file.path(root, "candidate.parquet")
  backup <- file.path(root, "backup.parquet")
  writeLines("original", source)
  writeLines("corrected", candidate)
  calls <- 0L
  local_mocked_bindings(
    .migration_rename = function(from, to) {
      calls <<- calls + 1L
      if (calls == 2L) return(FALSE)
      file.rename(from, to)
    }, .package = "pipdata"
  )
  expect_error(.install_migrated_file(source, candidate, backup,
                                     unname(tools::md5sum(source))), "restored")
  expect_identical(readLines(source), "original")
  expect_identical(readLines(backup), "original")
})

test_that("failed restoration retains the recoverable original and backup", {
  root <- withr::local_tempdir()
  source <- file.path(root, "survey.parquet")
  candidate <- file.path(root, "candidate.parquet")
  backup <- file.path(root, "backup.parquet")
  writeLines("original", source)
  writeLines("corrected", candidate)
  calls <- 0L
  local_mocked_bindings(
    .migration_rename = function(from, to) {
      calls <<- calls + 1L
      if (calls > 1L) return(FALSE)
      file.rename(from, to)
    }, .package = "pipdata"
  )
  expect_error(.install_migrated_file(source, candidate, backup,
                                     unname(tools::md5sum(source))),
               "restoration failed")
  expect_identical(readLines(backup), "original")
  expect_length(list.files(root, pattern = "^\\.pipdata-original-", all.files = TRUE), 1L)
})

test_that("installation refuses a mismatching existing backup", {
  root <- withr::local_tempdir()
  source <- file.path(root, "survey.parquet")
  candidate <- file.path(root, "candidate.parquet")
  backup <- file.path(root, "backup.parquet")
  writeLines("original", source)
  writeLines("corrected", candidate)
  writeLines("unrelated", backup)
  expect_error(.install_migrated_file(source, candidate, backup,
                                     unname(tools::md5sum(source))), "backup")
  expect_identical(readLines(source), "original")
  expect_identical(readLines(backup), "unrelated")
})

test_that("backup copy failure leaves the source intact", {
  root <- withr::local_tempdir()
  source <- file.path(root, "survey.parquet")
  candidate <- file.path(root, "candidate.parquet")
  backup <- file.path(root, "backup.parquet")
  writeLines("original", source)
  writeLines("corrected", candidate)
  local_mocked_bindings(.migration_copy = function(...) FALSE, .package = "pipdata")
  expect_error(.install_migrated_file(source, candidate, backup,
                                     unname(tools::md5sum(source))), "backup")
  expect_identical(readLines(source), "original")
})

test_that("installation can resume with a verified existing backup", {
  root <- withr::local_tempdir()
  source <- file.path(root, "survey.parquet")
  candidate <- file.path(root, "candidate.parquet")
  backup <- file.path(root, "backup.parquet")
  writeLines("original", source)
  writeLines("corrected", candidate)
  file.copy(source, backup)
  .install_migrated_file(source, candidate, backup, unname(tools::md5sum(source)))
  expect_identical(readLines(source), "corrected")
  expect_identical(readLines(backup), "original")
})
