repair_manifest <- function() {
  data.frame(pip_id = "AAA_2020_X_INC_ALL", country_code = "AAA",
             year = 2020L, welfare_type = "INC", version = "v01_v02")
}

repair_fixture <- function(root, manifest = repair_manifest()) {
  dir <- file.path(root, "country_code=AAA", "surveyid_year=2020",
                   "welfare_type=INC", "version=v01_v02")
  dir.create(dir, recursive = TRUE)
  path <- file.path(dir, paste0(manifest$pip_id, "-0.parquet"))
  writeBin(charToRaw("fixture"), path)
  path
}

test_that("inventory records exact files, fingerprints and partition references", {
  root <- withr::local_tempdir()
  path <- repair_fixture(root)
  target <- repair_manifest()
  other <- rbind(target, transform(target, pip_id = "different"),
                 transform(target, version = "v02_v01"))
  result <- .arrow_repair_inventory(target, target$pip_id, root,
                                    list(first = target, second = other))
  expect_identical(result$inventory$pip_id, target$pip_id)
  expect_identical(result$inventory$version, target$version)
  expect_identical(result$inventory$path, normalizePath(path, winslash = "/"))
  expect_identical(result$inventory$source_hash, unname(tools::md5sum(path)))
  expect_equal(result$references$release, c("first", "second", "second"))
  expect_equal(result$references$referencing_pip_id,
               c(target$pip_id, target$pip_id, "different"))
  expect_identical(readBin(path, "raw", 100), charToRaw("fixture"))
})

test_that("inventory rejects absent and duplicate requested entries", {
  root <- withr::local_tempdir()
  target <- repair_manifest()
  expect_error(.arrow_repair_inventory(target, "absent", root), "exactly one")
  expect_error(.arrow_repair_inventory(rbind(target, target), target$pip_id,
                                       root), "exactly one")
  expect_error(.arrow_repair_inventory(target, rep(target$pip_id, 2), root),
               "unique")
})

test_that("inventory rejects missing and multiple parquet files", {
  root <- withr::local_tempdir()
  target <- repair_manifest()
  expect_error(.arrow_repair_inventory(target, target$pip_id, root),
               "exactly one.*parquet")
  path <- repair_fixture(root)
  file.copy(path, file.path(dirname(path), "extra.parquet"))
  expect_error(.arrow_repair_inventory(target, target$pip_id, root),
               "exactly one.*parquet")
})

test_that("inventory rejects unsafe partition values and versions", {
  root <- withr::local_tempdir()
  target <- repair_manifest()
  for (bad in c("../other", "v01/v02", "v01\\v02", "", ".", NA_character_)) {
    target$version <- bad
    expect_error(.arrow_repair_inventory(target, target$pip_id, root), "unsafe")
  }
  target <- repair_manifest()
  target$country_code <- "../AAA"
  expect_error(.arrow_repair_inventory(target, target$pip_id, root), "unsafe")
})

test_that("piptm-style data tables work without modification", {
  root <- withr::local_tempdir()
  repair_fixture(root)
  target <- data.table::as.data.table(repair_manifest())
  before <- data.table::copy(target)
  result <- .arrow_repair_inventory(target, target$pip_id, root,
                                    list(release = target))
  expect_identical(result$inventory$pip_id, target$pip_id)
  expect_equal(result$references$release, "release")
  expect_identical(target, before)
})

test_that("nested parquet files are not partition leaf files", {
  root <- withr::local_tempdir()
  path <- repair_fixture(root)
  nested <- file.path(dirname(path), "nested")
  dir.create(nested)
  file.rename(path, file.path(nested, "survey.parquet"))
  target <- repair_manifest()
  expect_error(.arrow_repair_inventory(target, target$pip_id, root),
               "partition leaf")
})

test_that("inventory rejects a different survey filename", {
  root <- withr::local_tempdir()
  path <- repair_fixture(root)
  file.rename(path, file.path(dirname(path), "other-0.parquet"))
  target <- repair_manifest()
  expect_error(.arrow_repair_inventory(target, target$pip_id, root), "filename")
})
