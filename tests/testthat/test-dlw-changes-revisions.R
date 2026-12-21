revision_candidate <- function(filename, checksum, module = "GPWG") {
  data.table::data.table(
    Country = "BOL",
    Year = 2020L,
    Survey_acronym = "EH",
    Vermast = "01",
    Veralt = "01",
    Module = module,
    Collection = "GMD",
    FileName = filename,
    Checksum = checksum,
    Ext = "dta"
  )
}

test_that("selection labels new, corrected and unchanged files", {
  server <- data.table::rbindlist(list(
    revision_candidate("new.dta", "new"),
    revision_candidate("corrected.dta", "updated"),
    revision_candidate("unchanged.dta", "same"),
    revision_candidate("inactive.dta", "inactive", module = "ASPIRE")
  ))
  prior <- data.table::rbindlist(list(
    revision_candidate("old/path/CORRECTED.dta", "original"),
    revision_candidate("UNCHANGED.dta", "same")
  ))
  prior[, data_available := c("Yes", "No")]

  selected <- .select_dlw_acquisition_candidates(server, prior, TRUE)
  expect_identical(
    stats::setNames(selected$change_type, selected$FileName),
    c(corrected.dta = "corrected", new.dta = "new", unchanged.dta = "unchanged")
  )

  selected <- .select_dlw_acquisition_candidates(server, prior, FALSE)
  expect_identical(selected$change_type, c("corrected", "new"))
})

test_that("check_missing does not retry a normalized key marked Revision", {
  prior <- revision_candidate("old/path/SURVEY.dta", "same")
  prior[, `:=`(
    data_available = "Revision",
    revision_reason = "not_tabular"
  )]
  server <- data.table::rbindlist(list(
    revision_candidate("survey.dta", "same"),
    revision_candidate("renamed.dta", "same")
  ))

  selected <- .select_dlw_acquisition_candidates(
    server,
    prior,
    check_missing = TRUE
  )

  expect_identical(selected$FileName, "renamed.dta")
  expect_identical(selected$change_type, "new")
})

test_that("a revision blocks only its download until the catalog key changes", {
  bad_file <- "BOL_2020_EH_V01_M_V01_A_GMD_ALL.dta"
  sibling_file <- "BOL_2021_EH_V01_M_V01_A_GMD_ALL.dta"
  bad_id <- tolower(.dlw_survey_id(bad_file))
  sibling_id <- tolower(.dlw_survey_id(sibling_file))
  reason <- "missing_required_columns: welfare, age"
  good_data <- data.table::data.table(weight = 1, welfare = 2, age = 3L)
  server <- data.table::rbindlist(list(
    revision_candidate(bad_file, "bad", module = "ALL"),
    revision_candidate(sibling_file, "sibling", module = "ALL")[, Year := 2021L]
  ))
  downloads <- character()
  change_types <- character()
  validation_files <- character()
  acquire_one <- .acquire_one_gmd

  root <- withr::local_tempdir()
  folders <- list(
    dlw_data = file.path(root, "data"),
    dlw_inventory = file.path(root, "inventory"),
    dlw_metadata = file.path(root, "metadata")
  )
  testthat::local_mocked_bindings(
    .stamp_aliases = new.env(parent = emptyenv()),
    .package = "stamp"
  )
  stamp::st_init(folders$dlw_data, alias = "dlw", verbose = FALSE)
  stamp::st_init(folders$dlw_inventory, alias = "dlw_inv", verbose = FALSE)
  stamp::st_init(folders$dlw_metadata, alias = "dlw_meta", verbose = FALSE)
  prior <- data.table::copy(server)
  prior[, data_available := "No"]
  inventory_id <- "revision_test_inventory"
  pipload::pip_write(
    prior,
    inventory_id,
    alias = "dlw_inv",
    pk = c("Checksum", "FileName"),
    verbose = FALSE
  )

  testthat::local_mocked_bindings(
    get_wrk_release = function(...) invisible(TRUE),
    get_pip_folders = function(...) folders,
    log_info = function(...) invisible(TRUE),
    log_error = function(...) invisible(TRUE),
    .package = "pipfun"
  )
  testthat::local_mocked_bindings(
    dlw_server_catalog = function() data.table::copy(server),
    dlw_get_gmd = function(filename, ...) {
      downloads <<- c(downloads, filename)
      if (identical(filename, bad_file) &&
          identical(server[FileName == bad_file, Checksum], "bad")) {
        return(data.table::data.table(weight = 1))
      }
      data.table::copy(good_data)
    },
    .package = "dlw"
  )
  testthat::local_mocked_bindings(
    .acquire_one_gmd = function(candidate, verbose) {
      change_types <<- c(change_types, candidate$change_type)
      acquire_one(candidate, verbose)
    },
    .validate_one_gmd = function(candidate, ...) {
      validation_files <<- c(validation_files, candidate$FileName)
      stop("This test only checks which rows reach the validation worker.")
    },
    .package = "pipdata"
  )

  first <- pipdata_get_gmd(inventory_id, check_missing = TRUE, verbose = FALSE)

  expect_identical(first$outcome, "partial")
  expect_identical(downloads, c(bad_file, sibling_file))
  expect_identical(
    first$inventory[FileName == bad_file, data_available],
    "Revision"
  )
  expect_identical(first$inventory[FileName == bad_file, revision_reason], reason)
  expect_identical(
    first$inventory[FileName == sibling_file, data_available],
    "Yes"
  )
  expect_identical(
    nrow(stamp::st_versions(paste0(bad_id, ".qs2"), alias = "dlw")),
    0L
  )
  expect_equal(
    pipload::pip_read(sibling_id, alias = "dlw", verbose = FALSE),
    good_data
  )

  downloads <- character()
  second <- pipdata_get_gmd(inventory_id, check_missing = TRUE, verbose = FALSE)

  expect_identical(second$outcome, "no_work")
  expect_identical(downloads, character())
  expect_identical(
    second$inventory[FileName == bad_file, data_available],
    "Revision"
  )
  expect_identical(
    second$inventory[FileName == bad_file, revision_reason],
    reason
  )

  validation <- .pipdata_validate_gmd_core(
    acquisition_inventory_id = inventory_id,
    verbose = FALSE
  )
  expect_identical(validation_files, sibling_file)
  expect_identical(validation$summary$n_total, 1L)

  server[FileName == bad_file, Checksum := "corrected"]
  change_types <- character()
  third <- pipdata_get_gmd(inventory_id, check_missing = TRUE, verbose = FALSE)

  expect_identical(third$outcome, "success")
  expect_identical(downloads, bad_file)
  expect_identical(change_types, "corrected")
  expect_identical(third$inventory[FileName == bad_file, Checksum], "corrected")
  expect_identical(third$inventory[FileName == bad_file, data_available], "Yes")
  expect_identical(third$inventory[FileName == bad_file, revision_reason], "")
  expect_equal(pipload::pip_read(bad_id, alias = "dlw", verbose = FALSE), good_data)
})

test_that("same-name downloads preserve both stored versions", {
  root <- withr::local_tempdir()
  alias <- basename(root)
  stamp::st_init(root = root, alias = alias, verbose = FALSE)
  id <- "bol_2020_eh.qs2"
  original <- data.table::data.table(welfare = c(1, 2))
  corrected <- data.table::data.table(welfare = c(1, 3))

  first <- pipload::pip_write(original, id, alias = alias, verbose = FALSE)
  second <- pipload::pip_write(corrected, id, alias = alias, verbose = FALSE)

  expect_false(identical(first$version_id, second$version_id))
  expect_equal(
    stamp::st_load_version(id, first$version_id, verbose = FALSE, alias = alias),
    original
  )
  expect_equal(
    stamp::st_load_version(id, second$version_id, verbose = FALSE, alias = alias),
    corrected
  )
})

test_that("a table missing required prefixes is marked before it is saved", {
  saves <- 0L
  testthat::local_mocked_bindings(
    dlw_get_gmd = function(...) data.table::data.table(weight_hh = 1),
    .package = "dlw"
  )
  testthat::local_mocked_bindings(
    pip_write = function(...) {
      saves <<- saves + 1L
      list(version_id = "v1")
    },
    .package = "pipload"
  )
  candidate <- revision_candidate("all.dta", "first", module = "ALL")
  result <- .acquire_one_gmd(candidate, verbose = FALSE)

  expect_false(result$success)
  expect_identical(result$data_available, "Revision")
  expect_identical(result$revision_reason, "missing_required_columns: welfare, age")
  expect_identical(result$failure$phase, "content_check")
  expect_identical(result$failure$error_type, "dlw_missing_required_columns")
  expect_identical(saves, 0L)
})

test_that("a column without a name is checked, not retried as a download", {
  saves <- 0L
  unnamed <- data.frame(1, 2)
  names(unnamed) <- c(NA, "weight")
  testthat::local_mocked_bindings(
    dlw_get_gmd = function(...) unnamed,
    .package = "dlw"
  )
  testthat::local_mocked_bindings(
    pip_write = function(...) {
      saves <<- saves + 1L
      list(version_id = "v1")
    },
    .package = "pipload"
  )
  candidate <- revision_candidate("all.dta", "first", module = "ALL")
  result <- .acquire_one_gmd(candidate, verbose = FALSE)

  expect_identical(result$data_available, "Revision")
  expect_identical(
    result$revision_reason,
    "missing_required_columns: welfare, age"
  )
  expect_identical(saves, 0L)
})

test_that("old acquisition inventories load with empty revision reasons", {
  old <- revision_candidate("survey.dta", "first")
  old[, data_available := "Yes"]
  testthat::local_mocked_bindings(
    pip_read = function(...) old,
    .package = "pipload"
  )

  loaded <- .load_dlw_acquisition_inventory("dlw_gmd_inv")
  expect_identical(loaded$data_available, "Yes")
  expect_identical(loaded$revision_reason, "")
  expect_identical(
    .canonicalize_dlw_acquisition_inventory(old),
    .canonicalize_dlw_acquisition_inventory(loaded)
  )
})
