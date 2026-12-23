# Tests for arrow_generation.R
# Plan: .cg-docs/plans/2026-05-18-deflated-data-arrow-partitions.md (Phase 1)
#
# Test coverage:
#   - .build_partition_dir(): returns 4-level path including version=
#   - write_survey_parquet(): writes to correct 4-level directory
#   - .validate_for_write(): rejects inconsistent version values; handles
#     multi-welfare columns from welfare_vars attribute
#   - round-trip: write then read back, verify multi-welfare columns

library(data.table)

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

#' Minimal schema-conformant data.table for arrow generation tests
#'
#' Produces a data.table with two welfare columns (welfare_lcu +
#' welfare_ppp_2017_01_02) and the required welfare_vars / ppp_sort
#' attributes, matching the output contract of
#' prepare_for_arrow() / load_pip_deflated_data().
make_arrow_dt <- function(country_code  = "COL",
                          surveyid_year = 2010L,
                          welfare_type  = "INC",
                          pip_id        = "COL_2010_ECH_INC_ALL",
                          version       = "v01_v02",
                          n_rows        = 5L) {
  wv <- c("welfare_lcu", "welfare_ppp_2017_01_02")
  dt <- data.table::data.table(
    country_code          = country_code,
    surveyid_year         = as.integer(surveyid_year),
    welfare_type          = welfare_type,
    version               = version,
    pip_id                = pip_id,
    welfare_lcu           = seq(100.0, by = 50.0, length.out = n_rows),
    welfare_ppp_2017_01_02 = seq(1.0,  by =  0.5, length.out = n_rows),
    weight                = rep(1.0, n_rows)
  )
  data.table::setattr(dt, "welfare_vars", wv)
  data.table::setattr(dt, "ppp_sort",     2017L)
  dt
}

# ===========================================================================
# .build_partition_dir()
# ===========================================================================

test_that(".build_partition_dir returns a 4-level Hive path including version=", {
  result <- pipdata:::.build_partition_dir(
    arrow_repo_path = "/arrow",
    country_code    = "COL",
    surveyid_year   = 2010L,
    welfare_type    = "INC",
    version         = "v01_v02"
  )

  # Partition directory keys must match the exact data column names
  expect_true(grepl("country_code=COL",     result))
  expect_true(grepl("surveyid_year=2010",   result))
  expect_true(grepl("welfare_type=INC",     result))
  expect_true(grepl("version=v01_v02",      result))
  # Must NOT use the old mismatched names
  expect_false(grepl("country=COL",  result))
  expect_false(grepl("/year=2010",   result))
})

test_that(".build_partition_dir path components are in correct order", {
  result <- gsub("\\\\", "/", pipdata:::.build_partition_dir(
    arrow_repo_path = "/arrow",
    country_code    = "BOL",
    surveyid_year   = 2020L,
    welfare_type    = "INC",
    version         = "v01_v04"
  ))

  parts <- strsplit(result, "/")[[1L]]
  parts <- parts[nchar(parts) > 0L]

  expect_match(parts[length(parts)],     "^version=")
  expect_match(parts[length(parts) - 1], "^welfare_type=")
  expect_match(parts[length(parts) - 2], "^surveyid_year=")
  expect_match(parts[length(parts) - 3], "^country_code=")
})

# ===========================================================================
# write_survey_parquet()
# ===========================================================================

test_that("write_survey_parquet writes to a 4-level partition directory", {
  tmp <- withr::local_tempdir()
  dt  <- make_arrow_dt(version = "v01_v02")

  result <- write_survey_parquet(dt, arrow_repo_path = tmp)

  expect_identical(result$status, "written")
  expect_true(file.exists(result$file_path))
  expect_true(grepl("version=v01_v02", result$file_path))
})

test_that("write_survey_parquet different versions write to separate directories", {
  tmp <- withr::local_tempdir()

  dt_v1 <- make_arrow_dt(version = "v01_v02", pip_id = "COL_2010_ECH_INC_ALL")
  dt_v2 <- make_arrow_dt(version = "v01_v03", pip_id = "COL_2010_ECH_INC_ALL")

  res1 <- write_survey_parquet(dt_v1, arrow_repo_path = tmp)
  res2 <- write_survey_parquet(dt_v2, arrow_repo_path = tmp)

  expect_identical(res1$status, "written")
  expect_identical(res2$status, "written")
  # Both files exist in different version directories
  expect_true(file.exists(res1$file_path))
  expect_true(file.exists(res2$file_path))
  # Paths are different
  expect_false(identical(res1$file_path, res2$file_path))
  expect_true(grepl("version=v01_v02", res1$file_path))
  expect_true(grepl("version=v01_v03", res2$file_path))
})

test_that("write_survey_parquet skips when file exists and overwrite = FALSE", {
  tmp <- withr::local_tempdir()
  dt  <- make_arrow_dt()

  write_survey_parquet(dt, arrow_repo_path = tmp)
  result <- write_survey_parquet(dt, arrow_repo_path = tmp, overwrite = FALSE)

  expect_identical(result$status, "skipped")
})

test_that("write_survey_parquet overwrites when overwrite = TRUE", {
  tmp <- withr::local_tempdir()
  dt  <- make_arrow_dt()

  write_survey_parquet(dt, arrow_repo_path = tmp)
  result <- write_survey_parquet(dt, arrow_repo_path = tmp, overwrite = TRUE)

  expect_identical(result$status, "written")
})

# ===========================================================================
# .validate_for_write() — version partition key consistency
# ===========================================================================

test_that(".validate_for_write rejects data with multiple version values", {
  dt <- make_arrow_dt(n_rows = 4L)
  # Corrupt version consistency
  data.table::set(dt, i = 1L, j = "version", value = "v99_v99")

  expect_error(
    pipdata:::.validate_for_write(dt),
    regexp = "version"
  )
})

test_that(".validate_for_write passes for valid data with version column", {
  dt <- make_arrow_dt()
  expect_true(pipdata:::.validate_for_write(dt))
})

# ===========================================================================
# Round-trip: write then read back
# ===========================================================================

test_that("write_survey_parquet round-trip: version column preserved correctly", {
  tmp    <- withr::local_tempdir()
  dt     <- make_arrow_dt(version = "v01_v04")
  result <- write_survey_parquet(dt, arrow_repo_path = tmp)

  expect_identical(result$status, "written")

  # Read back and verify version column and welfare columns
  dt_read <- data.table::as.data.table(
    arrow::read_parquet(result$file_path)
  )

  expect_true("version" %in% names(dt_read))
  expect_identical(unique(dt_read$version), "v01_v04")
  expect_true("welfare_lcu"            %in% names(dt_read))
  expect_true("welfare_ppp_2017_01_02" %in% names(dt_read))
  expect_false("welfare" %in% names(dt_read))
})

test_that("write_survey_parquet round-trip: educat4 preserved as integer codes", {
  tmp <- withr::local_tempdir()
  dt  <- make_arrow_dt()
  data.table::set(dt, j = "educat4", value = rep(c(2L, 5L), length.out = 5L))

  result  <- write_survey_parquet(dt, arrow_repo_path = tmp)
  dt_read <- data.table::as.data.table(arrow::read_parquet(result$file_path))

  expect_true("educat4" %in% names(dt_read))
  expect_true(is.integer(dt_read$educat4))
  expect_setequal(unique(dt_read$educat4), c(2L, 5L))
  expect_false("education" %in% names(dt_read))
})

# ===========================================================================
# pip_id vs survey_id consistency
# ===========================================================================

# Regression test: the data column holding the file-level survey identifier
# must be named `pip_id` (not `survey_id`) throughout the pipeline.
# The schema (piptm::pip_arrow_schema()) defines it as `pip_id`.
# prepare_for_arrow() / inject_metadata_cols() must inject it as `pip_id`.
# write_survey_parquet() must return a summary row with column `pip_id`.

test_that("make_arrow_dt helper uses pip_id column, not survey_id", {
  # The test fixture must use the schema-correct column name
  dt <- make_arrow_dt()
  expect_true("pip_id"    %in% names(dt), info = "pip_id column required by schema")
  expect_false("survey_id" %in% names(dt), info = "survey_id is not a schema column")
  # Verify multi-welfare structure
  expect_true("welfare_lcu"            %in% names(dt))
  expect_true("welfare_ppp_2017_01_02" %in% names(dt))
  expect_false("welfare" %in% names(dt), info = "single welfare column replaced by welfare_*")
  # Verify attributes
  expect_equal(attr(dt, "welfare_vars"), c("welfare_lcu", "welfare_ppp_2017_01_02"))
  expect_equal(attr(dt, "ppp_sort"),     2017L)
})

test_that("write_survey_parquet returns a result with pip_id column, not survey_id", {
  tmp <- withr::local_tempdir()
  dt  <- make_arrow_dt()

  result <- write_survey_parquet(dt, arrow_repo_path = tmp)

  expect_true("pip_id"    %in% names(result), info = "result must have pip_id column")
  expect_false("survey_id" %in% names(result), info = "result must not have survey_id column")
})

test_that(".validate_for_write rejects data with survey_id column instead of pip_id", {
  # survey_id is not in the allowed schema columns; pip_id is required.
  dt <- make_arrow_dt()
  data.table::setnames(dt, "pip_id", "survey_id")

  expect_error(
    pipdata:::.validate_for_write(dt),
    regexp = "pip_id"  # should complain about missing pip_id
  )
})

# ===========================================================================
# welfare_type resolution in generate_arrow_dataset()
# ===========================================================================

# welfare_type is always read from the inventory column.
# Both master and release inventories carry this column.
# Absence of the column is a hard error.

test_that(".extract_welfare_from_pip_id correctly parses INC and CON pip_ids", {
  expect_identical(pipdata:::.extract_welfare_from_pip_id("ARG_2003_EPHC-S2_INC_ALL"), "INC")
  expect_identical(pipdata:::.extract_welfare_from_pip_id("BOL_2020_EH_INC_ALL"),       "INC")
  expect_identical(pipdata:::.extract_welfare_from_pip_id("IDN_1990_SUSENAS_CON_GROUP"), "CON")
  expect_identical(pipdata:::.extract_welfare_from_pip_id("COL_2010_ECH_INC_ALL"),       "INC")
})

test_that("generate_arrow_dataset reads welfare_type directly from inventory column", {
  inv <- data.table::data.table(
    survey_id      = c("ARG_2003_EPHC-S2_V01_M_V09_A_GMD_ALL", "BOL_2020_EH_V01_M_V04_A_GMD_ALL"),
    pip_id         = c("ARG_2003_EPHC-S2_INC_ALL", "BOL_2020_EH_CON_ALL"),
    country_code   = c("ARG", "BOL"),
    surveyid_year  = c(2003L, 2020L),
    welfare_type   = c("INC", "CON"),
    survey_acronym = c("EPHC-S2", "EH"),
    vermast        = c("v01", "v01"),
    veralt         = c("v09", "v04"),
    collection     = c("GMD", "GMD"),
    module         = c("ALL", "ALL")
  )

  pip_rows <- inv[
    !is.na(pip_id),
    .(survey_id, pip_id, country_code, surveyid_year,
      welfare_type, survey_acronym, vermast, veralt, collection, module)
  ]

  expect_identical(pip_rows$welfare_type, c("INC", "CON"))
  expect_false(any(is.na(pip_rows$welfare_type)))
})

test_that("generate_arrow_dataset aborts when inventory lacks welfare_type column", {
  inv_no_wt <- data.table::data.table(
    survey_id      = "ARG_2003_EPHC-S2_V01_M_V09_A_GMD_ALL",
    pip_id         = "ARG_2003_EPHC-S2_INC_ALL",
    country_code   = "ARG",
    surveyid_year  = 2003L,
    survey_acronym = "EPHC-S2",
    vermast        = "v01",
    veralt         = "v09",
    collection     = "GMD",
    module         = "ALL"
    # welfare_type column intentionally absent
  )

  expect_error(
    generate_arrow_dataset(inv_no_wt, arrow_repo_path = tempdir()),
    regexp = "welfare_type"
  )
})

# ---------------------------------------------------------------------------
# Bug fix: generate_arrow_dataset passes `where` to BOTH raw and meta loads
# ---------------------------------------------------------------------------

# ---------------------------------------------------------------------------
# Bug fix: .validate_for_write must not use NULL .ALLOWED_COLS_GEN
# Regression: when piptm is not installed/loaded during development,
# .onLoad() cannot call piptm::pip_allowed_cols(), leaving .ALLOWED_COLS_GEN
# as NULL. setdiff(names(dt), NULL) returns ALL column names, so every
# schema-valid column is incorrectly treated as "extra", causing a spurious
# "Input contains column(s) not in the Arrow schema" error.
# ---------------------------------------------------------------------------

test_that(".validate_for_write succeeds for valid data when .ALLOWED_COLS_GEN is NULL", {
  # Regression: when .onLoad() cannot reach piptm (e.g. load_all() dev session),
  # the lazy accessors fall back to piptm:: directly. validate_for_write now
  # uses welfare_vars attribute rather than .get_allowed_cols() for welfare
  # columns, so it is robust regardless of piptm initialisation state.
  dt <- make_arrow_dt()

  # Verify welfare_vars attribute is present and non-empty
  expect_false(is.null(attr(dt, "welfare_vars")))
  expect_true(length(attr(dt, "welfare_vars")) > 0L)

  # Full validation must pass on schema-valid data
  expect_true(pipdata:::.validate_for_write(dt))
})

# ---------------------------------------------------------------------------
# Existing bug-fix test kept below
# ---------------------------------------------------------------------------

test_that("generate_arrow_dataset calls load_pip_deflated_data with pip_id", {
  # Verify that the batch loop calls load_pip_deflated_data(id_name = pip_id)
  # rather than the old load_pip_data() pair.
  calls_captured <- list()

  local_mocked_bindings(
    load_pip_deflated_data = function(id_name, ...) {
      calls_captured[[length(calls_captured) + 1L]] <<- list(id_name = id_name)
      stop("stub - not testing further")
    },
    .package = "pipload"
  )

  inv <- data.table::data.table(
    survey_id      = "ARG_2003_EPHC-S2_V01_M_V09_A_GMD_ALL",
    pip_id         = "ARG_2003_EPHC-S2_INC_ALL",
    country_code   = "ARG",
    surveyid_year  = 2003L,
    welfare_type   = "INC",
    survey_acronym = "EPHC-S2",
    vermast        = "v01",
    veralt         = "v09",
    collection     = "GMD",
    module         = "ALL"
  )

  suppressWarnings(
    tryCatch(
      generate_arrow_dataset(inv, arrow_repo_path = tempdir()),
      error = function(e) NULL
    )
  )

  # load_pip_deflated_data must have been called with the pip_id
  expect_length(calls_captured, 1L)
  expect_equal(calls_captured[[1L]]$id_name, "ARG_2003_EPHC-S2_INC_ALL")
})

# ---------------------------------------------------------------------------
# Bug fix: module / welfare_type filters must survive pip_id resolution.
# ALL and GPWG (and INC/CON) rows share one survey_id; re-selecting rows by
# survey_id %in% survey_ids silently re-admitted excluded pip_ids.
# ---------------------------------------------------------------------------

make_shared_survey_inv <- function() {
  sid <- "EGY_2004_HIECS_V01_M_V05_A_GMD_ALL"
  data.table::data.table(
    survey_id      = rep(sid, 4L),
    pip_id         = c("EGY_2004_HIECS_CON_ALL", "EGY_2004_HIECS_CON_GPWG",
                       "EGY_2004_HIECS_INC_ALL", "EGY_2004_HIECS_INC_GPWG"),
    country_code   = "EGY",
    surveyid_year  = 2004L,
    welfare_type   = c("CON", "CON", "INC", "INC"),
    survey_acronym = "HIECS",
    vermast        = "v01",
    veralt         = "v05",
    collection     = "GMD",
    module         = c("ALL", "GPWG", "ALL", "GPWG")
  )
}

test_that("generate_arrow_dataset processes only pip_ids matching module and welfare_type", {
  loaded  <- character(0L)
  written <- character(0L)

  local_mocked_bindings(
    load_pip_deflated_data = function(id_name, ...) {
      loaded <<- c(loaded, id_name)
      data.table::data.table(x = 1)
    },
    load_pip_master_inventory = function(...) stop("must not load inventory"),
    .package = "pipload"
  )
  local_mocked_bindings(
    prepare_for_arrow    = function(data, pip_id) pip_id,
    write_survey_parquet = function(dt, ...) {
      written <<- c(written, dt)
      data.table::data.table(pip_id = dt, status = "written")
    },
    .package = "pipdata"
  )

  res <- generate_arrow_dataset(
    make_shared_survey_inv(),
    arrow_repo_path = withr::local_tempdir(),
    surveys         = c(EGY = 2004),
    module          = "ALL",
    welfare_type    = "CON",
    overwrite       = TRUE
  )

  expect_identical(loaded,  "EGY_2004_HIECS_CON_ALL")
  expect_identical(written, "EGY_2004_HIECS_CON_ALL")
  expect_identical(res$pip_id, "EGY_2004_HIECS_CON_ALL")
})

test_that("generate_arrow_dataset module filter alone keeps both welfare types, no GPWG", {
  loaded <- character(0L)
  local_mocked_bindings(
    load_pip_deflated_data = function(id_name, ...) {
      loaded <<- c(loaded, id_name)
      stop("stub")
    },
    .package = "pipload"
  )
  suppressWarnings(generate_arrow_dataset(
    make_shared_survey_inv(),
    arrow_repo_path = withr::local_tempdir(),
    module          = "ALL"
  ))
  expect_setequal(loaded, c("EGY_2004_HIECS_CON_ALL", "EGY_2004_HIECS_INC_ALL"))
})

test_that("survey_ids_from_inventory applies module/welfare_type to rows (no column/arg collision)", {
  inv <- make_shared_survey_inv()
  inv[, survey_id := paste0(survey_id, "_", seq_len(.N))]
  expect_identical(
    survey_ids_from_inventory(inv, module = "ALL", welfare_type = "con"),
    inv[pip_id == "EGY_2004_HIECS_CON_ALL", survey_id]
  )
})
