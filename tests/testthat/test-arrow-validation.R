test_that("Parquet footer validation rejects incompatible categorical types", {
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path), add = TRUE)
  data <- data.frame(
    country_code = "STP", surveyid_year = 2000L, welfare_type = "CON",
    version = "v01_v04", pip_id = "STP_2000_IOF_CON_ALL", weight = 1,
    welfare_lcu = 10, gender = factor("male")
  )
  arrow::write_parquet(data, path)
  expect_error(
    .validate_parquet_schema(path),
    "gender.*int32"
  )
})

test_that("Parquet footer validation requires a welfare field", {
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path), add = TRUE)
  data <- data.frame(
    country_code = "STP", surveyid_year = 2000L, welfare_type = "CON",
    version = "v01_v04", pip_id = "STP_2000_IOF_CON_ALL", weight = 1
  )
  arrow::write_parquet(data, path)
  expect_error(.validate_parquet_schema(path), "welfare")
})

test_that("Parquet footer validation accepts conforming fields and checks declarations", {
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path), add = TRUE)
  data <- data.frame(
    country_code = "STP", surveyid_year = 2000L, welfare_type = "CON",
    version = "v01_v04", pip_id = "STP_2000_IOF_CON_ALL", weight = 1,
    welfare_lcu = 10, gender = 1L
  )
  arrow::write_parquet(data, path)
  expect_invisible(.validate_parquet_schema(path, list(dimensions = "gender")))
  expect_error(.validate_parquet_schema(path, list(dimensions = "area")), "area")
  renamed <- paste0(path, ".renamed")
  on.exit(unlink(renamed), add = TRUE)
  expect_true(file.rename(path, renamed))
})

test_that("prepared data rejects invalid category codes and mixed pip IDs", {
  dt <- data.table::data.table(
    country_code = c("STP", "STP"), surveyid_year = c(2000L, 2000L),
    welfare_type = c("CON", "CON"), version = c("v01_v04", "v01_v04"),
    pip_id = c("STP_2000_IOF_CON_ALL", "OTHER"), weight = c(1, 1),
    welfare_lcu = c(10, 11), gender = c(99L, 0L)
  )
  attr(dt, "welfare_vars") <- "welfare_lcu"
  expect_error(validate_schema_conformance(dt), "pip_id")
  dt[, pip_id := "STP_2000_IOF_CON_ALL"]
  expect_error(validate_schema_conformance(dt), "gender")
})

test_that("prepared data rejects unknown columns and missing identities", {
  dt <- data.table::data.table(
    country_code = "STP", surveyid_year = 2000L, welfare_type = "CON",
    version = "v01_v04", pip_id = "STP_2000_IOF_CON_ALL", weight = 1,
    welfare_lcu = 10, unexpected = 1L
  )
  attr(dt, "welfare_vars") <- "welfare_lcu"
  expect_error(validate_schema_conformance(dt), "unexpected")
  dt[, unexpected := NULL]
  dt[, pip_id := NA_character_]
  expect_error(validate_schema_conformance(dt), "pip_id")
})

test_that("prepared data rejects invalid derived indicator codes", {
  dt <- data.table::data.table(
    country_code = "STP", surveyid_year = 2000L, welfare_type = "CON",
    version = "v01_v04", pip_id = "STP_2000_IOF_CON_ALL", weight = 1,
    welfare_lcu = 10, female = 2L
  )
  attr(dt, "welfare_vars") <- "welfare_lcu"
  expect_error(validate_schema_conformance(dt), "female.*invalid")
})

test_that("prepared data rejects pip IDs inconsistent with partition keys", {
  dt <- data.table::data.table(
    country_code = "STP", surveyid_year = 2000L, welfare_type = "CON",
    version = "v01_v04", pip_id = "COL_2000_IOF_INC_ALL", weight = 1,
    welfare_lcu = 10
  )
  attr(dt, "welfare_vars") <- "welfare_lcu"
  expect_error(validate_schema_conformance(dt), "pip_id.*partition")
})
