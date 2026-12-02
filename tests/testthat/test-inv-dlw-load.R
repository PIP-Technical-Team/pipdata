test_that("validated raw reads keep the exact version and the survey identity", {
  root <- withr::local_tempdir()
  alias <- basename(root)
  stamp::st_init(root, alias = alias, verbose = FALSE)
  withr::defer(rm(list = alias, envir = getFromNamespace(".stamp_aliases", "stamp")))
  testthat::local_mocked_bindings(
    get_pip_folders = function(folder, ...) {
      stopifnot(identical(folder, "dlw_data"))
      fs::path(root)
    },
    .package = "pipfun"
  )

  id <- "AAA_2010_SYNA_V01_M_V01_A_GMD_GPWG"
  raw <- data.table::data.table(year = 2010L, welfare = 365)
  pin <- pipload::pip_write(raw, tolower(id), alias = alias, verbose = FALSE)
  raw$welfare <- 730
  later <- pipload::pip_write(raw, tolower(id), alias = alias, verbose = FALSE)
  expect_false(identical(pin$version_id, later$version_id))

  inv <- data.frame(
    survey_id = id, latest_version_id = pin$version_id,
    file_path = paste0("Q:\\fixture-only\\", tolower(id), ".qs2"),
    status = "valid", data_available = "Yes"
  )
  loaded <- inv_dlw_load(inv)
  expect_identical(loaded$welfare, 365)
  expect_identical(attr(loaded, "survey_id"), id)
  expect_identical(attr(loaded, "module"), "GPWG")

  wrong <- inv
  wrong$file_path <- sub("gpwg.qs2", "hist.qs2", inv$file_path, fixed = TRUE)
  expect_error(inv_dlw_load(wrong), "does not match the survey ID",
               class = "pipdata_clean_validation_error")
  wrong$file_path <- sub(".qs2", ".fst", inv$file_path, fixed = TRUE)
  expect_error(inv_dlw_load(wrong), "requires a .qs2 filename",
               class = "pipdata_clean_validation_error")
  wrong <- inv
  wrong$latest_version_id <- "latest"
  expect_error(inv_dlw_load(wrong), "requires an exact raw version",
               class = "pipdata_clean_validation_error")
  wrong$latest_version_id <- NULL
  expect_error(inv_dlw_load(wrong), "requires an exact raw version",
               class = "pipdata_clean_validation_error")
  wrong$latest_version_id <- "not-a-retained-version"
  expect_error(inv_dlw_load(wrong), "not found")

  legacy <- inv
  legacy$survey_id <- tolower(id)
  legacy$file_path <- NULL
  expect_identical(inv_dlw_load(legacy)$welfare, 365)

  # Use a distinct synthetic survey so even a case-insensitive store cannot
  # resolve this read to either of the lowercase versions above.
  upper_id <- sub("SYNA", "SYNB", id, fixed = TRUE)
  upper_name <- paste0(tolower(upper_id), ".QS2")
  upper_pin <- pipload::pip_write(raw, upper_name, alias = alias, verbose = FALSE)
  compatible <- inv
  compatible$survey_id <- upper_id
  compatible$file_path <- upper_name
  compatible$latest_version_id <- upper_pin$version_id
  expect_identical(inv_dlw_load(compatible)$welfare, 730)
})
