test_that("each round uses its own local minimum and original amounts", {
  prices <- data.table::data.table(
    welfare_lcu = c(-0.10, 0, 0.56, 0.92),
    cpi2021 = 2, ppp_2021_01_02 = 1, ppp_2021_02_01 = 2,
    cpi2017 = 0.5, ppp_2017_01_02 = 2,
    cpi2011 = 1, ppp_2011_01_02 = c(1, 2, 3, 4),
    cpi2030 = 0.5, ppp_2030_01_02 = 1
  )
  data.table::setattr(prices, "base_years", c("2021", "2017", "2011", "2030"))
  adjusted <- deflate_wlf(prices)
  expect_identical(adjusted$welfare_lcu, c(-0.10, 0, 0.56, 0.92))
  expect_equal(adjusted$welfare_ppp_2021_01_02, c(0.28, 0.28, 0.28, 0.46))
  expect_equal(adjusted$welfare_ppp_2021_02_01, rep(0.28, 4))
  expect_equal(adjusted$welfare_ppp_2017_01_02, c(0.25, 0.25, 0.56, 0.92))
  expect_equal(adjusted$welfare_ppp_2011_01_02, c(0.22, 0.22, 0.22, 0.23))
  expect_equal(adjusted$welfare_ppp_2030_01_02, c(0, 0, 1.12, 1.84))
})

test_that("the minimum is applied before household and grouped means", {
  data <- data.table::data.table(welfare = c(0.20, 0.92), weight = c(1, 1))
  for (field in c("ppp_data_level", "cpi_data_level", "pop_data_level")) {
    data.table::setattr(data, field, "national")
  }
  for (adjust in list(.deflation_pipmd_core, .deflation_pipgd_core)) {
    result <- adjust(data, c("2021_national" = 2),
                     c(ppp_2021_01_02_national = 1), NULL)
    expect_equal(sort(result$welfare_lcu), c(0.20, 0.92))
    expect_equal(weighted.mean(result$welfare_ppp_2021_01_02, result$weight),
                 0.37)
  }
})

test_that("a missing or invalid price cannot produce a floored estimate", {
  prices <- data.table::data.table(
    welfare_lcu = 0, cpi2021 = 1, ppp_2021_01_02 = 1
  )
  data.table::setattr(prices, "base_years", "2021")
  for (field in c("cpi2021", "ppp_2021_01_02")) {
    for (bad in c(NA_real_, 0, -1, Inf)) {
      invalid <- data.table::copy(prices)
      data.table::set(invalid, j = field, value = bad)
      expect_error(deflate_wlf(invalid), "price")
    }
  }
})

test_that("a change in the floor triggers price adjustment again", {
  expect_true("get_welfare_ppp" %in% .PD_FINGERPRINT_COMPONENTS$deflate)
})

test_that("price adjustment needs at least one common round", {
  survey <- data.table::data.table(welfare = c(0.20, 0.92), weight = c(1, 1))
  for (field in c("ppp_data_level", "cpi_data_level", "pop_data_level")) {
    data.table::setattr(survey, field, "national")
  }
  ppp <- c(ppp_2021_01_02_national = 1)
  for (adjust in list(.deflation_pipmd_core, .deflation_pipgd_core)) {
    expect_error(
      adjust(survey, c("2017_national" = 1), ppp, NULL),
      "no common price year"
    )

    # A missing year must not discard a different year with both inputs.
    prices <- c("2017_national" = 1, "2021_national" = 2)
    result <- adjust(survey, prices, ppp, NULL)
    expect_equal(sort(result$welfare_ppp_2021_01_02), c(0.28, 0.46))
    expect_false(any(startsWith(names(result), "welfare_ppp_2017")))
  }
})

test_that("price failures leave the next survey free to save", {
  survey <- data.table::data.table(welfare = c(0.20, 0.92), weight = c(1, 1))
  for (field in c("ppp_data_level", "cpi_data_level", "pop_data_level")) {
    data.table::setattr(survey, field, "national")
  }

  # Use the release worker and the calculation. Replace only input and
  # output so this example needs no survey files or shared storage.
  saved <- character()
  testthat::local_mocked_bindings(
    pd_deflation_exact_strict = function(pip_id, ...) {
      cpi <- switch(pip_id,
        missing = c("2017_national" = 1),
        bad_cpi = c("2021_national" = 0),
        c("2021_national" = 2)
      )
      ppp <- c(ppp_2021_01_02_national = if (pip_id == "bad_ppp") -1 else 1)
      .deflation_pipmd_core(data.table::copy(survey), cpi, ppp, NULL)
    },
    pd_save_receipt = function(dt, pip_id, ...) {
      saved <<- c(saved, pip_id)
      expect_equal(sort(dt$welfare_ppp_2021_01_02), c(0.28, 0.46))
      list(success = TRUE)
    },
    .package = "pipdata"
  )

  run_one <- function(id) {
    entry <- data.table::data.table(
      pip_id = id, version_id_data = "v1", version_id_metadata = "v2",
      content_hash_data = "h1", content_hash_metadata = "h2"
    )
    pd_execute_deflate(entry, FALSE)
  }
  for (id in c("missing", "bad_cpi", "bad_ppp")) {
    failed <- run_one(id)
    expect_false(failed$success)
    expect_true(failed$condition$recoverable)
    expect_match(failed$condition$message, "price")
  }
  expect_true(run_one("valid")$success)
  expect_identical(saved, "valid")
})

test_that("a survey's own price columns are not the release's prices", {
  # A file with all variables can hold the survey's own PPP and CPI.
  survey <- data.table::data.table(
    welfare = c(2, 4), weight = c(1, 1),
    ppp_2021 = c(100, NA), ppp_2011 = c(50, 50), cpi2021 = c(9, NA)
  )
  for (field in c("ppp_data_level", "cpi_data_level", "pop_data_level")) {
    data.table::setattr(survey, field, "national")
  }

  result <- .deflation_pipmd_core(
    survey, c("2021_national" = 2), c(ppp_2021_01_02_national = 1), NULL
  )

  expect_equal(sort(result$welfare_ppp_2021_01_02), c(1, 2))
  expect_identical(
    grep("^welfare_ppp_", names(result), value = TRUE),
    "welfare_ppp_2021_01_02"
  )
  # The survey's own PPP is still in the file.
  expect_true(all(c("ppp_2021", "ppp_2011") %in% names(result)))
})
