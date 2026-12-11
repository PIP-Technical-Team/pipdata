completeness_test_pfw <- function() {
  data.table::data.table(
    country_code = c("COL", "COL", "COL", "PER", "BOL"),
    surveyid_year = c(2018L, 2018L, 2019L, 2018L, 2020L),
    survey_acronym = c("GEIH", "GEIH", "GEIH", "ENAHO", "EH"),
    welfare_type = c(
      "income", "consumption", "income", "income", "income"
    ),
    # Bolivia is in the file and not used by PIP.
    inpovcal = c(1L, 1L, 1L, 1L, 0L)
  )
}

completeness_test_available <- function() {
  data.table::data.table(
    survey_id = c(
      # Two files of one survey count as one survey.
      "COL_2018_GEIH_V01_M_V01_A_GMD_ALL",
      "COL_2018_GEIH_V01_M_V01_A_GMD_GPWG",
      "ECU_2020_ENEMDU_V01_M_V01_A_GMD_ALL",
      "BOL_2020_EH_V01_M_V01_A_GMD_ALL"
    )
  )
}

test_that("the report lists missing and extra surveys and does not stop", {
  report <- pd_completeness_report(
    completeness_test_pfw(),
    completeness_test_available(),
    verbose = FALSE
  )

  expect_s3_class(report, "data.table")
  expect_identical(
    data.table::as.data.table(as.list(report)),
    data.table::data.table(
      country_code = c("BOL", "ECU", "COL", "PER"),
      surveyid_year = c(2020L, 2020L, 2019L, 2018L),
      survey_acronym = c("EH", "ENEMDU", "GEIH", "ENAHO"),
      status = c(
        "available_not_in_pfw", "available_not_in_pfw",
        "in_pfw_not_available", "in_pfw_not_available"
      )
    )
  )
  expect_identical(
    attr(report, "counts"),
    c(
      in_pfw = 3L,
      available = 3L,
      in_pfw_not_available = 2L,
      available_not_in_pfw = 2L
    )
  )
})

test_that("the report covers the chosen countries only", {
  report <- pd_completeness_report(
    completeness_test_pfw(),
    completeness_test_available(),
    countries = "col",
    verbose = FALSE
  )

  expect_identical(report$country_code, "COL")
  expect_identical(report$surveyid_year, 2019L)
  expect_identical(report$status, "in_pfw_not_available")
  expect_error(
    pd_completeness_report(
      completeness_test_pfw(),
      completeness_test_available(),
      countries = "COLOMBIA",
      verbose = FALSE
    ),
    class = "pipdata_dlw_argument_error"
  )
})

test_that("a complete set gives an empty report and a notice", {
  pfw <- completeness_test_pfw()[country_code == "COL" & surveyid_year == 2018L]
  available <- completeness_test_available()[1:2]

  expect_message(
    report <- pd_completeness_report(
      pfw,
      available,
      available_label = "validated"
    ),
    "It does not stop the run"
  )
  expect_identical(nrow(report), 0L)
  expect_identical(
    attr(report, "counts")[["in_pfw_not_available"]],
    0L
  )
})

test_that("only valid, downloaded rows of a validation inventory are available", {
  pfw <- completeness_test_pfw()[inpovcal == 1L]
  inventory <- data.table::data.table(
    survey_id = c(
      "COL_2018_GEIH_V01_M_V01_A_GMD_ALL",
      "COL_2019_GEIH_V01_M_V01_A_GMD_ALL",
      "PER_2018_ENAHO_V01_M_V01_A_GMD_ALL"
    ),
    status = c("valid", "invalid", "valid"),
    data_available = c("Yes", "Yes", "No")
  )

  report <- pd_completeness_report(pfw, inventory, verbose = FALSE)

  expect_identical(
    report[, .(country_code, surveyid_year, status)],
    data.table::data.table(
      country_code = c("COL", "PER"),
      surveyid_year = c(2019L, 2018L),
      status = "in_pfw_not_available"
    )
  )
})

test_that("nothing available lists every PFW survey", {
  report <- pd_completeness_report(
    completeness_test_pfw(),
    data.table::data.table(survey_id = character()),
    verbose = FALSE
  )

  expect_identical(nrow(report), 3L)
  expect_true(all(report$status == "in_pfw_not_available"))
})

test_that("a table without the needed columns is refused", {
  expect_error(
    pd_completeness_report(
      data.table::data.table(country_code = "COL"),
      completeness_test_available(),
      verbose = FALSE
    ),
    class = "pipdata_completeness_argument_error"
  )
  expect_error(
    pd_completeness_report(
      completeness_test_pfw(),
      data.table::data.table(country_code = "COL"),
      verbose = FALSE
    ),
    class = "pipdata_completeness_argument_error"
  )
})
