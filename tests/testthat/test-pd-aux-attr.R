test_that("the 2005 PPP round is left out of a survey's CPI and PPP values", {
  survey <- list(
    country_code   = "COL",
    surveyid_year  = 2023L,
    survey_acronym = "GEIH"
  )

  # The real CPI file has a 2005 row without a value.
  cpi <- data.table::data.table(
    country_code    = "COL",
    year            = 2023L,
    survey_acronym  = "GEIH",
    cpi_year        = c(2005L, 2011L, 2017L, 2021L),
    reporting_level = "national",
    cpi_value       = c(NA, 1.8, 1.4, 1.2)
  )
  ppp <- data.table::data.table(
    country_code       = "COL",
    ppp_year           = c(2005, 2011, 2017, 2021),
    release_version    = "v1",
    adaptation_version = "v1",
    reporting_level    = "national",
    ppp                = c(1192, 1197, 1211, 1300)
  )

  cpi_values <- create_attr("cpi", filter_aux_data("cpi", cpi, survey))
  ppp_values <- create_attr("ppp", filter_aux_data("ppp", ppp, survey))

  expect_identical(
    cpi_values,
    c(`2011_national` = 1.8, `2017_national` = 1.4, `2021_national` = 1.2)
  )
  expect_identical(
    ppp_values,
    c(
      ppp_2011_01_01_national = 1197,
      ppp_2017_01_01_national = 1211,
      ppp_2021_01_01_national = 1300
    )
  )
})
