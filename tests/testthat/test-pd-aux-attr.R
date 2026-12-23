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

test_that("with no price table, the clean step keeps only the file's attributes", {
  # A clean-only run loads PFW and gdm only (plan 2026-12-15, R1).
  clean <- data.table::data.table(welfare = c(1, 2), weight = c(1, 1))
  data.table::setattr(clean, "country_code", "COL")
  data.table::setattr(clean, "welfare_type", "income")
  aux <- list(
    pfw = data.table::data.table(country_code = "COL"),
    gdm = data.table::data.table(country_code = "CHN", year = 2016L)
  )

  result <- pd_aux_attr(list(COL_2018_GEIH_INC_GPWG = clean), aux)

  expect_named(result, "COL_2018_GEIH_INC_GPWG")
  expect_setequal(
    names(result$COL_2018_GEIH_INC_GPWG),
    c("names", "class", "country_code", "welfare_type")
  )
})

test_that("only GDP and private consumption may be missing for a survey", {
  survey <- list(country_code = "AAA", surveyid_year = 2010L)
  aux <- data.table::data.table(
    country_code = "BBB", year = 2010L, reporting_level = "national",
    pce = 1, pop = 1
  )

  expect_identical(
    add_attr(survey, "pce", aux, c("country_code", "year")), survey
  )
  failure <- rlang::catch_cnd(
    add_attr(survey, "pop", aux, c("country_code", "year"))
  )
  expect_s3_class(failure, "pipdata_dependency_input_missing")
  expect_false(pd_is_run_failure(failure))
})

test_that("a survey gets one PPP value per PPP year, the default version", {
  # China's case: the first 2011 version has no national value. It is not the
  # default of its year, so it is left out and stops nothing.
  ppp <- data.table::data.table(
    country_code = "AAA",
    ppp_year = c(2011L, 2011L, 2021L, 2021L),
    release_version = c("v1", "v2", "v1", "v1"),
    adaptation_version = c("v1", "v2", "v1", "v2"),
    reporting_level = "national",
    ppp = c(NA, 2, 3, 4),
    ppp_default_by_year = c(FALSE, TRUE, FALSE, TRUE)
  )
  kept <- filter_aux_data("ppp", ppp, list(country_code = "AAA"))
  expect_identical(
    create_attr("ppp", kept),
    c(ppp_2011_02_02_national = 2, ppp_2021_01_02_national = 4)
  )
})
