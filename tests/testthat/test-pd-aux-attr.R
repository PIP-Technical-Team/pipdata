test_that("the 2005 PPP round is left out of a survey's CPI and PPP values", {
  survey <- list(
    country_code   = "COL",
    surveyid_year  = 2023L,
    survey_year    = 2023,
    survey_acronym = "GEIH"
  )

  # The real CPI file has a 2005 row without a value.
  cpi <- data.table::data.table(
    country_code    = "COL",
    year            = 2023L,
    survey_year     = 2023,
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
  survey <- list(country_code = "AAA", reporting_year = 2010L)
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

test_that("CPI and population are those of the years PFW gives", {
  # EU-SILC 2021 measures the income of 2020: PFW gives 2020.
  survey <- list(
    country_code   = "AAA",
    surveyid_year  = 2021L,
    survey_year    = 2020,
    reporting_year = 2020L,
    survey_acronym = "EU-SILC"
  )
  cpi <- data.table::data.table(
    country_code    = "AAA",
    year            = c(2020L, 2021L),
    survey_year     = c(2020, 2021),
    survey_acronym  = "EU-SILC",
    cpi_year        = 2021L,
    reporting_level = "national",
    cpi_value       = c(0.9, 1)
  )
  pop <- data.table::data.table(
    country_code = "AAA", year = c(2020L, 2021L),
    reporting_level = "national", pop = c(10, 11)
  )

  expect_identical(filter_aux_data("cpi", cpi, survey)$cpi_value, 0.9)
  expect_identical(filter_aux_data("pop", pop, survey)$pop, 10)

  # The plan of a run finds the same rows.
  indexes <- pd_build_aux_projection_indexes(list(cpi = cpi, pop = pop))
  expect_identical(pd_indexed_aux_rows(indexes, "cpi", survey)$cpi_value, 0.9)
  expect_identical(pd_indexed_aux_rows(indexes, "pop", survey)$pop, 10)

  # A survey over two calendar years keeps its fraction.
  survey$survey_year <- 2020.42
  cpi[1L, survey_year := 2020.4200001]
  expect_identical(filter_aux_data("cpi", cpi, survey)$cpi_value, 0.9)

  survey$survey_year <- NULL
  expect_error(
    filter_aux_data("cpi", cpi, survey), class = "pipdata_dependency_input_missing"
  )
})

test_that("PPP defaults must be unique within a year and reporting level", {
  id <- list(country_code = "AAA")
  ppp <- data.table::data.table(
    country_code = "AAA", ppp_year = 2021L,
    release_version = c("01", "02"), adaptation_version = "02",
    reporting_level = c("rural", "urban"), ppp = c(1, 2),
    ppp_default_by_year = TRUE
  )
  expect_identical(
    add_attr(id, "ppp", ppp, "country_code")$ppp,
    c(ppp_2021_01_02_rural = 1, ppp_2021_02_02_urban = 2)
  )
  ppp[, reporting_level := "national"]
  expect_error(
    filter_aux_data("ppp", ppp, id),
    "ppp_2021_01_02.*ppp_2021_02_02", class = "pipdata_entity_input_error"
  )
  ppp[, ppp_default_by_year := NULL]
  expect_identical(nrow(filter_aux_data("ppp", ppp, id)), 2L)
})
