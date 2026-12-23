test_that("each welfare file takes its own PFW row in either order or alone", {
  pd_env_set("process_survey_id", "AAA_2021_S")
  withr::defer(pd_env_rm("process_survey_id"))
  local_mocked_bindings(log_add = function(...) NULL, .package = "pipfun")
  dt <- data.table::data.table(welfare = c(10, 20), alt = c(1, 2), weight = 1)
  data.table::setattr(dt, "class", c("pipmd", class(dt)))
  data.table::setattr(dt, "country_code", "AAA")
  data.table::setattr(dt, "surveyid_year", 2021L)
  data.table::setattr(dt, "survey_acronym", "S")
  data.table::setattr(dt, "module", "GPWG")
  pfw <- data.table::data.table(
    country_code = "AAA", surveyid_year = 2021L, survey_acronym = "S",
    welfare_type = c("consumption", "income"), is_alt_welf = c(TRUE, FALSE),
    oth_welfare1_var = "alt", inpovcal = 1L,
    survey_year = c(2021, 2020.5), reporting_year = c(2021, 2020),
    use_imputed = c(0, 1), pop_domain = c(2, 1),
    cpi_domain = 1, ppp_domain = 1, gdp_domain = 1, pce_domain = 1
  )

  for (rows in list(1:2, 2:1, 2L)) {
    out <- pd_cpfw_merge(dt, pfw[rows])
    expect_length(out, length(rows))
    income <- out$AAA_2021_S_INC_GPWG
    expect_equal(income$welfare, c(10, 20))
    expect_equal(attr(income, "survey_year"), 2020.5)
    expect_equal(attr(income, "reporting_year"), 2020)
    expect_identical(attr(income, "pop_data_level"), "national")
    expect_identical(attr(income, "distribution_type"), "imputed")
    if (length(rows) == 2L) {
      consumption <- out$AAA_2021_S_CON_GPWG
      expect_equal(consumption$welfare, c(1, 2))
      expect_equal(attr(consumption, "survey_year"), 2021)
      expect_equal(attr(consumption, "reporting_year"), 2021)
      expect_identical(attr(consumption, "pop_data_level"), "area")
      expect_identical(attr(consumption, "distribution_type"), "micro")
    }
  }
  expect_error(pd_cpfw_merge(dt, pfw[c(1, 2, 1)]), class = "no_unq_pfw")
})

test_that("unnamed, repeated or unmatched files and PFW rows are refused", {
  row <- data.table::data.table(cache_id = "a")
  pfw <- list(a = row)
  files <- list(a = data.table::data.table())
  local_mocked_bindings(
    get_country_pfw = function(...) pfw,
    pd_split_alt_welfare = function(...) files,
    cpfw_merge = function(...) NULL,
    .package = "pipdata"
  )
  for (bad in list(unname(pfw), c(pfw, pfw), list(b = row),
                   setNames(pfw, ""), setNames(pfw, NA_character_))) {
    pfw <- bad
    expect_error(pd_cpfw_merge(NULL, NULL), class = "no_unq_pfw")
    pfw <- list(a = row)
    files <- bad
    expect_error(pd_cpfw_merge(NULL, NULL), class = "no_unq_pfw")
    files <- list(a = data.table::data.table())
  }
})
