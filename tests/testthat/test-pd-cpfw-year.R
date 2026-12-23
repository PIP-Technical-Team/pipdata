# The year inside a survey file: the year of the survey ID or a year PFW gives.

year_file <- function(year, surveyid_year = 2021) {
  dt <- data.table::data.table(welfare = seq_along(year), year = year)
  data.table::setattr(dt, "surveyid_year", surveyid_year)
}

year_pfw <- function(survey_year, reporting_year) {
  list(AAA_2021_SYN_INC_GPWG = data.table::data.table(
    survey_year = survey_year, reporting_year = reporting_year
  ))
}

test_that("a file may carry the year of its ID or a year of PFW", {
  # The income year, one year before the year in the name.
  expect_no_error(pd_check_file_year(year_file(2020), year_pfw(2020, 2020)))
  expect_no_error(pd_check_file_year(year_file(2021), year_pfw(2020, 2020)))
  # A survey over two calendar years: PFW gives a fraction.
  expect_no_error(
    pd_check_file_year(year_file(c(2021, 2022, NA)), year_pfw(2021.4, 2021))
  )
  # Nothing to check without a year column.
  expect_no_error(
    pd_check_file_year(year_file(2020)[, "welfare"], year_pfw(2021, 2021))
  )
})

test_that("a file with any other year is refused", {
  expect_error(
    pd_check_file_year(year_file(2019), year_pfw(2020, 2020)), class = "yr_wrng"
  )
  expect_error(
    pd_check_file_year(year_file(c(2020, 2018)), year_pfw(2020, 2020)),
    "carries the year 2018", class = "yr_wrng"
  )
})
