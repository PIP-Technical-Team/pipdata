# The group data type of a GROUP file comes from the survey file, else from
# gdm (decision of 2026-12-16, pipsystem handoff m3-gd-type-source).

# A GROUP survey table as pd_cpfw_merge() returns it, before cleaning.
gd_type_test_table <- function(gd_type = NULL) {
  gd <- data.table::data.table(
    welfare = c(10, 20, 30),
    weight = c(30, 40, 30)
  )
  data.table::setattr(gd, "class", c("pipgd", "data.table", "data.frame"))
  data.table::setattr(gd, "country_code", "COL")
  data.table::setattr(gd, "surveyid_year", 1988)
  if (!is.null(gd_type)) {
    data.table::setattr(gd, "gd_type", gd_type)
  }
  gd
}

gd_type_test_gdm <- function(gd_type = "T05") {
  data.table::data.table(
    country_code = c("COL", "BGD"),
    year = c(1988L, 1988L),
    reporting_level = c("urban", "national"),
    gd_type = c(gd_type, "T02")
  )
}

test_that("a GROUP file without a type takes the gdm type", {
  merged <- list(COL_1988 = gd_type_test_table())

  filled <- pd_fill_gd_type(merged, gd_type_test_gdm())

  expect_identical(attr(filled$COL_1988, "gd_type"), "T05")
  expect_identical(get_gd_type(filled$COL_1988), 5)
})

test_that("a lower-case gdm type is read as the same type", {
  merged <- list(COL_1988 = gd_type_test_table())

  filled <- pd_fill_gd_type(merged, gd_type_test_gdm("t05"))

  expect_identical(get_gd_type(filled$COL_1988), 5)
})

test_that("a GROUP file keeps its own type", {
  merged <- list(COL_1988 = gd_type_test_table("T02"))

  filled <- pd_fill_gd_type(merged, gd_type_test_gdm("T05"))

  expect_identical(attr(filled$COL_1988, "gd_type"), "T02")
})

test_that("a survey with no single gdm type still stops with gd_type_miss", {
  no_row <- gd_type_test_gdm()[country_code != "COL"]
  two_types <- data.table::rbindlist(list(
    gd_type_test_gdm("T05"),
    gd_type_test_gdm("T01")[country_code == "COL"]
  ))

  for (gdm in list(NULL, no_row, two_types)) {
    filled <- pd_fill_gd_type(list(COL_1988 = gd_type_test_table()), gdm)
    expect_null(attr(filled$COL_1988, "gd_type"))
    expect_error(get_gd_type(filled$COL_1988), class = "gd_type_miss")
  }
})

test_that("other modules are left alone", {
  md <- data.table::data.table(welfare = 1, weight = 1)
  data.table::setattr(md, "class", c("pipmd", "data.table", "data.frame"))

  filled <- pd_fill_gd_type(list(COL_1988_GPWG = md), gd_type_test_gdm())

  expect_null(attr(filled$COL_1988_GPWG, "gd_type"))
})

test_that("the clean step cleans a GROUP file with the gdm type", {
  survey_id <- "COL_1988_ENH_V01_M_V01_A_GMD_GROUP"
  seen_type <- NULL
  testthat::local_mocked_bindings(
    inv_dlw_load = function(...) data.table::data.table(),
    pd_cpfw_merge = function(...) list(COL_1988 = gd_type_test_table()),
    pd_dlw_clean = function(merged, ...) {
      seen_type <<- attr(merged$COL_1988, "gd_type")
      rlang::abort("stop after the clean call", class = "gd_type_test_stop")
    },
    .package = "pipdata"
  )
  action <- data.table::data.table(
    stage = "clean", entity_id = survey_id, survey_id = survey_id,
    expected_pip_ids = list("COL_1988_ENH_INC_GROUP")
  )
  inv_row <- data.table::data.table(
    survey_id = survey_id, status = "valid", data_available = "Yes"
  )
  execution <- list(snapshot = list(aux = list(objects = list(
    pfw = data.table::data.table(),
    gdm = gd_type_test_gdm()
  ))))

  try(
    pd_execute_clean(action, inv_row, execution, recode_spec = NULL),
    silent = TRUE
  )

  expect_identical(seen_type, "T05")
})
