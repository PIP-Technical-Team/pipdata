# Check C3 of the plan of 2026-12-15 (save by purpose): GROUP files become
# synthetic data. Points come from wbpip's example grouped data.

# A cleaned GROUP table as pd_dlw_clean() returns it: Lorenz points per
# area and the attributes the check before saving needs.
synth_test_group_table <- function(areas = "") {
  example <- wbpip::grouped_data_ex2
  rows <- lapply(areas, function(area_value) {
    points <- data.table::data.table(
      welfare = example$welfare,
      weight = example$weight,
      area = area_value
    )
    wbpip::gd_clean_data(
      points, "welfare", "weight", gd_type = 2, quiet = TRUE
    )
  })
  gd <- data.table::rbindlist(rows)
  data.table::setattr(gd, "class", c("pipgd", "data.table", "data.frame"))
  attributes_wanted <- list(
    survey_id = "CHN_2016_CNIHS_V01_M_V01_A_GMD_GROUP",
    country_code = "CHN",
    survey_acronym = "CNIHS",
    surveyid_year = 2016,
    welfare_type = "consumption",
    reporting_level = if (length(areas) > 1L) "2" else "1",
    distribution_type = "aggregate",
    gd_type = "T05",
    use_groupdata = 1,
    ppp_data_level = "national",
    cpi_data_level = "national",
    pop_data_level = "national",
    gdp_data_level = "national",
    pce_data_level = "national",
    aux_data_levels = "same"
  )
  for (name in names(attributes_wanted)) {
    data.table::setattr(gd, name, attributes_wanted[[name]])
  }
  gd
}

synth_test_gdm <- function(levels = "national", monthly = 300) {
  data.table::data.table(
    country_code = "CHN",
    year = 2016L,
    reporting_level = levels,
    welfare_type = "consumption",
    survey_mean_lcu = monthly
  )
}

test_that("a national GROUP file becomes synthetic data that passes the checks", {
  clean <- list(CHN_2016_CNIHS_CON_GROUP = synth_test_group_table())

  out <- pd_synth_group_files(clean, synth_test_gdm())

  synth <- out$CHN_2016_CNIHS_CON_GROUP
  expect_identical(nrow(synth), 100000L)
  expect_true(all(synth$welfare > 0))
  expect_true(all(synth$weight == 1))
  # 300 a month is 300 * 12 / 365 a day.
  expect_equal(
    collapse::fmean(synth$welfare, w = synth$weight),
    300 * 12 / 365,
    tolerance = 0.001
  )
  expect_identical(attr(synth, "survey_id"), "CHN_2016_CNIHS_V01_M_V01_A_GMD_GROUP")
  expect_identical(attr(synth, "gd_type"), "T05")
  expect_true(isTRUE(attr(synth, "synthetic")))
  expect_s3_class(synth, "pipgd")
  expect_no_error(pd_validate_clean_output(out))
})

test_that("an urban and rural GROUP file gets one synthetic set per area", {
  clean <- list(
    CHN_2016_CNIHS_CON_GROUP = synth_test_group_table(c("rural", "urban"))
  )
  gdm <- synth_test_gdm(c("rural", "urban"), monthly = c(844.148, 1923.24))

  synth <- pd_synth_group_files(clean, gdm)$CHN_2016_CNIHS_CON_GROUP

  expect_identical(
    synth[, .N, by = area][order(area)]$N,
    c(100000L, 100000L)
  )
  area_means <- synth[, .(mean = collapse::fmean(welfare, w = weight)), by = area]
  data.table::setorder(area_means, area)
  expect_equal(
    area_means$mean,
    c(844.148, 1923.24) * 12 / 365,
    tolerance = 0.001
  )
})

test_that("other modules pass through unchanged", {
  micro <- data.table::data.table(welfare = c(1, 2), weight = c(1, 1))
  data.table::setattr(micro, "class", c("pipmd", "data.table", "data.frame"))
  clean <- list(COL_2018_GEIH_INC_GPWG = micro)

  expect_identical(pd_synth_group_files(clean, NULL), clean)
})

test_that("a GROUP file without its gdm mean fails with a recorded reason", {
  clean <- list(
    CHN_2016_CNIHS_CON_GROUP = synth_test_group_table(c("rural", "urban"))
  )

  expect_error(
    pd_synth_group_files(clean, synth_test_gdm("rural")),
    class = "pipdata_clean_validation_error"
  )
  expect_error(
    pd_synth_group_files(clean, NULL),
    class = "pipdata_clean_validation_error"
  )
  # The run records it and goes on with the next survey.
  failure <- rlang::catch_cnd(pd_synth_group_files(clean, NULL))
  expect_false(pd_is_run_failure(failure))
})

test_that("synthetic data far from the gdm mean are refused", {
  synth <- data.table::data.table(welfare = c(1, 2, 3), weight = 1)

  expect_no_error(pd_check_synth_area(synth, 2.001, "national", "X"))
  expect_error(
    pd_check_synth_area(synth, 2.01, "national", "X"),
    class = "pipdata_clean_validation_error"
  )
  expect_error(
    pd_check_synth_area(
      data.table::data.table(welfare = c(NA, 4), weight = 1),
      4, "national", "X"
    ),
    class = "pipdata_clean_validation_error"
  )
})

test_that("negative incomes of a very unequal survey stay as zero", {
  # The curve fitted to a very unequal survey can start below zero. The mean
  # is still the gdm mean, and deflation raises the zeros to the minimum.
  daily_mean <- 300 * 12 / 365
  local_mocked_bindings(
    sd_create_synth_vector = function(...) {
      data.table::data.table(
        welfare = c(-0.001, 0.001, 1.5 * daily_mean, 1.5 * daily_mean),
        weight = c(1, 1, 1, 1)
      )[, welfare := welfare * daily_mean / mean(welfare)]
    },
    .package = "wbpip"
  )
  clean <- list(CHN_2016_CNIHS_CON_GROUP = synth_test_group_table())

  out <- pd_synth_group_files(clean, synth_test_gdm())
  synth <- out$CHN_2016_CNIHS_CON_GROUP

  expect_identical(nrow(synth), 4L)
  expect_identical(synth$welfare[1], 0)
  expect_true(all(synth$welfare[-1] > 0))
  expect_no_error(pd_validate_clean_output(out))
})

test_that("the clean step records a GROUP survey without gdm mean and returns", {
  survey_id <- "CHN_2016_CNIHS_V01_M_V01_A_GMD_GROUP"
  clean <- list(
    CHN_2016_CNIHS_CON_GROUP = synth_test_group_table(c("rural", "urban"))
  )
  testthat::local_mocked_bindings(
    inv_dlw_load = function(...) data.table::data.table(),
    pd_cpfw_merge = function(...) list(),
    pd_dlw_clean = function(...) clean,
    .package = "pipdata"
  )
  action <- data.table::data.table(
    stage = "clean", entity_id = survey_id, survey_id = survey_id,
    expected_pip_ids = list("CHN_2016_CNIHS_CON_GROUP")
  )
  inv_row <- data.table::data.table(
    survey_id = survey_id, status = "valid", data_available = "Yes"
  )
  execution <- list(snapshot = list(aux = list(objects = list(
    pfw = data.table::data.table(),
    gdm = synth_test_gdm("rural")
  ))))

  result <- pd_execute_clean(action, inv_row, execution, recode_spec = NULL)

  expect_false(result$success)
  expect_identical(result$condition$code, "pipdata_clean_validation_error")
  expect_match(result$condition$message, "urban")
})

test_that("a new gdm mean replans that GROUP survey only", {
  fixture <- c4_pipeline_fixture()
  # A CHN 2016 GROUP survey; the fixture's gdm has its rural mean.
  group_survey <- "CHN_2016_CNIHS_V01_M_V01_A_GMD_GROUP"
  c4_pipeline_change_aux(fixture, "pfw", function(pfw) {
    data.table::rbindlist(list(pfw, data.table::data.table(
      country_code = "CHN", surveyid_year = 2016L,
      survey_year = 2016, reporting_year = 2016L, survey_acronym = "CNIHS",
      welfare_type = "consumption", inpovcal = 1L, cpi_domain = 1L,
      ppp_domain = 1L, gdp_domain = 1L, pce_domain = 1L, pop_domain = 1L,
      cpi_domain_var = "urban", ppp_domain_var = "urban"
    )))
  })
  inv <- data.table::rbindlist(list(
    fixture$inv,
    fixture$inv[1L][, `:=`(
      survey_id = group_survey,
      latest_version_id = "dlw-2016-v1",
      content_hash = "dlw-CHN-2016-h1",
      file_path = paste0(group_survey, ".qs2"),
      country_code = "CHN",
      surveyid_year = 2016L,
      survey_acronym = "CNIHS",
      module = "GROUP",
      tool = "PC"
    )]
  ))
  first <- c4_pipeline_run(fixture, inv = inv, clean_only = TRUE)
  expect_identical(first$counters$workers$clean, group_survey)

  # Same tables: nothing to do.
  same <- c4_pipeline_run(fixture, inv = inv, clean_only = TRUE)
  expect_identical(same$counters$workers$clean, character())

  # A gdm row of another country changes nothing here.
  c4_pipeline_change_aux(fixture, "gdm", function(gdm) {
    data.table::rbindlist(list(gdm, data.table::data.table(
      country_code = "BGD", year = 1983L, reporting_level = "national",
      welfare_type = "consumption", survey_mean_lcu = 300
    )))
  })
  other <- c4_pipeline_run(fixture, inv = inv, clean_only = TRUE)
  expect_identical(other$counters$workers$clean, character())

  # A new rural mean for CHN 2016 cleans that survey again, and only it.
  c4_pipeline_change_aux(fixture, "gdm", function(gdm) {
    gdm[country_code == "CHN" & year == 2016L, survey_mean_lcu := 900]
    gdm
  })
  changed <- c4_pipeline_run(fixture, inv = inv, clean_only = TRUE)

  expect_identical(changed$counters$workers$clean, group_survey)
  units <- c4_pipeline_units(changed$result)
  expect_identical(units[survey_id == group_survey, status], "success")
  expect_setequal(units[survey_id != group_survey, unique(status)], "cached")
})

test_that("an index on the points does not reach the synthetic data", {
  gd <- synth_test_group_table(c("urban", "rural"))
  # A subset by area makes data.table keep an index on `area`.
  invisible(gd[area == "urban"])
  clean <- list(CHN_2016_CNIHS_CON_GROUP = gd)
  gdm <- synth_test_gdm(c("rural", "urban"), monthly = c(844.148, 1923.24))

  synth <- pd_synth_group_files(clean, gdm)$CHN_2016_CNIHS_CON_GROUP

  expect_null(attr(synth, "index"))
  expect_null(attr(synth, "sorted"))
  expect_identical(synth[area == "rural", .N], 100000L)
})

test_that("a file without area takes the survey's only gdm mean", {
  # An urban-only survey: gdm has its urban mean, the file has no area.
  clean <- list(CHN_2016_CNIHS_CON_GROUP = synth_test_group_table())
  gdm <- synth_test_gdm("urban", monthly = 600)

  synth <- pd_synth_group_files(clean, gdm)$CHN_2016_CNIHS_CON_GROUP

  expect_equal(
    collapse::fmean(synth$welfare, w = synth$weight),
    600 * 12 / 365,
    tolerance = 0.001
  )
  # The rows are labelled with the area of that mean.
  expect_identical(unique(synth$area), "urban")
  # With two gdm means and no area, the survey is refused.
  expect_error(
    pd_synth_group_files(clean, synth_test_gdm(c("rural", "urban"))),
    class = "pipdata_clean_validation_error"
  )
})

test_that("a wbpip fit error is recorded as a validation error", {
  clean <- list(CHN_2016_CNIHS_CON_GROUP = synth_test_group_table())
  testthat::local_mocked_bindings(
    sd_create_synth_vector = function(...) stop("no Lorenz fit"),
    .package = "wbpip"
  )

  expect_error(
    pd_synth_group_files(clean, synth_test_gdm()),
    class = "pipdata_clean_validation_error",
    regexp = "no Lorenz fit"
  )
})

test_that("PFW use_groupdata decides whether a GROUP survey is saved", {
  survey_id <- "CHN_2016_CNIHS_V01_M_V01_A_GMD_GROUP"
  # The clean step with its real PFW merge and cleaning; only the load, the
  # other auxiliary metadata and the save are replaced.
  testthat::local_mocked_bindings(
    inv_dlw_load = function(...) {
      example <- wbpip::grouped_data_ex2
      raw <- data.table::data.table(
        welfare = example$welfare, weight = example$weight, gd_type = "T02"
      )
      raw <- survey_id_to_attr(raw, survey_id)
      data.table::setattr(raw, "class", c("pipgd", "data.table", "data.frame"))
      raw
    },
    pd_aux_attr = function(clean, ...) lapply(clean, function(x) list()),
    pd_assert_execution_fence = function(...) invisible(TRUE),
    pd_assert_write_allowed = function(...) invisible(NULL),
    pd_save_receipt = function(x, id, ...) {
      list(success = TRUE, version_id = "v1", error = NA_character_)
    },
    pd_log_clean_save = function(...) invisible(TRUE),
    .package = "pipdata"
  )
  action <- data.table::data.table(
    stage = "clean", entity_id = survey_id, survey_id = survey_id,
    expected_pip_ids = list("CHN_2016_CNIHS_CON_GROUP"),
    input_hash = "input", code_hash = "code"
  )
  inv_row <- data.table::data.table(
    survey_id = survey_id, status = "valid", data_available = "Yes"
  )
  run_clean <- function(use_groupdata) {
    pfw <- data.table::data.table(
      country_code = "CHN", surveyid_year = 2016, survey_acronym = "CNIHS",
      welfare_type = "consumption", inpovcal = 1, use_groupdata = use_groupdata,
      cpi_domain = 1, ppp_domain = 1, gdp_domain = 1, pce_domain = 1,
      pop_domain = 1
    )
    execution <- list(snapshot = list(aux = list(objects = list(
      pfw = pfw, gdm = synth_test_gdm()
    ))))
    pd_execute_clean(action, inv_row, execution, recode_spec = NULL)
  }

  used <- run_clean(1)
  expect_true(used$success)
  expect_identical(used$receipts$pip_id, "CHN_2016_CNIHS_CON_GROUP")

  unused <- run_clean(0)
  expect_false(unused$success)
  expect_identical(nrow(unused$receipts), 0L)
  expect_match(unused$condition$message, "use_groupdata is not 1")
})

test_that("the synthetic mean is checked on the incomes that will be saved", {
  low <- -1
  high <- 3
  local_mocked_bindings(
    sd_create_synth_vector = function(welfare, population, mean, nobs) {
      data.table::data.table(welfare = c(low, high) * mean, weight = 1)
    },
    .package = "wbpip"
  )
  clean <- list(X = synth_test_group_table())
  # Before replacing the negative value the mean is exact. After it the
  # mean is 50 percent too high.
  expect_error(
    pd_synth_group_files(clean, synth_test_gdm()),
    "Synthetic mean", class = "pipdata_clean_validation_error"
  )
  high <- 2.001
  low <- -0.001
  out <- pd_synth_group_files(clean, synth_test_gdm())
  expect_equal(out$X$welfare, c(0, 2.001 * (300 * 12 / 365)))
  high <- 2
  for (low in c(NA_real_, NaN, Inf, -Inf)) {
    expect_error(
      pd_synth_group_files(clean, synth_test_gdm()),
      "not all finite", class = "pipdata_clean_validation_error"
    )
  }
})
