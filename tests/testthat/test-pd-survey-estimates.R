# Temporary stores for the files the estimates stage reads and writes. The
# stores that were registered before the test are put back after it.
local_estimate_stores <- function(env = parent.frame()) {
  registry <- getFromNamespace(".stamp_aliases", "stamp")
  aliases <- c("aux", "pip_pc", "pip_tm", "pip_deflated", "pip_inv", "piplog")
  previous <- mget(aliases, envir = registry, ifnotfound = list(NULL))
  withr::defer(
    {
      for (alias in aliases) {
        if (is.null(previous[[alias]])) {
          if (exists(alias, envir = registry, inherits = FALSE)) {
            rm(list = alias, envir = registry)
          }
        } else {
          assign(alias, previous[[alias]], envir = registry)
        }
      }
    },
    envir = env
  )

  # stamp refuses to register a store name again for another folder, so the
  # names an earlier test left behind are removed first.
  root <- withr::local_tempdir(.local_envir = env)
  for (alias in aliases) {
    if (exists(alias, envir = registry, inherits = FALSE)) {
      rm(list = alias, envir = registry)
    }
    stamp::st_init(file.path(root, alias), alias = alias, verbose = FALSE)
  }

  pfw <- data.table::data.table(
    country_code = c("COL", "ARG", "CHN", "PER"),
    surveyid_year = 2020L,
    survey_acronym = c("GEIH", "EPHC", "CNIHS", "ENAHO"),
    welfare_type = c("income", "income", "consumption", "income"),
    survey_coverage = c("national", "urban", "national", "national"),
    inpovcal = c(1L, 1L, 1L, 0L)
  )
  pipload::pip_write(pfw, "pfw", alias = "aux", verbose = FALSE)
  invisible(root)
}

COL <- "COL_2020_GEIH_INC_GPWG"
ARG <- "ARG_2020_EPHC_INC_GPWG"
CHN <- "CHN_2020_CNIHS_CON_GROUP"

# One price-adjusted file, saved the way the price step saves it, and its
# row of the shared list.
write_adjusted <- function(pip_id, welfare, weight = NULL, area = NULL) {
  survey <- data.table::data.table(
    welfare_ppp_2021_01_02 = welfare,
    welfare_ppp_2005_01_01 = welfare / 2
  )
  if (!is.null(weight)) {
    survey[, weight := weight]
  }
  data.table::setattr(survey, "pop_data_level", "national")
  if (!is.null(area)) {
    survey[, area := area]
    data.table::setattr(survey, "pop_data_level", "area")
  }
  saved <- pipload::pip_write(
    survey, pip_id,
    alias = "pip_deflated", verbose = FALSE
  )
  data.table::data.table(
    pip_id = pip_id, version_id_deflated = saved$version_id
  )
}

read_estimate <- function(name) {
  table <- pipload::pip_read(
    paste0("estimate_", name), alias = "pip_inv", verbose = FALSE
  )
  data.table::as.data.table(table)
}

statuses <- function(result, id) {
  unique(result$files[result$files$pip_id == id]$status)
}

test_that("every estimate of a survey is saved in its own table", {
  local_estimate_stores()
  master <- data.table::rbindlist(list(
    write_adjusted(COL, c(8, 2), c(2, 1)),
    # The Table Maker copy of the survey, and a survey PFW does not use.
    write_adjusted("COL_2020_GEIH_INC_ALL", c(8, 2), c(2, 1)),
    write_adjusted("PER_2020_ENAHO_INC_GPWG", c(8, 2), c(2, 1))
  ))

  result <- pd_survey_estimates(master = master, verbose = FALSE)

  expect_setequal(
    result$tables$estimate,
    c(
      "mean", "median", "gini", "mld", "polarization", "decile_shares",
      "poverty"
    )
  )
  expect_identical(unique(result$files$pip_id), COL)
  expect_identical(statuses(result, COL), "calculated")

  mean <- read_estimate("mean")
  expect_identical(mean$ppp_year, c(2005L, 2021L))
  # (8 * 2 + 2 * 1) / 3 = 6
  expect_equal(mean[ppp_year == 2021, mean], 6)
  expect_equal(mean[ppp_year == 2005, mean], 3)
  expect_identical(unique(mean$reporting_level), "national")
  expect_identical(unique(mean$version_id_deflated),
                   master$version_id_deflated[[1L]])

  shares <- read_estimate("decile_shares")[ppp_year == 2021]
  expect_identical(shares$decile, 1:10)
  expect_equal(sum(shares$share), 1)

  # PIP's lines for 2021; 2005 has none, so it has no rows.
  poverty <- read_estimate("poverty")
  expect_identical(poverty$poverty_line, c(3, 4.2, 8.3))
  expect_equal(poverty$headcount, c(1 / 3, 1 / 3, 1))
})

test_that("only what changed is calculated again", {
  local_estimate_stores()
  master <- data.table::rbindlist(list(
    write_adjusted(COL, c(2, 8), c(1, 2)),
    write_adjusted(ARG, c(2, 8, 9), c(1, 2, 1))
  ))
  first <- pd_survey_estimates(master = master, verbose = FALSE)
  second <- pd_survey_estimates(master = master, verbose = FALSE)
  expect_identical(unique(second$files$status), "current")
  expect_identical(second$tables, first$tables)

  # A new price-adjusted version of one survey.
  master <- data.table::rbindlist(list(
    write_adjusted(COL, c(2, 11), c(1, 2)),
    master[pip_id == ARG]
  ))
  third <- pd_survey_estimates(master = master, verbose = FALSE)
  expect_identical(statuses(third, COL), "calculated")
  expect_identical(statuses(third, ARG), "current")
  expect_equal(read_estimate("mean")[pip_id == COL & ppp_year == 2021, mean], 8)

  # One changed line: only that estimate is calculated again.
  local_mocked_bindings(.PD_POVERTY_LINES = list("2021" = 5))
  fourth <- pd_survey_estimates(master = master, verbose = FALSE)
  again <- fourth$files[status == "calculated"]
  expect_identical(unique(again$estimate), "poverty")
  expect_identical(unique(read_estimate("poverty")$poverty_line), 5)

  # A survey that leaves the shared list leaves the tables; a run for one
  # country keeps the rows of the others.
  pd_survey_estimates(
    countries = "COL", master = master[pip_id == ARG], verbose = FALSE
  )
  expect_identical(unique(read_estimate("mean")$pip_id), ARG)
})

test_that("a survey by area has its areas and the whole country", {
  local_estimate_stores()
  master <- data.table::rbindlist(list(
    write_adjusted(CHN, c(1, 3, 10), c(1, 1, 2), c("rural", "rural", "urban")),
    write_adjusted(ARG, c(2, 8), c(1, 1), c("urban", "urban"))
  ))

  pd_survey_estimates(master = master, verbose = FALSE)
  mean <- read_estimate("mean")[ppp_year == 2021]

  expect_identical(
    mean[pip_id == CHN, stats::setNames(mean, reporting_level)],
    c(national = 6, rural = 2, urban = 10)
  )
  # One area only: PFW's coverage names it, once.
  expect_identical(mean[pip_id == ARG, reporting_level], "urban")
})

test_that("a failure stays with its file and its estimate", {
  local_estimate_stores()
  master <- data.table::rbindlist(list(
    write_adjusted(COL, c(2, 8), c(1, 2)),
    # No weight: nothing can be calculated.
    write_adjusted(ARG, c(2, 8)),
    # All zero: a mean, but no Gini index.
    write_adjusted(CHN, c(0, 0), c(1, 1))
  ))

  result <- pd_survey_estimates(master = master, verbose = FALSE)

  expect_identical(statuses(result, COL), "calculated")
  expect_identical(statuses(result, ARG), "failed")
  expect_match(result$files[pip_id == ARG]$message, "no weight column")
  china <- result$files[pip_id == CHN]
  expect_identical(china[estimate == "mean", status], "calculated")
  expect_identical(china[estimate == "gini", status], "failed")
  expect_match(china[estimate == "gini", message], "not finite")
  expect_identical(unique(read_estimate("gini")$pip_id), COL)
  expect_setequal(read_estimate("mean")$pip_id, c(COL, CHN))

  # The next run tries only what failed.
  again <- pd_survey_estimates(master = master, verbose = FALSE)
  expect_identical(statuses(again, COL), "current")
  expect_identical(statuses(again, ARG), "failed")
})

test_that("several workers and small batches give the same tables", {
  skip_on_os("windows")
  local_estimate_stores()
  master <- data.table::rbindlist(list(
    write_adjusted(COL, c(2, 8), c(1, 2)),
    write_adjusted(ARG, c(2, 8, 9), c(1, 1, 1)),
    write_adjusted(CHN, c(1, 3, 10), c(1, 1, 2), c("rural", "rural", "urban"))
  ))
  pd_survey_estimates(master = master, verbose = FALSE)
  one <- lapply(names(.PD_ESTIMATES), read_estimate)

  local_estimate_stores()
  master <- data.table::rbindlist(list(
    write_adjusted(COL, c(2, 8), c(1, 2)),
    write_adjusted(ARG, c(2, 8, 9), c(1, 1, 1)),
    write_adjusted(CHN, c(1, 3, 10), c(1, 1, 2), c("rural", "rural", "urban"))
  ))
  pd_survey_estimates(
    master = master, workers = 2L, save_every = 1L, verbose = FALSE
  )
  many <- lapply(names(.PD_ESTIMATES), read_estimate)

  drop_version <- function(tables) {
    lapply(tables, function(x) x[, !"version_id_deflated"])
  }
  expect_equal(drop_version(many), drop_version(one))
})
