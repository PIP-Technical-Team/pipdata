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
    use_microdata = c(1L, 1L, 0L, 1L),
    use_groupdata = c(0L, 0L, 1L, 0L),
    use_bin = 0L,
    use_imputed = 0L,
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
    welfare_ppp_2017_01_01 = welfare / 2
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
  expect_identical(mean$ppp_year, c(2017L, 2021L))
  # (8 * 2 + 2 * 1) / 3 = 6
  expect_equal(mean[ppp_year == 2021, mean], 6)
  expect_equal(mean[ppp_year == 2017, mean], 3)
  expect_identical(unique(mean$reporting_level), "national")
  expect_identical(unique(mean$version_id_deflated),
                   master$version_id_deflated[[1L]])

  shares <- read_estimate("decile_shares")[ppp_year == 2021]
  expect_identical(shares$decile, 1:10)
  expect_equal(sum(shares$share), 1)

  # Each PPP year has its own lines.
  poverty <- read_estimate("poverty")
  expect_identical(
    poverty$poverty_line, c(2.15, 3.65, 6.85, 3, 4.2, 8.3)
  )
  poverty <- poverty[ppp_year == 2021]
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
  local_mocked_bindings(.PD_POVERTY_LINES = list("2017" = 5, "2021" = 5))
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

test_that("a year without lines fails only poverty for the whole file", {
  local_estimate_stores()
  survey <- data.table::data.table(
    welfare_ppp_2021_01_02 = c(2, 8),
    welfare_ppp_2005_01_01 = c(1, 4),
    weight = c(1, 2)
  )
  saved <- pipload::pip_write(
    survey, COL, alias = "pip_deflated", verbose = FALSE
  )
  master <- data.table::data.table(
    pip_id = COL, version_id_deflated = saved$version_id
  )
  result <- pd_survey_estimates(master = master, verbose = FALSE)
  expect_identical(result$files[status == "failed", estimate], "poverty")
  expect_match(result$files[estimate == "poverty", message], "2005")
  expect_equal(read_estimate("mean")[ppp_year == 2005, mean], 3)
  expect_identical(nrow(read_estimate("poverty")), 0L)
})

test_that("an empty selection saves empty tables with all their columns", {
  local_estimate_stores()
  master <- write_adjusted(COL, c(2, 8), c(1, 2))
  first <- pd_survey_estimates(master = master[0], verbose = FALSE)
  expect_identical(nrow(first$files), 0L)
  expect_false(anyNA(first$tables$version_id))
  empty <- lapply(names(.PD_ESTIMATES), read_estimate)
  expect_true(all(vapply(empty, nrow, integer(1)) == 0L))

  pd_survey_estimates(master = master, verbose = FALSE)
  filled <- lapply(names(.PD_ESTIMATES), read_estimate)
  expect_identical(lapply(empty, names), lapply(filled, names))
  cleared <- pd_survey_estimates(master = master[0], verbose = FALSE)
  expect_true(all(cleared$tables$rows == 0L))
  expect_identical(nrow(read_estimate("mean")), 0L)
})

test_that("PFW coverage changes even when the new level was already present", {
  local_estimate_stores()
  master <- rbind(
    write_adjusted(COL, c(2, 8), c(1, 2)),
    write_adjusted(CHN, c(1, 3, 10), c(1, 1, 2), c("rural", "rural", "urban"))
  )
  run <- function() {
    pd_survey_estimates(master = master, estimates = "mean", verbose = FALSE)
  }
  run()
  pfw <- pipload::pip_read("pfw", alias = "aux", verbose = FALSE)
  pfw[country_code == "COL", survey_coverage := "rural"]
  pfw[country_code == "CHN", survey_coverage := "urban"]
  pipload::pip_write(pfw, "pfw", alias = "aux", verbose = FALSE)

  expect_identical(unique(run()$files$status), "calculated")
  table <- read_estimate("mean")[ppp_year == 2021]
  expect_identical(table[pip_id == COL, reporting_level], "rural")
  expect_identical(table[pip_id == CHN, reporting_level], c("rural", "urban"))
  expect_identical(table[pip_id == CHN & reporting_level == "urban", mean], 10)
  expect_identical(unique(table[pip_id == CHN, coverage]), "urban")
  expect_identical(unique(run()$files$status), "current")
})

test_that("incomplete results are replaced as a whole for just that file", {
  local_estimate_stores()
  master <- rbind(
    write_adjusted(COL, c(2, 8), c(1, 2)),
    write_adjusted(
      CHN, c(1, 3, 8, 10), c(1, 1, 2, 1),
      c("rural", "rural", "urban", "urban")
    )
  )
  pd_survey_estimates(master = master, verbose = FALSE)
  check_repair <- function(name, damage, countries = NULL) {
    correct <- read_estimate(name)
    broken <- damage(data.table::copy(correct))
    pipload::pip_write(
      broken, paste0("estimate_", name), alias = "pip_inv", verbose = FALSE
    )
    result <- pd_survey_estimates(
      countries = countries, master = master, estimates = name, verbose = FALSE
    )
    expect_identical(statuses(result, CHN), "calculated")
    if (is.null(countries)) {
      expect_identical(statuses(result, COL), "current")
    }
    expect_equal(read_estimate(name), correct)
  }
  check_repair("mean", function(x) rbind(x, x[pip_id == CHN][1]))
  check_repair("mean", function(x) {
    x[reporting_level == "urban", method := "old"]
  })
  check_repair("mean", function(x) {
    x[reporting_level == "urban", version_id_deflated := "old"]
  })
  check_repair("mean", function(x) {
    x[reporting_level != "rural" | ppp_year != 2021]
  })
  check_repair("mean", function(x) {
    x[pip_id != CHN | reporting_level != "national"]
  })
  check_repair("mean", function(x) {
    x[reporting_level == "urban", mean := NA_real_]
  })
  check_repair("mean", function(x) {
    x[reporting_level == "urban", country_code := NA_character_]
  }, countries = "CHN")
  check_repair("decile_shares", function(x) {
    x[reporting_level != "rural" | decile != 2]
  })
  check_repair("decile_shares", function(x) {
    x[pip_id == CHN & decile == 3, decile := 11L]
  })
  check_repair("poverty", function(x) {
    x[pip_id == CHN & poverty_line == 3, poverty_line := 9]
  })
  check_repair("poverty", function(x) {
    x[pip_id == CHN & poverty_line == 4.2, ppp_year := 2017L]
  })
})

# findGlobals sees unqualified calls, including function arguments to vapply.
# Walk the qualified calls too, starting at the actual estimate calculation.
estimate_calls <- function(compute) {
  packages <- c("pipster", "wbpip")
  seen <- character()
  visit <- function(package, name) {
    id <- paste0(package, "::", name)
    if (package %in% packages && !id %in% seen) {
      seen <<- c(seen, id)
      walk(getFromNamespace(name, package), package)
    }
  }
  walker <- codetools::makeCodeWalker(
    handler = function(op, w) {
      if (op %in% c("::", ":::")) {
        function(e, w) visit(as.character(e[[2L]]), as.character(e[[3L]]))
      }
    },
    leaf = function(e, w) NULL
  )
  walk <- function(fn, package) {
    codetools::walkCode(body(fn), walker)
    globals <- codetools::findGlobals(fn)
    members <- ls(asNamespace(package), all.names = TRUE)
    for (name in intersect(globals, members)) {
      if (is.function(getFromNamespace(name, package))) {
        visit(package, name)
      }
    }
  }
  walk(compute, "pipdata")
  seen
}

test_that("each method lists every pipster and wbpip call it depends on", {
  for (name in names(.PD_ESTIMATES)) {
    estimate <- .PD_ESTIMATES[[name]]
    listed <- unlist(Map(
      function(package, fns) paste0(package, "::", fns),
      names(estimate$functions), estimate$functions
    ))
    missing <- setdiff(estimate_calls(estimate$compute), listed)
    expect_equal(missing, character(), info = name)
  }
})

test_that("the method changes with row selection, ordering and area rules", {
  original <- pd_estimate_method("mean")
  functions <- c("pd_estimate_file", "pd_estimate_levels", "data_level_column")
  for (name in functions) {
    local({
      bindings <- stats::setNames(list(function(...) NULL), name)
      testthat::local_mocked_bindings(!!!bindings, .package = "pipdata")
      expect_false(identical(pd_estimate_method("mean"), original), info = name)
    })
  }
})

test_that("imputation labels follow each area's rows and each price order", {
  local_estimate_stores()
  # In each area one draw is equal and the other has a Gini of 1/4.
  survey <- data.table::data.table(
    area = rep(c("urban", "rural"), each = 4),
    sim = rep(c(2, 1), 4),
    weight = rep(c(1, 3), 4),
    welfare_ppp_2021_01_02 = c(9, 4, 3, 4, 12, 2, 4, 2),
    welfare_ppp_2017_01_01 = c(3, 8, 9, 8, 4, 5, 12, 5)
  )
  data.table::setattr(survey, "pop_data_level", "area")
  data.table::setattr(survey, "distribution_type", "imputed")
  saved <- pipload::pip_write(
    survey, COL, alias = "pip_deflated", verbose = FALSE
  )
  master <- data.table::data.table(
    pip_id = COL, version_id_deflated = saved$version_id
  )
  pd_survey_estimates(
    master = master, estimates = c("gini", "mean"), verbose = FALSE
  )
  gini <- read_estimate("gini")
  expect_equal(gini[reporting_level != "national", gini], rep(0.125, 4))
  means <- read_estimate("mean")
  expect_equal(means[reporting_level == "national", mean], c(6.75, 5))
})

test_that("PFW selects one module, including for imputed microdata", {
  local_estimate_stores()
  pfw <- pipload::pip_read("pfw", alias = "aux", verbose = FALSE)
  pfw[country_code == "COL", use_imputed := 1L]
  ids <- c(COL, sub("GPWG", "BIN", COL), sub("GPWG", "HIST", COL),
           sub("GPWG", "HIST", ARG), CHN, sub("GROUP", "GPWG", CHN))
  master <- data.table::data.table(pip_id = ids, version_id_deflated = "v1")
  files <- pd_release_processed_files(master, pd_release_pfw_keys(pfw, NULL))
  expect_setequal(pd_estimate_inputs(files, pfw)$pip_id, ids[c(1, 4, 5)])

  pfw[country_code == "COL", `:=`(
    use_microdata = 0L, use_imputed = 0L, use_bin = 1L
  )]
  expect_setequal(pd_estimate_inputs(files, pfw)$pip_id, ids[c(2, 4, 5)])
})

test_that("all seven tables drop old choices only in the countries run", {
  local_estimate_stores()
  ids <- c(COL, ARG, sub("GPWG", "BIN", COL), sub("GPWG", "HIST", ARG))
  master <- data.table::rbindlist(lapply(ids, write_adjusted,
                                        welfare = c(2, 8), weight = c(1, 2)))
  pd_survey_estimates(master = master[1:2], verbose = FALSE)
  original <- lapply(stats::setNames(nm = names(.PD_ESTIMATES)), read_estimate)
  # Recreate the extra rows saved before selection by PFW.
  old <- lapply(original, function(table) {
    extra <- data.table::copy(table)
    extra[, pip_id := ids[match(pip_id, ids) + 2L]]
    extra[, module := sub("^.*_", "", pip_id)]
    extra[, version_id_deflated := master$version_id_deflated[match(pip_id, ids)]]
    rbind(table, extra)
  })
  pd_estimate_save(old)

  limited <- pd_survey_estimates("COL", master, verbose = FALSE)
  expect_identical(unique(limited$files$status), "current")
  for (name in names(old)) {
    expect_equal(read_estimate(name), old[[name]][pip_id != ids[3]])
  }
  full <- pd_survey_estimates(master = master, verbose = FALSE)
  expect_identical(unique(full$files$status), "current")
  for (name in names(original)) {
    expect_equal(read_estimate(name), original[[name]])
  }
})
