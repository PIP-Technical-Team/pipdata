# Temporary stores for everything the release record lists. The stores that
# were registered before the test are put back after it.
local_record_stores <- function(env = parent.frame()) {
  registry <- getFromNamespace(".stamp_aliases", "stamp")
  aliases <- c(
    "aux", "pip_pc", "pip_tm", "pip_meta", "pip_deflated", "pip_inv",
    "piplog"
  )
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
  invisible(root)
}

# Save one table and return its version and content hash.
write_one <- function(x, id, alias, metadata = list()) {
  saved <- pipload::pip_write(
    x,
    id,
    alias = alias,
    metadata = metadata,
    verbose = FALSE
  )
  return(list(
    version_id = saved$version_id,
    content_hash = saved$metadata$content_hash
  ))
}

# The GitHub file the test PFW comes from, as pipaux saves it.
PFW_GH <- list(
  file_path = "pfw.dta",
  ext = "dta",
  owner = "PIP-Technical-Team",
  repo = "aux_pfw",
  branch = "20261207_TEST",
  gh_raw_sha = "sha-saved"
)

# GitHub, replaced: the PFW file on the release branch has this SHA (or the
# lookup fails with this error). Every auxiliary table is current.
local_github <- function(sha = "sha-saved", error = NULL,
                         env = parent.frame()) {
  local_aux_state(env = env)
  testthat::local_mocked_bindings(
    pd_github_file_sha = function(owner, repo, branch, file_path) {
      if (!is.null(error)) {
        rlang::abort(error)
      }
      sha
    },
    .env = env
  )
}

# pipaux, replaced: these tables are not current (none, by default).
local_aux_state <- function(pending = character(), same_release = TRUE,
                            env = parent.frame()) {
  testthat::local_mocked_bindings(
    pd_pending_aux = function(measures) {
      found <- intersect(measures, pending)
      data.table::data.table(
        measure = found,
        status = rep("run", length(found)),
        reason = rep("request_changed", length(found))
      )
    },
    pd_aux_store_folders = function() {
      list(registered = "a", active = if (same_release) "a" else "b")
    },
    .env = env
  )
}

# CPI, PPP, population and a PFW that lists Colombia 2020 income, Colombia
# 1980 income (no file is processed for 1980) and Bolivia 2020 consumption.
# Peru 2020 is in PFW with inpovcal 0: the release does not use it.
write_aux <- function(gh = PFW_GH) {
  write_one(data.table::data.table(cpi = 1), "cpi", "aux")
  write_one(data.table::data.table(ppp = 2), "ppp", "aux")
  write_one(data.table::data.table(pop = 3), "pop", "aux")
  pfw <- data.table::data.table(
    country_code = c("COL", "COL", "PER", "BOL"),
    surveyid_year = c(2020L, 1980L, 2020L, 2020L),
    survey_acronym = c("GEIH", "ENH", "ENAHO", "EH"),
    welfare_type = c("income", "income", "income", "consumption"),
    survey_coverage = "national",
    use_microdata = 1L,
    use_groupdata = 0L,
    use_bin = 0L,
    use_imputed = 0L,
    inpovcal = c(1L, 1L, 0L, 1L)
  )
  write_one(pfw, "pfw", "aux", metadata = list(gh = gh))
  invisible(NULL)
}

# One processed file: cleaned data, metadata and price-adjusted file, and
# its row of the shared list.
write_processed <- function(pip_id, welfare, weight) {
  data <- write_one(
    data.table::data.table(welfare = welfare, weight = weight),
    pip_id,
    pd_clean_store(pip_id)
  )
  metadata <- write_one(
    data.table::data.table(pip_id = pip_id),
    pip_id,
    "pip_meta"
  )
  deflated <- write_one(
    data.table::data.table(welfare_ppp_2021_01_02 = welfare, weight = weight),
    pip_id,
    "pip_deflated"
  )
  data.table::data.table(
    pip_id = pip_id,
    version_id_data = data$version_id,
    content_hash_data = data$content_hash,
    version_id_metadata = metadata$version_id,
    content_hash_metadata = metadata$content_hash,
    version_id_deflated = deflated$version_id,
    content_hash_deflated = deflated$content_hash
  )
}

count_record_versions <- function() {
  nrow(stamp::st_versions("pip_release_record.qs2", alias = "pip_inv"))
}

test_that("the record lists the release's files and reads them back", {
  local_record_stores()
  local_github()
  write_aux()
  col_id <- "COL_2020_GEIH_INC_GPWG"
  per_id <- "PER_2020_ENAHO_INC_GPWG"
  con_id <- "COL_2020_GEIH_CON_GPWG"
  bol_id <- "BOL_2020_EH_CON_GPWG"
  master <- data.table::rbindlist(list(
    write_processed(col_id, c(1, 3), c(1, 3)),
    # Processed, but PFW does not use its survey (inpovcal 0).
    write_processed(per_id, c(2, 2), c(1, 1)),
    # Processed, but PFW lists Colombia 2020 for income only.
    write_processed(con_id, c(2, 2), c(1, 1)),
    # Consumption, and PFW lists it as consumption: recorded.
    write_processed(bol_id, c(2, 2), c(1, 1))
  ))
  pd_survey_estimates(master = master, verbose = FALSE)

  saved <- pd_release_record(master = master, verbose = FALSE)

  record <- saved$record
  expect_identical(saved$version_id, stamp::st_latest(
    "pip_release_record.qs2",
    alias = "pip_inv"
  ))
  expect_setequal(
    paste(record$kind, record$pip_id),
    c(
      "aux cpi", "aux ppp", "aux pop", "aux pfw",
      paste("estimate", names(.PD_ESTIMATES)),
      paste(c("data", "metadata", "deflated"), col_id),
      paste(c("data", "metadata", "deflated"), bol_id)
    )
  )
  expect_identical(
    record[kind == "deflated" & pip_id == col_id, version_id],
    master[pip_id == col_id, version_id_deflated]
  )
  expect_false(anyNA(record$content_hash))

  # PFW lists Colombia 1980 and no file was processed: reported.
  expect_identical(
    saved$pfw_without_files,
    data.table::data.table(
      country_code = "COL",
      surveyid_year = 1980L,
      survey_acronym = "ENH",
      welfare_type = "income"
    )
  )

  # (1 * 1 + 3 * 3) / (1 + 3) = 2.5
  mean <- pd_release_read("mean", "estimate")
  expect_identical(mean[pip_id == col_id, mean], 2.5)
  expect_setequal(mean$pip_id, c(col_id, bol_id))
  # Everyone in the Bolivian file has the same welfare: no polarization
  # index. That is reported and does not stop the record.
  expect_identical(
    saved$files_without_estimates,
    data.table::data.table(pip_id = bol_id, estimate = "polarization")
  )
  expect_identical(pd_release_read(col_id, "data")$welfare, c(1, 3))
  expect_identical(pd_release_read("cpi", "aux")$cpi, 1)

  # Outside the record: stops, whether the file exists or not.
  expect_error(
    pd_release_read(per_id, "deflated"),
    class = "pipdata_release_record_error"
  )
  expect_error(
    pd_release_read("BRA_2020_PNADC_INC_GPWG", "deflated"),
    class = "pipdata_release_record_error"
  )

  # Only stamp's exact versions of the record are accepted.
  expect_error(
    pd_release_read("mean", "estimate", record_version = -1),
    class = "pipdata_release_record_error"
  )

  # A country without processed files: nothing to record, nothing saved.
  expect_error(
    pd_release_record(countries = "BRA", master = master, verbose = FALSE),
    class = "pipdata_release_record_error"
  )

  # Nothing changed: stamp keeps the saved record.
  again <- pd_release_record(master = master, verbose = FALSE)
  expect_identical(again$version_id, saved$version_id)
  expect_identical(count_record_versions(), 1L)
})

test_that("an older record still reads the content it recorded", {
  local_record_stores()
  local_github()
  write_aux()
  pip_id <- "COL_2020_GEIH_INC_GPWG"
  master <- write_processed(pip_id, c(1, 3), c(1, 3))
  pd_survey_estimates(master = master, verbose = FALSE)
  first <- pd_release_record(master = master, verbose = FALSE)

  # A newer price-adjusted file, its estimates and a second record.
  newer <- write_one(
    data.table::data.table(welfare_ppp_2021_01_02 = c(1, 5), weight = c(1, 3)),
    pip_id,
    "pip_deflated"
  )
  master[, `:=`(
    version_id_deflated = newer$version_id,
    content_hash_deflated = newer$content_hash
  )]

  # The saved estimates are still the older file's: the record stops.
  expect_error(
    pd_release_record(master = master, verbose = FALSE),
    "another price-adjusted version",
    class = "pipdata_release_record_error"
  )
  expect_identical(count_record_versions(), 1L)

  pd_survey_estimates(master = master, verbose = FALSE)
  second <- pd_release_record(master = master, verbose = FALSE)

  expect_false(identical(first$version_id, second$version_id))
  expect_identical(count_record_versions(), 2L)
  # (1 * 1 + 5 * 3) / (1 + 3) = 4
  expect_identical(pd_release_read("mean", "estimate")$mean, 4)
  expect_identical(
    pd_release_read(
      "mean", "estimate",
      record_version = first$version_id
    )$mean,
    2.5
  )
  expect_identical(
    pd_release_read(
      pip_id,
      "deflated",
      record_version = first$version_id
    )$welfare_ppp_2021_01_02,
    c(1, 3)
  )
})

test_that("the record needs the estimate tables and reports what they lack", {
  local_record_stores()
  local_github()
  write_aux()
  ids <- c("COL_2020_GEIH_INC_GPWG", "BOL_2020_EH_CON_GPWG")
  master <- data.table::rbindlist(list(
    write_processed(ids[[1L]], c(1, 3), c(1, 3)),
    # All zero: it has a mean and no Gini index.
    write_processed(ids[[2L]], c(0, 0), c(1, 1))
  ))

  # No estimates saved yet.
  expect_error(
    pd_release_record(master = master, verbose = FALSE),
    "run the estimates stage",
    class = "pipdata_release_record_error"
  )
  expect_identical(count_record_versions(), 0L)

  # With the tables saved, the record goes through and names the estimate
  # that one file lacks.
  pd_survey_estimates(master = master, verbose = FALSE)
  saved <- pd_release_record(master = master, verbose = FALSE)
  expect_identical(
    saved$record[kind == "estimate", sort(pip_id)],
    sort(names(.PD_ESTIMATES))
  )
  missing <- saved$files_without_estimates
  expect_identical(unique(missing$pip_id), ids[[2L]])
  expect_true("gini" %in% missing$estimate)
  expect_false("mean" %in% missing$estimate)
})

test_that("the auxiliary files are found when the drive has another name", {
  # The same store, saved through one address and read through another, as
  # when macOS gives the network drive another name.
  root <- local_record_stores()
  write_aux()
  saved <- pd_release_aux_rows()

  other <- file.path(withr::local_tempdir(), "aux")
  fs::dir_copy(file.path(root, "aux"), other)
  registry <- getFromNamespace(".stamp_aliases", "stamp")
  rm(list = "aux", envir = registry)
  stamp::st_init(other, alias = "aux", verbose = FALSE)

  found <- pd_release_aux_rows()
  expect_identical(found, saved)
  expect_false(anyNA(found$version_id))

  # A measure that is not in the store has no version, and says so.
  absent <- pd_release_aux_rows(c("pfw", "gdp"))[pip_id == "gdp"]
  expect_true(is.na(absent$version_id))
  expect_match(absent$reason, "not in the auxiliary store")
})

test_that("the record stops when an auxiliary table is not current", {
  local_record_stores()
  local_github()
  write_aux()
  master <- write_processed("COL_2020_GEIH_INC_GPWG", c(1, 3), c(1, 3))
  pd_survey_estimates(master = master, verbose = FALSE)

  # Every table that the surveys read counts, also the means of grouped data
  for (table in c("cpi", "gdp", "gdm")) {
    local_aux_state(pending = table)
    expect_error(
      pd_release_record(master = master, verbose = FALSE),
      paste0(table, ": request_changed"),
      class = "pipdata_release_record_error"
    )
  }
  expect_identical(count_record_versions(), 0L)

  # A table that the surveys do not read does not stop it
  local_aux_state(pending = "npl")
  pd_release_record(master = master, verbose = FALSE)
  expect_identical(count_record_versions(), 1L)
})

test_that("the record stops when the store is that of another release", {
  local_record_stores()
  local_github()
  local_aux_state(same_release = FALSE)
  write_aux()
  master <- write_processed("COL_2020_GEIH_INC_GPWG", c(1, 3), c(1, 3))
  expect_error(
    pd_release_record(master = master, verbose = FALSE),
    "another release",
    class = "pipdata_release_record_error"
  )
  expect_identical(count_record_versions(), 0L)
})

test_that("the record stops when the saved PFW is not the file on GitHub", {
  local_record_stores()
  pip_id <- "COL_2020_GEIH_INC_GPWG"

  # The release branch moved after the aux stage saved PFW.
  local_github(sha = "sha-newer")
  write_aux()
  master <- write_processed(pip_id, c(1, 3), c(1, 3))
  pd_survey_estimates(master = master, verbose = FALSE)
  expect_error(
    pd_release_record(master = master, verbose = FALSE),
    "sha-newer",
    class = "pipdata_release_record_error"
  )

  # GitHub cannot be reached: no check, no record.
  local_github(error = "no network")
  expect_error(
    pd_release_record(master = master, verbose = FALSE),
    "no network",
    class = "pipdata_release_record_error"
  )

  expect_identical(count_record_versions(), 0L)

  # The same PFW as on GitHub: recorded.
  local_github()
  expect_no_error(pd_release_record(master = master, verbose = FALSE))
  expect_identical(count_record_versions(), 1L)
})

test_that("the record stops when the saved PFW has no GitHub file", {
  local_record_stores()
  local_github()
  write_aux(gh = list())
  master <- write_processed("COL_2020_GEIH_INC_GPWG", c(1, 3), c(1, 3))
  pd_survey_estimates(master = master, verbose = FALSE)

  expect_error(
    pd_release_record(master = master, verbose = FALSE),
    "which GitHub file",
    class = "pipdata_release_record_error"
  )
  expect_identical(count_record_versions(), 0L)
})

test_that("no processed file in PFW stops with a clear message", {
  local_record_stores()
  local_github()
  write_aux()
  master <- data.table::data.table(
    pip_id = "COL_2020_GEIH_INC_GPWG",
    version_id_deflated = NA_character_
  )

  expect_error(
    pd_release_record(master = master, verbose = FALSE),
    "no processed file",
    class = "pipdata_release_record_error"
  )
})

# Two countries with all seven estimates, sharing the saved tables.
record_pair <- function() {
  write_aux()
  master <- rbind(
    write_processed("COL_2020_GEIH_INC_GPWG", c(1, 3), c(1, 3)),
    write_processed("BOL_2020_EH_CON_GPWG", c(2, 8), c(1, 2))
  )
  pd_survey_estimates(master = master, verbose = FALSE)
  master
}

test_that("a partial method update cannot enter a full record", {
  local_record_stores()
  local_github()
  master <- record_pair()
  local_mocked_bindings(.PD_POVERTY_LINES = list("2021" = 5))
  result <- pd_survey_estimates(
    countries = "COL", estimates = "poverty", master = master, verbose = FALSE
  )
  expect_identical(result$files$status, "calculated")
  expect_error(
    pd_release_record(master = master, verbose = FALSE),
    "method.*BOL_2020_EH_CON_GPWG", class = "pipdata_release_record_error"
  )
  expect_identical(count_record_versions(), 0L)
  pd_release_record("COL", master, verbose = FALSE)
  expect_identical(pd_release_read("poverty", "estimate")$poverty_line, 5)
  full <- pd_survey_estimates(master = master, verbose = FALSE)
  expect_identical(full$files[status == "calculated", pip_id], master$pip_id[2])
  expect_no_error(pd_release_record(master = master, verbose = FALSE))
})

test_that("a record rejects changed coverage and incomplete results by file", {
  local_record_stores()
  local_github()
  master <- record_pair()
  pfw <- pipload::pip_read("pfw", alias = "aux", verbose = FALSE)
  pfw[country_code == "COL", survey_coverage := "rural"]
  write_one(pfw, "pfw", "aux", metadata = list(gh = PFW_GH))
  expect_error(
    pd_release_record(master = master, verbose = FALSE),
    "coverage.*COL_2020_GEIH_INC_GPWG", class = "pipdata_release_record_error"
  )
  pd_survey_estimates(master = master, verbose = FALSE)
  shares <- pipload::pip_read(
    "estimate_decile_shares", alias = "pip_inv", verbose = FALSE
  )
  write_one(
    shares[country_code != "BOL" | decile != 2L],
    "estimate_decile_shares", "pip_inv"
  )
  expect_error(
    pd_release_record(master = master, verbose = FALSE),
    "incomplete.*BOL_2020_EH_CON_GPWG", class = "pipdata_release_record_error"
  )
  expect_identical(count_record_versions(), 0L)
})

test_that("all poverty failures replace old results and leave means intact", {
  local_record_stores()
  local_github()
  master <- record_pair()
  original <- pd_release_record(master = master, verbose = FALSE)
  local_mocked_bindings(.PD_POVERTY_LINES = list("2021" = -1))
  result <- pd_survey_estimates(
    master = master, estimates = "poverty", verbose = FALSE
  )
  expect_identical(result$files$status, rep("failed", 2L))
  expect_false(anyNA(result$tables$version_id))
  saved <- pd_release_record(master = master, verbose = FALSE)
  expect_setequal(saved$files_without_estimates$pip_id, master$pip_id)
  expect_identical(unique(saved$files_without_estimates$estimate), "poverty")
  expect_identical(nrow(pd_release_read("poverty", "estimate")), 0L)
  expect_identical(
    saved$record[pip_id == "mean", version_id],
    original$record[pip_id == "mean", version_id]
  )
  expect_identical(
    nrow(pd_release_read("poverty", "estimate", original$version_id)), 6L
  )
})

test_that("one-country reads follow the record, even before coverage existed", {
  local_record_stores()
  local_github()
  master <- record_pair()
  saved <- pd_release_record("COL", master, verbose = FALSE)
  expect_identical(pd_release_read("mean", "estimate")$pip_id, master$pip_id[1])

  old <- pipload::pip_read("estimate_mean", alias = "pip_inv", verbose = FALSE)
  old <- old[, setdiff(names(old), "coverage"), with = FALSE]
  # An extra version of the same file must not leak into the record either.
  extra <- data.table::copy(old[country_code == "COL"])
  extra[, version_id_deflated := "another-version"]
  previous <- write_one(rbind(old, extra), "estimate_mean", "pip_inv")
  record <- saved$record
  record[kind == "estimate" & pip_id == "mean", `:=`(
    version_id = previous$version_id,
    content_hash = previous$content_hash
  )]
  historical <- write_one(record, "pip_release_record", "pip_inv")
  expect_error(
    pd_release_record("BOL", master, verbose = FALSE),
    "coverage.*BOL_2020_EH_CON_GPWG"
  )
  result <- pd_survey_estimates(
    countries = "BOL", master = master, estimates = "mean", verbose = FALSE
  )
  expect_identical(result$files$status, "calculated")
  expect_no_error(pd_release_record("BOL", master, verbose = FALSE))
  before <- pd_release_read("mean", "estimate", historical$version_id)
  expect_false("coverage" %in% names(before))
  expect_identical(before$pip_id, master$pip_id[1])
  expect_identical(before$version_id_deflated, master$version_id_deflated[1])
  expect_identical(before$mean, 2.5)
})

test_that("a stop between saves leaves a stale table until the next run", {
  local_record_stores()
  local_github()
  master <- record_pair()
  local_mocked_bindings(.PD_POVERTY_LINES = list("2021" = 5))
  old_method <- pd_estimate_method
  local_mocked_bindings(
    pd_estimate_method = function(name) {
      if (name == "mean") "new-mean" else old_method(name)
    }
  )
  save_table <- stamp::st_save
  local({
    local_mocked_bindings(
      st_save = function(x, path, ...) {
        if (identical(path, "estimate_poverty.qs2")) {
          stop("interrupted between tables")
        }
        save_table(x, path, ...)
      },
      .package = "stamp"
    )
    expect_error(
      pd_survey_estimates(
        master = master, estimates = c("mean", "poverty"), verbose = FALSE
      ),
      "interrupted between tables"
    )
  })
  mean <- pipload::pip_read("estimate_mean", alias = "pip_inv", verbose = FALSE)
  expect_identical(unique(mean$method), "new-mean")
  expect_error(
    pd_release_record(master = master, verbose = FALSE),
    "method", class = "pipdata_release_record_error"
  )
  expect_identical(count_record_versions(), 0L)
  again <- pd_survey_estimates(master = master, verbose = FALSE)
  calculated <- again$files[status == "calculated", estimate]
  expect_identical(unique(calculated), "poverty")
  expect_no_error(pd_release_record(master = master, verbose = FALSE))
  expect_identical(pd_release_read("poverty", "estimate")$poverty_line, c(5, 5))
})

test_that("the record uses the same latest table as the estimates stage", {
  local_record_stores()
  local_github()
  master <- record_pair()
  pointer <- stamp::st_catalog_query(alias = "pip_inv")
  local_mocked_bindings(.PD_POVERTY_LINES = list("2021" = 5))
  updated <- pd_survey_estimates(master = master, verbose = FALSE)
  local_mocked_bindings(
    st_catalog_query = function(...) pointer,
    .package = "stamp"
  )
  again <- pd_survey_estimates(master = master, verbose = FALSE)
  expect_identical(unique(again$files$status), "current")
  saved <- pd_release_record(master = master, verbose = FALSE)
  expect_identical(
    saved$record[pip_id == "poverty", version_id],
    updated$tables[estimate == "poverty", version_id]
  )
  expect_identical(pd_release_read("poverty", "estimate")$poverty_line, c(5, 5))
})

test_that("a wrong module is a PFW gap and never an estimate", {
  local_record_stores()
  local_github()
  write_aux()
  ids <- c("COL_2020_GEIH_INC_GPWG", "COL_2020_GEIH_INC_HIST",
           "BOL_2020_EH_CON_BIN")
  master <- data.table::rbindlist(lapply(ids, write_processed,
                                        welfare = c(2, 8), weight = c(1, 2)))
  result <- pd_survey_estimates(master = master, verbose = FALSE)
  expect_identical(unique(result$files$pip_id), ids[1])
  saved <- pd_release_record(master = master, verbose = FALSE)
  expect_setequal(saved$pfw_without_files$survey_acronym, c("ENH", "EH"))
  expect_equal(nrow(saved$files_without_estimates), 0L)
  expect_setequal(saved$record[kind == "data", pip_id], ids)
})
