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
# lookup fails with this error).
local_github <- function(sha = "sha-saved", error = NULL,
                         env = parent.frame()) {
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
