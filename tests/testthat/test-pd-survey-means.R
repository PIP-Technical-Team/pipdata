# Temporary stores for the price-adjusted files, the means and the logs,
# and the two clean stores pd_survey_means() registers when they are missing.
# The stores that were registered before the test are put back after it.
local_mean_stores <- function(env = parent.frame()) {
  registry <- getFromNamespace(".stamp_aliases", "stamp")
  aliases <- c(
    "pip_pc", "pip_tm", "pip_deflated", "pip_means", "piplog"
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

# One price-adjusted file, saved the way the price step saves it. Returns
# its version.
write_adjusted <- function(pip_id, welfare, weight = NULL) {
  survey <- data.table::data.table(welfare_ppp_2021_01_02 = welfare)
  if (!is.null(weight)) {
    survey[, weight := weight]
  }
  saved <- pipload::pip_write(
    survey,
    pip_id,
    alias = "pip_deflated",
    verbose = FALSE
  )
  return(saved$version_id)
}

read_mean <- function(pip_id) {
  pipload::pip_read(pip_id, alias = "pip_means", verbose = FALSE)
}

count_mean_versions <- function(pip_id) {
  nrow(stamp::st_versions(paste0(pip_id, ".qs2"), alias = "pip_means"))
}

test_that("the mean is saved once and computed again for a new parent", {
  local_mean_stores()
  pip_id <- "COL_2020_GEIH_INC_GPWG"
  master <- data.table::data.table(
    pip_id = pip_id,
    version_id_deflated = write_adjusted(pip_id, c(1, 3), c(1, 3))
  )

  first <- pd_survey_means(master = master, verbose = FALSE)

  expect_identical(first$status, "computed")
  saved <- read_mean(pip_id)
  expect_identical(saved$pip_id, pip_id)
  expect_identical(saved$ppp_column, "welfare_ppp_2021_01_02")
  # (1 * 1 + 3 * 3) / (1 + 3) = 2.5
  expect_identical(saved$mean, 2.5)

  # Nothing changed: nothing is computed or saved.
  second <- pd_survey_means(master = master, verbose = FALSE)
  expect_identical(second$status, "current")
  expect_identical(count_mean_versions(pip_id), 1L)

  # A new version of the price-adjusted file: computed again.
  master[, version_id_deflated := write_adjusted(pip_id, c(1, 5), c(1, 3))]
  third <- pd_survey_means(master = master, verbose = FALSE)
  expect_identical(third$status, "computed")
  expect_identical(count_mean_versions(pip_id), 2L)
  # (1 * 1 + 5 * 3) / (1 + 3) = 4
  expect_identical(read_mean(pip_id)$mean, 4)
})

test_that("a file without weight is recorded and the others go on", {
  local_mean_stores()
  ids <- c(
    "COL_2019_GEIH_INC_GPWG",
    "COL_2020_GEIH_INC_GPWG",
    "COL_2021_GEIH_INC_GROUP"
  )
  master <- data.table::data.table(
    pip_id = ids,
    version_id_deflated = c(
      write_adjusted(ids[[1L]], c(1, 3)),
      write_adjusted(ids[[2L]], c(1, 3), c(1, 3)),
      "group-version"
    )
  )

  result <- pd_survey_means(master = master, verbose = FALSE)

  expect_identical(result$pip_id, ids)
  expect_identical(result$status, c("failed", "computed", "group"))
  expect_match(result$message[[1L]], "weight")
  expect_identical(read_mean(ids[[2L]])$mean, 2.5)
  expect_identical(count_mean_versions(ids[[1L]]), 0L)
  expect_identical(count_mean_versions(ids[[3L]]), 0L)
})

test_that("a new parent version with the same mean is recorded once", {
  local_mean_stores()
  pip_id <- "COL_2020_GEIH_INC_GPWG"
  master <- data.table::data.table(
    pip_id = pip_id,
    version_id_deflated = write_adjusted(pip_id, c(1, 3), c(1, 3))
  )
  pd_survey_means(master = master, verbose = FALSE)

  # Same welfare and weight, one more column: a new version, the same mean.
  survey <- data.table::data.table(
    welfare_ppp_2021_01_02 = c(1, 3),
    weight = c(1, 3),
    region = c("a", "b")
  )
  new_version <- pipload::pip_write(
    survey,
    pip_id,
    alias = "pip_deflated",
    verbose = FALSE
  )$version_id
  master[, version_id_deflated := new_version]

  expect_identical(
    pd_survey_means(master = master, verbose = FALSE)$status,
    "computed"
  )
  expect_identical(
    pd_survey_means(master = master, verbose = FALSE)$status,
    "current"
  )
  expect_identical(read_mean(pip_id)$version_id_deflated, new_version)
})

test_that("the mean follows the version the shared list names", {
  local_mean_stores()
  pip_id <- "COL_2020_GEIH_INC_GPWG"
  first_version <- write_adjusted(pip_id, c(1, 3), c(1, 3))
  newer_version <- write_adjusted(pip_id, c(1, 5), c(1, 3))
  master <- data.table::data.table(
    pip_id = pip_id,
    version_id_deflated = first_version
  )

  # The shared list names the older version: its mean, not the newest one's.
  expect_identical(
    pd_survey_means(master = master, verbose = FALSE)$status,
    "computed"
  )
  expect_identical(read_mean(pip_id)$mean, 2.5)

  master[, version_id_deflated := newer_version]
  expect_identical(
    pd_survey_means(master = master, verbose = FALSE)$status,
    "computed"
  )
  expect_identical(read_mean(pip_id)$mean, 4)

  # Back to the older version: the saved mean is the newer one's, so it is
  # computed again.
  master[, version_id_deflated := first_version]
  expect_identical(
    pd_survey_means(master = master, verbose = FALSE)$status,
    "computed"
  )
  expect_identical(read_mean(pip_id)$mean, 2.5)
  # Unchanged since: stamp keeps the saved version.
  expect_identical(
    pd_survey_means(master = master, verbose = FALSE)$status,
    "current"
  )
  expect_identical(count_mean_versions(pip_id), 3L)
})
