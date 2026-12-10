#' Save each survey's mean
#'
#' For each file of the shared survey list (master inventory) that has a
#' price-adjusted version, reads that exact version from the `"pip_deflated"`
#' store, computes the weighted mean of every `welfare_ppp_*` column with
#' [pipster::pipmd_mean()] and the column `weight`, and saves one table per
#' file in the `"pip_means"` store through stamp. The price-adjusted file and
#' version are saved as the table's parent.
#'
#' stamp decides what is current: a saved mean is current when
#' [stamp::st_is_stale()] says its price-adjusted file has no newer version,
#' and the saved mean comes from the version the shared list names. Otherwise
#' the mean is computed again; when the result equals the saved one, stamp
#' does not save it again and the file is reported as current. A change in
#' the mean function itself is not detected (plan decision D2).
#'
#' Grouped-data files (module `GROUP`) are listed, not computed. A file that
#' fails is recorded with its reason, and the other files go on. A file with
#' more than one price-adjusted version in the shared list fails.
#'
#' @param countries `NULL` (all countries, the default) or a character vector
#'   of three-letter country codes.
#' @param master The shared survey list. `NULL` (the default) loads it with
#'   [pipload::load_pip_master_inventory()].
#' @param verbose Logical. Print a one-line count of the results.
#'
#' @return A `data.table` with one row per file: `pip_id`,
#'   `version_id_deflated` (the price-adjusted version used), `status`
#'   (`"computed"`, `"current"`, `"group"` or `"failed"`), `version_id` (the
#'   saved mean's version; `NA` for `"group"` and `"failed"`) and `message`
#'   (the reason for `"group"` and `"failed"`).
#'
#'   Each saved table has the columns `pip_id`, `ppp_column`, `mean` and
#'   `version_id_deflated`. The last one makes a new price-adjusted version
#'   always a new saved version, so the new parent is recorded even when the
#'   mean is the same.
#'
#' @family pd_survey_means pipeline
#' @export
#'
#' @examples
#' \dontrun{
#' pipfun::setup_working_release("20261207", "TEST", verbose = FALSE)
#' pd_survey_means(countries = "COL")
#' }
pd_survey_means <- function(
  countries = NULL,
  master = NULL,
  verbose = getOption("pipdata.verbose", default = TRUE)
) {
  countries <- .normalize_dlw_countries(countries)
  .pd_register_pipeline_stores(only_missing = TRUE)

  if (is.null(master)) {
    master <- pipload::load_pip_master_inventory(verbose = verbose)
  }
  master <- data.table::copy(data.table::as.data.table(master))
  if (!"version_id_deflated" %in% names(master)) {
    master[, version_id_deflated := NA_character_]
  }

  # Every file with a price-adjusted version, once.
  files <- master[
    !is.na(version_id_deflated) & nzchar(version_id_deflated),
    .(pip_id, version_id_deflated)
  ] |>
    unique()
  if (!is.null(countries)) {
    files <- files[pd_survey_country(pip_id) %in% countries]
  }

  # A file listed with two versions has no single version to follow.
  repeated <- files$pip_id[duplicated(files$pip_id)]

  result <- lapply(
    seq_len(nrow(files)),
    function(i) {
      if (files$pip_id[[i]] %in% repeated) {
        return(pd_survey_mean_record(
          files$pip_id[[i]], files$version_id_deflated[[i]], "failed",
          message = "More than one price-adjusted version in the shared list."
        ))
      }
      pd_survey_mean_one(
        pip_id = files$pip_id[[i]],
        version = files$version_id_deflated[[i]]
      )
    }
  ) |>
    data.table::rbindlist()
  if (!nrow(result)) {
    result <- pd_survey_mean_record(character(), character(), character())
  }

  if (isTRUE(verbose)) {
    counts <- result[, .N, by = status]
    cli::cli_inform(c(
      "i" = "Survey means: {paste(counts$status, counts$N, collapse = ', ')}."
    ))
  }

  return(result[])
}

# One row of the result of pd_survey_means().
pd_survey_mean_record <- function(
  pip_id,
  version,
  status,
  version_id = NA_character_,
  message = NA_character_
) {
  data.table::data.table(
    pip_id = pip_id,
    version_id_deflated = version,
    status = status,
    version_id = version_id,
    message = message
  )
}

# Compute and save the mean of one price-adjusted file, unless stamp says the
# saved mean is current. Never stops: a failure becomes a "failed" row.
pd_survey_mean_one <- function(pip_id, version) {
  module <- utils::tail(strsplit(pip_id, "_", fixed = TRUE)[[1L]], 1L)
  if (grepl("GROUP", module, ignore.case = TRUE)) {
    return(pd_survey_mean_record(
      pip_id, version, "group",
      message = "Grouped data: the mean is not computed here."
    ))
  }

  file <- paste0(pip_id, ".qs2")

  tryCatch(
    {
      # The parent's address in this session. stamp's staleness check finds
      # the parent by this address; if it cannot, a newer price-adjusted
      # version would never be seen, so the file fails instead.
      parent_path <- as.character(fs::path(
        stamp::st_alias_get("pip_deflated")$root,
        file
      ))
      if (is.na(stamp::st_latest(parent_path, alias = NULL))) {
        rlang::abort(paste(
          "stamp does not find the price-adjusted file by its address",
          parent_path
        ))
      }

      saved_version <- stamp::st_latest(file, alias = "pip_means")
      is_saved <- !is.na(saved_version) && nzchar(saved_version)
      if (is_saved && !isTRUE(stamp::st_is_stale(file, alias = "pip_means"))) {
        saved_mean <- pipload::pip_read(
          pip_id,
          alias = "pip_means",
          verbose = FALSE
        )
        if (identical(unique(saved_mean$version_id_deflated), version)) {
          return(pd_survey_mean_record(
            pip_id, version, "current", version_id = saved_version
          ))
        }
      }

      survey <- pipload::pip_read(
        pip_id,
        version = version,
        alias = "pip_deflated",
        verbose = FALSE
      )
      ppp_columns <- grep("^welfare_ppp_", names(survey), value = TRUE)
      if (!length(ppp_columns)) {
        rlang::abort("The price-adjusted file has no welfare_ppp_ column.")
      }
      if (!"weight" %in% names(survey)) {
        rlang::abort("The price-adjusted file has no weight column.")
      }

      means <- data.table::data.table(
        pip_id = pip_id,
        ppp_column = ppp_columns,
        mean = vapply(
          ppp_columns,
          function(column) {
            pipster::pipmd_mean(survey[[column]], survey[["weight"]])$mean
          },
          numeric(1),
          USE.NAMES = FALSE
        ),
        version_id_deflated = version
      )

      saved <- stamp::st_save(
        means,
        file,
        alias = "pip_means",
        parents = list(list(path = parent_path, version_id = version)),
        verbose = FALSE
      )
      if (is.null(saved$version_id)) {
        rlang::abort(paste(
          "The mean could not be saved:",
          saved$error %||% "no reason given"
        ))
      }

      # stamp keeps the saved version when the result has not changed.
      status <- if (isTRUE(saved$skipped)) "current" else "computed"
      pd_survey_mean_record(
        pip_id, version, status, version_id = saved$version_id
      )
    },
    error = function(cnd) {
      pd_survey_mean_record(
        pip_id, version, "failed", message = conditionMessage(cnd)
      )
    }
  )
}
