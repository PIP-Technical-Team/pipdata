#' Compare the surveys PFW lists with the surveys that are available
#'
#' PFW is the list of surveys a release should have. This function compares
#' that list with the surveys that are available and returns the differences:
#' surveys PFW lists that are not available, and surveys that are available
#' and PFW does not list. It informs the user. It never stops a run because
#' surveys are missing or extra.
#'
#' Surveys are compared by country, survey year and survey acronym. Several
#' files of one survey (modules or versions) count as one survey.
#'
#' @param pfw The Price FrameWork table of the release, with the columns
#'   `country_code`, `surveyid_year` and `survey_acronym`. When it has the
#'   column `inpovcal`, only rows with `inpovcal == 1` count as listed: these
#'   are the rows the cleaning stage uses. Default: PFW of the working
#'   release.
#' @param available A table with one row per available file or survey and
#'   the column `survey_id` (for example
#'   `"COL_2018_GEIH_V01_M_V01_A_GMD_ALL"`). When it has the columns `status`
#'   and `data_available`, as the validation inventory does, only rows with
#'   `status == "valid"` and `data_available == "Yes"` count as available.
#'   Default: the validation inventory of the working release.
#' @param countries `NULL` (all countries, the default) or a character vector
#'   of three-letter country codes. With codes, the report covers those
#'   countries only.
#' @param available_label One word for the notice that says what "available"
#'   means in this call, for example `"validated"` or `"processed"`.
#' @param verbose Logical scalar. Print the short notice.
#'
#' @return Invisibly, a `data.table` with one row per difference and the
#'   columns `country_code`, `surveyid_year`, `survey_acronym` and `status`.
#'   `status` is `"in_pfw_not_available"` or `"available_not_in_pfw"`. The
#'   table has no rows when PFW and the available surveys agree. The
#'   attribute `counts` holds the number of surveys on each side.
#' @family pd_process_data pipeline
#' @export
#' @examples
#' pfw <- data.frame(
#'   country_code = c("COL", "COL"),
#'   surveyid_year = c(2018L, 2019L),
#'   survey_acronym = "GEIH",
#'   inpovcal = 1L
#' )
#' available <- data.frame(
#'   survey_id = c(
#'     "COL_2018_GEIH_V01_M_V01_A_GMD_ALL",
#'     "PER_2018_ENAHO_V01_M_V01_A_GMD_ALL"
#'   )
#' )
#' pd_completeness_report(pfw, available)
pd_completeness_report <- function(
  pfw = pipload::load_aux_data("pfw", verbose = FALSE),
  available = pipload::load_gmd_valid_inv(verbose = FALSE),
  countries = NULL,
  available_label = "available",
  verbose = TRUE
) {
  countries <- .normalize_dlw_countries(countries)
  key_columns <- c("country_code", "surveyid_year", "survey_acronym")

  listed <- .pd_completeness_pfw_keys(pfw, key_columns)
  found <- .pd_completeness_available_keys(available, key_columns)
  if (!is.null(countries)) {
    listed <- listed[country_code %in% countries]
    found <- found[country_code %in% countries]
  }

  not_available <- listed[!found, on = key_columns]
  not_listed <- found[!listed, on = key_columns]
  not_available[, status := "in_pfw_not_available"]
  not_listed[, status := "available_not_in_pfw"]
  report <- data.table::rbindlist(
    list(not_available, not_listed),
    use.names = TRUE
  )
  data.table::setorderv(report, c("status", key_columns))
  data.table::setattr(
    report,
    "counts",
    c(
      in_pfw = nrow(listed),
      available = nrow(found),
      in_pfw_not_available = nrow(not_available),
      available_not_in_pfw = nrow(not_listed)
    )
  )

  if (isTRUE(verbose)) {
    scope <- if (is.null(countries)) {
      "all countries"
    } else {
      paste(countries, collapse = ", ")
    }
    cli::cli_inform(c(
      "i" = "PFW completeness ({scope}): PFW lists {nrow(listed)} survey{?s}; {nrow(found)} {available_label}.",
      "*" = "In PFW and not {available_label}: {nrow(not_available)}.",
      "*" = "{available_label} and not in PFW: {nrow(not_listed)}.",
      "i" = "This is a report. It does not stop the run."
    ))
  }
  return(invisible(report))
}

# Surveys PFW lists: one row per country, survey year and survey acronym.
.pd_completeness_pfw_keys <- function(pfw, key_columns) {
  if (!is.data.frame(pfw) || !all(key_columns %in% names(pfw))) {
    rlang::abort(
      paste(
        "`pfw` must be a table with the columns",
        paste(key_columns, collapse = ", ")
      ),
      class = c("pipdata_completeness_argument_error", "piperr")
    )
  }
  listed <- data.table::as.data.table(data.table::copy(pfw))
  # The cleaning stage uses only the rows with inpovcal == 1.
  if ("inpovcal" %in% names(listed)) {
    listed <- listed[inpovcal == 1]
  }
  listed <- listed[, .(
    country_code = toupper(as.character(country_code)),
    surveyid_year = as.integer(surveyid_year),
    survey_acronym = toupper(as.character(survey_acronym))
  )]
  return(unique(listed))
}

# Surveys that are available: the first three parts of each survey ID are
# country, survey year and survey acronym.
.pd_completeness_available_keys <- function(available, key_columns) {
  if (!is.data.frame(available) || !"survey_id" %in% names(available)) {
    rlang::abort(
      "`available` must be a table with the column survey_id.",
      class = c("pipdata_completeness_argument_error", "piperr")
    )
  }
  found <- data.table::as.data.table(data.table::copy(available))
  if (all(c("status", "data_available") %in% names(found))) {
    found <- found[status == "valid" & data_available == "Yes"]
  }
  found <- found[!is.na(survey_id) & nzchar(survey_id)]
  if (!nrow(found)) {
    return(data.table::data.table(
      country_code = character(),
      surveyid_year = integer(),
      survey_acronym = character()
    ))
  }
  parts <- data.table::tstrsplit(
    toupper(found$survey_id),
    "_",
    fixed = TRUE,
    keep = 1:3
  )
  found <- data.table::data.table(
    country_code = parts[[1L]],
    surveyid_year = suppressWarnings(as.integer(parts[[2L]])),
    survey_acronym = parts[[3L]]
  )
  return(unique(found))
}
