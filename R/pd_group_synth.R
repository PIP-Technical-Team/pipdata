# GROUP files become synthetic data -------------------------------------
#
# A GROUP file holds a few points of a Lorenz curve per area, not
# households. The poverty calculator needs a distribution, so each area is
# turned into synthetic data: 100,000 welfare values drawn from the Lorenz
# curve that wbpip fits to the points, scaled to the area's survey mean in
# gdm (decision Q2 of the plan of 2026-12-15: weight 1 within each area; the
# area population is applied at deflation).

# Rows of synthetic data per area.
.PD_SYNTH_NOBS <- 1e5

# Largest relative gap allowed between the weighted mean of the synthetic
# data and the daily gdm mean.
.PD_SYNTH_MEAN_TOLERANCE <- 0.001

# gdm keeps a monthly mean in local currency (pipaux R/aux_gdm.R:230-231,
# where the daily conversion is commented out). Formatted surveys are in
# local currency per day.
.PD_GDM_MONTHLY_TO_DAILY <- 12 / 365

# Abort with the class the clean step records before it goes on with the
# next survey (pd_is_run_failure() in R/pipeline_stage_cores.R).
pd_synth_abort <- function(message, pip_id) {
  rlang::abort(
    message,
    class = c("pipdata_clean_validation_error", "piperr"),
    pip_id = pip_id
  )
}

#' Turn the GROUP files of one cleaned survey into synthetic data
#'
#' Each area's synthetic incomes must be finite. After negative incomes
#' become zero, the weighted mean must be within 0.1% of the daily gdm mean.
#'
#' @param clean Named list of cleaned tables, as returned by [pd_dlw_clean()].
#' @param gdm The auxiliary table `gdm`: survey means of grouped data, one row
#'   per country, year, reporting level and welfare type.
#' @return `clean`, with each `pipgd` table replaced by its synthetic data.
#'   Other tables are returned unchanged. A `pipgd` table whose PFW row does
#'   not have `use_groupdata == 1` aborts, so the survey is not saved.
#' @noRd
pd_synth_group_files <- function(clean, gdm) {
  for (pip_id in names(clean)) {
    if (inherits(clean[[pip_id]], "pipgd")) {
      clean[[pip_id]] <- pd_synth_group_file(clean[[pip_id]], gdm, pip_id)
    }
  }
  return(clean)
}

pd_synth_group_file <- function(gd, gdm, pip_id) {
  # PFW decides whether a GROUP file is used, as in production
  # (pip_ingestion_pipeline R/from_gd_2_synth.R).
  if (!isTRUE(attr(gd, "use_groupdata") == 1)) {
    pd_synth_abort(
      "PFW use_groupdata is not 1 for this survey: GROUP file not used.",
      pip_id
    )
  }
  if (is.null(gdm)) {
    pd_synth_abort(
      "No gdm table is loaded: a GROUP file needs its survey mean.",
      pip_id
    )
  }
  gdm <- data.table::as.data.table(gdm)
  att <- attributes(gd)
  areas <- unique(as.character(gd$area))
  # gdm rows of this survey, compared outside `[` so that no gdm column can
  # hide a local name.
  survey_rows <- gdm[
    toupper(gdm$country_code) == toupper(att$country_code) &
      as.integer(gdm$year) == as.integer(att$surveyid_year) &
      tolower(gdm$welfare_type) == tolower(att$welfare_type)
  ]

  synthetic <- lapply(areas, function(area_value) {
    # A file without an area variable covers the whole country, unless gdm
    # has one mean only for the survey (an urban-only survey, for example):
    # that mean is the survey's.
    no_area <- is.na(area_value) || !nzchar(trimws(area_value))
    level <- if (no_area) "national" else tolower(trimws(area_value))
    mean_row <- survey_rows[tolower(survey_rows$reporting_level) == level]
    if (no_area && !nrow(mean_row) && nrow(survey_rows) == 1L) {
      mean_row <- survey_rows
      level <- tolower(survey_rows$reporting_level)
    }
    if (nrow(mean_row) != 1L || !is.finite(mean_row$survey_mean_lcu) ||
        mean_row$survey_mean_lcu <= 0) {
      pd_synth_abort(
        paste0(
          "No single positive gdm mean for area '", level, "' (",
          nrow(mean_row), " rows found)."
        ),
        pip_id
      )
    }
    daily_mean <- mean_row$survey_mean_lcu * .PD_GDM_MONTHLY_TO_DAILY

    points <- gd[as.character(gd$area) %in% area_value]
    synth <- tryCatch(
      wbpip:::sd_create_synth_vector(
        welfare = points$welfare,
        population = points$weight,
        mean = daily_mean,
        nobs = .PD_SYNTH_NOBS
      ),
      error = function(cnd) {
        pd_synth_abort(
          paste0(
            "wbpip could not build synthetic data for area '", level,
            "': ", conditionMessage(cnd)
          ),
          pip_id
        )
      }
    )
    # In a very unequal survey the curve fitted to the points can start with a
    # negative slope, that is, with a few negative incomes. They stay in the
    # data as zero, because they are people. Deflation then raises them, with
    # every other very low income, to the minimum of the PPP round
    # (get_welfare_ppp()), as in production
    # (pip_ingestion_pipeline R/from_gd_2_synth.R:294-303).
    # Leave non-finite values visible to the check, including negative infinity.
    synth[is.finite(welfare) & welfare < 0, welfare := 0]
    pd_check_synth_area(synth, daily_mean, level, pip_id)
    # A file without area that took an urban or rural gdm mean is labelled
    # with that area: the check before saving wants an area in a subnational
    # survey.
    area_label <- if (no_area && level != "national") level else area_value
    synth[, area := area_label]
    synth
  })

  out <- data.table::rbindlist(synthetic)
  # wbpip returns welfare and weight only: put back the file's attributes
  # (identity, welfare type, reporting level, gd_type, data levels) and its
  # class, and say that the rows are synthetic.
  # data.table's own bookkeeping (index, sort key) describes the points, not
  # the new rows: it is left out.
  keep <- setdiff(
    names(att),
    c("names", "row.names", ".internal.selfref", "index", "sorted")
  )
  for (name in keep) {
    data.table::setattr(out, name, att[[name]])
  }
  data.table::setattr(out, "synthetic", TRUE)
  return(out)
}

# Checks of one area's synthetic data, on top of the check every cleaned file
# gets before saving (pd_validate_clean_output()).
pd_check_synth_area <- function(synth, daily_mean, level, pip_id) {
  if (!nrow(synth) || !all(is.finite(synth$welfare))) {
    pd_synth_abort(
      paste0("Synthetic welfare for area '", level, "' is not all finite."),
      pip_id
    )
  }
  synth_mean <- collapse::fmean(synth$welfare, w = synth$weight)
  gap <- abs(synth_mean / daily_mean - 1)
  if (!is.finite(gap) || gap > .PD_SYNTH_MEAN_TOLERANCE) {
    pd_synth_abort(
      paste0(
        "Synthetic mean for area '", level, "' is ", signif(synth_mean, 6),
        "; the daily gdm mean is ", signif(daily_mean, 6), "."
      ),
      pip_id
    )
  }
  invisible(TRUE)
}
