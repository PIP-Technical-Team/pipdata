#' Merge country/survey PFW info with dataliweb survey data
#'
#' @param dt DLW country/survey data
#' @param pfw PFW
#'
#' @return A list of survey files, each matched by `cache_id` to one PFW
#'   row. Missing, repeated or unmatched names stop the survey.
#' @export
#'
#' @examples
#' \dontrun{
#' release <- "20250203"
#' pipfun::setup_working_release(release)
#'
#' pfw  <- pipload::pip_load_aux("pfw")
#' md   <- pipload::pip_load_dlw(country = "PHL", 2012)
#' md  <- survey_id_to_attr(md, unique(md$survey_id))
#' l    <- pd_cpfw_merge(md, pfw)
#'
#' gd   <- pipload::pip_load_dlw("CHN", 2015)
#' gd  <- survey_id_to_attr(gd, unique(gd$survey_id))
#' l    <- pd_cpfw_merge(gd, pfw)
#' }
pd_cpfw_merge <- function(dt, pfw) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # computations   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## PFW for specific country --------

  cpfw <- get_country_pfw(dt, pfw)
  # Splitting by cache_id can hide repeated PFW rows inside one list item.
  # Check before the welfare split reads the flags of individual rows.
  valid_names <- function(x) {
    ids <- names(x)
    !is.null(ids) && !anyNA(ids) && all(nzchar(ids)) && !anyDuplicated(ids)
  }
  if (!valid_names(cpfw) ||
      !all(vapply(cpfw, function(row) isTRUE(nrow(row) == 1L), logical(1)))) {
    rlang::abort(
      "Each welfare file needs exactly one named PFW row.",
      class = c("piperr", "no_unq_pfw")
    )
  }
  pd_check_file_year(dt, cpfw)

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Split data.table for alternative welfare --------

  lf   <- pd_split_alt_welfare(dt, cpfw)

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Map survey to cpfw --------

  # The split puts main welfare first, even when PFW lists it last.
  if (!valid_names(lf) || !setequal(names(lf), names(cpfw))) {
    rlang::abort(
      "Welfare files and PFW rows need the same unique cache IDs.",
      class = c("piperr", "no_unq_pfw")
    )
  }
  lfs <- purrr::map2(lf, cpfw[names(lf)], cpfw_merge)

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Return   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  return(lfs)

}

#' Check that the year inside a survey file belongs to that survey
#'
#' PFW is the source of truth for the years of a survey. The file may carry
#' the year in its name, or a year PFW gives for the survey: the welfare year
#' (`survey_year`, a fraction such as 2011.5 when the survey covers two
#' calendar years) or the reporting year. The EU-SILC files from 2021 on carry
#' the income year, one year before the year in their name.
#'
#' @param dt data.table with the survey data and its `surveyid_year`
#'   attribute. Nothing is checked when it has no `year` column.
#' @param cpfw list of the survey's PFW rows, as given by [get_country_pfw()]
#'
#' @return `dt`, invisibly. Aborts with class `c("piperr", "yr_wrng")` when the
#'   file carries any other year.
#' @keywords internal
pd_check_file_year <- function(dt, cpfw) {
  if (!"year" %in% names(dt)) {
    return(invisible(dt))
  }

  file_years <- collapse::funique(as.numeric(dt$year))
  file_years <- file_years[!is.na(file_years)]

  pfw_years <- unlist(lapply(cpfw, function(survey) {
    c(survey[["survey_year"]], survey[["reporting_year"]])
  }))
  pfw_years <- as.numeric(pfw_years)
  survey_years <- unique(c(
    as.numeric(attr(dt, "surveyid_year")), floor(pfw_years), ceiling(pfw_years)
  ))
  survey_years <- survey_years[!is.na(survey_years)]

  wrong_years <- setdiff(file_years, survey_years)
  if (length(wrong_years)) {
    rlang::abort(
      paste0(
        "The survey file carries the year ", toString(wrong_years),
        ", but PFW and the survey ID give ", toString(sort(survey_years)), "."
      ),
      class = c("piperr", "yr_wrng")
    )
  }

  return(invisible(dt))
}

#' Merge country/survey PFW with dataliweb survey data
#'
#' @param dt data.table
#' @param cpfw data.table with country/survey PFW
#' @param ...  other parameters
#'
#' @return data.table
#' @export
cpfw_merge <- function(dt, cpfw, ...){

      # Create hard copy
      dt_c <- copy(dt)

      #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ## Main variables (same for md and gd) --------
      dt_c <- add_main_att(dt_c, cpfw)

      #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ## Domain variables (same for md and gd) --------
      dt_c <- add_dom_vars(dt_c, cpfw)

      #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ## Distribution type  (different for md and gd) --------
      dt_f <- add_dist_type(dt_c, cpfw)

      #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ## Transform unique variables into attributes --------

      # dt_f <- col_to_attr(dt_c, tst)


  return(dt_f)

}

#' Add metadata as attributes to data.table
#'
#' @inheritParams cpfw_merge
#'
#' @return data.table
#'
#' @keywords internal
add_main_att <- function(dt, cpfw) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # computations   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  att <- names(attributes(dt))

  main_attr <- c("country_code",
                 "surveyid_year",
                 "welfare_type")

  att_missing <- main_attr[!(main_attr %in% att)]

  # Inform what country/surveys are missing a main variable
  # (it might not be necessary)

  if(length(att_missing)>0){

    survey_id <- c(pd_env_get("process_survey_id"))

    vars <- cli::cli_vec(att_missing, list("vec-trunc" = 3))

    msg <- cli::format_error("Main variable{?s} {vars} missing")

    pipfun::log_add(event = "info",
                    message = msg,
                    name = "pipdata_log",
                    logmeta = list(info = "mn_var_inf",
                                   survey = survey_id))

  }

  # Add variables if missing

  for (x in att_missing) {

    # attr(dt, x) <- cpfw[[x]][[1]]
    data.table::setattr(dt, x, cpfw[[x]][[1]])

  }

  # Add reporting level from cpf

  setattr(dt, "reporting_level", cpfw$reporting_level)

  # The years PFW gives for the survey. CPI, population, GDP and consumption
  # are matched with them: the year in the survey ID can be a later one.

  setattr(dt, "survey_year", cpfw[["survey_year"]])
  setattr(dt, "reporting_year", cpfw[["reporting_year"]])

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Return   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  return(dt)

}

# Add metadata variables to country/survey
#
# @inheritParams cpfw_merge
#
# @return data.table
#
# @keywords internal
# add_main_vars <- function(dt, cpfw) {
#
#       #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#       # computations   ---------
#       #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#       variables <- colnames(dt)
#
#       main_vars <- c("survey_year",
#                      "country_code",
#                      "welfare_type")
#
#       vars <- main_vars[!(main_vars %in% variables)]
#
#       # Inform what country/surveys are missing a main variable
#
#       if(length(vars)>0){
#
#         survey_id <- c(.pipdataenv$survey_id)
#
#         vars <- cli::cli_vec(vars, list("vec-trunc" = 3))
#
#         msg <- cli::format_error("Main variable{?s} {vars} missing")
#
#         pipfun::log_add(event = "info",
#                         message = msg,
#                         name = "pipdata_log",
#                         logmeta = list(info = "mn_var_inf",
#                                     survey = survey_id))
#
#       }
#
#       # Add variables if missing
#
#       dt[, (main_vars) :=
#            lapply(main_vars, \(x) {
#
#              if (!(x %in% variables)) {
#                cpfw[[x]]
#
#              } else {
#                dt[[x]]
#
#              }
#            })]
#
#   #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#   # Return   ---------
#   #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#   return(dt)
#
# }


#' Add Domain variables
#'
#' @inheritParams cpfw_merge
#'
#' @return data.table
#' @keywords internal
add_dom_vars <- function(dt, cpfw) {
  resolved <- pd_resolve_data_levels(cpfw)
  for (measure in names(resolved$data_levels)) {
    setattr(
      dt,
      paste0(measure, "_data_level"),
      unname(resolved$data_levels[[measure]])
    )
  }
  setattr(dt, "aux_data_levels", resolved$aux_data_levels)
  return(dt)
}

#' Add distribution type (lower level, S3 methods)
#'
#' @inheritParams cpfw_merge
#'
#' @return data.table
#' @export
add_dist_type <- function(dt, cpfw) {
  UseMethod("add_dist_type")
}


#' Add distribution type micro
#'
#' @inheritParams cpfw_merge
#'
#' @return data.table
#' @export
add_dist_type.pipmd <- function(dt, cpfw) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Create distribution_type   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    if (cpfw$use_imputed == 1) {

      # dt[, distribution_type := "imputed"]
      setattr(dt, "distribution_type", "imputed")

    }else {

      # dt[, distribution_type := "micro"]
      setattr(dt, "distribution_type", "micro")

    }

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Return   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  return(dt)

}

#' Add distribution type group
#'
#' @inheritParams cpfw_merge
#'
#' @return data.table
#' @export
add_dist_type.pipgd <- function(dt, cpfw) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Create distribution_type   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # dt[,
  #      distribution_type := {
  #
  #        if (cpfw$pop_domain == 1) {
  #
  #          y <- "group"
  #
  #        } else if (cpfw$pop_domain ==  2) {
  #
  #          larea <- length(unique(area))
  #
  #          if (larea %in% c(0, 1)) {
  #            y <- "group"
  #          } else {
  #            y <- "aggregate"
  #          }
  #
  #        } else {
  #          y <- ""
  #        }
  #        y
  #
  #      }
  #   ]

  if (cpfw$pop_domain == 1) {

    dist_type <- "group"

  } else if (cpfw$pop_domain ==  2) {

    larea <- length(unique(dt$area))

    if (larea %in% c(0, 1)) {
      dist_type <- "group"
    } else {
      dist_type <- "aggregate"
    }

  } else {
    dist_type <- ""
  }

  setattr(dt, "distribution_type", dist_type)
  # PFW says whether this GROUP file is used (pd_synth_group_files()).
  setattr(dt, "use_groupdata", cpfw$use_groupdata)

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Return   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  return(dt)

}

#' Transform unique value variable into attributes
#'
#' @inheritParams cpfw_merge
#'
#' @return data.table
#' @keywords internal
# col_to_attr <- function(dt, cpfw) {
#
#   #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#   # computations   ---------
#   #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#
#   pref             <- c("ppp", "cpi", "gdp", "pce", "pop")
#
#   vars <- names(dt)
#
#   fixed_vars <- vars[!(vars %in% data_level_vars)]
#
#   # Use Zander functions (NEED TO FIX TO USE PIPLOAD)
#
#   dt <- all_cols_to_attr(dt, fixed_cols = fixed_vars)
#
#   #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#   # Return   ---------
#   #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#   return(dt)
#
# }
