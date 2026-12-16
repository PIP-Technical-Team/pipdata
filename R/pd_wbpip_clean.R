#' Clean data for wbpip compatibility (high level)
#'
#' @param lf list of dataframe returned by `pd_dlw_clean()`
#'
#' @return list with data.tables
#' @export
pd_wbpip_clean <- function(lf) {

  # Computations -------

  rl <- purrr::map(.x = lf, .f = wbpip_clean)

  # Return -------------
  return(rl)

}

#' Clean data to meet wbpip requirements and formats
#'
#' @param df dataframe returned by `pd_dlw_clean()`
#' @param ... Other parameters
#'
#' @return dataframe
#' @export
wbpip_clean <- function(df, ...) {
  UseMethod("wbpip_clean")
}



#' wbpip_clean method for pipmd class (microdata)
#'
#' @inheritParams wbpip_clean
#'
#' @return data.table
#' @export
wbpip_clean.pipmd <- function(df, ...) {

  md <- copy(df)

  # Computations -------
  md <- wbpip:::md_clean_data(
    md,
    welfare = "welfare",
    weight = "weight",
    quiet = TRUE
  )$data

  # Return -------------
  return(md)

}

#' wbpip_clean method for pipgd class (group data)
#'
#' @inheritParams wbpip_clean
#'
#' @return data.table
#' @export
wbpip_clean.pipgd <- function(df, ...) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Select gd_type --------

  gd_type <- get_gd_type(df)

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Clean per area --------

  dt <- area_gd_clean(df, gd_type)

  # Return -------------
  return(dt)

}


#' Find group data type for cleaning
#'
#' @param df data.table
#'
#' @return data.table
#' @keywords internal
get_gd_type <- function(df) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # computations   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  gd_type <- attributes(df)$gd_type

  if (is.null(gd_type)) {
    # piperr(message = "There is no gd_type in pfw",
    #        name = "gd_type_miss")

    # survey_id <- pd_env_get("log_survey_id")
    #
    cli::cli_abort(
      message = "There is no gd_type in the survey file or in gdm",
      class = c("piperr", "gd_type_miss")
    )
  }

  # gdm writes some types in lower case ("t05").
  gd_type <- as.numeric(sub("T0", "", toupper(gd_type)))

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Return   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  return(gd_type)

}

#' Give GROUP files without a group data type the type in gdm
#'
#' The type comes from the survey file (`gd_type` variable, read by
#' [inv_dlw_load()]). Many GROUP files do not have it. gdm has it for almost
#' every survey: the extension of the PovcalNet source file (pipaux
#' `R/aux_gdm.R`). A file keeps its own type when it has one; it agreed with
#' gdm in every GROUP file checked (pipsystem handoff m3-gd-type-source).
#'
#' @param merged Named list of survey tables, as returned by
#'   [pd_cpfw_merge()].
#' @param gdm The auxiliary table `gdm`, or `NULL`.
#' @return `merged`, with the `gd_type` attribute set on each `pipgd` table
#'   that had none and has exactly one type in gdm.
#' @noRd
pd_fill_gd_type <- function(merged, gdm) {
  for (name in names(merged)) {
    dt <- merged[[name]]
    if (!inherits(dt, "pipgd") || !is.null(attr(dt, "gd_type"))) {
      next
    }
    gd_type <- pd_gdm_gd_type(dt, gdm)
    if (!is.null(gd_type)) {
      data.table::setattr(dt, "gd_type", gd_type)
      merged[[name]] <- dt
    }
  }
  return(merged)
}

# The one group data type gdm has for the survey's country and year, or NULL
# when gdm has none or more than one: get_gd_type() then stops the survey.
pd_gdm_gd_type <- function(dt, gdm) {
  country <- toupper(as.character(attr(dt, "country_code")))
  year <- suppressWarnings(as.integer(attr(dt, "surveyid_year")))
  if (is.null(gdm) || length(country) != 1L || length(year) != 1L ||
      is.na(year)) {
    return(NULL)
  }
  same_survey <- toupper(gdm$country_code) == country &
    as.integer(gdm$year) == year
  types <- unique(toupper(gdm$gd_type[same_survey]))
  types <- types[!is.na(types) & nzchar(types)]
  if (length(types) != 1L) {
    return(NULL)
  }
  return(types)
}

#' Clean group data per area
#'
#' @param df data.frame
#' @param gd_type group data type
#'
#' @return data.table
#' @keywords internal
area_gd_clean <- function(df, gd_type) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # computations   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  dt <- df|>
    collapse::fgroup_by(area)|>
    collapse::fmutate(wbpip::gd_clean_data(.data,
      welfare = "welfare",
      population = "weight",
      gd_type = gd_type,
      quiet = TRUE
    ))|>
    collapse::fungroup()

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Return   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  return(dt)

}
