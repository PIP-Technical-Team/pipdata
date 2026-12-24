# The estimates pipdata asks pipster for, one entry each. pipster only
# calculates; choosing surveys, reading and saving happen here.
#
#   compute    function(welfare, weight, ppp_year) returning a list of
#              vectors of one length: the value columns of the saved table.
#   functions  the functions of pipster and wbpip that make the number. When
#              one of them changes, the estimate is calculated again.

# PIP's international poverty lines, dollars a day, by PPP year. Source: the
# `visible` lines of pl.yaml in PIP-Technical-Team/aux_pl (branch DEV, read
# 2026-12-22). That dataset has no branch for release 20261207_TEST, so the
# release's auxiliary data does not hold it.
.PD_POVERTY_LINES <- list(
  "2011" = c(1.9, 3.2, 5.5),
  "2017" = c(2.15, 3.65, 6.85),
  "2021" = c(3, 4.2, 8.3)
)

.PD_ESTIMATES <- list(
  mean = list(
    compute = function(welfare, weight, ppp_year) {
      pipster::pipmd_mean(welfare, weight)
    },
    functions = list(pipster = c("pipmd_mean", "pipmd_check_input"))
  ),
  median = list(
    compute = function(welfare, weight, ppp_year) {
      pipster::pipmd_median(welfare, weight)
    },
    functions = list(
      pipster = c(
        "pipmd_median", "pipmd_sorted", "pipmd_check_input", "pipmd_finite"
      ),
      wbpip = c("md_compute_median", "md_compute_lorenz")
    )
  ),
  gini = list(
    compute = function(welfare, weight, ppp_year) {
      pipster::pipmd_gini(welfare, weight)
    },
    functions = list(
      pipster = c(
        "pipmd_gini", "pipmd_sorted", "pipmd_check_input", "pipmd_finite"
      ),
      wbpip = "md_compute_gini"
    )
  ),
  mld = list(
    compute = function(welfare, weight, ppp_year) {
      pipster::pipmd_mld(welfare, weight)
    },
    functions = list(
      pipster = c(
        "pipmd_mld", "pipmd_mean", "pipmd_check_input", "pipmd_finite"
      ),
      wbpip = "md_compute_mld"
    )
  ),
  polarization = list(
    compute = function(welfare, weight, ppp_year) {
      pipster::pipmd_polarization(welfare, weight)
    },
    functions = list(
      pipster = c(
        "pipmd_polarization", "pipmd_gini", "pipmd_mean", "pipmd_median",
        "pipmd_sorted", "pipmd_check_input", "pipmd_finite"
      ),
      wbpip = c(
        "md_compute_polarization", "md_compute_gini", "md_compute_median",
        "md_compute_lorenz", "md_compute_fgt", "calc_fgt"
      )
    )
  ),
  decile_shares = list(
    compute = function(welfare, weight, ppp_year) {
      shares <- pipster::pipmd_quantile_shares(welfare, weight, n = 10L)
      list(decile = shares$quantile, share = shares$share)
    },
    functions = list(
      pipster = c(
        "pipmd_quantile_shares", "pipmd_sorted", "pipmd_check_input",
        "pipmd_finite"
      ),
      wbpip = c("md_compute_cumulative_share", "md_compute_lorenz")
    )
  ),
  poverty = list(
    compute = function(welfare, weight, ppp_year) {
      lines <- .PD_POVERTY_LINES[[as.character(ppp_year)]]
      if (!length(lines)) {
        rlang::abort(paste("No poverty lines configured for PPP year", ppp_year))
      }
      values <- pipster::pipmd_poverty(welfare, weight, povline = lines)
      names(values)[names(values) == "povline"] <- "poverty_line"
      values
    },
    functions = list(
      pipster = c("pipmd_poverty", "pipmd_check_input", "pipmd_finite"),
      wbpip = c(
        "md_compute_poverty_stats", "md_compute_fgt", "calc_fgt",
        "md_compute_watts", "watt_computation"
      )
    )
  )
)

#' Calculate and save the estimates of each survey
#'
#' For each survey in the release's PFW, reads the exact price-adjusted
#' version of the requested file once, calculates estimates with pipster
#' and saves them through stamp. `use_bin` selects BIN and `use_groupdata`
#' selects GROUP. `use_microdata` selects GPWG when available and HIST
#' otherwise, including when `use_imputed` is set. A survey without the
#' requested file has no estimates and appears in the release record's
#' `pfw_without_files` report.
#'
#' For imputed welfare, each estimate is calculated separately for each
#' imputation and averaged with equal weights within each level and price year.
#'
#' There is one saved table per estimate, `estimate_<name>.qs2`, in the
#' release's inventory store (`"pip_inv"`), with the rows of every survey:
#'
#' * `mean`, `median`, `gini`, `mld` (mean log deviation) and `polarization`:
#'   one value;
#' * `decile_shares`: `decile` and `share`, the share of total welfare of
#'   each tenth of the population (not the values that separate them);
#' * `poverty`: `headcount`, `poverty_gap`, `poverty_severity` and `watts` at
#'   PIP's international poverty lines of the PPP year (`poverty_line`).
#'
#' Every table also has the survey (`pip_id`, `country_code`,
#' `surveyid_year`, `survey_acronym`, `welfare_type`, `module`),
#' `coverage` (PFW's `survey_coverage` at calculation time), `reporting_level`,
#' `ppp_column`, `ppp_year`, `version_id_deflated` (the price-adjusted version)
#' and `method` (a code that changes with the calculation). A survey by area
#' has a result for each area. When coverage names a separate level, such as
#' national, that level uses the whole file.
#'
#' For each estimate, a file's rows are reused together only if the version
#' in the shared list, the method and PFW coverage still match. Every level
#' must have the same PPP columns, including the level named by coverage.
#' Each level and column must have exactly the expected values, deciles or
#' poverty lines, with no duplicates or missing values. Older tables without
#' coverage are recalculated once.
#'
#' A PPP year without configured lines fails the file's poverty estimate.
#' A failed estimate leaves no rows for that file and is tried again on the
#' next run. Other estimates continue. Each selected table is saved even
#' when empty. Other countries and unselected estimates keep their results.
#'
#' @param countries `NULL` (all countries, the default) or a character vector
#'   of three-letter country codes. The rows of other countries are kept.
#' @param master The shared survey list. `NULL` (the default) loads it with
#'   [pipload::load_pip_master_inventory()].
#' @param estimates Names of the estimates to calculate. All by default.
#' @param workers Number of files read and calculated at the same time. One
#'   process saves. Windows always uses 1.
#' @param save_every Save the tables after this many files, so that a run
#'   that stops keeps what it has.
#' @param verbose Logical. Print a one-line count of the results.
#'
#' @return A list of two `data.table`s: `tables`, one row per estimate
#'   (`estimate`, `version_id`, `files`, `rows`), and `files`, one row per
#'   file and estimate (`pip_id`, `estimate`, `status`: `"calculated"`,
#'   `"current"` or `"failed"`, and `message`, the reason of a failure).
#'
#' @family pd_survey_estimates pipeline
#' @export
#'
#' @examples
#' \dontrun{
#' pipfun::setup_working_release("20261207", "TEST", verbose = FALSE)
#' pd_survey_estimates(countries = "COL")
#' pipload::pip_read("estimate_gini", alias = "pip_inv")
#' }
pd_survey_estimates <- function(
  countries = NULL,
  master = NULL,
  estimates = names(.PD_ESTIMATES),
  workers = pd_workers(),
  save_every = 200L,
  verbose = getOption("pipdata.verbose", default = TRUE)
) {
  countries <- .normalize_dlw_countries(countries)
  estimates <- match.arg(estimates, names(.PD_ESTIMATES), several.ok = TRUE)
  if (.Platform$OS.type == "windows") {
    workers <- 1L
  }
  .pd_register_pipeline_stores(only_missing = TRUE)

  if (is.null(master)) {
    master <- pipload::load_pip_master_inventory(verbose = verbose)
  }
  files <- pd_estimate_files(master, countries)
  methods <- vapply(estimates, pd_estimate_method, character(1))
  saved <- lapply(
    stats::setNames(nm = estimates),
    function(name) pd_estimate_read(name, methods[[name]], files, countries)
  )

  # What is still missing: one row per file and estimate.
  plan <- data.table::CJ(row = seq_len(nrow(files)), estimate = estimates)
  plan[, pip_id := files$pip_id[row]]
  current <- lapply(saved, function(table) {
    unique(table[, .(pip_id)])
  }) |>
    data.table::rbindlist(idcol = "estimate")
  plan[, status := "calculated"]
  plan[
    current,
    status := "current",
    on = .(estimate, pip_id)
  ]
  plan[, message := NA_character_]

  todo <- unique(plan[status != "current", row])
  chunks <- split(todo, ceiling(seq_along(todo) / save_every))
  versions <- stats::setNames(rep(NA_character_, length(estimates)), estimates)

  for (chunk in chunks) {
    results <- parallel::mclapply(
      chunk,
      function(i) {
        wanted <- plan[row == i & status != "current", estimate]
        pd_estimate_file(files[i], wanted, methods)
      },
      mc.cores = workers,
      mc.preschedule = FALSE
    )
    for (at in seq_along(chunk)) {
      result <- results[[at]]
      # A worker that died returns no list. Its file is a failure like any
      # other: recorded, and tried again in the next run.
      if (!is.list(result)) {
        plan[
          row == chunk[[at]] & status != "current",
          `:=`(status = "failed", message = "The worker process stopped.")
        ]
        next
      }
      for (name in names(result$failures)) {
        plan[
          row == chunk[[at]] & estimate == name,
          `:=`(status = "failed", message = result$failures[[name]])
        ]
      }
    }

    results <- Filter(is.list, results)
    for (name in estimates) {
      new <- lapply(results, function(result) result$values[[name]]) |>
        data.table::rbindlist()
      if (nrow(new)) {
        # Rows already saved for these files were dropped when the table was
        # read, so nothing is listed twice.
        saved[[name]] <- if (nrow(saved[[name]])) {
          data.table::rbindlist(list(saved[[name]], new), use.names = TRUE)
        } else {
          new
        }
      }
    }
    versions <- pd_estimate_save(saved)
  }
  # Nothing to calculate: the tables may still have lost a file that left
  # the release. stamp keeps the saved version when nothing changed.
  if (!length(chunks)) {
    versions <- pd_estimate_save(saved)
  }

  tables <- data.table::data.table(
    estimate = estimates,
    version_id = unname(versions[estimates]),
    files = vapply(
      saved, function(x) data.table::uniqueN(x$pip_id), integer(1)
    ),
    rows = vapply(saved, nrow, integer(1))
  )
  if (isTRUE(verbose)) {
    counts <- plan[, .N, by = status]
    cli::cli_inform(c(
      "i" = "Survey estimates, {nrow(files)} files: {paste(counts$status, counts$N, collapse = ', ')}."
    ))
  }

  return(list(
    tables = tables,
    files = plan[, .(pip_id, estimate, status, message)]
  ))
}

# The files to estimate: poverty-calculator files with a price-adjusted
# version, of the surveys PFW lists, with the reporting level of the whole
# file (PFW's survey_coverage).
pd_estimate_files <- function(master, countries) {
  pfw <- data.table::as.data.table(
    pipload::pip_read("pfw", alias = "aux", verbose = FALSE)
  )
  listed <- pd_release_pfw_keys(pfw, countries)
  files <- pd_release_processed_files(master, listed)
  return(pd_estimate_inputs(files, pfw))
}

# Use the same PFW file and coverage for the calculation and the release record.
pd_estimate_inputs <- function(files, pfw) {
  files <- files[pd_clean_store(pip_id) == "pip_pc"]
  coverage <- data.table::as.data.table(pfw)[inpovcal == 1, .(
    country_code = toupper(as.character(country_code)),
    surveyid_year = as.integer(surveyid_year),
    survey_acronym = toupper(as.character(survey_acronym)),
    welfare_type = tolower(as.character(welfare_type)),
    coverage = tolower(as.character(survey_coverage)),
    # Imputation changes the calculation within microdata, not the file.
    requested = data.table::fcase(
      use_microdata == 1, "GPWG",
      use_bin == 1, "BIN",
      use_groupdata == 1, "GROUP"
    )
  )]
  keys <- setdiff(names(coverage), c("coverage", "requested"))
  files <- files[coverage, on = keys, nomatch = NULL]
  files[, module := toupper(sub("^.*_", "", pip_id))]
  # HIST supplies microdata only until GPWG is available for this survey.
  files[, has_gpwg := "GPWG" %in% module, by = keys]
  files <- files[
    module == requested |
      (requested == "GPWG" & module == "HIST" & !has_gpwg)
  ]

  return(files[, c(
    "pip_id", keys, "module", "coverage", "version_id_deflated"
  ), with = FALSE])
}

# A code of everything that makes one estimate's number: how pipdata calls
# it and the pipster and wbpip functions behind it.
pd_estimate_method <- function(name) {
  estimate <- .PD_ESTIMATES[[name]]
  behind <- lapply(names(estimate$functions), function(package) {
    lapply(estimate$functions[[package]], function(fn) {
      pd_canonical_function(
        get(fn, envir = asNamespace(package), inherits = FALSE)
      )
    })
  })
  lines <- if (identical(name, "poverty")) .PD_POVERTY_LINES

  preparation <- lapply(
    list(
      pd_estimate_file, pd_estimate_levels, data_level_column,
      pipster::pipmd_imputations
    ),
    pd_canonical_function
  )
  return(pd_hash_object(list(
    pd_canonical_function(estimate$compute), preparation, .data_level_columns,
    behind, lines
  )))
}

pd_estimate_id <- function(name) {
  paste0("estimate_", name)
}

# A saved empty table distinguishes a run with no successes from a stage
# that never ran. Its columns also let older tables acquire missing fields
# without inventing coverage for files outside the run.
pd_estimate_empty <- function(name) {
  values <- switch(
    name,
    decile_shares = list(decile = integer(), share = numeric()),
    poverty = list(
      poverty_line = numeric(), headcount = numeric(), poverty_gap = numeric(),
      poverty_severity = numeric(), watts = numeric()
    ),
    stats::setNames(list(numeric()), name)
  )
  data.table::data.table(
    pip_id = character(), country_code = character(), surveyid_year = integer(),
    survey_acronym = character(), welfare_type = character(),
    module = character(),
    coverage = character(), reporting_level = character(),
    ppp_column = character(), ppp_year = integer(),
    data.table::as.data.table(values),
    version_id_deflated = character(), method = character()
  )
}

# Read exactly the version whose identifier and content hash will be recorded.
pd_estimate_latest <- function(name) {
  id <- pd_estimate_id(name)
  versions <- stamp::st_versions(paste0(id, ".qs2"), alias = "pip_inv")
  if (!nrow(versions)) {
    return(NULL)
  }
  version <- versions$version_id[[1L]]
  table <- pipload::pip_read(
    id, version = version, alias = "pip_inv", verbose = FALSE
  )
  return(list(
    version_id = version,
    content_hash = versions$content_hash[[1L]],
    table = data.table::rbindlist(
      list(pd_estimate_empty(name), table), use.names = TRUE, fill = TRUE
    )
  ))
}

# One decision per file. A single bad row rules out the whole estimate.
# Files with no rows are missing, so they have no invalid result to report.
pd_estimate_invalid <- function(table, name, method, files, countries) {
  if (!is.null(countries)) {
    # A missing country label must not hide a row of a selected file.
    table <- table[pip_id %in% files$pip_id | country_code %in% countries]
  }
  if (!nrow(table)) {
    return(data.table::data.table(pip_id = character(), reason = character()))
  }
  at <- match(table$pip_id, files$pip_id)
  version_ok <- table$version_id_deflated == files$version_id_deflated[at]
  method_ok <- table$method == method
  coverage_ok <- table$coverage == files$coverage[at]

  # Count complete level-column pairs, then require their full cross product.
  pairs <- table[, {
    expected <- switch(
      name,
      decile_shares = 1:10,
      poverty = .PD_POVERTY_LINES[[as.character(ppp_year[1L])]],
      1L
    )
    actual <- switch(name, decile_shares = decile, poverty = poverty_line, .N)
    .(
      coverage = coverage[1L],
      complete = !anyNA(.BY) && !anyNA(.SD) &&
        .N == length(expected) && setequal(actual, expected) &&
        !anyDuplicated(actual)
    )
  }, by = .(pip_id, reporting_level, ppp_column, ppp_year)]
  pairs[, year := sub("^welfare_ppp_([0-9]{4}).*$", "\\1", ppp_column)]
  checks <- pairs[, .(
    complete = all(complete) && all(year == ppp_year) &&
      .N == length(unique(reporting_level)) * length(unique(ppp_column)) &&
      coverage[1L] %in% reporting_level
  ), by = pip_id]
  checks[, reason := data.table::fcase(
    pip_id %in% table$pip_id[!version_ok %in% TRUE],
    "from another price-adjusted version",
    pip_id %in% table$pip_id[!method_ok %in% TRUE], "method",
    pip_id %in% table$pip_id[!coverage_ok %in% TRUE], "coverage",
    !complete, "incomplete",
    default = NA_character_
  )]
  return(checks[!is.na(reason), .(pip_id, reason)])
}

pd_estimate_read <- function(name, method, files, countries) {
  saved <- pd_estimate_latest(name)
  if (is.null(saved)) {
    return(pd_estimate_empty(name))
  }
  table <- saved$table
  invalid <- pd_estimate_invalid(table, name, method, files, countries)
  return(table[!pip_id %in% invalid$pip_id])
}

# Save even when the last file left or every calculation failed.
pd_estimate_save <- function(tables) {
  vapply(
    names(tables),
    function(name) {
      table <- tables[[name]]
      order <- intersect(
        c("pip_id", "reporting_level", "ppp_column", "decile", "poverty_line"),
        names(table)
      )
      data.table::setorderv(table, order)
      file <- paste0(pd_estimate_id(name), ".qs2")
      saved <- stamp::st_save(table, file, alias = "pip_inv", verbose = FALSE)
      if (is.null(saved$version_id)) {
        rlang::abort(
          paste0(
            "The estimate table ", name, " could not be saved: ",
            saved$error %||% "no reason given"
          ),
          class = c("pipdata_survey_estimates_error", "piperr")
        )
      }
      saved$version_id
    },
    character(1)
  )
}

# Read one price-adjusted file and calculate the wanted estimates. Never
# stops: returns the values by estimate and the failures by estimate.
pd_estimate_file <- function(file, wanted, methods) {
  survey <- tryCatch(
    {
      survey <- pipload::pip_read(
        file$pip_id,
        version = file$version_id_deflated,
        alias = "pip_deflated",
        verbose = FALSE
      )
      if (!any(startsWith(names(survey), "welfare_ppp_"))) {
        rlang::abort("The price-adjusted file has no welfare_ppp_ column.")
      }
      if (!"weight" %in% names(survey)) {
        rlang::abort("The price-adjusted file has no weight column.")
      }
      # Datalibweb calls the imputation label sim.
      imputation <- NULL
      if (identical(attr(survey, "distribution_type"), "imputed")) {
        imputation <- survey[["imputation_id"]] %||% survey[["sim"]]
        if (is.null(imputation)) {
          rlang::abort("Imputed welfare has no imputation label.")
        }
      }
      survey
    },
    error = function(cnd) cnd
  )
  if (inherits(survey, "error")) {
    reason <- conditionMessage(survey)
    return(list(
      values = list(),
      failures = stats::setNames(rep(list(reason), length(wanted)), wanted)
    ))
  }

  survey_columns <- file[, .(
    pip_id, country_code, surveyid_year, survey_acronym, welfare_type, module,
    coverage
  )]
  levels <- pd_estimate_levels(survey, file$coverage)
  ppp_columns <- names(survey)[startsWith(names(survey), "welfare_ppp_")]
  values <- list()
  failures <- list()
  for (level in names(levels)) {
    level_rows <- levels[[level]]
    level_weight <- as.numeric(survey[["weight"]])[level_rows]
    for (column in ppp_columns) {
      # Ordered by welfare once for all the estimates.
      welfare <- as.numeric(survey[[column]])[level_rows]
      weight <- level_weight
      draw <- imputation[level_rows]
      if (is.unsorted(welfare, na.rm = TRUE)) {
        ascending <- order(welfare)
        welfare <- welfare[ascending]
        weight <- weight[ascending]
        draw <- draw[ascending]
      }
      ppp_year <- as.integer(
        sub("^welfare_ppp_([0-9]{4}).*$", "\\1", column)
      )
      for (name in setdiff(wanted, names(failures))) {
        value <- tryCatch(
          pipster::pipmd_imputations(
            welfare, weight, draw, .PD_ESTIMATES[[name]]$compute, ppp_year
          ),
          error = function(cnd) cnd
        )
        if (inherits(value, "error")) {
          failures[[name]] <- paste0(
            column, ", ", level, ": ", conditionMessage(value)
          )
        } else {
          values[[name]] <- c(values[[name]], list(data.table::data.table(
            survey_columns,
            reporting_level = level,
            ppp_column = column,
            ppp_year = ppp_year,
            data.table::as.data.table(value),
            version_id_deflated = file$version_id_deflated,
            method = methods[[name]]
          )))
        }
      }
    }
  }
  # All the PPP columns and levels of a file, or none: half a result would
  # look finished in the next run.
  values <- lapply(
    values[setdiff(names(values), names(failures))],
    data.table::rbindlist
  )

  return(list(values = values, failures = failures))
}

# The price step gave each area weights that add up to its population,
# so the whole file is the pooled distribution for national coverage.
pd_estimate_levels <- function(survey, coverage) {
  levels <- stats::setNames(list(seq_len(nrow(survey))), coverage)
  level_column <- data_level_column(attr(survey, "pop_data_level"))
  if (is.na(level_column)) {
    return(levels)
  }
  area <- as.character(survey[[level_column]])
  areas <- sort(unique(area))
  if (length(areas) > 1L) {
    # When PFW names an area, use that area's rows once. Pooling under
    # the same name would label the whole distribution as that area.
    levels[areas] <- lapply(areas, function(one) which(area %in% one))
  }

  return(levels)
}
