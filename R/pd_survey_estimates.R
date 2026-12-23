# The estimates pipdata asks pipster for, one entry each. pipster only
# calculates; choosing surveys, reading and saving happen here.
#
#   compute    function(welfare, weight, ppp_year) returning a list of
#              vectors of one length: the value columns of the saved table.
#              NULL when the estimate does not exist for that PPP year.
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
      pipster = c("pipmd_median", "pipmd_sorted", "pipmd_check_input"),
      wbpip = c("md_compute_median", "md_compute_lorenz")
    )
  ),
  gini = list(
    compute = function(welfare, weight, ppp_year) {
      pipster::pipmd_gini(welfare, weight)
    },
    functions = list(
      pipster = c("pipmd_gini", "pipmd_sorted", "pipmd_check_input"),
      wbpip = "md_compute_gini"
    )
  ),
  mld = list(
    compute = function(welfare, weight, ppp_year) {
      pipster::pipmd_mld(welfare, weight)
    },
    functions = list(
      pipster = c("pipmd_mld", "pipmd_mean", "pipmd_check_input"),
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
        "pipmd_sorted", "pipmd_check_input"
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
        "pipmd_quantile_shares", "pipmd_sorted", "pipmd_check_input"
      ),
      wbpip = c("md_compute_cumulative_share", "md_compute_lorenz")
    )
  ),
  poverty = list(
    compute = function(welfare, weight, ppp_year) {
      lines <- .PD_POVERTY_LINES[[as.character(ppp_year)]]
      if (is.null(lines)) {
        return(NULL)
      }
      values <- pipster::pipmd_poverty(welfare, weight, povline = lines)
      names(values)[names(values) == "povline"] <- "poverty_line"
      values
    },
    functions = list(
      pipster = c("pipmd_poverty", "pipmd_check_input"),
      wbpip = c(
        "md_compute_poverty_stats", "md_compute_fgt", "calc_fgt",
        "md_compute_watts", "watt_computation"
      )
    )
  )
)

#' Calculate and save the estimates of each survey
#'
#' For each poverty-calculator file of a survey in the release's PFW that has
#' a price-adjusted version, reads that exact version once, calculates the
#' estimates with pipster and saves them through stamp. Table Maker files
#' (module `ALL`) are the same surveys in another form and are not used.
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
#' `reporting_level`, `ppp_column`, `ppp_year`, `version_id_deflated` (the
#' price-adjusted version the row comes from) and `method` (a code that
#' changes when the functions behind the number change). There is one set of
#' rows per PPP column and reporting level. The whole file is reported at the
#' level PFW gives in `survey_coverage`; a survey that PFW treats by area
#' (such as China) also has rows for `rural` and `urban`.
#'
#' A row is current when its price-adjusted version is the one the shared
#' list names and its method has not changed. Only the others are calculated.
#' Each estimate stands alone: when one fails for a file, the reason is
#' reported, the file's other estimates and the other files go on, and the
#' next run tries that one again.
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
  plan[, `:=`(
    pip_id = files$pip_id[row],
    version_id_deflated = files$version_id_deflated[row],
    method = methods[estimate]
  )]
  current <- lapply(saved, function(table) {
    unique(table[, .(pip_id, version_id_deflated, method)])
  }) |>
    data.table::rbindlist(idcol = "estimate")
  plan[, status := "calculated"]
  plan[
    current,
    status := "current",
    on = .(estimate, pip_id, version_id_deflated, method)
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
  files <- files[pd_clean_store(pip_id) == "pip_pc"]

  coverage <- pfw[inpovcal == 1, .(
    country_code = toupper(as.character(country_code)),
    surveyid_year = as.integer(surveyid_year),
    survey_acronym = toupper(as.character(survey_acronym)),
    welfare_type = tolower(as.character(welfare_type)),
    coverage = tolower(as.character(survey_coverage))
  )]
  keys <- names(listed)
  files[
    coverage,
    coverage := i.coverage,
    on = keys
  ]
  files[, module := toupper(sub("^.*_", "", pip_id))]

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

  return(pd_hash_object(
    list(pd_canonical_function(estimate$compute), behind, lines)
  ))
}

pd_estimate_id <- function(name) {
  paste0("estimate_", name)
}

# One saved estimate table. Of the chosen countries, only the rows that are
# current stay: same price-adjusted version as in `files` and same method. A
# table never holds a number whose input or method has changed.
pd_estimate_read <- function(name, method, files, countries) {
  id <- pd_estimate_id(name)
  version <- stamp::st_latest(paste0(id, ".qs2"), alias = "pip_inv")
  if (is.na(version) || !nzchar(version)) {
    return(data.table::data.table(
      pip_id = character(),
      version_id_deflated = character(),
      method = character()
    ))
  }
  table <- data.table::as.data.table(
    pipload::pip_read(id, alias = "pip_inv", verbose = FALSE)
  )
  chosen <- if (is.null(countries)) {
    rep(TRUE, nrow(table))
  } else {
    table$country_code %in% countries
  }
  listed <- files$version_id_deflated[match(table$pip_id, files$pip_id)]
  current <- table$version_id_deflated %in% listed &
    table$version_id_deflated == listed &
    table$method == method

  return(table[!chosen | current %in% TRUE])
}

# Save each table that has rows; the version of each, NA for an empty one.
pd_estimate_save <- function(tables) {
  vapply(
    names(tables),
    function(name) {
      table <- tables[[name]]
      if (!nrow(table)) {
        return(NA_character_)
      }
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
    pip_id, country_code, surveyid_year, survey_acronym, welfare_type, module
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
      if (is.unsorted(welfare, na.rm = TRUE)) {
        ascending <- order(welfare)
        welfare <- welfare[ascending]
        weight <- weight[ascending]
      }
      ppp_year <- as.integer(
        sub("^welfare_ppp_([0-9]{4}).*$", "\\1", column)
      )
      for (name in setdiff(wanted, names(failures))) {
        value <- tryCatch(
          .PD_ESTIMATES[[name]]$compute(welfare, weight, ppp_year),
          error = function(cnd) cnd
        )
        if (inherits(value, "error")) {
          failures[[name]] <- paste0(
            column, ", ", level, ": ", conditionMessage(value)
          )
        } else if (!is.null(value)) {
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

# The rows of each reporting level of one price-adjusted file: the whole
# file, and each area when PFW treats the survey by area. The price step
# already gave the areas weights that add up to their population, so the
# whole file is the pooled national distribution.
pd_estimate_levels <- function(survey, coverage) {
  levels <- stats::setNames(list(seq_len(nrow(survey))), coverage)
  level_column <- data_level_column(attr(survey, "pop_data_level"))
  if (is.na(level_column)) {
    return(levels)
  }
  area <- as.character(survey[[level_column]])
  areas <- sort(unique(area))
  if (length(areas) > 1L) {
    levels <- c(
      levels,
      lapply(stats::setNames(nm = areas), function(one) which(area %in% one))
    )
  }

  return(levels)
}
