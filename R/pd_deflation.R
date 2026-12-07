# Fixed M2 adapter. Only admitted atomic columns are operated on, after removing
# the table class; the legacy S3 deflation route below is deliberately unchanged.
pd_deflation_frame <- function(x) {
  if (!is.list(x) || !(identical(class(x), "data.frame") ||
      identical(class(x), c("data.table", "data.frame")) ||
      identical(class(x), c("pipmd", "data.table", "data.frame")))) {
    stop("bounded input requires a supported microdata table")
  }
  x <- unclass(x)
  if (!length(x) || anyNA(names(x)) || any(!nzchar(names(x))) ||
      anyDuplicated(names(x))) stop("bounded empty or duplicate table columns")
  sizes <- integer(length(x))
  for (i in seq_along(x)) {
    value <- x[[i]]
    if (is.object(value)) {
      if (!identical(class(value), "factor")) {
        stop("bounded column has unsupported class")
      }
      levels <- attr(value, "levels")
      if (length(attributes(value)) != 2L ||
          !all(c("levels", "class") %in% names(attributes(value))) ||
          is.object(levels) || !is.character(levels) ||
          !is.null(attributes(levels)) || anyNA(levels) || anyDuplicated(levels)) {
        stop("bounded malformed factor levels or attributes")
      }
      value <- unclass(value)
      if (!identical(typeof(value), "integer") ||
          any(!is.na(value) & (value < 1L | value > length(levels)))) {
        stop("bounded malformed factor codes")
      }
    }
    if (!is.atomic(value) || !is.null(attr(value, "dim"))) {
      stop("bounded column must be an atomic vector")
    }
    sizes[[i]] <- length(value)
  }
  if (!length(sizes) || sizes[[1L]] == 0L || any(sizes != sizes[[1L]])) {
    stop("bounded empty or malformed table")
  }
  return(x)
}

pd_deflation_number <- function(x, label, zero = FALSE, allow_missing = FALSE) {
  malformed <- is.object(x) || !typeof(x) %in% c("integer", "double") ||
    !is.null(attr(x, "dim")) || !length(x)
  if (!malformed && allow_missing) {
    # Match plain NA without exempting NaN, and only after checking shape.
    x <- x[!x %in% NA_real_]
  }
  if (malformed || any(!is.finite(x)) ||
      any(if (zero) x < 0 else x <= 0)) {
    stop(paste("bounded", label, "requires finite positive values (welfare permits zero)"))
  }
  return(invisible(NULL))
}

pd_deflation_select <- function(values, keys, label, allow_missing = FALSE) {
  pd_deflation_number(values, label, allow_missing = allow_missing)
  labels <- names(values)
  if (is.null(labels) || anyNA(labels) || any(!nzchar(labels)) ||
      anyDuplicated(labels)) stop(paste("bounded duplicate or unnamed", label))
  positions <- match(keys, labels)
  if (anyNA(positions)) stop(paste("bounded missing exact coverage for", label))
  selected <- unname(values[positions])
  if (allow_missing) pd_deflation_number(selected, label)
  return(selected)
}

pd_deflation_domains <- function(metadata, pfw) {
  pfw <- pd_deflation_frame(pfw)
  required <- c("country_code", "surveyid_year", "survey_acronym",
    "welfare_type", "is_alt_welf", "cpi_domain", "ppp_domain", "pop_domain")
  if (!all(required %in% names(pfw))) stop("bounded PFW identity is incomplete")
  for (field in c("country_code", "survey_acronym", "welfare_type")) {
    if (is.object(pfw[[field]]) || !is.character(pfw[[field]]) ||
        anyNA(pfw[[field]])) stop("bounded malformed PFW identity")
  }
  pd_deflation_number(pfw$surveyid_year, "PFW year")
  if (is.object(pfw$is_alt_welf) || !is.logical(pfw$is_alt_welf) ||
      anyNA(pfw$is_alt_welf)) stop("bounded malformed PFW alternative flag")
  rows <- pfw$country_code == metadata$country_code &
    pfw$surveyid_year == metadata$surveyid_year &
    pfw$survey_acronym == metadata$survey_acronym &
    pfw$welfare_type == metadata$welfare_type & !pfw$is_alt_welf
  if (sum(rows) != 1L) stop("bounded missing or duplicate PFW identity")
  out <- c(cpi = "national", ppp = "national", pop = "national")
  for (measure in names(out)) {
    column <- pfw[[paste0(measure, "_domain")]]
    pd_deflation_number(column, "domain")
    value <- column[rows]
    if (!value %in% c(1, 2)) stop("bounded unsupported domain")
    if (value == 2) {
      if (measure != "pop") {
        variable <- pfw[[paste0(measure, "_domain_var")]]
        if (is.object(variable) || !is.character(variable) ||
            length(variable) != length(rows) ||
            !identical(variable[rows], "urban")) {
          stop("bounded unsupported area domain variable")
        }
      }
      out[[measure]] <- "area"
    }
  }
  return(out)
}

pd_deflation_area <- function(data, level) {
  if (level == "national") return(rep("national", length(data$welfare)))
  column <- .data_level_columns[[level]]
  if (!identical(column, "area") || !column %in% names(data)) {
    stop("bounded missing area domain registry column")
  }
  area <- data[[column]]
  if (identical(class(area), "factor")) {
    area <- attr(area, "levels")[unclass(area)]
  }
  if (is.object(area) || !is.character(area) ||
      length(area) != length(data$welfare) || anyNA(area) ||
      !all(area %in% c("urban", "rural"))) stop("bounded malformed area coverage")
  return(area)
}

pd_deflation_population <- function(weight, year, area, pop, rescale) {
  keys <- paste0(year, "_", area)
  target <- pd_deflation_select(pop, keys, "population")
  if (!rescale) return(list(weight = weight, keys = unique(keys), rule = "unchanged"))
  out <- weight
  for (domain in unique(area)) {
    rows <- area == domain
    total <- sum(weight[rows])
    pd_deflation_number(total, "domain weight sum")
    out[rows] <- weight[rows] * (target[rows] / total)
  }
  pd_deflation_number(out, "final weights")
  return(list(weight = out, keys = unique(keys), rule = "exact-year-domain-share"))
}

pd_deflate_microdata <- function(data, metadata, pfw, selections) {
  data <- pd_deflation_frame(data)
  required <- c("countrycode", "year", "survname", "hhid", "pid", "area",
                "welfare", "weight")
  if (!all(required %in% names(data))) stop("bounded microdata identity is incomplete")
  fields <- c("country_code", "surveyid_year", "survey_acronym", "welfare_type",
              "cpi", "ppp", "pop")
  if (is.object(metadata) || !is.list(metadata) ||
      anyNA(names(metadata)) || any(!nzchar(names(metadata))) ||
      anyDuplicated(names(metadata)) || !all(fields %in% names(metadata))) {
    stop("bounded malformed or missing exact metadata fields")
  }
  for (field in c("country_code", "survey_acronym", "welfare_type")) {
    value <- metadata[[field]]
    if (is.object(value) || !is.character(value) || length(value) != 1L ||
        anyNA(value) || !nzchar(value)) stop("bounded malformed metadata identity")
  }
  year <- metadata$surveyid_year
  pd_deflation_number(year, "survey year")
  if (length(year) != 1L || year != as.integer(year)) stop("bounded malformed year")
  pd_deflation_number(data$year, "row year")
  if (any(data$year != year)) stop("bounded mixed or mismatched year identity")
  for (field in c("countrycode", "survname", "hhid", "pid")) {
    value <- data[[field]]
    if (is.object(value) || !is.character(value) || anyNA(value) ||
        any(!nzchar(value))) stop("bounded malformed row identity")
  }
  if (any(data$countrycode != metadata$country_code) ||
      any(data$survname != metadata$survey_acronym) ||
      anyDuplicated(paste0(nchar(data$hhid), ":", data$hhid, data$pid))) {
    stop("bounded mismatched or duplicate row identity")
  }
  pd_deflation_number(data$welfare, "welfare", zero = TRUE)
  pd_deflation_number(data$weight, "weights")
  if (is.object(selections) || !is.character(selections) ||
      !is.null(attr(selections, "dim")) || !length(selections) ||
      anyNA(selections) || any(!grepl("^ppp_[0-9]{4}_[0-9]{2}_[0-9]{2}$", selections))) {
    stop("bounded malformed or empty vintage selection")
  }
  years <- substr(selections, 5L, 8L)
  if (anyDuplicated(years)) stop("bounded duplicate selected year")
  domains <- pd_deflation_domains(metadata, pfw)
  population <- pd_deflation_population(data$weight, year,
    pd_deflation_area(data, domains[["pop"]]), metadata$pop,
    domains[["pop"]] != "national")
  cpi_area <- pd_deflation_area(data, domains[["cpi"]])
  ppp_area <- pd_deflation_area(data, domains[["ppp"]])
  old <- names(data)[grepl("^welfare_[0-9]{4}$", names(data))]
  out <- data[setdiff(names(data), old)]
  out$welfare_lcu <- data$welfare
  out$weight <- population$weight
  cpi_keys <- character()
  ppp_keys <- character()
  for (i in seq_along(selections)) {
    ck <- paste0(years[[i]], "_", cpi_area)
    pk <- paste0(selections[[i]], "_", ppp_area)
    cpi <- pd_deflation_select(metadata$cpi, ck, "CPI", allow_missing = TRUE)
    ppp <- pd_deflation_select(metadata$ppp, pk, "PPP")
    value <- wbpip::deflate_welfare_mean(data$welfare, ppp, cpi)
    pd_deflation_number(value, "deflated welfare", zero = TRUE)
    if (any(data$welfare > 0 & value == 0)) {
      stop("bounded positive welfare underflowed to zero")
    }
    out[[paste0("welfare_", years[[i]])]] <- value
    cpi_keys <- c(cpi_keys, unique(ck))
    ppp_keys <- c(ppp_keys, unique(pk))
  }
  attributes(out) <- list(names = names(out), class = "data.frame",
    row.names = c(NA_integer_, -as.integer(length(data$welfare))))
  return(list(x = out, metadata = list(
    consumed_ppp_keys = ppp_keys, consumed_cpi_keys = cpi_keys,
    domains = domains, population_keys = population$keys,
    final_weight_rule = population$rule, final_weight = population$weight)))
}

pd_engine_deflation_recipe <- function(path, clean, metadata, pfw, selections) {
  parents <- unname(lapply(list(clean, metadata, pfw), function(record) {
    if (!is.list(record) || !pd_engine_string(record$path) ||
        !pd_engine_string(record$version_id)) {
      rlang::abort("Price adjustment requires exact clean, metadata and PFW pins.")
    }
    return(list(path = record$path, version_id = record$version_id))
  }))
  calculation <- function(path, parents) {
    data <- pipload::pip_read(clean_path, format = "qs2",
      version = clean_version, verbose = FALSE)
    metadata <- pipload::pip_read(metadata_path, format = "qs2",
      version = metadata_version, verbose = FALSE)
    pfw <- pipload::pip_read(pfw_path, format = "qs2",
      version = pfw_version, verbose = FALSE)
    pd_deflate_microdata(data, metadata, pfw, selections)
  }
  constants <- list(
    clean_path = clean$path, clean_version = clean$version_id,
    metadata_path = metadata$path, metadata_version = metadata$version_id,
    pfw_path = pfw$path, pfw_version = pfw$version_id, selections = selections
  )
  return(list(path = path, parents = parents, calculation = calculation,
              helpers = list(), constants = constants, semantic_schema = NULL,
              semantic = list(), format = "rds"))
}

pd_engine_mean_recipe <- function(path, adjustment, year) {
  if (!pd_engine_string(year) || !grepl("^[0-9]{4}$", year)) {
    rlang::abort("Mean requires one explicit four-digit PPP year.")
  }
  selections <- adjustment$constants$selections
  if (!is.character(selections) || !any(grepl(
    paste0("^ppp_", year, "_[0-9]{2}_[0-9]{2}$"), selections
  ))) {
    rlang::abort(paste0("Paired adjustment does not select welfare_", year, "."))
  }
  calculation <- function(path, parents) {
    parent <- parents[[1L]]
    adjusted <- unclass(stamp::st_load_version(parent$path, parent$version_id,
                                              verbose = FALSE))
    list(x = pd_mean_microdata(adjusted[[welfare_column]], adjusted[["weight"]]))
  }
  return(list(
    path = path,
    parents = list(list(path = adjustment$path, version_id = NULL)),
    calculation = calculation,
    helpers = list(),
    constants = list(welfare_column = paste0("welfare_", year)),
    semantic_schema = NULL,
    semantic = list(),
    format = "rds"
  ))
}

#' Validate a single cleaned survey for deflation
#'
#' @param dt A cleaned survey `data.table` with class `pipmd` or `pipgd`.
#' @return Invisibly `TRUE` if valid; aborts with an informative error otherwise.
#' @noRd
.validate_deflation_input <- function(dt) {
  if (!data.table::is.data.table(dt)) {
    cli::cli_abort(
      "Input must be a {.cls data.table}, not {.cls {class(dt)[1]}}.",
      class = c("validate_deflation_input", "piperr")
    )
  }
  if (!any(c("pipmd", "pipgd") %in% class(dt))) {
    cli::cli_abort(
      "Input must have class {.cls pipmd} or {.cls pipgd}.",
      class = c("validate_deflation_input", "piperr")
    )
  }
  required_cols <- c("welfare", "weight")
  missing_cols  <- setdiff(required_cols, names(dt))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Input is missing required columns: {.field {missing_cols}}.",
      class = c("validate_deflation_input", "piperr")
    )
  }
  na_cols <- required_cols[vapply(required_cols, function(col) anyNA(dt[[col]]), logical(1L))]
  if (length(na_cols) > 0L) {
    cli::cli_abort(
      "Input has NA values in required columns: {.field {na_cols}}.",
      class = c("validate_deflation_input", "piperr")
    )
  }
  required_attrs <- c(
    "survey_id",
    "country_code",
    "surveyid_year",
    "survey_acronym",
    "reporting_level",
    "ppp_data_level",
    "cpi_data_level"
  )
  missing_attrs <- setdiff(required_attrs, names(attributes(dt)))
  if (length(missing_attrs) > 0L) {
    cli::cli_abort(
      "Input is missing required attributes: {.field {missing_attrs}}.",
      class = c("validate_deflation_input", "piperr")
    )
  }
  invisible(TRUE)
}

#' Load CPI, PPP, and population metadata for a survey from stamp
#'
#' Uses the master inventory to resolve the metadata stamp version that
#' corresponds to the given `pip_id` and optional data version, then loads
#' the metadata from stamp and returns the CPI, PPP, and population as
#' named numeric vectors (the format produced by [pd_aux_attr()]).
#'
#' @param pip_id Character scalar. The survey identifier (e.g.
#'   `"CHN_2015_CHIP_INC_D1"`).
#' @param version Character scalar or `NULL`. If `NULL`, the most recent
#'   inventory entry for `pip_id` (by `created_at_metadata`) is used. When
#'   supplied, it must match the `content_hash_data` column in the inventory.
#' @param verbose Logical scalar passed from [pd_deflation()]. Controls
#'   whether `pipload` I/O calls emit informational messages.
#' @return A named list with elements `cpi`, `ppp`, and `pop`, each a named
#'   numeric vector as stored in the `pip_meta` stamp alias.
#' @noRd
.load_deflation_aux <- function(pip_id, version = NULL, verbose) {
  inv <- pipload::load_pip_master_inventory(verbose = verbose)

  # Use a local binding with a different name to avoid data.table scoping:
  # inside DT[i], bare names resolve to columns first, so `pip_id` would

  # match the column rather than the function argument.
  target_id <- pip_id
  row <- inv[inv$pip_id == target_id, ]
  if (nrow(row) == 0L) {
    cli::cli_abort(
      paste0(
        "No inventory entry found for {.val {pip_id}}. ",
        "Run pd_process_data() first to populate the master inventory."
      ),
      class = c("load_deflation_aux", "piperr")
    )
  }

  if (!is.null(version)) {
    target_ver <- version
    row <- row[row$content_hash_data == target_ver, ]
    if (nrow(row) == 0L) {
      cli::cli_abort(
        "No inventory entry for {.val {pip_id}} at data version {.val {version}}.",
        class = c("load_deflation_aux", "piperr")
      )
    }
  } else {
    # Sort descending on created_at_metadata (ISO timestamp) so head() reliably
    # selects the most recent inventory entry.
    row <- row[order(row$created_at_metadata, decreasing = TRUE), ]
    row <- utils::head(row, 1L)
  }

  # Use version_id_metadata stored in the master inventory.
  # If the version is stale (artifact replaced by a newer run), fall back
  # to loading the latest available version.
  meta_version <- if (
    "version_id_metadata" %in%
      names(row) &&
      !is.na(row$version_id_metadata[[1L]])
  ) {
    row$version_id_metadata[[1L]]
  } else {
    NULL
  }

  meta <- tryCatch(
    pipload::pip_read(
      id = pip_id,
      alias = "pip_meta",
      version = meta_version,
      verbose = verbose
    ),
    error = function(e) NULL
  )

  if (is.null(meta)) {
    cli::cli_warn(
      paste0(
        "Stored version for {.val {pip_id}} metadata is stale or missing. ",
        "Loading latest available version."
      ),
      class = c("load_deflation_aux_stale_version", "pipwrn")
    )
    meta <- pipload::pip_read(
      id = pip_id,
      alias = "pip_meta",
      version = NULL,
      verbose = verbose
    )
  }

  list(cpi = meta$cpi, ppp = meta$ppp, pop = meta$pop)
}

#' Deflation of welfare using auxiliary data
#'
#' Deflates a single cleaned survey `data.table`. Two input modes:
#'
#' - **Mode A** (`dt`): pass the cleaned survey directly. When
#'   `cpi`/`ppp`/`pop` are `NULL`, auxiliary metadata is loaded automatically
#'   from stamp via the master inventory.
#' - **Mode B** (`pip_id`): pass a survey identifier and optional stamp
#'   version. The survey and metadata are both loaded automatically.
#'
#' To deflate many surveys in a batch, use the exported
#' `pd_deflate_pipeline()` wrapper, which iterates over the master inventory
#' and calls `pd_deflation()` for each survey.
#'
#' @param dt A single cleaned survey `data.table` (class `pipmd` or `pipgd`),
#'   or `NULL` when `pip_id` is given instead.
#' @param cpi Named numeric vector of CPI values (as returned by
#'   [pd_aux_attr()]), or a `data.table` from `pipload::pip_load_aux("cpi")`
#'   for the legacy interface. `NULL` triggers inventory-based loading.
#' @param ppp Named numeric vector of PPP values (as returned by
#'   [pd_aux_attr()]), or a `data.table` from `pipload::pip_load_aux("ppp")`
#'   for the legacy interface. `NULL` triggers inventory-based loading.
#' @param pop Named numeric vector of population values (as returned by
#'   [pd_aux_attr()]), or a `data.table` from `pipload::pip_load_aux("pop")`
#'   for the legacy interface. `NULL` triggers inventory-based loading.
#' @param pip_id Character scalar. Survey identifier for Mode B (load from
#'   stamp). Ignored when `dt` is provided.
#' @param version Character scalar or `NULL`. Stamp version used when loading
#'   the survey (Mode B) or resolving the metadata version from the master
#'   inventory.
#' @param verbose Logical. When `TRUE` (the default), informational messages
#'   from downstream `pipload`/`stamp` I/O calls are shown. Set to `FALSE` to
#'   suppress them. Defaults to `getOption("pipdata.verbose", default = TRUE)`.
#'
#' @return The input survey `data.table` augmented with `welfare_lcu` and
#'   `welfare_ppp_*` columns, and three attributes:
#'   - `welfare_vars`: character vector of all `welfare_*` column names
#'   - `adj_pop`: logical; `TRUE` if population weights were adjusted
#'   - `ppp_sort`: integer base year used for row sorting (e.g. `2017L`), or
#'     `NULL` when deflation produced no `welfare_ppp_*` columns
#'   Returns `NA` when deflation fails (error logged via `log_failure()`).
#' @export
#'
#' @note `pd_deflation()` is a single-survey deflation helper. When
#'   `cpi`/`ppp`/`pop` are `NULL` (the default), it resolves the matching
#'   metadata version from the master inventory and loads CPI/PPP/pop
#'   automatically. All package-level environment access uses the unified
#'   `.pipdataenv` via accessor helpers (`pd_env_set()`, `pd_env_get()`,
#'   `pd_env_rm()`).
#'
#' @family pd_process_data pipeline
#'
#' @examples
#' \dontrun{
#' # Mode A: pass survey directly, aux loaded automatically from master inventory
#' release <- "20250203"
#' pipfun::setup_working_release(release)
#' pfw <- pipload::pip_load_aux("pfw")
#' gd  <- pipload::pip_load_dlw("CHN", 2015)
#' ls  <- pd_cpfw_merge(gd, pfw)
#' x   <- pd_dlw_clean(gd)[["CHN_2015_CHIP_INC_D1"]]
#' pd_deflation(x)
#'
#' # Legacy Mode A: explicit aux tables
#' ppp <- pipload::pip_load_aux("ppp")
#' cpi <- pipload::pip_load_aux("cpi")
#' pop <- pipload::pip_load_aux("pop")
#' pd_deflation(x, cpi = cpi, ppp = ppp, pop = pop)
#'
#' # Mode B: load by survey id
#' pd_deflation(pip_id = "CHN_2015_CHIP_INC_D1")
#' }
pd_deflation <- function(
  dt = NULL,
  cpi = NULL,
  ppp = NULL,
  pop = NULL,
  pip_id = NULL,
  version = NULL,
  verbose = getOption("pipdata.verbose", default = TRUE)
) {
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Input resolution   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  # Mode B: load single survey from stamp by pip_id
  if (is.null(dt)) {
    if (is.null(pip_id)) {
      cli::cli_abort(
        "Either {.arg dt} or {.arg pip_id} must be provided.",
        class = c("pd_deflation", "piperr")
      )
    }
    dt <- pipload::pip_read(id = pip_id, alias = "pip", version = version, verbose = verbose)
    # stamp round-trips strip the pip S3 class prefix — restore it.
    # Prefer assign_pipclass() (reads the `module` column); fall back to
    # inferring from the pip_id last segment when module was dropped on save.
    if ("module" %in% names(dt)) {
      dt <- pipload::assign_pipclass(dt)
    } else {
      pip_module <- utils::tail(strsplit(pip_id, "_", fixed = TRUE)[[1L]], 1L)
      dt <- if (grepl("GROUP", pip_module, ignore.case = TRUE)) {
        pipload::as_pipgd(dt)
      } else {
        pipload::as_pipmd(dt)
      }
    }
  }

  # Resolve pip_id from survey attributes when not supplied by the caller.
  # Construct using the same logic as cache_id():
  #   {country_code}_{surveyid_year}_{survey_acronym}_{INC|CON}_{module}
  if (is.null(pip_id)) {
    required_id_attrs <- c(
      "country_code",
      "surveyid_year",
      "survey_acronym",
      "welfare_type",
      "module"
    )
    missing_id_attrs <- setdiff(required_id_attrs, names(attributes(dt)))
    if (length(missing_id_attrs) > 0L) {
      cli::cli_abort(
        "Cannot construct {.arg pip_id}: missing attributes {.field {missing_id_attrs}}.",
        class = c("pd_deflation", "piperr")
      )
    }
    wt_map <- c(income = "INC", consumption = "CON")
    wt <- wt_map[attr(dt, "welfare_type")]
    pip_id <- paste(
      attr(dt, "country_code"),
      attr(dt, "surveyid_year"),
      attr(dt, "survey_acronym"),
      wt,
      attr(dt, "module"),
      sep = "_"
    )
  }

  # Determine whether aux was provided explicitly (legacy path)
  use_legacy <- !is.null(cpi) && !is.null(ppp) && !is.null(pop)

  if (use_legacy) {
    if (data.table::is.data.table(ppp)) {
      ppp <- ppp_to_wide(ppp = ppp)
    }
    if (data.table::is.data.table(cpi) && "cpi2005_SM21" %in% names(cpi)) {
      data.table::setnames(cpi, "cpi2005_SM21", "cpi2005") # temporal solution
    }
  } else {
    aux <- .load_deflation_aux(pip_id = pip_id, version = version, verbose = verbose)
    cpi <- aux$cpi
    ppp <- aux$ppp
    pop <- aux$pop
  }

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Deflate   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  deflation(dt, cpi = cpi, ppp = ppp, pop = pop)
}

pd_deflation_exact <- function(pip_id, data_version_id, metadata_version_id,
                               data_hash = NULL, metadata_hash = NULL,
                               verbose = FALSE) {
  if (any(!nzchar(c(data_version_id, metadata_version_id)))) {
    cli::cli_abort("Exact data and metadata versions are required.",
                   class = c("pd_deflation_exact", "piperr"))
  }
  dt <- pipload::pip_read(id = pip_id, alias = "pip",
                          version = data_version_id, verbose = verbose)
  meta <- pipload::pip_read(id = pip_id, alias = "pip_meta",
                            version = metadata_version_id, verbose = verbose)
  if (!is.null(data_hash) && !identical(stamp::st_hash_obj(dt), data_hash)) {
    cli::cli_abort("Exact cleaned-data hash mismatch.",
                   class = c("pd_deflation_exact_hash", "piperr"))
  }
  if (!is.null(metadata_hash) && !identical(stamp::st_hash_obj(meta), metadata_hash)) {
    cli::cli_abort("Exact metadata hash mismatch.",
                   class = c("pd_deflation_exact_hash", "piperr"))
  }
  pd_deflation(dt = dt, cpi = meta$cpi, ppp = meta$ppp, pop = meta$pop,
               pip_id = pip_id, verbose = verbose)
}

#' Strict exact deflation for typed stage execution
#'
#' Unlike the public deflation methods, this internal path does not use
#' `safe_deflation()` and therefore preserves transform conditions.
#' @noRd
pd_deflation_exact_strict <- function(pip_id, data_version_id,
                                      metadata_version_id, data_hash = NULL,
                                      metadata_hash = NULL, verbose = FALSE) {
  if (any(!nzchar(c(data_version_id, metadata_version_id)))) {
    cli::cli_abort("Exact data and metadata versions are required.",
                   class = c("pd_deflation_exact", "piperr"))
  }
  dt <- pipload::pip_read(id = pip_id, alias = "pip",
                          version = data_version_id, verbose = verbose)
  meta <- pipload::pip_read(id = pip_id, alias = "pip_meta",
                            version = metadata_version_id, verbose = verbose)
  if (!is.null(data_hash) && !identical(stamp::st_hash_obj(dt), data_hash)) {
    cli::cli_abort("Exact cleaned-data hash mismatch.",
                   class = c("pd_deflation_exact_hash", "piperr"))
  }
  if (!is.null(metadata_hash) &&
      !identical(stamp::st_hash_obj(meta), metadata_hash)) {
    cli::cli_abort("Exact metadata hash mismatch.",
                   class = c("pd_deflation_exact_hash", "piperr"))
  }
  .validate_deflation_input(dt)
  if (inherits(dt, "pipmd")) {
    return(.deflation_pipmd_core(dt, meta$cpi, meta$ppp, meta$pop))
  }
  .deflation_pipgd_core(dt, meta$cpi, meta$ppp, meta$pop)
}

#' Deflation of welfare using auxiliary data (lower level)
#'
#' @param dt data.table of cleaned DLW survey from `wbpip_clean`
#' @inheritParams pd_deflation
#' @param ... extra arguments
#'
#' @return data.table
#' @export
deflation <- function(dt,  cpi, ppp, pop,...) {
  UseMethod("deflation")
}

#' Deflation of welfare for micro data
#'
#' @inheritParams deflation
#' @return data.table
#' @export
deflation.pipmd <- function(dt, cpi, ppp, pop, ...) {
  .validate_deflation_input(dt)
  safe_deflation(dt, cpi, ppp, pop, .deflation_pipmd_core)
}

#' Deflation of welfare for group data
#'
#' @inheritParams deflation
#' @return data.table
#' @export
deflation.pipgd <- function(dt, cpi, ppp, pop, ...) {
  .validate_deflation_input(dt)
  safe_deflation(dt, cpi, ppp, pop, .deflation_pipgd_core)
}

#' Shared tryCatch scaffold for deflation S3 methods
#'
#' Sets the `log_survey_id` environment variable, wraps `deflation_fn` in a
#' tryCatch, and returns `NA` with a log entry on failure.
#'
#' @param dt A cleaned survey `data.table`.
#' @param cpi CPI aux (named numeric vector or `data.table`).
#' @param ppp PPP aux (named numeric vector or `data.table`).
#' @param pop Population aux (named numeric vector or `data.table`).
#' @param deflation_fn A function accepting `(dt, cpi, ppp, pop)` that
#'   performs the actual deflation logic.
#' @return The result of `deflation_fn`, or `NA` if it errors.
#' @noRd
safe_deflation <- function(dt, cpi, ppp, pop, deflation_fn) {
  pd_env_set("log_survey_id", attr(dt, "survey_id"))
  on.exit(pd_env_rm("log_survey_id"))

  tryCatch(
    expr = deflation_fn(dt, cpi, ppp, pop),
    error = function(cnd) {
      survey_id <- pd_env_get("log_survey_id")
      cli::cli_alert("The survey {survey_id} was skipped")
      log_failure(cnd)
      NA
    }
  )
}

#' Core deflation logic for micro-data surveys
#'
#' @param dt Cleaned `pipmd` data.table (copy will be made internally).
#' @param cpi CPI aux (named numeric vector or `data.table`).
#' @param ppp PPP aux (named numeric vector or wide `data.table` after
#'   [ppp_to_wide()]).
#' @param pop Population aux (named numeric vector or `data.table`).
#' @return Deflated `data.table` with `welfare_lcu` and `welfare_ppp_*`
#'   columns plus factor-formatted character columns. Includes attributes:
#'   - `welfare_vars`: character vector of welfare column names
#'   - `adj_pop`: logical; TRUE if population adjustment was applied
#'   - `ppp_sort`: integer base year used for row sorting (e.g. `2017L`), or
#'     `NULL` when no `welfare_ppp_*` columns are present
#' @noRd
.deflation_pipmd_core <- function(dt, cpi, ppp, pop) {
  dt_c <- data.table::copy(dt)
  cpi <- if (data.table::is.data.table(cpi)) data.table::copy(cpi) else cpi
  ppp <- if (data.table::is.data.table(ppp)) data.table::copy(ppp) else ppp
  pop <- if (data.table::is.data.table(pop)) data.table::copy(pop) else pop

  dt_c <- add_aux(dt_c, ppp, cpi)
  dt_c <- welfare_lcu(dt_c)
  dt_c <- deflate_wlf(dt_c)

  # Track whether population adjustment was applied. adj_pop is TRUE iff
  # pop_data_level is a registered column-pointer sentinel resolved by
  # data_level_column() (currently only "area").
  adj_pop <- !is.na(data_level_column(attr(dt_c, "pop_data_level")))

  # Branch on the survey's own pop_data_level attr — handles the mixed-domain
  # case where reporting_level == 2 but pop_data_level == "national" correctly.
  if (adj_pop) {
    dt_c <- adjust_population(dt_c, pop)
  }

  # Remove welfare column (welfare_lcu is the canonical version after deflation)
  dt_c[, welfare := NULL]

  result <- finalize_deflation_output(char_to_fct(dt_c))

  # Set welfare_vars attribute (all columns starting with "welfare_")
  welfare_cols <- grep("^welfare_", names(result), value = TRUE)
  data.table::setattr(result, "welfare_vars", welfare_cols)
  data.table::setattr(result, "adj_pop", adj_pop)

  result
}

#' Core deflation logic for grouped-data surveys
#'
#' @inheritParams .deflation_pipmd_core
#' @return Deflated `data.table` with `welfare_lcu` and `welfare_ppp_*`
#'   columns plus factor-formatted character columns. Includes attributes:
#'   - `welfare_vars`: character vector of welfare column names
#'   - `adj_pop`: logical; always FALSE for grouped-data (no subnational support)
#'   - `ppp_sort`: integer base year used for row sorting (e.g. `2017L`), or
#'     `NULL` when no `welfare_ppp_*` columns are present
#' @noRd
.deflation_pipgd_core <- function(dt, cpi, ppp, pop) {
  dt_c <- data.table::copy(dt)
  cpi <- if (data.table::is.data.table(cpi)) data.table::copy(cpi) else cpi
  ppp <- if (data.table::is.data.table(ppp)) data.table::copy(ppp) else ppp
  pop <- if (data.table::is.data.table(pop)) data.table::copy(pop) else pop

  dt_c <- add_aux(dt_c, ppp, cpi)
  dt_c <- welfare_lcu(dt_c)
  dt_c <- deflate_wlf(dt_c)

  # Remove welfare column (welfare_lcu is the canonical version after deflation)
  dt_c[, welfare := NULL]

  result <- finalize_deflation_output(char_to_fct(dt_c))

  # Set welfare_vars attribute (all columns starting with "welfare_")
  # For grouped-data, population adjustment is never applied (always FALSE)
  welfare_cols <- grep("^welfare_", names(result), value = TRUE)
  data.table::setattr(result, "welfare_vars", welfare_cols)
  data.table::setattr(result, "adj_pop", FALSE)

  result
}


#' Reorder columns and rows in deflation output
#'
#' Columns: `welfare_lcu`, `weight` first; then `welfare_ppp_*`
#' (newest base year first); then all remaining columns.
#' Rows: sorted ascending by the newest `welfare_ppp_*` column, then `weight`.
#'
#' @param dt Deflated `data.table` (after `char_to_fct()`).
#' @return `dt` with columns and rows reordered (mutates by reference).
#'   Sets attribute `ppp_sort` (integer) to the base year of the
#'   `welfare_ppp_*` column used for sorting (e.g. `2017L`), or `NULL`
#'   when no `welfare_ppp_*` columns are present.
#' @keywords internal
finalize_deflation_output <- function(dt) {
  nms <- names(dt)

  # Helper: sort a character vector of column names by the first 4-digit year
  # found in the name, descending (newest first).
  sort_by_year_desc <- function(cols) {
    yrs <- as.integer(regmatches(cols, regexpr("[0-9]{4}", cols)))
    cols[order(-yrs)]
  }

  wlf_ppp <- sort_by_year_desc(grep("^welfare_ppp_", nms, value = TRUE))
  ppp_cols <- sort_by_year_desc(grep("^ppp_[0-9]{4}", nms, value = TRUE))
  cpi_cols <- sort_by_year_desc(grep("^cpi[0-9]{4}", nms, value = TRUE))

  new_block <- intersect(
    c(wlf_ppp, "area", ppp_cols, cpi_cols),
    nms
  )
  anchor <- intersect(c("welfare_lcu", "weight"), nms)
  rest <- setdiff(nms, c(anchor, new_block))
  data.table::setcolorder(dt, c(anchor, new_block, rest))

  if (length(wlf_ppp) > 0L) {
    data.table::setorderv(dt, c(wlf_ppp[[1L]], "weight"))
    # Record which PPP year was used for sorting so callers do not need to
    # parse column names (e.g. "welfare_ppp_2017_01_01" → ppp_sort = 2017L).
    ppp_sort_year <- as.integer(
      regmatches(wlf_ppp[[1L]], regexpr("[0-9]{4}", wlf_ppp[[1L]]))
    )
    data.table::setattr(dt, "ppp_sort", ppp_sort_year)
  } else {
    data.table::setattr(dt, "ppp_sort", NULL)
  }

  dt
}

#' Convert PPP data from `pipload` to wide format
#'
#' @param ppp data frame with ppp data from `pipload::pip_load_aux("ppp")`
#'
#' @return data.table with PPP values to wide format based on versioning
#' @export
#'
#' @examples
#' \dontrun{
#' release <- "20250203"
#' pipfun::setup_working_release(release)
#'
#' ppp <-  pipload::pip_load_aux("ppp")
#' x   <-  ppp_to_wide(ppp)
#' names(x)
#' }
ppp_to_wide <- function(ppp) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Identify ppp versions --------

  ppp[,
      ppp_version := {
        x <- paste0("ppp_", ppp_year, "_", release_version, "_", adaptation_version)
        x <- gsub("_v", "_0", x )
      }
  ]

  ppp_v <- ppp[, unique(ppp_version)]

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Transfer ppp data.table from long to wide --------

  ppp <- dcast(ppp,
               formula = country_code + ppp_data_level ~ ppp_version,
               value.var = "ppp",
  )

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Add all ppp_version to attributes --------

  setattr(ppp, "ppp_versions", ppp_v)

  #   ____________________________________________________________________________
  #   Return                                                                  ####
  return(ppp)

}

# add_rep_lvl() was removed 2026-05-07. It incorrectly broadcast the literal
# string "area" from the ppp_data_level attribute to all rows of a
# reporting_level column, causing NA PPP/CPI lookups for subnational surveys.
# Each deflation function now branches on its own *_data_level attribute
# directly — see add_ppp(), add_cpi(), and adjust_population().

#' Add auxiliary data for deflation
#'
#' @inheritParams pd_deflation
#' @return data.table
#' @keywords internal
add_aux <- function(dt, ppp ,cpi) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # computations   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

      ### Merge ppp ---------

      dt <- add_ppp(dt, ppp)

      ### Merge cpi ---------

      dt <- add_cpi(dt, cpi)

      ### Check and add base years

      dt <- cpi_ppp_years(dt, ppp)

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Return   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  return(dt)

}

#' Merge survey with PPP
#'
#' Accepts either a named numeric vector (format produced by [pd_aux_attr()])
#' or a wide `data.table` (legacy format from [ppp_to_wide()]).
#'
#' Named vector names follow the pattern
#' `ppp_{ppp_year}_{release_version}_{adaptation_version}_{reporting_level}`,
#' e.g. `"ppp_2017_01_01_national"`. Each unique version becomes a column in
#' `dt` with the matching value looked up via `ppp_data_level`.
#'
#' @param dt A cleaned survey `data.table` with a `ppp_data_level` attribute.
#' @param ppp Named numeric vector or wide `data.table`.
#' @return `dt` augmented with one column per PPP version and a `ppp_versions`
#'   attribute listing the version names.
#' @keywords internal
add_ppp <- function(dt, ppp) {

  if (data.table::is.data.table(ppp)) {
    # Legacy data.table path: ppp already in wide format from ppp_to_wide()
    ppp_c <- ppp[ppp$country_code == attributes(dt)$country_code$values]
    dt <- joyn::merge(
      dt,
      ppp_c,
      by = "ppp_data_level",
      match_type = "m:1",
      keep = "left",
      reportvar = FALSE,
      verbose = FALSE
    )
    return(dt)
  }

  # Named-vector path: names = "{ppp_version}_{reporting_level}"
  # ppp_version = "ppp_{year}_{rel}_{adapt}" (exactly 4 underscore-separated
  # segments), so split at position 5 to separate version from reporting level.
  nm <- names(ppp)
  parts <- strsplit(nm, "_", fixed = TRUE)
  ppp_versions <- vapply(
    parts,
    function(p) paste(p[seq_len(4L)], collapse = "_"),
    character(1L)
  )
  report_levels <- vapply(
    parts,
    function(p) paste(p[-seq_len(4L)], collapse = "_"),
    character(1L)
  )

  ppp_lvl <- attr(dt, "ppp_data_level")
  ppp_col <- data_level_column(ppp_lvl)
  unique_versions <- unique(ppp_versions)
  for (v in unique_versions) {
    idx <- ppp_versions == v
    lev_map <- stats::setNames(ppp[idx], report_levels[idx])
    # Branch on this function's ppp_data_level attribute via
    # data_level_column() — handles mixed domains independently of cpi.
    if (is.na(ppp_col)) {
      # National (or other literal level): scalar broadcast to all rows.
      dt[, (v) := lev_map[ppp_lvl]]
    } else {
      # Subnational: per-row lookup using the resolved column values.
      if (!ppp_col %in% names(dt)) {
        cli::cli_abort(
          "ppp_data_level is {.val {ppp_lvl}} but {.arg dt} has no {.field {ppp_col}} column.",
          class = c("add_ppp", "piperr")
        )
      }
      dt[, (v) := lev_map[as.character(dt[[ppp_col]])]]
    }
  }

  data.table::setattr(dt, "ppp_versions", unique_versions)
  return(dt)
}

#' Merge survey with CPI
#'
#' Accepts either a named numeric vector (format produced by [pd_aux_attr()])
#' or a `data.table` (legacy format from `pipload::pip_load_aux("cpi")`).
#'
#' Named vector names follow the pattern `{cpi_year}_{reporting_level}`,
#' e.g. `"2017_national"`. Each unique year becomes a `cpiYYYY` column in `dt`
#' with the matching value looked up via `cpi_data_level`.
#'
#' @param dt A cleaned survey `data.table` with a `cpi_data_level` attribute.
#' @param cpi Named numeric vector or `data.table`.
#' @return `dt` augmented with one `cpiYYYY` column per base year and a
#'   `cpi_years` attribute listing the year strings.
#' @keywords internal
add_cpi <- function(dt, cpi) {

  if (data.table::is.data.table(cpi)) {
    # Legacy data.table path
    con <- attr(dt, "country_code")
    svy_year <- attr(dt, "surveyid_year")
    svy_acr <- attr(dt, "survey_acronym")
    cpi_c <- cpi[
      country_code == con & survey_year == svy_year & survey_acronym == svy_acr
    ]
    cpi_vars <- grep("^cpi[0-9]{4}$", names(cpi_c), value = TRUE)
    cpi_years <- gsub("cpi([0-9]+)", "\\1", cpi_vars) |> unique() |> sort()
    data.table::setattr(dt, "cpi_years", cpi_years)
    cpi_to_keep <- c("cpi_data_level", cpi_vars)
    cpi_c <- cpi_c[, ..cpi_to_keep]
    dt <- joyn::merge(
      dt,
      cpi_c,
      by = "cpi_data_level",
      match_type = "m:1",
      keep = "left",
      reportvar = FALSE,
      verbose = FALSE
    )
    return(dt)
  }

  # Named-vector path: names = "{cpi_year}_{reporting_level}"
  # cpi_year is a 4-digit integer, always the first underscore-delimited segment.
  nm <- names(cpi)
  cpi_years <- sub("^([0-9]+)_.*$", "\\1", nm)
  report_levels <- sub("^[0-9]+_(.+)$", "\\1", nm)

  cpi_lvl <- attr(dt, "cpi_data_level")
  cpi_col <- data_level_column(cpi_lvl)
  unique_years <- unique(cpi_years)
  data.table::setattr(dt, "cpi_years", unique_years)

  for (yr in unique_years) {
    col <- paste0("cpi", yr)
    idx <- cpi_years == yr
    lev_map <- stats::setNames(cpi[idx], report_levels[idx])
    # Branch on this function's cpi_data_level attribute via
    # data_level_column() — handles mixed domains independently of ppp.
    if (is.na(cpi_col)) {
      # National (or other literal level): scalar broadcast to all rows.
      dt[, (col) := lev_map[cpi_lvl]]
    } else {
      # Subnational: per-row lookup using the resolved column values.
      if (!cpi_col %in% names(dt)) {
        cli::cli_abort(
          "cpi_data_level is {.val {cpi_lvl}} but {.arg dt} has no {.field {cpi_col}} column.",
          class = c("add_cpi", "piperr")
        )
      }
      dt[, (col) := lev_map[as.character(dt[[cpi_col]])]]
    }
  }

  return(dt)
}

#' Identify base years for deflation
#'
#' Compares available CPI and PPP years (from `dt` attributes set by
#' [add_cpi()] and [add_ppp()]) and sets a `base_years` attribute on `dt`.
#' When `ppp` is a named numeric vector the PPP versions are read from the
#' `ppp_versions` attribute of `dt` (set by [add_ppp()]); when `ppp` is a
#' `data.table` the versions come from its own `ppp_versions` attribute.
#'
#' @param dt A `data.table` that has already been processed by [add_cpi()] and
#'   [add_ppp()].
#' @param ppp Named numeric vector or wide PPP `data.table` (used only to
#'   locate the `ppp_versions` attribute).
#' @return `dt` with a `base_years` attribute.
#' @keywords internal
cpi_ppp_years <- function(dt, ppp) {
  tryCatch(
    expr = {
      # Named-vector path: ppp_versions attribute was placed on dt by add_ppp().
      # Legacy DT path: ppp_versions attribute lives on the ppp data.table.
      ppp_versions <- attr(dt, "ppp_versions")
      if (is.null(ppp_versions)) {
        ppp_versions <- attr(ppp, "ppp_versions")
      }

      if (is.null(ppp_versions)) {
        cli::cli_abort(
          "Cannot determine ppp_versions. Ensure add_ppp() ran before cpi_ppp_years()."
        )
      }

      ppp_years <- gsub("ppp_([0-9]+)(.*)", "\\1", ppp_versions) |>
        unique() |>
        sort()

      cpi_years <- attributes(dt)$cpi_years

      if (setequal(cpi_years, ppp_years)) {
        data.table::setattr(dt, "base_years", cpi_years)
      } else {
        base_ys <- intersect(cpi_years, ppp_years)
        data.table::setattr(dt, "base_years", base_ys)
        piperr(
          message = paste0(
            "CPI and PPP years available do NOT match. ",
            "Only the intersect will be used: {.field {base_ys}}"
          ),
          name = "cpi_ppp"
        )
      }
    },
    cpi_ppp = function(cnd) {
      log_failure(cnd)
    }
  )

  return(dt)
}


#' Create welfare_lcu variable
#'
#' @inheritParams pd_deflation
#'
#' @return data.table
#' @keywords internal
welfare_lcu <- function(dt) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # computations   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  dt[,
     welfare_lcu := welfare
  ]
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Return   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  return(dt)

}


#' Deflate welfare vector
#'
#' @param dt data.table with welfare LCU
#'
#' @return data.table
#' @keywords internal
deflate_wlf <- function(dt) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # computations   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  base_years <- attributes(dt)$base_years

  dt_c <- copy(dt) # Fix copy

  # get_welfare_ppp mutates dt_c in-place via data.table := assignment.
  # purrr::walk is used instead of purrr::map to make the side-effect
  # intent explicit and avoid silently discarding the return values.
  purrr::walk(base_years, get_welfare_ppp, dt = dt_c)

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Return   ---------
  return(dt_c)

}

#' Defate welfare variable to PPP values
#'
#' @param dt_wlcu data.table with welfare variable called `welfare_lcu`
#' @param base_year numeric: base year
#'
#' @return data.table with welfare in PPP values
#' @noRd
get_welfare_ppp <- function(dt_wlcu, base_year) {

  #   ____________________________________________________________________________
  #   Computations                                                            ####

  cpiv     <- paste0("cpi", base_year)

  ppp_vars  <- grep("^ppp_[0-9]{4}", names(dt_wlcu), value = TRUE)
  ppp_pat   <- paste0("^ppp_", base_year)
  ppp_vars  <- grep(ppp_pat, names(dt_wlcu), value = TRUE)

  welf_vars <- glue("welfare_{ppp_vars}")

  dt_wlcu[,
     (welf_vars) := lapply(.SD, \(v) {
       wbpip::deflate_welfare_mean(
         welfare_mean = welfare_lcu,
         ppp          = v,
         cpi          = get(cpiv)
       )
     }),
     .SDcols = ppp_vars]

  dt_wlcu <- dt_wlcu[,
           ..welf_vars]


  #   ____________________________________________________________________________
  #   Return                                                                  ####
  return(dt_wlcu)
}

#' Scale subnational population weights to national accounts (WDI).
#'
#' Accepts either a named numeric vector (format produced by [pd_aux_attr()])
#' or a `data.table` (legacy format from `pipload::pip_load_aux("pop")`).
#'
#' Named vector names follow the pattern `{year}_{reporting_level}`,
#' e.g. `"2015_national"`. For each reporting level in `df`, the entry with
#' the closest year to `survey_year` is used as the WDI population figure;
#' when multiple entries tie on distance they are inverse-distance-weighted.
#'
#' Helper moved here from pd_add_pip_vars.R (archived 2026-04-30) since
#' pd_deflation.R is the only active caller. Not exported.
#'
#' @param df  A `data.table` with columns `country_code`, `year`,
#'   `area`, and `weight`. The `area` column holds per-row level values
#'   (`"rural"`, `"urban"`) that must match the suffix keys in the named `pop`
#'   vector. The caller passes a copy so reference-semantics mutation does not
#'   affect the source object.
#' @param pop Named numeric vector or a `data.table` with columns
#'   `country_code`, `year`, `pop_data_level`, and `pop`.
#' @return `df` with `weight` rescaled to match the WDI population figure.
#' @noRd
adjust_population <- function(df, pop) {

  if (data.table::is.data.table(pop)) {
    # Legacy data.table path — original implementation.
    spop <- df[,
      .(weight = sum(weight, na.rm = TRUE)),
      by = c("country_code", "survey_year", "reporting_level")
    ]
    # Rename pop_data_level → reporting_level for a clean two-key join
    # (avoids by.x/by.y recycling warning in joyn 0.3.0).
    pop_r <- data.table::copy(pop)
    data.table::setnames(pop_r, "pop_data_level", "reporting_level")
    dpop <- joyn::inner_join(
      x = pop_r,
      y = spop,
      by = c("country_code", "reporting_level"),
      relationship = "many-to-one",
      reportvar = FALSE,
      verbose = FALSE
    )
    dpop <-
      dpop[,
        diff_year := abs(year - survey_year)
      ][,
        .SD[diff_year == min(diff_year)],
        by = reporting_level
      ][,
        wght := data.table::fifelse(diff_year == 0, 1, 1 / diff_year)
      ]
    fact <-
      dpop[,
        lapply(.SD, stats::weighted.mean, w = wght),
        by = "reporting_level",
        .SDcols = c("pop", "weight")
      ][,
        pop_fact := pop / weight
      ][,
        c("pop", "weight") := NULL
      ]
    df <- joyn::left_join(
      x = df,
      y = fact,
      by = "reporting_level",
      relationship = "many-to-one",
      reportvar = FALSE,
      verbose = FALSE
    )
    df[, weight := weight * pop_fact]
    return(df)
  }

  # Named-vector path: names = "{year}_{reporting_level}"
  if (!"year" %in% names(df)) {
    cli::cli_abort(
      "{.fn adjust_population} requires a {.field year} column in {.arg df}.",
      class = c("adjust_population", "piperr")
    )
  }
  survey_year <- df$year[[1L]]
  nm <- names(pop)
  pop_years <- as.integer(sub("^([0-9]+)_.*$", "\\1", nm))
  pop_levels <- sub("^[0-9]+_(.+)$", "\\1", nm)

  # Use the area column as the grouping key. For subnational surveys the area
  # column holds per-row values ("rural", "urban") that match the pop vector
  # keys (e.g. "2015_rural"). adjust_population() is only called when
  # pop_data_level resolves through data_level_column() (currently only
  # "area") in .deflation_pipmd_core; this consumer remains area-specific.
  if (!"area" %in% names(df)) {
    cli::cli_abort(
      "{.fn adjust_population} requires an {.field area} column in {.arg df}.",
      class = c("adjust_population", "piperr")
    )
  }

  spop <- df[,
    .(weight = sum(weight, na.rm = TRUE)),
    by = "area"
  ]

  fact_rows <- lapply(spop$area, function(rl) {
    idx <- pop_levels == rl
    if (!any(idx)) {
      return(NULL)
    }
    yrs <- pop_years[idx]
    vals <- pop[idx]
    diffs <- abs(yrs - survey_year)
    min_d <- min(diffs)
    keep <- diffs == min_d
    if (sum(keep) == 1L || min_d == 0L) {
      pop_val <- vals[which(keep)[[1L]]]
    } else {
      wts <- 1 / diffs[keep]
      pop_val <- stats::weighted.mean(vals[keep], w = wts)
    }
    sw <- spop[spop$area == rl, weight]
    data.table::data.table(area = rl, pop_fact = pop_val / sw)
  })

  fact <- data.table::rbindlist(Filter(Negate(is.null), fact_rows))

  if (nrow(fact) == 0L) {
    cli::cli_abort(
      "No population data found for area levels in survey.",
      class = c("adjust_population", "piperr")
    )
  }

  df <- joyn::left_join(
    x = df,
    y = fact,
    by = "area",
    relationship = "many-to-one",
    reportvar = FALSE,
    verbose = FALSE
  )
  df[, weight := weight * pop_fact]
  return(df)
}
