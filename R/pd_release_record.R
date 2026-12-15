#' Record the exact files a release uses
#'
#' Saves the release record: one table, saved through stamp as
#' `pip_release_record.qs2` in the release's inventory store (`"pip_inv"`),
#' that names the exact version of every file the release uses. Read a file
#' of the release with [pd_release_read()].
#'
#' PFW is the source of truth of the release. Before anything else, the
#' function checks that the release's saved PFW is still the file on its
#' release branch on GitHub (the `gh_raw_sha` pipaux saves with it); when it
#' is not, or when GitHub cannot be reached, it stops: run the `aux` stage
#' again first.
#'
#' The record lists, for each processed file of a survey that the release's
#' PFW lists (rows with `inpovcal == 1`; country, survey year, survey
#' acronym and welfare type must match): the cleaned data (`"data"`), its
#' metadata (`"metadata"`), the price-adjusted file (`"deflated"`) and the
#' saved mean (`"mean"`). A processed file is a file with a price-adjusted
#' version in the shared survey list (master inventory); the versions of its
#' data, metadata and price-adjusted file are the ones that list names. It
#' also lists CPI, PPP, population and PFW (`"aux"`), at the version the
#' release's auxiliary store holds now.
#'
#' The mean is the newest one saved by [pd_survey_means()], and it must come
#' from the price-adjusted version the shared list names. Grouped-data files
#' (module `GROUP`) have no mean and need none. When a file has no version
#' to record, the function stops, names the files, and saves nothing.
#'
#' The release inventory is not changed (plan decision D1, option A). When
#' nothing changed since the last record, stamp keeps the saved record and
#' no new version is written.
#'
#' @param countries `NULL` (all countries, the default) or a character vector
#'   of three-letter country codes. With codes, the record lists the files of
#'   those countries only, plus the auxiliary files. The release has one
#'   record: a record for some countries replaces, as its newest version, a
#'   record made for all of them.
#' @param master The shared survey list. `NULL` (the default) loads it with
#'   [pipload::load_pip_master_inventory()].
#' @param verbose Logical. Print a one-line count of what was recorded.
#'
#' @return A list: `version_id`, the saved record's version (pass it to
#'   [pd_release_read()] to read through this record later); `skipped`,
#'   `TRUE` when nothing changed and stamp kept the saved record; `record`,
#'   the record, a `data.table` with the columns `pip_id` (for `"aux"` rows,
#'   the measure: `"cpi"`, `"ppp"`, `"pop"` or `"pfw"`), `kind`, `alias`,
#'   `version_id` and `content_hash`; `pfw_without_files`, the surveys PFW
#'   lists that have no processed file (`country_code`, `surveyid_year`,
#'   `survey_acronym`, `welfare_type`). They are reported, not recorded, and
#'   do not stop the record.
#'
#' @family pd_release_record pipeline
#' @export
#'
#' @examples
#' \dontrun{
#' pipfun::setup_working_release("20261207", "TEST", verbose = FALSE)
#' saved <- pd_release_record(countries = "COL")
#' pd_release_read("COL_2023_GEIH_INC_GPWG", "mean")
#' }
pd_release_record <- function(
  countries = NULL,
  master = NULL,
  verbose = getOption("pipdata.verbose", default = TRUE)
) {
  countries <- .normalize_dlw_countries(countries)
  .pd_register_pipeline_stores(only_missing = TRUE)

  aux <- pd_release_aux_rows()
  pd_release_pfw_check(aux[pip_id == "pfw", version_id])
  pfw <- pipload::pip_read(
    "pfw",
    version = aux[pip_id == "pfw", version_id],
    alias = "aux",
    verbose = FALSE
  )

  if (is.null(master)) {
    master <- pipload::load_pip_master_inventory(verbose = verbose)
  }
  listed <- pd_release_pfw_keys(pfw, countries)
  files <- pd_release_processed_files(master, listed)
  if (!nrow(files)) {
    rlang::abort(
      paste(
        "The release record was not saved: no processed file of a survey",
        "in PFW for the countries chosen."
      ),
      class = c("pipdata_release_record_error", "piperr")
    )
  }
  pfw_without_files <- listed[!files, on = names(listed)]

  surveys <- data.table::rbindlist(list(
    files[, .(
      pip_id,
      kind = "data",
      alias = pd_clean_store(pip_id),
      version_id = version_id_data,
      content_hash = content_hash_data
    )],
    files[, .(
      pip_id,
      kind = "metadata",
      alias = "pip_meta",
      version_id = version_id_metadata,
      content_hash = content_hash_metadata
    )],
    files[, .(
      pip_id,
      kind = "deflated",
      alias = "pip_deflated",
      version_id = version_id_deflated,
      content_hash = content_hash_deflated
    )]
  ))
  surveys[, reason := "(no version in the shared list)"]
  means <- lapply(
    seq_len(nrow(files)),
    function(i) {
      pd_release_mean_row(files$pip_id[[i]], files$version_id_deflated[[i]])
    }
  ) |>
    data.table::rbindlist()

  record <- data.table::rbindlist(
    list(surveys, means, aux),
    use.names = TRUE,
    fill = TRUE
  )
  data.table::setorderv(record, c("kind", "pip_id"))

  # Every row must name one exact version. Otherwise nothing is saved.
  missing <- record[
    is.na(version_id) | !nzchar(version_id) |
      is.na(content_hash) | !nzchar(content_hash)
  ]
  if (nrow(missing)) {
    rlang::abort(
      c(
        "The release record was not saved: some files have no version.",
        stats::setNames(
          paste(missing$kind, missing$pip_id, missing$reason),
          rep("x", nrow(missing))
        ),
        "i" = "Run the stages before `record` (process, means) first."
      ),
      class = c("pipdata_release_record_error", "piperr")
    )
  }
  record[, reason := NULL]

  saved <- stamp::st_save(
    record,
    "pip_release_record.qs2",
    alias = "pip_inv",
    verbose = FALSE
  )
  if (is.null(saved$version_id)) {
    rlang::abort(
      paste(
        "The release record could not be saved:",
        saved$error %||% "no reason given"
      ),
      class = c("pipdata_release_record_error", "piperr")
    )
  }

  if (isTRUE(verbose)) {
    counts <- record[, .N, by = kind]
    cli::cli_inform(c(
      "i" = "Release record {saved$version_id}: {paste(counts$kind, counts$N, collapse = ', ')}.",
      "i" = if (isTRUE(saved$skipped)) "Nothing changed; the saved record is kept.",
      "i" = "PFW surveys without a processed file: {nrow(pfw_without_files)}."
    ))
  }

  return(list(
    version_id = saved$version_id,
    skipped = isTRUE(saved$skipped),
    record = record[],
    pfw_without_files = pfw_without_files[]
  ))
}

#' Read one file of the release through its record
#'
#' Reads exactly the version that the release record names. A file that is
#' not in the record stops with an error; the newest file is never read
#' instead.
#'
#' @param pip_id The file's `pip_id`, for example `"COL_2023_GEIH_INC_GPWG"`,
#'   or, for `kind = "aux"`, the measure: `"cpi"`, `"ppp"`, `"pop"` or
#'   `"pfw"`.
#' @param kind One of `"data"`, `"metadata"`, `"deflated"`, `"mean"` or
#'   `"aux"`.
#' @param record_version `NULL` (the default) reads through the newest saved
#'   record. A version of the record (one string), as [pd_release_record()]
#'   returns it, reads through that record.
#'
#' @return The file, as saved.
#'
#' @family pd_release_record pipeline
#' @export
#'
#' @examples
#' \dontrun{
#' pipfun::setup_working_release("20261207", "TEST", verbose = FALSE)
#' pd_release_read("COL_2023_GEIH_INC_GPWG", "mean")
#' }
pd_release_read <- function(pip_id, kind, record_version = NULL) {
  is_one_string <- function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  }
  # stamp also takes numbers and words such as "select" as a version; only
  # an exact version of the record is accepted here.
  if (!is_one_string(pip_id) || !is_one_string(kind) ||
      !(is.null(record_version) || is_one_string(record_version)) ||
      identical(record_version, "select") ||
      identical(record_version, "available")) {
    rlang::abort(
      paste(
        "`pip_id` and `kind` must be one string each, and `record_version`",
        "NULL or one exact version of the record."
      ),
      class = c("pipdata_release_record_error", "piperr")
    )
  }
  .pd_register_pipeline_stores(only_missing = TRUE)

  record <- data.table::as.data.table(pipload::pip_read(
    "pip_release_record",
    version = record_version,
    alias = "pip_inv",
    verbose = FALSE
  ))
  wanted_id <- pip_id
  wanted_kind <- kind
  row <- record[record$pip_id == wanted_id & record$kind == wanted_kind]

  if (nrow(row) != 1L || is.na(row$version_id) || !nzchar(row$version_id)) {
    rlang::abort(
      paste0(
        "Not in the release record: ", wanted_kind, " ", wanted_id,
        " (", nrow(row), " rows). The newest file is not read instead."
      ),
      class = c("pipdata_release_record_error", "piperr")
    )
  }

  return(pipload::pip_read(
    wanted_id,
    version = row$version_id,
    alias = row$alias,
    verbose = FALSE
  ))
}

# CPI, PPP, population and PFW: the version the release's auxiliary store
# holds now. A measure that is missing gets an empty version, so the record
# stops and names it.
pd_release_aux_rows <- function(measures = c("cpi", "ppp", "pop", "pfw")) {
  catalog <- data.table::as.data.table(stamp::st_catalog_query(alias = "aux"))
  # pd_release_read() reads <measure>.qs2 at the root of the store, so only
  # those files count.
  root <- fs::path_norm(stamp::st_alias_get("aux")$root)
  catalog <- catalog[
    tolower(fs::path_ext(path)) == "qs2" &
      fs::path_norm(fs::path_dir(path)) == root
  ]
  catalog[, measure := tolower(fs::path_ext_remove(fs::path_file(path)))]

  rows <- lapply(measures, function(selected) {
    found <- catalog[measure == selected]
    if (nrow(found) == 1L) {
      return(data.table::data.table(
        pip_id = selected,
        kind = "aux",
        alias = "aux",
        version_id = found$version_id,
        content_hash = found$content_hash,
        reason = NA_character_
      ))
    }
    data.table::data.table(
      pip_id = selected,
      kind = "aux",
      alias = "aux",
      version_id = NA_character_,
      content_hash = NA_character_,
      reason = sprintf("(%d files in the auxiliary store)", nrow(found))
    )
  }) |>
    data.table::rbindlist()

  if (anyNA(rows[pip_id == "pfw", version_id])) {
    rlang::abort(
      "The release record was not saved: no single PFW in the auxiliary store.",
      class = c("pipdata_release_record_error", "piperr")
    )
  }
  return(rows)
}

# The surveys PFW lists for the release (rows with inpovcal == 1): one row
# per country, survey year, survey acronym and welfare type.
pd_release_pfw_keys <- function(pfw, countries) {
  key_columns <- c(
    "country_code", "surveyid_year", "survey_acronym", "welfare_type"
  )
  if (!all(c(key_columns, "inpovcal") %in% names(pfw))) {
    rlang::abort(
      paste(
        "The release record was not saved: PFW has no column",
        paste(setdiff(c(key_columns, "inpovcal"), names(pfw)), collapse = ", ")
      ),
      class = c("pipdata_release_record_error", "piperr")
    )
  }
  listed <- data.table::as.data.table(pfw)[
    inpovcal == 1,
    .(
      country_code = toupper(as.character(country_code)),
      surveyid_year = as.integer(surveyid_year),
      survey_acronym = toupper(as.character(survey_acronym)),
      welfare_type = tolower(as.character(welfare_type))
    )
  ] |>
    unique()
  if (!is.null(countries)) {
    listed <- listed[country_code %in% countries]
  }
  return(listed[])
}

# The processed files of the surveys PFW lists: rows of the shared list with
# a price-adjusted version whose country, year, survey acronym and welfare
# type (the first four parts of pip_id; INC is income, CON consumption) are
# in `listed`.
pd_release_processed_files <- function(master, listed) {
  key_columns <- names(listed)

  files <- data.table::copy(data.table::as.data.table(master))
  columns <- c(
    "version_id_data", "content_hash_data",
    "version_id_metadata", "content_hash_metadata",
    "version_id_deflated", "content_hash_deflated"
  )
  for (column in setdiff(columns, names(files))) {
    files[, (column) := NA_character_]
  }
  files <- files[
    !is.na(version_id_deflated) & nzchar(version_id_deflated),
    c("pip_id", columns),
    with = FALSE
  ]

  if (!nrow(files)) {
    return(files[])
  }
  parts <- data.table::tstrsplit(
    toupper(files$pip_id),
    "_",
    fixed = TRUE,
    keep = 1:4
  )
  files[, `:=`(
    country_code = parts[[1L]],
    surveyid_year = suppressWarnings(as.integer(parts[[2L]])),
    survey_acronym = parts[[3L]],
    welfare_type = data.table::fcase(
      parts[[4L]] == "INC", "income",
      parts[[4L]] == "CON", "consumption",
      default = NA_character_
    )
  )]
  files <- files[listed, on = key_columns, nomatch = NULL]

  repeated <- unique(files$pip_id[duplicated(files$pip_id)])
  if (length(repeated)) {
    rlang::abort(
      paste(
        "The release record was not saved: more than one row in the shared",
        "list for", paste(repeated, collapse = ", ")
      ),
      class = c("pipdata_release_record_error", "piperr")
    )
  }

  return(files[])
}

# The record row of one file's mean: the newest saved mean, when it comes
# from the price-adjusted version the shared list names. Grouped-data files
# have no mean: no row. Otherwise a row with an empty version and the reason.
pd_release_mean_row <- function(pip_id, version_deflated) {
  module <- utils::tail(strsplit(pip_id, "_", fixed = TRUE)[[1L]], 1L)
  if (grepl("GROUP", module, ignore.case = TRUE)) {
    return(NULL)
  }
  row <- data.table::data.table(
    pip_id = pip_id,
    kind = "mean",
    alias = "pip_means",
    version_id = NA_character_,
    content_hash = NA_character_,
    reason = NA_character_
  )

  version <- stamp::st_latest(paste0(pip_id, ".qs2"), alias = "pip_means")
  if (is.na(version) || !nzchar(version)) {
    row[, reason := "(no saved mean; run the means stage)"]
    return(row)
  }

  # The parent stamp recorded when the mean was saved.
  sidecar <- pipload::pip_read(
    pip_id,
    version = version,
    alias = "pip_means",
    verbose = FALSE,
    metadata_only = TRUE
  )
  parents <- sidecar$parents
  parent_versions <- if (is.data.frame(parents)) {
    parents$version_id
  } else {
    vapply(
      parents,
      function(parent) parent$version_id %||% NA_character_,
      character(1)
    )
  }
  if (!version_deflated %in% parent_versions) {
    row[, reason := "(the saved mean is from another price-adjusted version)"]
    return(row)
  }

  row[, `:=`(version_id = version, content_hash = sidecar$content_hash)]
  return(row)
}

# PFW is the source of truth of the release: the saved PFW must still be the
# file on its release branch on GitHub. pipaux saves the GitHub file and its
# SHA with PFW (sidecar entry `gh`) and checks it when the `aux` stage runs;
# this checks it again when the release is recorded. It compares with the
# release branch, not with DEV: DEV moves on to later releases.
pd_release_pfw_check <- function(version) {
  sidecar <- pipload::pip_read(
    "pfw",
    version = version,
    alias = "aux",
    verbose = FALSE,
    metadata_only = TRUE
  )
  entries <- sidecar$gh
  if (is.data.frame(entries)) {
    entries <- lapply(seq_len(nrow(entries)), function(i) as.list(entries[i, ]))
  } else if (length(entries) && !is.list(entries[[1L]])) {
    entries <- list(entries)
  }
  fields <- c("owner", "repo", "branch", "file_path", "gh_raw_sha")
  complete <- length(entries) > 0L && all(vapply(
    entries,
    function(entry) {
      all(vapply(
        fields,
        function(field) {
          value <- entry[[field]]
          length(value) == 1L && !is.na(value) && nzchar(value)
        },
        logical(1)
      ))
    },
    logical(1)
  ))
  if (!complete) {
    rlang::abort(
      paste(
        "The release record was not saved: the saved PFW does not say which",
        "GitHub file it came from. Run the `aux` stage again."
      ),
      class = c("pipdata_release_record_error", "piperr")
    )
  }

  for (entry in entries) {
    on_github <- tryCatch(
      pd_github_file_sha(
        owner = entry$owner,
        repo = entry$repo,
        branch = entry$branch,
        file_path = entry$file_path
      ),
      error = function(cnd) conditionMessage(cnd)
    )
    if (!identical(on_github, entry$gh_raw_sha)) {
      rlang::abort(
        c(
          "The release record was not saved: the saved PFW is not the file on GitHub.",
          "x" = paste0(
            entry$owner, "/", entry$repo, "@", entry$branch, " ",
            entry$file_path, ": saved ", entry$gh_raw_sha, ", GitHub ",
            on_github
          ),
          "i" = "Run the `aux` stage, then `process`, `means` and `record`."
        ),
        class = c("pipdata_release_record_error", "piperr")
      )
    }
  }
  return(invisible(TRUE))
}

# The SHA of one file on a GitHub branch. A function of its own so that tests
# can replace it.
pd_github_file_sha <- function(owner, repo, branch, file_path) {
  pipfun::get_file_info_from_gh(
    owner = owner,
    repo = repo,
    branch = branch,
    file_path = file_path
  )$sha
}
