#' Save cleaned PIP data or metadata to versioned storage
#'
#' Iterates over a named list of cleaned `data.table` objects and writes
#' each one to the PIP storage backend via [pipload::pip_write()].
#' Errors during individual saves are caught, logged, and returned as
#' `NULL` so that remaining surveys can continue.
#'
#' @param data A named list of `data.table` objects to save. Names
#'   are used as the `id` argument to [pipload::pip_write()].
#' @param alias Character scalar. The storage alias passed to
#'   [pipload::pip_write()] (e.g., `"pip"` for survey data,
#'   `"pip_meta"` for metadata).
#' @param verbose Logical. Controls verbosity of downstream
#'   [pipload::pip_write()] calls. Default:
#'   `getOption("pipdata.verbose", default = TRUE)`.
#'
#' @return A named list with one entry per artifact: `list(pip_id, success = TRUE)`
#'   on success or `NULL` on failure. Version metadata is persisted to the
#'   stamp catalog and read back by [build_pip_inventory()] — it is not
#'   returned here.
#'
#' @details
#' Artifacts are written largest-first (by `object.size()`) so that the
#' largest serialisation buffers are allocated while the heap is cleanest.
#' Before writing any artifact whose in-memory size exceeds
#' `getOption("pipdata.gc_threshold_bytes", default = 100e6)` (default 100 MB),
#' a `gc()` cycle is triggered to reclaim fragmented memory and reduce the risk
#' of `cannot allocate buffer` errors from `qs2`.
#'
#' @family pd_process_data pipeline
#' @export
save_pip_data <- function(
  data,
  alias,
  verbose = getOption("pipdata.verbose", default = TRUE)
) {
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # computations   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  survey_sizes <- vapply(names(data), \(y) as.numeric(utils::object.size(data[[y]])), numeric(1))
  sorted_names <- names(sort(survey_sizes, decreasing = TRUE))

  versions <- lapply(sorted_names, \(y) {
    # on.exit ------------
    on.exit({
      pd_env_rm("save_id_name")
    })

    pd_env_set("save_id_name", y)

    tryCatch(
      expr = {
        threshold <- getOption("pipdata.gc_threshold_bytes", default = 100e6)
        if (as.numeric(utils::object.size(data[[y]])) > threshold) {
          gc(verbose = FALSE)
        }

        # Save data (version metadata is persisted to stamp catalog)
        pipload::pip_write(x = data[[y]], id = y, alias = alias, verbose = verbose)

        list(pip_id = y, success = TRUE)
      },
      error = function(cnd) {
        id_name <- c(pd_env_get("save_id_name"))

        pipfun::log_add(
          event = "error",
          message = cnd$message,
          name = "pipdata_log",
          logmeta = list(
            error = "save_error",
            id_name = id_name,
            status = "The cleaned survey was not saved"
          )
        )

        NULL
      }
    )
  })

  names(versions) <- sorted_names

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Return   ---------
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  return(versions)
}

# Stores of the cleaned survey files, by purpose. ALL files feed Table Maker
# (store pip_tm); GPWG, HIST, BIN and GROUP files feed the poverty calculator
# (store pip_pc). The rule is the tool label's (inv_dlw_load(): ALL is "TB",
# every other module "PC").
.PD_CLEAN_STORES <- c("pip_pc", "pip_tm")

# Folders of the two clean stores, under pip_repository.
.PD_CLEAN_STORE_FOLDERS <- c(
  pip_pc = "pc_data/surveys",
  pip_tm = "tm_data/surveys"
)

# Store of a cleaned file, from its PIP ID (COUNTRY_YEAR_ACRONYM_WELFARE_MODULE).
pd_clean_store <- function(pip_id) {
  module <- toupper(sub("^.*_", "", as.character(pip_id)))
  return(data.table::fifelse(module == "ALL", "pip_tm", "pip_pc"))
}

# One line in pipdata's log per saved cleaned file: ID, module, store and
# version. The log records and never decides: a logging failure does not
# stop the save.
pd_log_clean_save <- function(pip_id, store, version_id) {
  tryCatch(
    pipfun::log_add(
      event = "info",
      message = paste("Saved", pip_id, "in", store),
      name = "pipdata_log",
      args = list(),
      logmeta = list(
        info = "clean_save",
        pip_id = pip_id,
        module = toupper(sub("^.*_", "", pip_id)),
        store = store,
        version_id = version_id %||% NA_character_
      )
    ),
    error = function(e) invisible(FALSE),
    warning = function(w) invisible(FALSE)
  )
}

# Which stored hashes `x` matches, each under the hash method its version
# recorded. `x` is hashed once per method in use, not once per version: a
# file such as the master inventory has hundreds of versions. A version
# without a recorded method was hashed with obj-v1, as stamp assumes.
pd_hash_matches_rows <- function(x, hashes, methods) {
  methods <- methods %||% rep(NA_character_, length(hashes))
  methods[is.na(methods) | !nzchar(methods)] <- "obj-v1"
  matches <- logical(length(hashes))
  for (method in unique(methods)) {
    rows <- which(methods == method)
    matches[rows] <- hashes[rows] == stamp::st_hash_obj(x, method = method)
  }
  matches %in% TRUE
}

pd_save_receipt <- function(x, id, alias, verbose = FALSE, lease = NULL) {
  if (!is.null(lease)) pd_lease_assert(lease)
  result <- tryCatch(
    pipload::pip_write(x = x, id = id, alias = alias, verbose = verbose),
    error = function(e) e
  )
  if (inherits(result, "error")) {
    return(list(alias = alias, artifact = id, path = NA_character_,
                version_id = NA_character_, content_hash = NA_character_,
                size_bytes = NA_real_, created_at = NA_character_,
                skipped = FALSE, success = FALSE, error = conditionMessage(result)))
  }
  path <- result$path %||% NA_character_
  version_id <- result$version_id %||% NA_character_
  content_hash <- result$metadata$content_hash %||% NA_character_
  skipped <- isTRUE(result$skipped) || is.na(version_id) || !nzchar(version_id)
  versions <- if (!is.na(path) && nzchar(path)) {
    tryCatch(stamp::st_versions(path, alias = alias), error = function(e) NULL)
  } else NULL
  if (skipped && !is.null(versions)) {
    candidates <- seq_len(nrow(versions))
    if (!is.na(version_id) && nzchar(version_id)) {
      candidates <- which(versions$version_id == version_id)
    }
    match_rows <- pd_hash_matches_rows(
      x,
      hashes = versions$content_hash[candidates],
      methods = versions$hash_method[candidates]
    )
    match <- versions[candidates[match_rows]]
    if (nrow(match) == 1L) {
      version_id <- match$version_id[[1L]]
      content_hash <- match$content_hash[[1L]]
    }
  }
  exact_rows <- versions$version_id == version_id &
    versions$content_hash == content_hash
  saved <- if (isTRUE(sum(exact_rows) == 1L)) {
    versions[which(exact_rows)]
  }
  success <- is.character(path) && length(path) == 1L && nzchar(path) &&
    is.character(version_id) && length(version_id) == 1L && nzchar(version_id) &&
    !is.null(saved) &&
    stamp::st_hash_matches(x, content_hash, method = saved$hash_method)
  if (!isTRUE(success)) saved <- NULL
  # stamp returns the reason of a failed save in `error`; keep it
  failure <- result$error %||% "Stamp receipt verification failed."
  list(alias = alias, artifact = id, path = path, version_id = version_id,
       content_hash = content_hash,
       size_bytes = saved$size_bytes %||% NA_real_,
       created_at = saved$created_at %||% NA_character_,
       skipped = skipped, success = success,
       error = if (isTRUE(success)) NA_character_ else failure)
}

# Message of a failed save: the fixed text, then the reasons the saves gave.
pd_receipt_failure_message <- function(text, reasons = NULL) {
  reasons <- unique(as.character(unlist(reasons)))
  reasons <- reasons[!is.na(reasons) & nzchar(reasons)]

  return(paste(c(text, reasons), collapse = " "))
}

pd_revalidate_receipt <- function(receipt) {
  required <- c("alias", "artifact", "path", "version_id", "content_hash",
                "success")
  if (!is.list(receipt) || !all(required %in% names(receipt)) ||
      !isTRUE(receipt$success)) {
    rlang::abort("Artifact receipt is not a verified success.",
                 class = "pipdata_receipt_invalid")
  }
  versions <- tryCatch(
    stamp::st_versions(receipt$path, alias = receipt$alias),
    error = function(e) NULL
  )
  exact <- !is.null(versions) && sum(
    versions$version_id == receipt$version_id &
      versions$content_hash == receipt$content_hash
  ) == 1L
  if (!exact) {
    rlang::abort("Artifact receipt no longer resolves exactly.",
                 class = "pipdata_receipt_stale")
  }
  invisible(receipt)
}

