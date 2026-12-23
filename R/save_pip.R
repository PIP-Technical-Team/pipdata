#' Save cleaned PIP data or metadata to versioned storage
#'
#' Iterates over a named list of cleaned `data.table` objects and writes
#' each one to the PIP storage backend via [pipload::pip_write()].
#' A save must return a version or explicitly skip an unchanged file.
#' A returned or thrown error is logged and gives `NULL` for that file so
#' the remaining surveys can continue.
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
        pd_write_pip(data[[y]], y, alias, verbose)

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

# Rows of pipdata's log. A copy of the session returns the rows it added
# (pd_log_since()) and the main session adds them to its own log
# (pd_log_replay()). Without the captured arguments: those can be the survey.
pd_log_count <- function() {
  log <- tryCatch(pipfun::log_get("pipdata_log"), error = function(e) NULL)
  return(NROW(log))
}

pd_log_since <- function(count) {
  log <- tryCatch(pipfun::log_get("pipdata_log"), error = function(e) NULL)
  if (NROW(log) <= count) {
    return(NULL)
  }
  rows <- data.table::as.data.table(log)[seq.int(count + 1L, NROW(log))]
  return(rows[, c("event", "message", "logmeta"), with = FALSE])
}

pd_log_replay <- function(rows) {
  for (i in seq_len(NROW(rows))) {
    tryCatch(
      pipfun::log_add(
        event = rows$event[[i]],
        message = rows$message[[i]],
        name = "pipdata_log",
        args = list(),
        logmeta = rows$logmeta[[i]]
      ),
      error = function(e) invisible(FALSE)
    )
  }
  invisible(NULL)
}

# A failed write can leave an older version with exactly the same contents.
# Decide whether stamp accepted the write before consulting that history.
pd_write_pip <- function(x, id, alias, verbose) {
  result <- pipload::pip_write(x = x, id = id, alias = alias, verbose = verbose)
  if (!is.null(result$error)) {
    rlang::abort(result$error)
  }
  version <- result$version_id
  if (!isTRUE(result$skipped) &&
      (!is.character(version) || length(version) != 1L ||
       is.na(version) || !nzchar(trimws(version)))) {
    rlang::abort("Stamp returned neither a saved version nor an explicit skip.")
  }
  return(result)
}

pd_save_receipt <- function(x, id, alias, verbose = FALSE, lease = NULL) {
  if (!is.null(lease)) pd_lease_assert(lease)
  attempted_hash <- stamp::st_hash_obj(x)
  result <- tryCatch(
    pd_write_pip(x, id, alias, verbose),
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
  skipped <- isTRUE(result$skipped)
  versions <- if (!is.na(path) && nzchar(path)) {
    tryCatch(stamp::st_versions(path, alias = alias), error = function(e) NULL)
  } else NULL
  if (skipped && !is.null(versions)) {
    match_rows <- versions$content_hash == attempted_hash
    if (!is.na(version_id) && nzchar(version_id)) {
      match_rows <- match_rows & versions$version_id == version_id
    }
    match <- versions[which(match_rows)]
    if (nrow(match) == 1L) {
      version_id <- match$version_id[[1L]]
      content_hash <- match$content_hash[[1L]]
    }
  }
  exact_rows <- versions$version_id == version_id &
    versions$content_hash == content_hash
  exact <- !is.null(versions) && sum(exact_rows) == 1L
  success <- is.character(path) && length(path) == 1L && nzchar(path) &&
    is.character(version_id) && length(version_id) == 1L && nzchar(version_id) &&
    identical(content_hash, attempted_hash) && exact
  saved <- if (isTRUE(success)) versions[which(exact_rows)]
  list(alias = alias, artifact = id, path = path, version_id = version_id,
       content_hash = content_hash,
       size_bytes = saved$size_bytes %||% NA_real_,
       created_at = saved$created_at %||% NA_character_,
       skipped = skipped, success = success,
       error = if (isTRUE(success)) NA_character_ else {
         "Stamp receipt verification failed."
       })
}

# Message of a failed save: the fixed text, then the reasons the saves gave.
pd_receipt_failure_message <- function(text, reasons = NULL) {
  reasons <- unique(as.character(unlist(reasons)))
  reasons <- reasons[!is.na(reasons) & nzchar(reasons)]

  return(paste(c(text, reasons), collapse = " "))
}

# Check the receipts of several files with one question per store. A file
# that its store's list does not show at that version is checked on its own.
pd_revalidate_receipts <- function(receipts) {
  receipts <- data.table::as.data.table(receipts)
  file_key <- function(id, version_id, content_hash) {
    paste(toupper(id), version_id, content_hash)
  }
  for (store in unique(receipts$alias)) {
    rows <- receipts[which(receipts$alias == store)]
    catalog <- tryCatch(
      data.table::as.data.table(stamp::st_catalog_query(alias = store)),
      error = function(e) data.table::data.table()
    )
    needed <- c("path", "version_id", "content_hash")
    listed <- if (all(needed %in% names(catalog))) {
      file_key(
        fs::path_ext_remove(fs::path_file(catalog$path)),
        catalog$version_id, catalog$content_hash
      )
    } else {
      character()
    }
    found <- rows$success %in% TRUE & file_key(
      fs::path_ext_remove(fs::path_file(rows$path)),
      rows$version_id, rows$content_hash
    ) %in% listed
    for (i in which(!found)) {
      pd_revalidate_receipt(as.list(rows[i]))
    }
  }
  invisible(receipts)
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

