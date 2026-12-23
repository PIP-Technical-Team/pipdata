# Inventory only: callers explicitly supply the target and reference manifests.
# References are matched by physical partition, including different pip_ids.
.arrow_repair_inventory <- function(entries, ids, arrow_root, manifests = list()) {
  fields <- c("pip_id", "country_code", "year", "welfare_type", "version")
  validate_manifest <- function(x) {
    if (!is.data.frame(x) || !all(fields %in% names(x))) {
      cli::cli_abort("Each manifest must be a data frame with required fields.")
    }
    for (field in fields) {
      value <- x[[field]]
      if (is.list(value) || anyNA(value) ||
          any(!grepl("^[A-Za-z0-9][A-Za-z0-9_.-]*$", as.character(value)))) {
        cli::cli_abort("Manifest contains unsafe values in {field}.")
      }
    }
    if (any(!grepl("^[0-9]+$", as.character(x$year)))) {
      cli::cli_abort("Manifest contains unsafe values in year.")
    }
    invisible(NULL)
  }
  validate_manifest(entries)
  if (!is.character(ids) || !length(ids) || anyNA(ids) ||
      any(!nzchar(ids)) || anyDuplicated(ids)) {
    cli::cli_abort("Requested IDs must be non-empty and unique.")
  }
  if (!is.character(arrow_root) || length(arrow_root) != 1L ||
      is.na(arrow_root) || !dir.exists(arrow_root)) {
    cli::cli_abort("Arrow root must be an existing directory.")
  }
  if (!is.list(manifests) || is.data.frame(manifests) ||
      (length(manifests) && (is.null(names(manifests)) ||
       anyNA(names(manifests)) || any(!nzchar(names(manifests))) ||
       anyDuplicated(names(manifests))))) {
    cli::cli_abort("Reference manifests must be a uniquely named list.")
  }
  invisible(lapply(manifests, validate_manifest))
  counts <- vapply(ids, function(id) sum(entries$pip_id == id), integer(1L))
  if (any(counts != 1L)) {
    cli::cli_abort("Each requested ID must have exactly one manifest entry.")
  }
  root <- normalizePath(arrow_root, winslash = "/", mustWork = TRUE)
  root_prefix <- paste0(sub("/+$", "", root), "/")
  inside_root <- function(path) {
    if (.Platform$OS.type == "windows") {
      return(startsWith(tolower(path), tolower(root_prefix)))
    }
    startsWith(path, root_prefix)
  }
  targets <- entries[match(ids, entries$pip_id), , drop = FALSE]
  inventory <- vector("list", length(ids))
  references <- list()
  for (i in seq_along(ids)) {
    row <- targets[i, , drop = FALSE]
    partition <- file.path(root, paste0("country_code=", row$country_code),
                           paste0("surveyid_year=", row$year),
                           paste0("welfare_type=", row$welfare_type),
                           paste0("version=", row$version))
    files <- if (dir.exists(partition)) {
      list.files(partition, pattern = "\\.parquet$", full.names = TRUE,
                 recursive = TRUE, ignore.case = TRUE, all.files = TRUE)
    } else character()
    if (length(files) != 1L || dir.exists(files)) {
      cli::cli_abort("Expected exactly one parquet file for {ids[[i]]}.")
    }
    path <- normalizePath(files, winslash = "/", mustWork = TRUE)
    if (!inside_root(path)) cli::cli_abort("Parquet path is outside Arrow root.")
    leaf <- normalizePath(partition, winslash = "/", mustWork = TRUE)
    if (!identical(dirname(path), leaf)) {
      cli::cli_abort("Parquet file must be in the expected partition leaf.")
    }
    if (!identical(basename(path), .build_parquet_filename(ids[[i]]))) {
      cli::cli_abort("Parquet filename does not match requested survey {ids[[i]]}.")
    }
    hash <- unname(tools::md5sum(path))
    if (is.na(hash)) cli::cli_abort("Could not fingerprint {.path {path}}.")
    inventory[[i]] <- data.frame(pip_id = ids[[i]], version = as.character(row$version),
                                 path = path, source_hash = hash)
    for (release in names(manifests)) {
      manifest <- manifests[[release]]
      matches <- rep(TRUE, nrow(manifest))
      for (field in fields[-1L]) {
        matches <- matches & as.character(manifest[[field]]) ==
          as.character(row[[field]])
      }
      if (any(matches)) {
        references[[length(references) + 1L]] <- data.frame(
          pip_id = ids[[i]], release = release,
          referencing_pip_id = as.character(manifest$pip_id[matches])
        )
      }
    }
  }
  references <- if (length(references)) do.call(rbind, references) else {
    data.frame(pip_id = character(), release = character(),
               referencing_pip_id = character())
  }
  list(inventory = do.call(rbind, inventory), references = references)
}
