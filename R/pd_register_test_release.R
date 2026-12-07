pd_test_release_abort <- function(message) {
  rlang::abort(message, class = "pipdata_test_release")
}

pd_prepare_test_release <- function(bundle, specification) {
  fail <- pd_test_release_abort
  if (!pipload:::.pipload_snapshot_supported()) {
    fail("TEST release capture requires Stamp with scoped snapshot checksum support.")
  }
  release <- bundle$context$release
  if (!pd_engine_string(release) ||
      !grepl("^[0-9]{8}_[0-9]{4}_[0-9]{2}_[0-9]{2}_TEST\\z", release, perl = TRUE)) {
    fail("An explicit valid TEST release name is required.")
  }
  date <- substr(release, 1L, 8L)
  if (!identical(format(as.Date(date, "%Y%m%d"), "%Y%m%d"), date)) {
    fail("An explicit valid TEST release date is required.")
  }
  root <- getOption("pipload.test_release_root")
  if (!pd_engine_string(root) || !fs::is_absolute_path(root) ||
      !fs::dir_exists(root) || !identical(as.character(fs::path_real(root)), root) ||
      identical(as.character(fs::path_dir(root)), root)) {
    fail("Configure a canonical isolated TEST release root.")
  }
  scoped <- root
  if (.Platform$OS.type == "windows") scoped <- tolower(scoped)
  if (!identical(scoped, bundle$input_root) ||
      !startsWith(bundle$context$canonical_root, paste0(scoped, "/"))) {
    fail("The release store must match the approved recipe TEST input root.")
  }
  index_root <- pd_engine_path("test-releases", root)
  release_dir <- file.path(index_root, release)
  if (file.exists(release_dir) || fs::is_link(release_dir)) {
    fail("The TEST release name already exists.")
  }
  if (!pd_engine_names(specification) ||
      !setequal(names(specification), c("inputs", "outputs"))) {
    fail("Supply the expected TEST input and output members.")
  }
  inputs <- specification$inputs
  outputs <- specification$outputs
  if (!is.list(inputs) || is.object(inputs) || !is.character(outputs) ||
      !length(outputs)) fail("Supply the expected TEST input and output members.")
  ids <- c(names(inputs), names(outputs))
  if (length(ids) != length(inputs) + length(outputs) || anyNA(ids) ||
      any(!nzchar(trimws(ids))) || anyDuplicated(ids)) {
    fail("Release member names must be unique and nonempty.")
  }

  paths <- vapply(outputs, function(path) {
    if (!pd_engine_string(path) || !fs::is_absolute_path(path)) {
      fail("Release members require absolute paths in the configured TEST store.")
    }
    return(pd_engine_path(path, root))
  }, character(1L))
  if (anyDuplicated(paths) || !setequal(paths, bundle$paths)) {
    fail("The TEST release must name every output in the build request.")
  }
  supported <- vapply(bundle$nodes, function(node) {
    node$request$format %in% c("rds", "qs2")
  }, logical(1L))
  if (!all(supported)) fail("TEST release members must use rds or qs2 format.")
  return(list(root = root, release = release, directory = release_dir,
              inputs = inputs, paths = paths, alias = bundle$alias))
}

pd_register_test_release <- function(capture, result) {
  fail <- pd_test_release_abort
  root <- capture$root
  release <- capture$release
  paths <- capture$paths
  inputs <- capture$inputs
  release_dir <- capture$directory
  columns <- c("release_id", "path", "status", "version_id", "receipt_id", "request_id")
  if (!is.data.frame(result) || !all(columns %in% names(result)) ||
      nrow(result) != length(paths) || anyDuplicated(result$path) ||
      !setequal(result$path, unname(paths)) ||
      !all(!is.na(result$release_id) & result$release_id == release) ||
      !all(result$status %in% c("built", "unchanged", "skipped"))) {
    fail("A complete successful build of all expected outputs is required.")
  }
  scalar_path <- function(path) {
    if (!pd_engine_string(path) || !fs::is_absolute_path(path)) {
      fail("Release members require absolute paths in the configured TEST store.")
    }
    return(pd_engine_path(path, root))
  }

  exact_pin <- function(pin) {
    pd_engine_string(pin) && grepl("^[0-9a-f]{16}\\z", pin, perl = TRUE)
  }
  member <- function(id, path, pin, alias, parents) {
    if (!pd_engine_string(pin) ||
        !grepl("^[0-9a-f]{16}(-[0-9]{10})?\\z", pin, perl = TRUE) ||
        !pd_engine_string(alias)) {
      fail(paste("An exact saved version and alias are required for member", id))
    }
    config <- stamp::st_alias_get(alias)
    if (is.null(config)) fail(paste("No registered TEST alias for member", id))
    owner <- as.character(fs::path_real(config$root))
    if (.Platform$OS.type == "windows") owner <- tolower(owner)
    if (!startsWith(path, paste0(owner, "/"))) {
      fail(paste("Member is outside its registered TEST alias:", id))
    }
    pd_engine_path(config$stamp_path, root)
    version_dir <- file.path(path, "versions", pin)
    artifact <- pd_engine_path(file.path(version_dir, "artifact"), root)
    if (!file.exists(artifact) || dir.exists(artifact)) {
      fail(paste("Missing exact TEST member", id, "at version", pin))
    }
    for (sidecar in c("sidecar.json", "sidecar.qs2")) {
      pd_engine_path(file.path(version_dir, sidecar), root)
    }
    metadata <- stamp::st_read_sidecar(path, alias = alias, version_id = pin)
    if (!pd_engine_string(metadata$format) ||
        !metadata$format %in% c("rds", "qs2") ||
        !identical(fs::path_ext(path), metadata$format)) {
      fail(paste("Unsupported stored TEST member format:", id))
    }
    checksum <- metadata$file_hash
    if (!exact_pin(checksum) || !identical(stamp:::st_hash_file(artifact), checksum)) {
      fail(paste("Missing or mismatched saved checksum for TEST member", id))
    }
    list(path = substring(path, nchar(root) + 2L), version_id = pin,
         parents = parents, file_hash = checksum)
  }
  input_members <- lapply(names(inputs), function(id) {
    x <- inputs[[id]]
    if (!is.list(x)) fail(paste("Malformed exact TEST input", id))
    parents <- x$parents %||% character()
    if (!is.character(parents) || anyNA(parents) || anyDuplicated(parents) ||
        !all(parents %in% setdiff(names(inputs), id))) {
      fail(paste("Invalid input references for member", id))
    }
    member(id, scalar_path(x$path), x$version_id, x$alias, parents)
  })
  names(input_members) <- names(inputs)

  output_receipts <- lapply(names(paths), function(id) {
    path <- paths[[id]]
    row <- match(path, result$path)
    if (!pd_engine_string(result$receipt_id[[row]])) {
      fail(paste("Missing output proof for member", id))
    }
    alias <- capture$alias
    value <- member(id, path, result$version_id[[row]], alias, character())
    info <- stamp::st_execution_info(path, result$receipt_id[[row]], alias = alias)
    if (!identical(info$state, "success") ||
        !identical(info$version_id, value$version_id) ||
        !identical(info$receipt$request_id, result$request_id[[row]])) {
      fail(paste("Output proof does not match member", id))
    }
    return(list(member = value, parents = info$receipt$request$parents))
  })
  names(output_receipts) <- names(paths)

  members <- c(input_members, lapply(output_receipts, `[[`, "member"))
  keys <- vapply(members, function(x) paste(x$path, x$version_id, sep = "\n"), "")
  if (anyDuplicated(keys)) fail("Release members must identify distinct saved versions.")
  for (id in names(output_receipts)) {
    refs <- vapply(output_receipts[[id]]$parents, function(parent) {
      path <- scalar_path(parent$path)
      paste(substring(path, nchar(root) + 2L), parent$version_id, sep = "\n")
    }, "")
    selected <- match(refs, keys)
    if (anyNA(selected)) fail(paste("A parent is missing for member", id))
    members[[id]]$parents <- names(members)[selected]
  }
  record <- list(schema = 1L, release = release, members = members)
  pipload:::.pipload_validate_test_release(record, release)

  fs::dir_create(dirname(release_dir))
  # Reserve the name once. Readers recognize it only after the file is complete.
  if (!dir.create(release_dir, showWarnings = FALSE)) {
    fail("The TEST release name already exists or could not be reserved.")
  }
  staged <- file.path(release_dir, "members.pending")
  complete <- FALSE
  on.exit(if (!complete) unlink(c(staged, release_dir), recursive = TRUE), add = TRUE)
  saveRDS(record, staged)
  if (!file.rename(staged, file.path(release_dir, "members.rds"))) {
    fail("Could not install the exact TEST release member list.")
  }
  complete <- TRUE
  return(invisible(record))
}
