# Installation is deliberately separate from migration staging. Callers must
# use a quiet window: rename and restore are not a multi-file transaction.
.migration_rename <- function(from, to) file.rename(from, to)
.migration_copy <- function(from, to) file.copy(from, to, overwrite = FALSE)

.install_migrated_file <- function(source, candidate, backup, source_hash) {
  paths <- normalizePath(c(source, candidate, backup), mustWork = FALSE)
  if (anyDuplicated(tolower(paths))) {
    cli::cli_abort("Source, candidate and backup must be distinct paths.")
  }
  if (!file.exists(source) || !file.exists(candidate) ||
      !dir.exists(dirname(backup))) {
    cli::cli_abort("Source, candidate or backup directory does not exist.")
  }
  digest <- function(path) unname(tools::md5sum(path))
  if (!identical(digest(source), source_hash)) {
    cli::cli_abort("Source changed since migration preflight: {.path {source}}")
  }
  if (file.exists(backup)) {
    if (!identical(digest(backup), source_hash)) {
      cli::cli_abort("Existing backup does not match the original: {.path {backup}}")
    }
  } else if (!.migration_copy(source, backup) ||
             !identical(digest(backup), source_hash)) {
    cli::cli_abort("Could not create and verify backup: {.path {backup}}")
  }

  staged <- tempfile(".pipdata-candidate-", tmpdir = dirname(source))
  original <- tempfile(".pipdata-original-", tmpdir = dirname(source))
  on.exit(if (file.exists(staged)) unlink(staged), add = TRUE)
  candidate_hash <- digest(candidate)
  if (!.migration_copy(candidate, staged) ||
      !identical(digest(staged), candidate_hash)) {
    cli::cli_abort("Could not stage and verify replacement for {.path {source}}")
  }
  if (!identical(digest(source), source_hash)) {
    cli::cli_abort("Source changed during staging: {.path {source}}")
  }
  rename <- function(from, to) {
    tryCatch(isTRUE(.migration_rename(from, to)), error = function(e) FALSE)
  }
  if (!rename(source, original)) {
    cli::cli_abort("Could not move original; backup remains at {.path {backup}}")
  }
  if (!rename(staged, source)) {
    if (!rename(original, source)) {
      cli::cli_abort(c(
        "Installation and restoration failed for {.path {source}}.",
        "i" = "Original retained at {.path {original}}; backup at {.path {backup}}."
      ))
    }
    cli::cli_abort("Installation failed; original restored from temporary copy.")
  }
  if (!identical(digest(source), candidate_hash)) {
    cli::cli_abort(c(
      "Installed file failed verification: {.path {source}}",
      "i" = "Original retained at {.path {original}}; backup at {.path {backup}}."
    ))
  }
  unlink(original)
  invisible(list(source = source, backup = backup, source_hash = source_hash,
                 installed_hash = candidate_hash, status = "installed"))
}
