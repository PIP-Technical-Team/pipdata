# Repair a store whose list of files, `.stamp/catalog.qs2`, is damaged or
# missing. The work is done by stamp, which owns the layout of its stores and
# tests the repair. Until December 2026 this script held its own copy of
# stamp's rules; it went out of date when stamp changed.
#
# Usage, after the working release is set up and when no other process uses
# the store:
#
#   source("data-raw/rebuild_stamp_catalog.R")
#   rebuild_stamp_catalog(alias = "pip_meta")                  # only reports
#   rebuild_stamp_catalog(alias = "pip_meta", dry_run = FALSE) # writes
#
# Read `?stamp::st_rebuild_catalog` first: it says what cannot be recovered.

rebuild_stamp_catalog <- function(alias = "pip_meta", dry_run = TRUE) {
  if (!"st_rebuild_catalog" %in% getNamespaceExports("stamp")) {
    stop(
      "This version of stamp cannot rebuild a catalog. ",
      "Install one that has st_rebuild_catalog().",
      call. = FALSE
    )
  }

  stamp::st_rebuild_catalog(alias = alias, dry_run = dry_run)
}
