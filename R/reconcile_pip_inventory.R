pd_reconcile_inventory <- function(master, stage, results, survey_id = NULL,
                                   expected_pip_ids = NULL) {
  out <- data.table::as.data.table(data.table::copy(master))
  results <- data.table::as.data.table(data.table::copy(results))
  fail <- function(reason) structure(
    list(success = FALSE, candidate = out,
         tombstones = data.table::data.table(), reason = reason),
    class = "pipdata_reconciliation"
  )
  if (!all(c("pip_id", "version_id", "content_hash", "success") %in% names(results)) ||
      !nrow(results) || any(!results$success) || anyNA(results[, .(pip_id, version_id, content_hash)]) ||
      anyDuplicated(results$pip_id)) return(fail("unverified_result"))
  if (stage == "clean") {
    expected <- tryCatch(
      pd_validate_expected_pip_ids(expected_pip_ids),
      error = function(e) character()
    )
    if (!length(expected) ||
        !identical(sort(results$pip_id), expected)) {
      return(fail("incomplete_output_set"))
    }
    selected_survey_id <- survey_id
    # The name of an output has no file version in it. When a newer version
    # of the survey's file writes an output that an older version wrote
    # before, the rows of the older version leave the list with it: its
    # files are the older versions of the same outputs.
    replaced_surveys <- unique(c(
      selected_survey_id,
      out$survey_id[out$pip_id %in% results$pip_id]
    ))
    from_replaced <- out$survey_id %in% replaced_surveys
    old <- out[from_replaced]
    out <- out[!from_replaced]
    downstream <- c(
      "version_id_metadata", "content_hash_metadata", "path_metadata",
      "size_bytes_metadata", "created_at_metadata", "version_id_deflated",
      "content_hash_deflated", "path_deflated", "size_bytes_deflated",
      "created_at_deflated", "deflated", "aux_cpi_hash_at_deflation",
      "aux_ppp_hash_at_deflation", "aux_pop_hash_at_deflation",
      "latest_release_version_id"
    )
    source_fields <- unname(.PD_DLW_SOURCE_COLUMNS)
    file_fields <- c(
      version_id = "version_id_data",
      content_hash = "content_hash_data",
      size_bytes = "size_bytes_data",
      created_at = "created_at_data",
      stats::setNames(source_fields, source_fields)
    )
    receipt_cols <- c("alias", "artifact", "path", "skipped", "success",
                      "error", "input_hash", "code_hash", "stage")
    invariant_cols <- setdiff(
      names(results), c(receipt_cols, downstream, names(file_fields), file_fields)
    )
    add <- results[, invariant_cols, with = FALSE]
    add[, survey_id := selected_survey_id]
    # Replace file facts together, including any missing fields on a prior row.
    for (field in names(file_fields)) {
      column <- file_fields[[field]]
      if (field %in% names(results) || column %in% names(out)) {
        template <- if (column %in% names(out)) out[[column]] else old[[column]]
        value <- pd_match_column_type(results[[field]] %||% NA, template)
        if (is.null(value)) return(fail("column_type_mismatch"))
        data.table::set(add, j = column, value = value)
      }
    }
    list_columns <- union(
      names(out),
      c("survey_id", "pip_id", file_fields)
    )
    # One row per new output, with what the list already holds for it.
    # Only the key of the results goes into the join: joining the whole
    # table would add a second copy (`i.<name>`) of every shared column.
    # What the list holds for an older version of the file is not a fact of
    # this one, so only the rows of this survey ID are used.
    same_version <- old[old$survey_id == selected_survey_id]
    retained <- same_version[add[, .(pip_id)], on = "pip_id"]
    for (column in setdiff(intersect(names(add), list_columns), "pip_id")) {
      retained[, (column) := add[[column]]]
    }
    add <- retained
    # A survey that is new to the list has no welfare type yet, and the
    # metadata step needs one for every row. It is the fourth part of the
    # output name, as in build_pip_inventory().
    if ("welfare_type" %in% names(add)) {
      type_of_row <- as.character(add$welfare_type)
      missing_type <- is.na(type_of_row)
      type_of_row[missing_type] <- pd_welfare_type_from_pip_id(
        add$pip_id[missing_type]
      )
      data.table::set(add, j = "welfare_type", value = type_of_row)
    }
    for (column in intersect(downstream, names(add))) {
      value <- if (column == "deflated") FALSE else NA
      data.table::set(add, j = column, value = value)
    }
    tombstones <- old[!pip_id %in% results$pip_id,
                      .(survey_id, pip_id, reason = "output_removed")]
    out <- data.table::rbindlist(list(out, add), fill = TRUE)
  } else if (stage == "metadata") {
    if (any(!results$pip_id %in% out$pip_id)) return(fail("unknown_pip_id"))
    out[results, on = "pip_id", `:=`(
      version_id_metadata = i.version_id,
      content_hash_metadata = i.content_hash,
      version_id_deflated = NA_character_,
      content_hash_deflated = NA_character_,
      deflated = FALSE)]
  } else if (stage == "deflate") {
    if (any(!results$pip_id %in% out$pip_id)) return(fail("unknown_pip_id"))
    out[results, on = "pip_id", `:=`(
      version_id_deflated = i.version_id,
      content_hash_deflated = i.content_hash,
      deflated = TRUE)]
  } else {
    rlang::abort("Unknown reconciliation stage.", class = "pipdata_dependency_stage_error")
  }
  data.table::setorder(out, survey_id, pip_id)
  if (!exists("tombstones", inherits = FALSE)) {
    tombstones <- data.table::data.table()
  }
  structure(list(success = TRUE, candidate = out, tombstones = tombstones,
                 reason = NA_character_), class = "pipdata_reconciliation")
}

# Welfare type of an output: the fourth part of its name, for example "INC"
# in "COL_2024_GEIH_INC_ALL". NA when the name has fewer than four parts.
pd_welfare_type_from_pip_id <- function(pip_id) {
  parts <- strsplit(as.character(pip_id), "_", fixed = TRUE)

  welfare_type <- vapply(
    parts,
    function(part) if (length(part) >= 4L) part[[4L]] else NA_character_,
    character(1L)
  )

  return(welfare_type)
}

# Give a new file fact the type its list column already has, so that adding
# the row keeps every value (an older list may store sizes as `fs_bytes` or
# dates as date-times). Returns NULL when a value would be lost, so the
# caller fails the step instead of writing a blank.
pd_match_column_type <- function(value, template) {
  # An absent column, or one that holds only blanks, takes the new type.
  if (is.null(template) || (is.logical(template) && all(is.na(template)))) {
    return(value)
  }
  if (inherits(template, "POSIXct")) {
    converted <- tryCatch(
      as.POSIXct(
        as.character(value),
        tz = "UTC",
        tryFormats = c("%Y-%m-%dT%H:%M:%OSZ", "%Y-%m-%dT%H:%M:%OS",
                       "%Y-%m-%d %H:%M:%OS")
      ),
      error = function(e) rep(as.POSIXct(NA, tz = "UTC"), length(value))
    )
    attr(converted, "tzone") <- attr(template, "tzone")
  } else {
    converted <- value
    suppressWarnings(storage.mode(converted) <- storage.mode(template))
    oldClass(converted) <- oldClass(template)
  }
  if (any(!is.na(value) & is.na(converted))) {
    return(NULL)
  }
  converted
}
