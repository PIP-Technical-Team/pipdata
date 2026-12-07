# Validate physical Parquet types without reading observation values.
.validate_parquet_schema <- function(path, expected = NULL) {
  schema <- piptm::pip_arrow_schema()
  fields <- schema$fields
  input <- arrow::ReadableFile$create(path)
  on.exit(input$close(), add = TRUE)
  parquet <- arrow::ParquetFileReader$create(input)$GetSchema()
  columns <- parquet$names
  required <- names(fields)[vapply(fields, function(x) {
    isTRUE(x$required)
  }, logical(1L))]
  errors <- character()
  missing <- setdiff(required, columns)
  if (length(missing)) {
    errors <- c(errors, paste("missing required columns:", paste(missing, collapse = ", ")))
  }
  welfare <- setdiff(grep("^welfare_", columns, value = TRUE), "welfare_type")
  if (!length(welfare)) errors <- c(errors, "missing welfare columns")
  if (!is.null(expected)) {
    missing_expected <- setdiff(unlist(expected, use.names = FALSE), columns)
    if (length(missing_expected)) {
      errors <- c(errors, paste("missing expected columns:",
                                paste(missing_expected, collapse = ", ")))
    }
  }
  for (column in columns) {
    type <- if (column %in% names(fields)) {
      fields[[column]]$type$ToString()
    } else if (startsWith(column, "welfare_")) {
      arrow::float64()$ToString()
    } else {
      errors <- c(errors, paste0(column, ": not in the current schema"))
      next
    }
    found <- parquet$GetFieldByName(column)$type$ToString()
    if (!identical(found, type)) {
      errors <- c(errors, paste0(column, ": expected ", type, ", found ", found))
    }
  }
  if (length(errors)) {
    cli::cli_abort(c(
      "Parquet file {.path {path}} is incompatible with the current schema.",
      setNames(errors, rep("x", length(errors)))
    ))
  }
  invisible(columns)
}
