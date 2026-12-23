# Several surveys at the same time.
#
# Most of the time of a run is spent waiting for the network drive. Copies of
# the session (forks) read, calculate and save files, several at once; the
# main session alone updates the lists of files, the log and the records.

# How many surveys to work on at the same time (option `pipdata.workers`).
# Windows cannot copy a running R session, so there it is always one.
pd_workers <- function() {
  workers <- as.integer(getOption("pipdata.workers", 1L))
  if (identical(.Platform$OS.type, "windows") || is.na(workers)) {
    return(1L)
  }
  return(max(1L, workers))
}

# Stores of the survey files: what the three steps read and write.
.PD_SURVEY_STORES <- c("pip_pc", "pip_tm", "pip_meta", "pip_deflated")

# lapply() over surveys, in copies of the session when there are several
# workers. `stores` names the stores `fun` reads and saves in. The files are
# listed after every `every` units, so that a run that stops keeps them. A
# copy that ended without a result gives NULL.
pd_lapply <- function(units, fun, stores, workers = pd_workers(),
                      every = getOption("pipdata.manifest_checkpoint_n", 25L)) {
  if (workers == 1L || length(units) < 2L) {
    return(lapply(units, fun))
  }
  groups <- split(units, ceiling(seq_along(units) / every))
  results <- lapply(groups, function(group) {
    lapply(
      pd_prepare_group(group, fun, workers, stores),
      function(prepared) {
        if (!is.null(prepared$error)) {
          rlang::cnd_signal(prepared$error)
        }
        prepared$result
      }
    )
  })

  return(do.call(c, unname(results)))
}

# Run `prepare()` for a group of units in copies of this session. The files
# they save in `stores` are listed once, here, when all have ended.
pd_prepare_group <- function(units, prepare, workers, stores) {
  stamp::st_batch_start(stores)
  entries <- list()
  on.exit(stamp::st_batch_finish(entries), add = TRUE)

  prepared <- suppressWarnings(parallel::mclapply(
    units,
    pd_prepare_one,
    prepare = prepare,
    mc.cores = workers,
    mc.preschedule = FALSE
  ))
  # A process that was killed leaves no list behind.
  prepared <- lapply(prepared, function(one) if (is.list(one)) one)

  entries <- unlist(lapply(prepared, `[[`, "entries"), recursive = FALSE)
  for (one in prepared) {
    pd_log_replay(one$log)
  }

  return(prepared)
}

# In a copy of the session: one unit's result, with what the main session has
# to add to the lists of files and to the log.
pd_prepare_one <- function(unit, prepare) {
  log_rows <- pd_log_count()
  started_at <- Sys.time()
  value <- tryCatch(
    list(result = prepare(unit)),
    error = function(cnd) {
      cnd$trace <- NULL
      list(error = cnd)
    }
  )
  value$started_at <- started_at
  value$entries <- stamp::st_batch_take()
  value$log <- pd_log_since(log_rows)

  return(value)
}

# Result of one prepared unit. An error in it stops the run here, in the main
# session, as it does with one worker.
pd_prepared_result <- function(prepared, unit) {
  if (!is.null(prepared$error)) {
    rlang::cnd_signal(prepared$error)
  }
  result <- prepared$result
  if (is.null(result)) {
    result <- list(
      success = FALSE,
      condition = new_stage_condition_record(
        severity = "error",
        code = "pipdata_worker_ended",
        message = "The process working on this survey ended without a result.",
        stage = unit$stage[[1L]],
        entity_id = unit$entity_id[[1L]],
        survey_id = unit$survey_id[[1L]],
        pip_id = unit$pip_id[[1L]],
        operation = "worker",
        recoverable = TRUE
      )
    )
  }
  attr(result, "started_at") <- prepared$started_at

  return(result)
}
