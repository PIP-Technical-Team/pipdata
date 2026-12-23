.PD_PIPELINE_MEASURES <- c("pfw", "cpi", "ppp", "pop", "gdp", "pce", "gdm")

# A clean-only run formats and saves the surveys and stops. Formatting needs
# PFW, and the survey mean of grouped data (gdm) for GROUP files; no price
# table is read.
.PD_CLEAN_ONLY_MEASURES <- c("pfw", "gdm")

pd_validate_pipeline_arguments <- function(
  force, verbose, force_surveys, bootstrap, bootstrap_entities,
  checkpoint_size, checkpoint_seconds, clean_only = FALSE
) {
  logical_scalar <- function(value, name) {
    if (!is.logical(value) || length(value) != 1L || is.na(value)) {
      rlang::abort(
        paste(name, "must be one nonmissing logical value."),
        class = "pipdata_pipeline_argument_error"
      )
    }
  }
  selector <- function(value, name) {
    if (is.null(value)) {
      return(character())
    }
    if (!is.character(value) || anyNA(value) ||
        any(!nzchar(trimws(value)))) {
      rlang::abort(
        paste(name, "must contain nonempty character identifiers."),
        class = "pipdata_pipeline_argument_error"
      )
    }
    return(unique(value))
  }
  logical_scalar(force, "force")
  logical_scalar(verbose, "verbose")
  logical_scalar(bootstrap, "bootstrap")
  logical_scalar(clean_only, "clean_only")
  if (isTRUE(force) && !is.null(force_surveys)) {
    cli::cli_abort(.force_exclusive_msg, class = "piperr")
  }
  if (!isTRUE(bootstrap) && !is.null(bootstrap_entities)) {
    cli::cli_abort(
      "bootstrap_entities requires bootstrap = TRUE.",
      class = "pipdata_bootstrap_selector_error"
    )
  }
  valid_checkpoint_size <- is.numeric(checkpoint_size) &&
    length(checkpoint_size) == 1L && !is.na(checkpoint_size) &&
    is.finite(checkpoint_size) && checkpoint_size > 0 &&
    checkpoint_size == floor(checkpoint_size) &&
    checkpoint_size <= .Machine$integer.max
  if (!valid_checkpoint_size) {
    rlang::abort(
      "checkpoint_size must be one positive whole number.",
      class = "pipdata_pipeline_argument_error"
    )
  }
  valid_checkpoint_seconds <- is.numeric(checkpoint_seconds) &&
    length(checkpoint_seconds) == 1L && !is.na(checkpoint_seconds) &&
    checkpoint_seconds > 0
  if (!valid_checkpoint_seconds) {
    rlang::abort(
      "checkpoint_seconds must be Inf or one positive number.",
      class = "pipdata_pipeline_argument_error"
    )
  }
  return(list(
    force = force,
    verbose = verbose,
    force_surveys = selector(force_surveys, "force_surveys"),
    bootstrap = bootstrap,
    bootstrap_entities = selector(
      bootstrap_entities, "bootstrap_entities"
    ),
    checkpoint_size = as.integer(checkpoint_size),
    checkpoint_seconds = as.numeric(checkpoint_seconds),
    clean_only = clean_only
  ))
}

pd_resolve_pipeline_selectors <- function(selectors, inv, master, name) {
  if (!length(selectors)) {
    return(character())
  }
  resolved <- resolve_force_surveys(
    selectors,
    inv_svy_full = data.table::as.data.table(data.table::copy(inv)),
    dt_master = data.table::as.data.table(data.table::copy(master)),
    verbose = FALSE
  )
  if (length(resolved$unknown)) {
    rlang::abort(
      paste(
        "Unknown", name, "selector(s):",
        paste(sort(unique(resolved$unknown)), collapse = ", ")
      ),
      class = paste0("pipdata_", name, "_selector_error"),
      unknown_identifiers = sort(unique(resolved$unknown))
    )
  }
  return(sort(unique(resolved$survey_ids)))
}

pd_accept_stage_wave <- function(execution, stage,
                                 blocked_entities = character()) {
  accepted <- execution
  accepted$plan <- execution$plan
  selected_stage <- stage
  accepted$plan$actions <- data.table::copy(
    execution$plan$actions[stage == selected_stage]
  )
  keys <- paste(
    accepted$plan$actions$stage,
    accepted$plan$actions$entity_id
  )
  accepted$plan$reasons <- data.table::copy(
    execution$plan$reasons[
      paste(stage, entity_id) %in% keys
    ]
  )
  pd_validate_plan(accepted$plan)
  if (length(blocked_entities)) {
    accepted$plan$actions[
      entity_id %in% blocked_entities,
      scheduling_state := "blocked"
    ]
  }
  return(accepted)
}

pd_boundary_stage_outcome <- function(execution, stage, cnd) {
  actions <- execution$plan$actions
  outcome <- pd_new_stage_outcome(stage, execution$manifest_identity)
  blocked <- if ("scheduling_state" %in% names(actions)) {
    actions$scheduling_state == "blocked"
  } else {
    rep(FALSE, nrow(actions))
  }
  blocked[is.na(blocked)] <- FALSE
  for (i in which(blocked)) {
    outcome$units <- rbind(
      outcome$units,
      pd_stage_unit_row(
        actions[i], stage, "skipped", "upstream_failed"
      )
    )
  }
  for (i in which(actions$action == "none" & !blocked)) {
    outcome$units <- rbind(
      outcome$units,
      pd_stage_unit_row(actions[i], stage, "cached", "current")
    )
  }
  remaining <- actions[!entity_id %in% outcome$units$entity_id]
  active_id <- if (nrow(remaining)) remaining$entity_id[[1L]] else NULL
  outcome <- pd_terminalize_stage_outcome(
    outcome,
    actions,
    cnd,
    active_id = active_id,
    active_started = Sys.time()
  )
  outcome$errors <- list()
  return(outcome)
}

pd_pipeline_stage_log_ref <- function(stage, run_id, outcome) {
  attempted <- sum(outcome$units$status %in% c("success", "failed"))
  discriminator <- switch(
    stage,
    clean = if (attempted) "process_summary_inf" else NA_character_,
    metadata = NA_character_,
    deflate = if (attempted) "deflate_summary_inf" else NA_character_
  )
  return(list(
    name = "pipdata_log",
    run_id = run_id,
    summary_discriminator = discriminator,
    log_checkpoint = NULL
  ))
}

pd_pipeline_run_condition <- function(cnd, stage) {
  new_stage_condition_record(
    cnd,
    "error",
    stage = stage,
    operation = "run_boundary",
    recoverable = FALSE
  )
}

# Run-level warning for surveys the shared survey list holds and the completed
# validation does not. A warning record holds at most 100 values, so it keeps
# the count and the first 100 IDs; pd_surveys_not_validated() gives them all.
pd_surveys_not_validated_record <- function(not_validated) {
  new_stage_condition_record(
    severity = "warning",
    code = "pipdata_surveys_not_validated",
    message = paste(
      length(not_validated),
      "survey(s) processed before are not validated now.",
      "Their stored files and inventory rows are unchanged."
    ),
    stage = "clean",
    operation = "run_boundary",
    recoverable = TRUE,
    details = list(
      n_surveys = length(not_validated),
      survey_ids = utils::head(not_validated, 100L)
    )
  )
}

pd_pipeline_summary_logmeta <- function(result) {
  stage_status <- function(stage) {
    stage_result <- result$stage_results[[stage]]
    if (is.null(stage_result)) NA_character_ else stage_result$status
  }
  generation <- function(identity) {
    if (is.null(identity)) NA_integer_ else as.integer(identity$generation)
  }
  return(list(
    info = "pipeline_run_summary_inf",
    run_id = result$run_id,
    status = result$status,
    terminal = result$terminal,
    n_selected = result$counts$selected,
    n_attempted = result$counts$attempted,
    n_success = result$counts$succeeded,
    n_failed = result$counts$failed,
    n_cached = result$counts$cached,
    n_blocked = result$counts$blocked,
    clean_status = stage_status("clean"),
    metadata_status = stage_status("metadata"),
    deflate_status = stage_status("deflate"),
    manifest_before_generation = generation(result$manifest_before),
    manifest_after_generation = generation(result$manifest_after),
    started_at = result$started_at,
    completed_at = result$completed_at
  ))
}

pd_log_pipeline_summary <- function(result) {
  tryCatch(
    pipfun::log_add(
      event = "info",
      message = "Pipeline run completed.",
      name = "pipdata_log",
      args = list(
        run_id = result$run_id,
        status = result$status,
        terminal = result$terminal
      ),
      logmeta = pd_pipeline_summary_logmeta(result)
    ),
    error = function(cnd) invisible(NULL)
  )
  invisible(result)
}

pd_log_clean_summary <- function(result) {
  tryCatch(
    pipfun::log_add(
      event = "info",
      message = "Processing complete.",
      name = "pipdata_log",
      args = list(run_id = result$run_id, stage = "clean"),
      logmeta = list(
        info = "process_summary_inf",
        run_id = result$run_id,
        n_total = result$counts[["attempted"]],
        n_success = result$counts[["succeeded"]],
        n_failed = result$counts[["failed"]],
        surveys_success = result$units[status == "success", survey_id]
      )
    ),
    error = function(cnd) invisible(NULL)
  )
  invisible(result)
}

pd_final_retained_manifest <- function(execution) {
  retained <- pd_manifest_read(execution$context, allow_absent = TRUE)
  identity <- if (inherits(retained, "pipdata_manifest_absent")) {
    NULL
  } else {
    attr(retained, "manifest_identity")
  }
  if (!identical(identity, execution$manifest_identity)) {
    rlang::abort(
      "The final retained manifest differs from the accepted execution.",
      class = "pipdata_manifest_parent_changed"
    )
  }
  if (!inherits(retained, "pipdata_manifest_absent")) {
    execution$manifest <- retained
  }
  return(execution)
}

#' Run the staged PIP data pipeline incrementally
#'
#' Runs the durable `clean`, `metadata`, and `deflate` stages in topological
#' waves under one dependency-manifest writer lease. Current nodes are returned
#' as cached units. Downstream waves are accepted only after committed upstream
#' receipts have been reloaded into the authoritative dependency facts.
#'
#' @param inv The complete completed-validation inventory. If `NULL`, the
#'   current durable validation inventory is loaded with
#'   [pipload::load_gmd_valid_inv()]. The run works with the surveys this
#'   inventory holds as valid, and only with the newest version of each
#'   survey and module (highest master version, then highest alternative
#'   version). A survey processed in an earlier run or release
#'   that is not in it does not stop the run: its stored files and inventory
#'   rows are left as they are, and it is reported in the `warnings` of the
#'   result (code `pipdata_surveys_not_validated`).
#' @param force Logical scalar. Rebuild all selected nodes and temporarily use
#'   Stamp timestamp versioning. Mutually exclusive with `force_surveys`.
#' @param verbose Logical scalar passed to pipeline storage operations.
#' @param force_surveys Optional character vector of exact `survey_id` or
#'   `pip_id` selectors. Selected chains are added to ordinary invalidation.
#' @param bootstrap Logical scalar. Explicitly permit unknown C2 provenance.
#' @param bootstrap_entities Optional character vector of bootstrap survey or
#'   PIP selectors. A PIP selector includes its owning clean survey and complete
#'   atomic output chain. Requires `bootstrap = TRUE`.
#' @param checkpoint_size Positive whole number: how many files each step works
#'   on before it records them in the shared list and in the run's record.
#' @param checkpoint_seconds `Inf` or a positive numeric checkpoint interval in
#'   seconds.
#' @param recipes Optional opt-in M2 envelope with exactly `context` and `nodes`.
#'   `context` supplies nonempty `release`, `identity = "TEST"`, and an existing
#'   absolute E-drive `root` already initialized in stamp. `nodes` is an unnamed
#'   list, including an empty list. Each node requires `path`, `parents`,
#'   `calculation`, `helpers`, `constants`, `semantic_schema`, `semantic`, and
#'   lowercase `format` (`rds`, `qs2`, or `fst`); only `audit` and `review` are
#'   optional. See the M2 section below. `NULL` preserves the legacy route.
#' @param countries `NULL` (all countries, the default) or a character vector
#'   of three-letter country codes. With codes, only the validated surveys of
#'   those countries are processed. The surveys of every other country keep
#'   their stored files and their inventory rows unchanged.
#' @param modules `NULL` (all modules, the default) or module names such as
#'   `"GPWG"`. With names, only the validated files of those modules are
#'   processed; the others keep their stored files and inventory rows. The
#'   poverty calculator uses GPWG, BIN, GROUP and HIST; Table Maker uses ALL.
#' @param clean_only Logical scalar. `TRUE` runs the clean stage only: each
#'   survey is formatted, checked and saved, and the run stops. Planning reads
#'   PFW and `gdm` (the survey mean of grouped data) only, so a survey with no
#'   CPI, PPP or PCE value is still formatted. The metadata and deflate stages
#'   are not run and their results are `NULL`.
#'
#' @return A visible `pipdata_pipeline_result`. This differs intentionally from
#'   the legacy stage wrappers, which continue to return master inventories.
#'   With `recipes`, a data.table of stamp feedback instead: `release_id`, `path`,
#'   `preview_decision`, `status`, `reason`, `version_id`, `request_id`,
#'   `receipt_id`, `outcome_id`, `failure_class`, `governing_failure_id`,
#'   `message`, and actual `attempted`. Unavailable proof IDs are `NA_character_`.
#'
#' @details
#' The following staged-pipeline description applies when `recipes = NULL`.
#' The C2 dependency manifest and exact Stamp receipts are the only currentness
#' authority. The function does not persist a run cursor. A restart creates a
#' new run and replans from the latest valid manifest. Recoverable entity errors
#' block only their descendants. Unknown storage, lease, fence, receipt, and
#' checkpoint failures stop later writes and are captured only after a complete
#' stage context exists. Interrupts and explicit cancellation conditions always
#' propagate.
#'
#' The only durable nodes are `clean:<survey_id>`, `metadata:<pip_id>`, and
#' `deflate:<pip_id>`. Load, PFW merge, recode, auxiliary attachment, and save
#' helpers are code-fingerprint components, not separately cached nodes. Each
#' selected node is reported as current or stale/forced and then as cached,
#' runnable, successful, failed, skipped, or blocked. Cached clean nodes do not
#' load household artifacts.
#'
#' `force = TRUE` rebuilds the complete selected graph. `force_surveys` adds
#' the selected survey or PIP chain to ordinary invalidation without suppressing
#' unrelated stale work. An absent manifest or unknown pre-C2 provenance
#' requires `bootstrap = TRUE`; use `bootstrap_entities` for a restrictive
#' canary before a complete baseline rebuild.
#'
#' Auxiliary invalidation is keyed. For example, a CPI change for Colombia 2018
#' refreshes only matching Colombia 2018 metadata and deflate nodes; another
#' Colombia year and unrelated country/year nodes stay cached. Worker completion
#' is not success until exact receipts, inventories, and a manifest checkpoint
#' are finalized. Recoverable entity failures block only their descendants. A
#' later call resumes by authoritative replan from Stamp and the last valid
#' manifest, without a persisted run cursor or an exactly-once guarantee.
#'
#' The legacy route always uses the canonical auxiliary measures `pfw`, `cpi`,
#' `ppp`, `pop`, `gdp`, `pce` and `gdm`; a clean-only run uses `pfw` and `gdm`.
#' Production activation remains blocked until
#' signed target Windows/SMB fencing and immutable unique-rename evidence are
#' complete.
#'
#' With `recipes`, pipdata supplies a complete request set to public
#' [stamp::st_plan_rebuild()] and [stamp::st_rebuild()]. Stamp alone selects and
#' revalidates run/skip/blocked work; legacy manifests and selectors are not used.
#' Nondefault legacy controls are rejected. All selected outputs are targets,
#' including multiple roots and intermediate nodes. Parents are unnamed lists
#' of exactly `path` and `version_id`; pins must be explicit nonempty character
#' IDs, never numeric or mutable selectors. `NULL` is allowed only for a selected
#' upstream recipe and is resolved by stamp during this call. Cycles are rejected.
#'
#' Calculations have exactly `(path, parents)` formals and return exactly one
#' named `x` (including `NULL` when supported), optionally `metadata`, `format`,
#' `code`, and `code_label`. Format must agree with the request. Declared semantic
#' values are passed as metadata; supplied semantic metadata must match exactly.
#' Ordinary R helper closures and complete immutable constants are explicitly
#' declared in disjoint named lists. Deep copies run in a locked environment
#' whose parent is the base environment, not their original capturing environment.
#' Fingerprints are SHA-256 over serialized canonical bodies/formals and values;
#' neither caller digests nor package-version substitutes are accepted. Changes
#' to helpers/constants invalidate the request; audit-only edits do not.
#'
#' Only reviewed pure base operations, declared helper calls, exact-version
#' public pipload/stamp reads and explicit stamp-classified failures are supported.
#' Dynamic lookup/dispatch, primitives as components, mutable run-state captures,
#' hidden global dependencies, package-internal calls and direct side effects
#' are rejected. This is a trusted declarative callback contract, not a security
#' sandbox, arbitrary legacy closure support, or automatic dependency discovery.
#' Read callbacks must consume the supplied exact parents, not mutable selectors.
#' A guarded public-read boundary enforces the effective parent path/pin pair and
#' explicit physical format before reading. Ambient locale/timezone conversions
#' and unsupported S3 generics are rejected. Reviewed base operations reject
#' classed operands; explicitly unclass reviewed input values before operations.
#' The read/base/closure policy code is also SHA-256 bound into request proof.
#' Recursive guarded operations also reject classed elements nested in lists,
#' so registered methods cannot silently supply undeclared value dependencies.
#'
#' The one package-owned exception is private `pd_deflate_microdata(data,
#' metadata, pfw, selections)`. It admits one nonempty microdata survey and one
#' exact PFW identity, strips the table class before operating on admitted
#' columns, and calls a frozen copy of `wbpip::deflate_welfare_mean`.
#' Input `welfare` must already be LCU/day; CPI is the dimensionless survey/base
#' price ratio and PPP is base-year LCU per international dollar. The calculation
#' is `welfare / CPI / PPP`, with no extra `/365` or currency/spatial multiplier.
#' `selections`
#' explicitly names one `ppp_YEAR_RELEASE_ADAPTATION` vintage per year; CPI and
#' PPP levels resolve independently, with exact named-vector coverage and no
#' default year or vintage fallback. Output retains the input row order,
#' `welfare` and daily `welfare_lcu`, adding dynamic `welfare_YEAR` columns.
#' National population leaves weights unchanged. Area population uses exact
#' survey-year shares and aligned weights, never household size. The returned
#' provenance names consumed keys, domains, final-weight rule and final weights;
#' declare these and original/consumed source pins as typed semantic metadata.
#' The adapter body, admission/selection/domain/population helpers, registry,
#' frozen arithmetic body and fixed namespace boundary enter request proof.
#' Callers cannot replace the reserved adapter with a helper or constant. This
#' does not admit general data.table/S3 dispatch or change public legacy behavior.
#'
#' The route checks consumed public producer exports and explicit arguments
#' before recipe preparation, lease acquisition or rebuild; version labels alone
#' do not establish those capabilities. Nonempty recipes require the suggested
#' package `codetools` for proof generation. If unavailable, an actionable
#' `pipdata_engine_dependency_error` requests installation in an approved library;
#' no proof bypass, automatic installation or write-side work is performed.
#'
#' A separate lease is scoped to release, TEST identity, and canonical root;
#' changing a calculation never creates a different writer scope. Frozen proof,
#' root/options and ownership are checked before and after callbacks, including
#' exceptions. A latched guard prevents later callback attempts. Required success
#' proof is read through returned exact receipt IDs and same-pin metadata, never
#' a catalog/latest substitute. Integrity failures raise
#' `pipdata_engine_integrity_error` carrying actual `feedback` and `causes`;
#' cancellation remains cancellation even if cleanup also fails.
#'
#' Deterministic and unknown node failures block descendants but not independent
#' work. External failures retry only on a later explicit call.
#' `rlang::abort(..., class = "stamp_deterministic_failure")` and
#' `rlang::abort(..., class = "stamp_external_failure")` signal the corresponding
#' classified calculation failures; unclassified errors are unknown failures.
#' Review is explicit
#' `list(outcome_id = governing_failure_id)` plus a real parent/component change;
#' review alone is not force. Governing IDs are recovered from exact committed
#' outcome history across repeated blocks and process restarts. Retained-output
#' recalculation can return `unchanged` with a new receipt but the same output pin;
#' descendants can then remain skipped. No in-call retry or run cursor is created.
#' This bounded TEST route does not activate production stages or certify SMB,
#' concurrency beyond the local lease, full-suite coverage, or umbrella closure.
#'
#' @family pd_process_data pipeline
#' @export
#' @examples
#' \dontrun{
#' pipfun::setup_working_release("20260831", "TEST")
#' result <- pd_run_pipeline(verbose = FALSE)
#' print(result)
#' }
pd_run_pipeline <- function(
  inv = NULL,
  force = FALSE,
  verbose = getOption("pipdata.verbose", default = TRUE),
  force_surveys = NULL,
  bootstrap = FALSE,
  bootstrap_entities = NULL,
  checkpoint_size = 25L,
  checkpoint_seconds = Inf,
  recipes = NULL,
  countries = NULL,
  clean_only = FALSE,
  modules = NULL
) {
  if (!is.null(recipes)) {
    if (!is.null(inv) || !identical(force, FALSE) || !is.null(force_surveys) ||
        !identical(bootstrap, FALSE) || !is.null(bootstrap_entities) ||
        !identical(checkpoint_size, 25L) || !identical(checkpoint_seconds, Inf) ||
        !is.null(countries) || !identical(clean_only, FALSE) ||
        !is.null(modules)) {
      rlang::abort("The recipes route is incremental only; nondefault legacy controls are unsupported.",
                    class = "pipdata_engine_recipe_error")
    }
    if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
      rlang::abort("verbose must be TRUE or FALSE.")
    }
    return(pd_engine_run(recipes, verbose))
  }
  arguments <- pd_validate_pipeline_arguments(
    force,
    verbose,
    force_surveys,
    bootstrap,
    bootstrap_entities,
    checkpoint_size,
    checkpoint_seconds,
    clean_only
  )
  countries <- .normalize_dlw_countries(countries)
  modules <- .normalize_dlw_modules(modules)
  started_at <- Sys.time()
  if (is.null(inv)) {
    inv <- pipload::load_gmd_valid_inv(verbose = arguments$verbose)
  }
  # The valid files before the newest version of each survey and module is
  # chosen, so the user is told how many older versions are left out.
  valid_files <- if (all(c("status", "data_available") %in% names(inv))) {
    trimws(as.character(inv$survey_id[
      inv$status %in% "valid" & inv$data_available %in% "Yes"
    ]))
  } else {
    character()
  }
  inv <- .filter_completed_dlw_validation_inventory(inv)
  # Country choice: the work list keeps the validated surveys of the chosen
  # countries. The shared survey list is never cut, so the rows of every
  # other country survive each write.
  if (!is.null(countries)) {
    inv <- inv[pd_survey_country(survey_id) %in% countries]
    valid_files <- valid_files[pd_survey_country(valid_files) %in% countries]
  }
  # Module choice, in the same way.
  if (!is.null(modules)) {
    inv <- inv[pd_survey_module(survey_id) %in% modules]
    valid_files <- valid_files[pd_survey_module(valid_files) %in% modules]
  }
  older_versions <- setdiff(valid_files, inv$survey_id)
  if (arguments$verbose && length(older_versions)) {
    cli::cli_inform(c(
      "i" = paste(
        "{length(older_versions)} valid file{?s} {?is/are} left out: only",
        "the newest version of each survey and module is processed."
      )
    ))
  }
  # A session that did not run the download or validation function first has
  # no store registered for the price-adjusted surveys. Register it here when
  # the pipeline folder is known; stores already registered are left alone.
  main_dir <- getOption("pipfun.main_dir")
  if (is.character(main_dir) && length(main_dir) == 1L && dir.exists(main_dir)) {
    .pd_register_pipeline_stores(main_dir, only_missing = TRUE)
  }
  context <- pd_dependency_context()
  preliminary_master <- pipload::load_pip_master_inventory(
    verbose = arguments$verbose
  )
  pd_resolve_pipeline_selectors(
    arguments$force_surveys,
    inv,
    preliminary_master,
    "force"
  )
  pd_resolve_pipeline_selectors(
    arguments$bootstrap_entities,
    inv,
    preliminary_master,
    "bootstrap"
  )

  run_id <- pd_random_id()
  lease <- pd_lease_acquire(context, run_id = run_id)
  release_primary <- NULL
  on.exit({
    tryCatch(
      pd_lease_release(lease),
      error = function(cnd) {
        if (is.null(release_primary)) {
          rlang::cnd_signal(cnd)
        }
      }
    )
  }, add = TRUE)

  master <- tryCatch(
    pipload::load_pip_master_inventory(verbose = arguments$verbose),
    error = function(cnd) {
      release_primary <<- cnd
      rlang::cnd_signal(cnd)
    }
  )
  # Surveys processed in an earlier run or release that are not validated
  # now. The run works with what is available: it goes on, leaves their
  # stored files and inventory rows as they are, and reports them.
  not_validated <- pd_surveys_not_validated(inv, master, countries, modules)
  run_warnings <- list()
  if (length(not_validated)) {
    run_warnings <- list(pd_surveys_not_validated_record(not_validated))
    if (arguments$verbose) {
      cli::cli_inform(c(
        "i" = paste(
          "{length(not_validated)} survey{?s} processed before {?is/are}",
          "not validated now. Stored files and inventory rows are unchanged."
        )
      ))
    }
  }
  resolved_force <- pd_resolve_pipeline_selectors(
    arguments$force_surveys, inv, master, "force"
  )
  resolved_bootstrap <- pd_resolve_pipeline_selectors(
    arguments$bootstrap_entities, inv, master, "bootstrap"
  )
  if (!length(arguments$bootstrap_entities)) {
    resolved_bootstrap <- NULL
  }
  execution <- pd_prepare_execution_locked(
    inv = inv,
    master = master,
    context = context,
    lease = lease,
    bootstrap = arguments$bootstrap,
    bootstrap_entities = resolved_bootstrap,
    force = arguments$force,
    force_surveys = resolved_force,
    verbose = arguments$verbose,
    measures = if (arguments$clean_only) {
      .PD_CLEAN_ONLY_MEASURES
    } else {
      .PD_PIPELINE_MEASURES
    },
    metadata_measures = if (arguments$clean_only) {
      character()
    } else {
      c("cpi", "ppp", "pop")
    },
    strict_bootstrap_selectors = TRUE,
    scope_surveys = inv$survey_id,
    clean_only = arguments$clean_only
  )
  manifest_before <- execution$manifest_identity
  initial_plan_hash <- pd_plan_hash(execution)
  options <- pd_pipeline_options(
    verbose = arguments$verbose,
    force = arguments$force,
    force_surveys = arguments$force_surveys,
    bootstrap = arguments$bootstrap,
    bootstrap_entities = arguments$bootstrap_entities,
    checkpoint_size = arguments$checkpoint_size,
    checkpoint_seconds = arguments$checkpoint_seconds,
    entity_error_policy = "continue",
    fatal_error_policy = "capture_at_run_boundary"
  )

  execution <- pd_accept_stage_wave(execution, "clean")
  clean_context <- pd_stage_context(
    execution, run_id, options, execution$plan$actions,
    arguments$force_surveys
  )
  contexts <- list(clean = clean_context, metadata = NULL, deflate = NULL)
  outcomes <- list(clean = NULL, metadata = NULL, deflate = NULL)
  run_errors <- list()
  terminal <- FALSE
  terminal_stage <- NA_character_
  stage_terminal <- stats::setNames(rep(FALSE, length(.PDP_STAGES)),
                                    .PDP_STAGES)
  active_stage <- "clean"
  active_execution <- execution

  versioning_switched <- FALSE
  old_versioning <- NULL
  if (arguments$force) {
    on.exit({
      if (versioning_switched) {
        stamp::st_opts(versioning = old_versioning)
      }
    }, add = TRUE)
  }

  caught <- tryCatch({
    if (arguments$force) {
      old_versioning <- stamp::st_opts("versioning", .get = TRUE)
      stamp::st_opts(versioning = "timestamp")
      versioning_switched <- TRUE
    }
    recode_spec <- if (any(execution$plan$actions$action != "none")) {
      sync_recode_spec(alias = "pip_inv", verbose = arguments$verbose)
    } else {
      NULL
    }
    clean <- pd_run_clean_stage_prepared(
      execution,
      execution$plan$actions,
      run_id,
      clean_context,
      master,
      inv,
      options,
      recode_spec,
      arguments$verbose
    )
    execution <- clean$execution
    active_execution <- execution
    master <- clean$master
    outcomes$clean <- clean$outcome
    if (isTRUE(clean$terminal)) {
      terminal <- TRUE
      terminal_stage <- "clean"
      stage_terminal[["clean"]] <- TRUE
      release_primary <- clean$error
    }

    # A clean-only run stops after the clean stage.
    if (!terminal && !arguments$clean_only) {
      active_stage <- "metadata"
      execution <- pd_refresh_execution_facts(
        execution,
        master,
        force = arguments$force,
        force_surveys = resolved_force,
        bootstrap = arguments$bootstrap,
        bootstrap_entities = resolved_bootstrap,
        verbose = arguments$verbose,
        strict_bootstrap_selectors = TRUE,
        scope_surveys = inv$survey_id
      )
      failed_surveys <- outcomes$clean$units[
        status == "failed", unique(survey_id)
      ]
      execution <- pd_accept_stage_wave(
        execution,
        "metadata",
        execution$plan$actions[
          stage == "metadata" & survey_id %in% failed_surveys,
          entity_id
        ]
      )
      active_execution <- execution
      contexts$metadata <- pd_stage_context(
        execution, run_id, options, execution$plan$actions,
        arguments$force_surveys
      )
      metadata <- pd_run_metadata_stage_prepared(
        execution,
        execution$plan$actions,
        run_id,
        contexts$metadata,
        master,
        options,
        arguments$verbose
      )
      execution <- metadata$execution
      active_execution <- execution
      master <- metadata$master
      outcomes$metadata <- metadata$outcome
      if (isTRUE(metadata$terminal)) {
        terminal <- TRUE
        terminal_stage <- "metadata"
        stage_terminal[["metadata"]] <- TRUE
        release_primary <- metadata$error
      }
    }

    if (!terminal && !arguments$clean_only) {
      active_stage <- "deflate"
      execution <- pd_refresh_execution_facts(
        execution,
        master,
        force = arguments$force,
        force_surveys = resolved_force,
        bootstrap = arguments$bootstrap,
        bootstrap_entities = resolved_bootstrap,
        verbose = arguments$verbose,
        strict_bootstrap_selectors = TRUE,
        scope_surveys = inv$survey_id
      )
      failed_metadata <- outcomes$metadata$units[
        status %in% c("failed", "skipped"), unique(entity_id)
      ]
      execution <- pd_accept_stage_wave(
        execution,
        "deflate",
        execution$plan$actions[
          stage == "deflate" & entity_id %in% failed_metadata,
          entity_id
        ]
      )
      active_execution <- execution
      contexts$deflate <- pd_stage_context(
        execution, run_id, options, execution$plan$actions,
        arguments$force_surveys
      )
      deflate <- pd_run_deflate_stage_prepared(
        execution,
        execution$plan$actions,
        run_id,
        contexts$deflate,
        master,
        options,
        arguments$verbose
      )
      execution <- deflate$execution
      active_execution <- execution
      master <- deflate$master
      outcomes$deflate <- deflate$outcome
      if (isTRUE(deflate$terminal)) {
        terminal <- TRUE
        terminal_stage <- "deflate"
        stage_terminal[["deflate"]] <- TRUE
        release_primary <- deflate$error
      }
    }

    if (!terminal) {
      pd_assert_execution_fence(execution)
    }
    NULL
  }, error = function(cnd) cnd)

  if (inherits(caught, "condition")) {
    if (pd_is_pipeline_cancellation(caught)) {
      release_primary <- caught
      rlang::cnd_signal(caught)
    }
    release_primary <- caught
    terminal <- TRUE
    terminal_stage <- active_stage
    if (!is.null(contexts[[active_stage]]) &&
        is.null(outcomes[[active_stage]])) {
      outcomes[[active_stage]] <- pd_boundary_stage_outcome(
        active_execution, active_stage, caught
      )
      stage_terminal[[active_stage]] <- TRUE
    }
    run_errors[[length(run_errors) + 1L]] <-
      pd_pipeline_run_condition(caught, active_stage)
  }

  retained <- tryCatch(
    pd_final_retained_manifest(active_execution),
    error = function(cnd) cnd
  )
  if (inherits(retained, "condition")) {
    release_primary <- retained
    rlang::cnd_signal(retained)
  } else {
    execution <- retained
    active_execution <- retained
  }

  stage_results <- stats::setNames(vector("list", length(.PDP_STAGES)),
                                   .PDP_STAGES)
  for (stage in .PDP_STAGES) {
    if (!is.null(contexts[[stage]]) && !is.null(outcomes[[stage]])) {
      stage_results[[stage]] <- pd_stage_outcome_result(
        outcomes[[stage]],
        contexts[[stage]],
        active_execution,
        terminal = stage_terminal[[stage]],
        log_ref = pd_pipeline_stage_log_ref(
          stage, run_id, outcomes[[stage]]
        )
      )
    }
  }
  plan_hashes <- c(
    initial = initial_plan_hash,
    vapply(.PDP_STAGES, function(stage) {
      if (is.null(contexts[[stage]]) || is.null(stage_results[[stage]])) {
        return(NA_character_)
      }
      contexts[[stage]]$dependency$plan_hash
    }, character(1L))
  )
  result <- new_pipdata_pipeline_result(
    run_id = run_id,
    stage_results = stage_results,
    warnings = run_warnings,
    errors = run_errors,
    plan_hashes = plan_hashes,
    manifest_before = manifest_before,
    manifest_after = active_execution$manifest_identity,
    log_ref = list(
      name = "pipdata_log",
      run_id = run_id,
      summary_discriminator = "pipeline_run_summary_inf",
      log_checkpoint = NULL
    ),
    started_at = started_at,
    completed_at = Sys.time(),
    terminal = terminal
  )
  if (!is.null(result$stage_results$clean) &&
      result$stage_results$clean$counts[["attempted"]] > 0L) {
    pd_log_clean_summary(result$stage_results$clean)
  }
  if (!is.null(result$stage_results$deflate) &&
      result$stage_results$deflate$counts[["attempted"]] > 0L) {
    pd_log_deflate_summary(result$stage_results$deflate)
  }
  pd_log_pipeline_summary(result)
  return(result)
}
