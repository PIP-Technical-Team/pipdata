.PD_FINGERPRINT_COMPONENTS <- list(
  clean = c("inv_dlw_load", "pd_cpfw_merge", "pd_dlw_clean", "apply_recode_spec",
            "pd_wbpip_clean", "pd_split_alt_welfare", "expected_pip_ids",
            "pd_expected_clean_pip_ids", "pd_exact_pfw_projection",
            "pd_dependency_key_adapter", "pd_canonical_projection",
            "pd_hash_object",
            "data_to_dt", "get_country_pfw", "load_stamp_recode_spec",
            "recode_binary", "recode_binned", "recode_haven",
            "recode_indicator", "recode_quantile", "recode_range",
            "survey_id_to_attr", "cache_id", "report_lvl", "pd_env_get",
            "dlw_clean", "dlw_clean.pipmd", "dlw_clean.pipgd",
            "wbpip_clean", "wbpip_clean.pipmd", "wbpip_clean.pipgd",
            "add_dist_type", "add_dist_type.pipmd", "add_dist_type.pipgd",
            "add_area", "add_area.pipmd", "add_area.pipgd",
            "get_gd_type", "area_gd_clean", "format_wgt", "format_wlf",
            "shift_subnatid", "pip_vars", "pd_validate_clean_output",
            ".validate_clean_survey", ".assert_clean_eligible_inv_row"),
  metadata = c(
    "pd_aux_attr", "pd_metadata_refresh", "pd_normalize_metadata_keys",
    "pd_validate_metadata_base"
  ),
  deflate = c("pd_deflation_exact", "pd_deflation_exact_strict", "pd_deflation", "adjust_population",
              ".load_deflation_aux", "deflation", "deflation.pipmd",
              "deflation.pipgd", "safe_deflation", ".validate_deflation_input",
              ".deflation_pipmd_core", ".deflation_pipgd_core",
              "finalize_deflation_output", "add_aux", "welfare_lcu",
               "deflate_wlf", "char_to_fct", "ppp_to_wide", "add_cpi",
               "add_ppp", "cpi_ppp_years", "data_level_column", "log_failure", "pd_env_set",
              "pd_env_rm", "piperr", "add_log", "find_condition")
)

.PD_FINGERPRINT_CONSTANTS <- list(clean = ".DOMAIN_COLS")

.PD_EXTERNAL_FINGERPRINT_COMPONENTS <- list(
  clean = c("md_clean_data", "gd_clean_data", "md_compute_quantiles"),
  deflate = "deflate_welfare_mean"
)

pd_canonical_function <- function(fn) {
  fn <- utils::removeSource(fn)
  list(formals = formals(fn), body = body(fn))
}

pd_code_fingerprints <- function(components = .PD_FINGERPRINT_COMPONENTS,
                                  namespace = asNamespace("pipdata"),
                                  constants = .PD_FINGERPRINT_CONSTANTS,
                                  external_components =
                                    .PD_EXTERNAL_FINGERPRINT_COMPONENTS) {
  rows <- lapply(names(components), function(stage) {
    names <- sort(unique(components[[stage]]))
    hashes <- vapply(names, function(name) {
      if (!exists(name, envir = namespace, inherits = FALSE)) {
        rlang::abort(paste("Missing fingerprint component", name),
                     class = "pipdata_fingerprint_component_missing")
      }
      pd_hash_object(pd_canonical_function(get(name, envir = namespace)))
    }, character(1))
    data.table::data.table(stage, component = names, hash = hashes)
  })
  detail <- data.table::rbindlist(rows)
  if (identical(namespace, asNamespace("pipdata"))) {
    constant_rows <- lapply(names(constants), function(stage) {
      data.table::rbindlist(lapply(constants[[stage]], function(name) {
        if (!exists(name, envir = namespace, inherits = FALSE)) {
          rlang::abort(paste("Missing fingerprint constant", name),
                       class = "pipdata_fingerprint_component_missing")
        }
        data.table::data.table(
          stage, component = name,
          hash = pd_hash_object(get(name, envir = namespace, inherits = FALSE))
        )
      }))
    })
    recode_path <- system.file("extdata", "recode_spec.yml", package = "pipdata")
    recode_hash <- if (nzchar(recode_path)) digest::digest(file = recode_path, algo = "sha256") else NA_character_
    external <- lapply(names(external_components), function(stage) {
      data.table::rbindlist(lapply(external_components[[stage]], function(name) {
        fn <- get(name, envir = asNamespace("wbpip"), inherits = FALSE)
        data.table::data.table(
          stage, component = paste0("wbpip::", name),
          hash = pd_hash_object(pd_canonical_function(fn))
        )
      }))
    })
    detail <- data.table::rbindlist(c(list(detail), constant_rows, external,
      list(data.table::data.table(stage = "clean", component = "recode_spec.yml",
                                   hash = recode_hash))))
  }
  summary <- detail[, .(hash = pd_hash_object(stats::setNames(hash, component))), by = stage]
  list(summary = summary, components = detail,
       audit = list(pipdata = as.character(utils::packageVersion("pipdata")),
                    stamp = as.character(utils::packageVersion("stamp")),
                    pipload = as.character(utils::packageVersion("pipload"))))
}

pd_fingerprint_audit <- function(components = .PD_FINGERPRINT_COMPONENTS,
                                 namespace = asNamespace("pipdata")) {
  declared <- unique(unlist(components))
  calls <- unique(unlist(lapply(declared, function(name) {
    if (!exists(name, namespace, inherits = FALSE)) return(character())
    fn <- get(name, namespace)
    if (!is.function(fn)) return(character())
    globals <- codetools::findGlobals(fn, merge = FALSE)$functions
    intersect(globals, ls(namespace, all.names = TRUE))
  })))
  setdiff(calls, declared)
}

pd_engine_digest <- function(x) {
  digest::digest(serialize(x, NULL, version = 3L), algo = "sha256",
                 serialize = FALSE)
}

pd_engine_names <- function(x) {
  is.list(x) && !is.object(x) && (!length(x) ||
    (!is.null(names(x)) && !anyNA(names(x)) && all(nzchar(names(x))) &&
       !anyDuplicated(names(x))))
}

pd_engine_value <- function(x, allow_na = FALSE) {
  # Only reviewed immutable base value representations, never reference objects.
  if (is.null(x)) return(TRUE)
  if (!typeof(x) %in% c("logical", "integer", "double", "complex", "character",
                        "raw", "list")) return(FALSE)
  if (is.object(x) && !all(class(x) %in%
      c("data.frame", "factor", "ordered", "Date", "POSIXct", "POSIXt"))) {
    return(FALSE)
  }
  if (is.list(x)) {
    if (!all(vapply(x, pd_engine_value, logical(1L), allow_na = allow_na))) return(FALSE)
  } else if (!allow_na && anyNA(x)) return(FALSE)
  attrs <- attributes(x)
  is.null(attrs) || all(vapply(attrs, pd_engine_value, logical(1L), allow_na = allow_na))
}

pd_engine_require_codetools <- function() {
  if (!requireNamespace("codetools", quietly = TRUE)) {
    rlang::abort(paste0("The recipes route requires optional package codetools. ",
      "Install it in an approved library before retrying; proof was not generated."),
      class = "pipdata_engine_dependency_error")
  }
  invisible(NULL)
}

pd_engine_require_capabilities <- function() {
  required <- list(
    pip_read = c("id", "format", "version", "alias", "verbose", "metadata_only"),
    st_plan_rebuild = c("targets", "include_targets", "requests"),
    st_rebuild = c("plan", "rebuild_fun"),
    st_execution_info = c("path", "receipt_id", "alias"),
    st_read_sidecar = c("rel_path", "alias", "version_id"),
    st_load_version = c("path", "version_id"), st_alias_list = character(),
    st_alias_get = "alias", st_opts = ".get")
  for (name in names(required)) {
    package <- if (identical(name, "pip_read")) "pipload" else "stamp"
    api <- tryCatch(getExportedValue(package, name), error = function(e) NULL)
    ordinary <- is.function(api) && !is.primitive(api)
    missing <- if (ordinary) setdiff(required[[name]], names(formals(api))) else required[[name]]
    if (!ordinary || length(missing)) {
      rlang::abort(paste0("The recipes route requires ", package, "::", name,
        " with explicit arguments: ", paste(required[[name]], collapse = ", "),
        ". Use a compatible reviewed producer build; no lease or rebuild started."),
        class = "pipdata_engine_dependency_error")
    }
  }
  invisible(NULL)
}

pd_deflation_namespace <- function(arithmetic) {
  function(pkg, name) {
    if (!identical(substitute(pkg), quote(wbpip)) ||
        !identical(substitute(name), quote(deflate_welfare_mean))) {
      stop("bounded adapter permits only its frozen arithmetic dependency")
    }
    arithmetic
  }
}

pd_deflation_adapter <- function() {
  names <- c("pd_deflate_microdata", "pd_deflation_frame",
    "pd_deflation_number", "pd_deflation_select", "pd_deflation_domains",
    "pd_deflation_area", "pd_deflation_population")
  functions <- mget(names, envir = asNamespace("pipdata"), inherits = FALSE)
  arithmetic <- wbpip::deflate_welfare_mean
  functions[["wbpip::deflate_welfare_mean"]] <- arithmetic
  allowed <- c("{", "(", "if", "else", "for", "return", "<-", "=",
    "[", "[[", "$", "[<-", "[[<-", "$<-", "!", "!=", "==", "<", ">",
    "<=", ">=", "&&", "||", "&", "|", "%in%", "/", "*", "+", "-",
    "c", "list", "length", "names", "class", "attr", "attributes", "attributes<-",
    "is.object", "is.list", "is.atomic", "is.character", "is.logical",
    "is.null", "is.finite", "is.na", "identical", "any", "all", "anyNA",
    "anyDuplicated", "unclass", "unname", "unique", "rep", "seq_along",
    "sum", "paste", "paste0", "match", "as.integer", "substr", "grepl",
    "setdiff", "typeof", "stop", "invisible", "integer", "character",
    "nzchar", "nchar", "::")
  inspect <- function(expression) {
    if (!is.call(expression)) return(invisible(NULL))
    head <- expression[[1L]]
    if (is.call(head)) {
      if (!identical(head, quote(wbpip::deflate_welfare_mean))) {
        rlang::abort("Unsupported bounded qualified dependency.")
      }
    } else if (!is.symbol(head) || !as.character(head) %in%
               c(allowed, names(functions))) {
      rlang::abort(paste("Unsupported bounded adapter operation:", deparse(head)))
    }
    args <- as.list(expression)[-1L]
    for (i in seq_along(args)) {
      if (!identical(args[[i]], quote(expr = ))) inspect(args[[i]])
    }
    invisible(NULL)
  }
  frozen <- new.env(parent = baseenv())
  registry <- .data_level_columns
  if (!pd_engine_value(registry)) rlang::abort("Invalid bounded domain registry.")
  assign(".data_level_columns", unserialize(serialize(registry, NULL, version = 3L)), frozen)
  for (name in names(functions)) {
    fn <- functions[[name]]
    if (!is.function(fn) || is.primitive(fn)) {
      rlang::abort("Bounded adapter requires ordinary fixed functions.")
    }
    inspect(body(fn))
    defaults <- formals(fn)
    for (i in seq_along(defaults)) {
      if (!identical(defaults[[i]], quote(expr = ))) inspect(defaults[[i]])
    }
    globals <- codetools::findGlobals(fn, merge = FALSE)
    if (length(setdiff(globals$functions, c(allowed, names(functions)))) ||
        length(setdiff(globals$variables, ".data_level_columns"))) {
      rlang::abort("Undeclared bounded adapter dependency.")
    }
    copy <- utils::removeSource(fn)
    attributes(copy) <- NULL
    environment(copy) <- frozen
    assign(name, copy, frozen)
  }
  arithmetic <- get("wbpip::deflate_welfare_mean", frozen, inherits = FALSE)
  assign("::", pd_deflation_namespace(arithmetic), frozen)
  lockEnvironment(frozen, bindings = TRUE)
  components <- lapply(functions, pd_canonical_function)
  components$pd_deflation_adapter <- pd_canonical_function(pd_deflation_adapter)
  components$pd_deflation_namespace <- pd_canonical_function(pd_deflation_namespace)
  components$.data_level_columns <- registry
  return(list(calculation = get("pd_deflate_microdata", frozen, inherits = FALSE),
              components = components))
}

pd_mean_namespace <- function(dependencies) {
  function(pkg, name) {
    key <- paste0(as.character(substitute(pkg)), "::",
                  as.character(substitute(name)))
    dependency <- dependencies[[key]]
    if (is.null(dependency)) stop("Unsupported bounded mean dependency.")
    return(dependency)
  }
}

pd_mean_adapter <- function() {
  calculation <- tryCatch(pipster::pipmd_mean, error = function(e) NULL)
  if (!is.function(calculation) || is.primitive(calculation) ||
      !identical(as.list(formals(calculation)), alist(welfare = , weight = ))) {
    rlang::abort(
      "Mean recipes require a reviewed pipster::pipmd_mean(welfare, weight).",
      class = "pipdata_engine_dependency_error"
    )
  }
  collapse_namespace <- asNamespace("collapse")
  dependencies <- list(
    "cli::cli_abort" = cli::cli_abort,
    "collapse::fmean" = utils::getS3method("fmean", "default", envir = collapse_namespace),
    "collapse::fsum" = utils::getS3method("fsum", "default", envir = collapse_namespace)
  )
  allowed <- c("{", "(", "if", "return", "<-", "$", "!", "||", "!=", "<",
               "<=", "-", "^", "+", "/", "*", "is.numeric", "is.object",
               "is.null", "dim", "all", "is.finite", "length", "sum", "any",
               "as.numeric", "ceiling", "log2", "max", "abs", "min", "list")
  qualified <- list(quote(cli::cli_abort), quote(collapse::fmean),
                    quote(collapse::fsum))
  inspect <- function(expr) {
    if (!is.call(expr)) return(invisible(NULL))
    head <- expr[[1L]]
    if (!(is.symbol(head) && as.character(head) %in% allowed) &&
        !any(vapply(qualified, identical, logical(1L), y = head))) {
      rlang::abort("Unsupported operation in the bounded pipster mean.",
                   class = "pipdata_engine_dependency_error")
    }
    for (arg in as.list(expr)[-1L]) inspect(arg)
    return(invisible(NULL))
  }
  inspect(body(calculation))
  globals <- codetools::findGlobals(calculation, merge = FALSE)
  if (length(setdiff(globals$functions, c(allowed, "::"))) ||
      length(setdiff(globals$variables, ".Machine"))) {
    rlang::abort("Undeclared bounded pipster mean dependency.",
                 class = "pipdata_engine_dependency_error")
  }
  # Bind the actual producer code; no caller-supplied package functions enter.
  frozen <- new.env(parent = baseenv())
  assign("::", pd_mean_namespace(dependencies), frozen)
  lockEnvironment(frozen, bindings = TRUE)
  calculation <- utils::removeSource(calculation)
  attributes(calculation) <- NULL
  environment(calculation) <- frozen

  # The numeric default methods call native code in the loaded collapse library.
  dll <- getLoadedDLLs()[["collapse"]]
  components <- c(
    lapply(dependencies, pd_canonical_function),
    list(
      pd_mean_adapter = pd_canonical_function(pd_mean_adapter),
      pd_mean_namespace = pd_canonical_function(pd_mean_namespace),
      "pipster::pipmd_mean" = pd_canonical_function(calculation),
      "collapse:native" = digest::digest(file = dll[["path"]], algo = "sha256"),
      ".Machine:double.max.exp" = .Machine$double.max.exp
    )
  )
  return(list(calculation = calculation, components = components))
}

pd_engine_proof <- function(calculation, helpers, constants) {
  pd_engine_require_codetools()
  fail <- function(message) rlang::abort(message,
    class = "pipdata_engine_recipe_error")
  if (!pd_engine_names(helpers) || !pd_engine_names(constants)) {
    fail("Helpers and constants require unique nonempty names.")
  }
  bindings <- c(names(helpers), names(constants))
  adapter_name <- "pd_deflate_microdata"
  mean_name <- "pd_mean_microdata"
  if (any(c(adapter_name, mean_name) %in% bindings)) {
    fail("Bounded adapter names are reserved.")
  }
  if (anyDuplicated(bindings) || any(bindings %in% c("path", "parents"))) {
    fail("Proof bindings must be disjoint from each other and callback formals.")
  }
  functions <- c(list(calculation), unname(helpers))
  if (!all(vapply(functions, function(fn) is.function(fn) && !is.primitive(fn),
                   logical(1L)))) fail("Components must be ordinary R closures, not primitives.")
  adapter_used <- any(vapply(functions, function(fn)
     adapter_name %in% codetools::findGlobals(fn), logical(1L)))
  adapter <- if (adapter_used) pd_deflation_adapter() else NULL
  if (adapter_used) bindings <- c(bindings, adapter_name)
  mean_used <- any(vapply(functions, function(fn)
    mean_name %in% codetools::findGlobals(fn), logical(1L)))
  mean <- if (mean_used) pd_mean_adapter() else NULL
  if (mean_used) bindings <- c(bindings, mean_name)
  if (!identical(names(formals(calculation)), c("path", "parents"))) {
    fail("Calculation requires exactly (path, parents) formals.")
  }
  if (!all(vapply(constants, pd_engine_value, logical(1L)))) {
    fail("Constants require complete immutable values without missing values.")
  }
  forbidden <- c("<<-", "->>", "assign", "delayedAssign", "makeActiveBinding",
    "get", "get0", "mget", "exists", "eval", "evalq", "eval.parent", "parse",
    "str2lang", "str2expression", "do.call", "match.fun", "environment",
    "environment<-", "parent.env", "parent.frame", "sys.frame", "sys.function",
    "sys.call", "sys.calls", "sys.frames", "sys.parents", "sys.nframe",
    "globalenv", "as.environment", "asNamespace", "getNamespace", "getFromNamespace",
    "getExportedValue", "getS3method", "UseMethod", "NextMethod", ":::",
    ".Call", ".C", ".Fortran", ".External", ".Internal", ".Primitive",
    "options", "getOption", "Sys.getenv", "Sys.setenv", "Sys.unsetenv",
    "Sys.time", "Sys.Date", "Sys.info", "Sys.getpid", "getwd", "setwd",
    "system", "system2", "shell", "source", "sys.source", "load", "save",
    "saveRDS", "readRDS", "serialize", "unserialize", "file", "url",
    "gzfile", "bzfile", "xzfile", "pipe", "socketConnection", "unlink",
    "dir.create", "list.files", "list.dirs", "dir", "file.copy", "file.rename",
    "file.remove", "write", "writeLines", "writeBin", "readLines", "readBin",
    "cat", "sink", "library", "require", "loadNamespace", "attach", "detach",
    "unlockBinding", "lockBinding", "lockEnvironment", "bindingIsActive",
    "set.seed", "RNGkind", "sample", "sample.int", "runif", "rnorm",
    "on.exit", "reg.finalizer", "trace", "untrace", "debug", "browser")
  reads <- list(pipload = c("pip_read"), stamp = c("st_execution_info",
    "st_read_sidecar", "st_load_version"),
    rlang = "abort")
  pure_base <- c("{", "(", "if", "else", "for", "while", "repeat", "break",
    "next", "return", "function", "<-", "=", "->", "+", "-", "*", "/", "^",
    "%%", "%/%", ":", "[", "[[", "$", "[<-", "[[<-", "$<-", "!", "&", "&&",
    "|", "||", "==", "!=", "<", ">", "<=", ">=", "%in%", "~", "list", "c",
    "length", "lengths", "names", "names<-", "unname", "attr", "attr<-",
    "attributes", "attributes<-", "dim", "dim<-", "dimnames", "dimnames<-",
    "nrow", "ncol", "seq_len", "seq_along", "seq.int", "rep", "rep.int",
    "sum", "prod", "min", "max", "range", "abs", "sqrt", "log", "log10",
    "log2", "exp", "round", "floor", "ceiling", "trunc", "sign", "mean",
    "any", "all", "anyNA", "which", "which.min", "which.max", "identical",
    "is.null", "is.na", "is.nan", "is.finite", "is.infinite", "is.list",
    "is.logical", "is.integer", "is.double", "is.numeric", "is.character",
    "is.atomic", "is.vector", "is.matrix", "is.data.frame", "isTRUE", "isFALSE",
    "as.logical", "as.integer", "as.double", "as.numeric", "as.character",
    "as.list", "as.vector", "as.matrix", "as.data.frame", "data.frame", "matrix",
    "array", "structure", "paste", "paste0", "sprintf", "nchar", "nzchar",
    "tolower", "toupper", "trimws", "substr", "substring", "grepl", "grep",
    "sub", "gsub", "strsplit", "startsWith", "endsWith", "match", "unique",
    "duplicated", "anyDuplicated", "sort", "order", "rev", "head", "tail",
    "intersect", "union", "setdiff", "setequal", "stop", "stopifnot", "invisible")
  # These generics/conversions have implicit methods or ambient locale/timezone
  # inputs. The narrow recipe protocol does not claim to fingerprint that state.
  pure_base <- setdiff(pure_base, c("mean", "as.character", "as.logical",
    "as.integer", "as.double", "as.numeric", "as.list", "as.vector", "as.matrix",
    "as.data.frame", "data.frame", "structure", "attr<-", "attributes<-",
    "sort", "order", "tolower", "toupper", "sprintf", "grep", "grepl", "sub",
    "gsub", "strsplit", "unique", "duplicated", "anyDuplicated"))
  pure_base <- c(pure_base, "unclass")
  visit_arguments <- function(expr) {
    entries <- as.list(expr)[-1L]
    for (i in seq_along(entries)) {
      if (!identical(entries[[i]], quote(expr = ))) inspect_call(entries[[i]])
    }
  }
  inspect <- function(expr) {
    if (is.pairlist(expr) || is.expression(expr)) {
      lapply(as.list(expr), inspect)
    } else if (is.call(expr)) {
      head <- expr[[1L]]
      if (!is.symbol(head)) fail("Unsupported dynamic function dispatch.")
      name <- as.character(head)
      if (name %in% forbidden) fail(paste("Unsupported dynamic or side-effect operation:", name))
      if (name == "::") {
        package <- as.character(expr[[2L]])
        fun <- as.character(expr[[3L]])
        if (length(package) != 1L || length(fun) != 1L ||
            !fun %in% reads[[package]]) fail("Unsupported qualified dependency.")
      } else {
        # A qualified call has a :: expression as its head; handled below.
        for (item in as.list(expr)[-1L]) inspect(item)
      }
    }
    invisible(NULL)
  }
  inspect_call <- function(expr) {
    if (is.call(expr) && is.call(expr[[1L]]) &&
        identical(expr[[1L]][[1L]], as.name("::"))) {
      inspect(expr[[1L]])
      visit_arguments(expr)
    } else if (is.call(expr)) {
      if (!is.symbol(expr[[1L]])) fail("Unsupported dynamic function dispatch.")
      if (as.character(expr[[1L]]) %in% forbidden) {
        fail(paste("Unsupported dynamic or side-effect operation:", expr[[1L]]))
      }
      if (!as.character(expr[[1L]]) %in% c(pure_base, names(helpers),
          if (adapter_used) adapter_name, if (mean_used) mean_name)) {
        fail("Unsupported dynamic or undeclared function dispatch.")
      }
      if (as.character(expr[[1L]]) %in% c("<-", "=", "->") &&
          is.call(expr[[2L]])) fail("Unsupported implicit replacement dispatch.")
      visit_arguments(expr)
    } else if (is.pairlist(expr) || is.expression(expr)) {
      for (item in as.list(expr)) inspect_call(item)
    }
    invisible(NULL)
  }
  private <- new.env(parent = baseenv())
  access <- new.env(parent = emptyenv())
  access$parents <- list()
  # Internal audited boundaries are not caller-supplied helpers. Their code is
  # separately included in component proof; effective parents belong to stamp.
  assign("::", pd_engine_read_boundary(access), private)
  if (adapter_used) assign(adapter_name, adapter$calculation, private)
  if (mean_used) assign(mean_name, mean$calculation, private)
  operators <- setdiff(pure_base, c("{", "(", "if", "else", "for", "while",
    "repeat", "break", "next", "return", "function", "<-", "=", "->",
    "&&", "||", "list", "unclass", "invisible", "stop", "stopifnot"))
  operators <- operators[vapply(operators, function(op)
    exists(op, baseenv(), inherits = FALSE), logical(1L))]
  for (op in operators) assign(op, pd_engine_base_boundary(op), private)
  for (name in names(constants)) {
    assign(name, unserialize(serialize(constants[[name]], NULL, version = 3L)),
           envir = private)
  }
  copies <- lapply(functions, function(fn) {
    inspect_call(body(fn))
    # Defaults are executable code too.
    defaults <- formals(fn)
    for (i in seq_along(defaults)) {
      if (!identical(defaults[[i]], quote(expr = ))) inspect_call(defaults[[i]])
    }
    globals <- codetools::findGlobals(fn, merge = FALSE)
    free <- unique(c(globals$functions, globals$variables))
    free <- setdiff(free, c(bindings, "::"))
    unknown <- free[!vapply(free, function(name) exists(name, baseenv(),
                                                      inherits = FALSE), logical(1L))]
    if (length(unknown)) fail(paste("Undeclared free dependency:", paste(unknown, collapse = ", ")))
    mutable <- setdiff(globals$variables,
      c(bindings, "pi", "letters", "LETTERS", "month.abb", "month.name"))
    if (length(mutable)) fail("Unsupported undeclared or run-state value dependency.")
    unsupported <- setdiff(globals$functions, c(bindings, pure_base, "::"))
    if (length(unsupported)) fail(paste("Unsupported base/dynamic operation:",
                                       paste(unsupported, collapse = ", ")))
    fn <- utils::removeSource(fn)
    attributes(fn) <- NULL
    environment(fn) <- private
    fn
  })
  for (i in seq_along(helpers)) assign(names(helpers)[[i]], copies[[i + 1L]], envir = private)
  lockEnvironment(private, bindings = TRUE)
  out <- list(calculation = copies[[1L]], helpers = names(helpers),
                constants = names(constants), environment = private, access = access,
                adapter = adapter$components, mean = mean$components)
  out$components <- pd_engine_components(out)
  return(out)
}

pd_engine_components <- function(proof) {
  descriptor <- function(value, schema) list(hash = pd_engine_digest(value),
    algorithm = "sha256", schema = schema)
  out <- list(calculation = descriptor(pd_canonical_function(proof$calculation),
                                       "pipdata-r-function-v1"))
  out[["runtime:read-policy"]] <- descriptor(
    pd_canonical_function(pd_engine_read_boundary), "pipdata-read-policy-v1")
  out[["runtime:base-policy"]] <- descriptor(
    pd_canonical_function(pd_engine_base_boundary), "pipdata-base-policy-v1")
  out[["runtime:closure-policy"]] <- descriptor(
    pd_canonical_function(pd_engine_proof), "pipdata-closure-policy-v1")
  for (name in sort(proof$helpers)) {
    out[[paste0("helper:", name)]] <- descriptor(pd_canonical_function(
      get(name, proof$environment, inherits = FALSE)), "pipdata-r-function-v1")
  }
  for (name in sort(proof$constants)) {
    out[[paste0("constant:", name)]] <- descriptor(
      get(name, proof$environment, inherits = FALSE), "pipdata-r-value-v1")
  }
  for (name in sort(names(proof$adapter))) {
    out[[paste0("adapter:", name)]] <- descriptor(proof$adapter[[name]],
      "pipdata-bounded-deflation-v1")
  }
  for (name in sort(names(proof$mean))) {
    out[[paste0("adapter:mean:", name)]] <- descriptor(proof$mean[[name]],
      "pipdata-bounded-mean-v1")
  }
  return(out[sort(names(out))])
}

pd_engine_base_boundary <- function(op) {
  primitive <- get(op, baseenv(), inherits = FALSE)
  if (op == "$") return(function(x, name) {
    if (is.object(x)) rlang::abort("Implicit S3 dispatch is unsupported; use unclass explicitly.")
    base::`[[`(x, as.character(substitute(name)))
  })
  if (op %in% c("[", "[[")) return(function(x, ...) {
    if (is.object(x)) rlang::abort("Implicit S3 dispatch is unsupported; use unclass explicitly.")
    primitive(x, ...)
  })
  function(...) {
    args <- list(...)
    has_character <- function(x) {
      is.character(x) || (is.list(x) && any(vapply(x, has_character, logical(1L))))
    }
    if (op %in% c("<", ">", "<=", ">=", "min", "max", "range") &&
        any(vapply(args, has_character, logical(1L)))) {
      rlang::abort("Ambient character collation is unsupported.")
    }
    has_classed <- function(x) {
      is.object(x) || (is.list(x) && any(vapply(x, has_classed, logical(1L))))
    }
    if (any(vapply(args, has_classed, logical(1L)))) {
      rlang::abort("Implicit S3 dispatch is unsupported; use unclass explicitly.")
    }
    do.call(primitive, args)
  }
}

pd_engine_read_boundary <- function(access) {
  function(pkg, name) {
    package <- as.character(substitute(pkg))
    fun <- as.character(substitute(name))
    api <- getExportedValue(package, fun)
    if (package == "rlang" && fun == "abort") return(api)
    function(...) {
      args <- list(...)
      matched <- as.list(match.call(api,
        as.call(c(list(as.name("read")), args)), expand.dots = FALSE))[-1L]
      path_field <- if (fun == "pip_read") "id" else if (fun == "st_read_sidecar") "rel_path" else "path"
      pin_field <- if (fun == "pip_read") "version" else if (fun == "st_execution_info") "receipt_id" else "version_id"
      path <- matched[[path_field]]
      pin <- matched[[pin_field]]
      if (fun == "pip_read" && (!pd_engine_string(matched$format) ||
          !matched$format %in% c("rds", "qs2", "fst"))) {
        rlang::abort("Parent reads require an explicit supported format.")
      }
      if (!pd_engine_string(path) || !pd_engine_string(pin) ||
          tolower(trimws(pin)) %in% c("latest", "current", "available", "oldest", "select", "pick", "choose", "0") ||
          grepl("^[+-][0-9]+$", pin)) rlang::abort("Reads require an explicit exact declared parent pin.")
      matching <- Filter(function(parent) {
        identical(tolower(as.character(fs::path_abs(path))), tolower(parent$path)) &&
          (fun == "st_execution_info" || identical(pin, parent$version_id))
      }, access$parents)
      if (length(matching) != 1L) rlang::abort("Read is not an effective declared parent path/version.")
      if (!is.null(getOption("stamp.execution_input_root"))) {
         parent_path <- matching[[1L]]$path
         canonical <- function(x) {
           path <- as.character(fs::path_norm(x))
           if (.Platform$OS.type == "windows") tolower(path) else path
         }
         if (!identical(canonical(fs::path_abs(path)), parent_path)) {
           rlang::abort("Read must use the exact declared path spelling.")
         }
          # Pin the read to the same owner as the admitted request.
          aliases <- stamp::st_alias_list()
         roots <- canonical(aliases$root)
         owners <- which(startsWith(parent_path, paste0(roots, "/")))
         output <- match(getOption("stamp.execution_output_alias"), aliases$alias)
         if (length(output) == 1L && !is.na(output) && output %in% owners) {
           owners <- output
         } else if (length(owners)) {
           owners <- owners[nchar(roots[owners]) == max(nchar(roots[owners]))]
         }
         if (length(owners) != 1L) rlang::abort("Exact parent owner is ambiguous or absent.")
         owner <- aliases$alias[[owners]]
         if (!is.null(matched$alias) && !identical(matched$alias, owner)) {
           rlang::abort("Parent read alias differs from the verified owner.")
         }
         if (fun == "pip_read" &&
             !identical(tolower(fs::path_ext(parent_path)), matched$format)) {
           rlang::abort("Parent read format must match the verified path.")
         }
         value <- switch(fun,
           pip_read = if (isTRUE(matched$metadata_only)) {
             stamp::st_read_sidecar(parent_path, alias = owner, version_id = pin)
           } else {
             stamp::st_load_version(parent_path, pin, alias = owner, verbose = FALSE)
           },
           st_load_version = stamp::st_load_version(parent_path, pin, alias = owner,
                                                   verbose = FALSE),
           st_read_sidecar = stamp::st_read_sidecar(parent_path, alias = owner,
                                                    version_id = pin),
           st_execution_info = stamp::st_execution_info(parent_path, pin, alias = owner)
         )
      } else {
        value <- do.call(api, args)
      }
      if (fun == "st_execution_info" &&
          (!identical(value$state, "success") ||
           !identical(value$version_id, matching[[1L]]$version_id))) {
        rlang::abort("Exact parent receipt does not prove the declared version.")
      }
      value
    }
  }
}
