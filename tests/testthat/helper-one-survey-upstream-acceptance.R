# Declarations only. No package loading, fixture writes, or unrelated test bodies.
# Raw aux shapes adapted from pipaux test-m2-stamp-cpi-ppp-pfw.R:84-217.
upstream_acceptance_preflight <- function() {
  testthat::skip_if(Sys.getenv("PIPDATA_UPSTREAM_ACCEPTANCE_CHILD") != "1",
                    "Requires the inspected disposable upstream-acceptance child")
  paths <- c(tempdir(), Sys.getenv(c("TEMP", "TMP", "TMPDIR")),
             getOption("pipfun.main_dir"),
             getOption("pipdata.dependency_manifest_path"))
  aliases <- data.table::as.data.table(stamp::st_alias_list())
  wanted <- c("dlw", "dlw_inv", "dlw_meta", "aux", "pip", "pip_meta",
              "pip_deflated", "pip_master", "pip_inv")
  stopifnot(all(wanted %in% aliases$alias))
  paths <- c(paths, aliases$root)
  resolved <- normalizePath(paths, winslash = "/", mustWork = TRUE)
  stopifnot(length(resolved) > 0L, all(grepl("^E:/", resolved, ignore.case = TRUE)))
  root <- normalizePath(getOption("pipdata.upstream_runtime_root"),
                        winslash = "/", mustWork = TRUE)
  stopifnot(length(root) == 1L, grepl("^E:/", root, ignore.case = TRUE),
            all(startsWith(tolower(resolved), paste0(tolower(root), "/")) |
                  tolower(resolved) == tolower(root)))
  evidence <- Sys.getenv("PIPDATA_UPSTREAM_EVIDENCE_DIR")
  if (nzchar(evidence)) {
    stopifnot(dir.exists(evidence),
              grepl("^E:/", normalizePath(evidence, winslash = "/", mustWork = TRUE),
                    ignore.case = TRUE))
  }
  packages <- c("pipdata", "pipaux", "pipload", "pipfun", "stamp", "wbpip")
  loaded <- stats::setNames(lapply(packages, function(package) {
    list(path = getNamespaceInfo(asNamespace(package), "path"),
         version = as.character(utils::packageVersion(package)))
  }), packages)
  functions <- c("inv_dlw_load", "dlw_validation_engine", "pd_execute_clean",
                  "pd_dlw_clean", "pd_aux_attr")
  hashes <- stats::setNames(lapply(functions, function(name) {
    stamp:::st_hash_code(get(name, asNamespace("pipdata")))
  }), functions)
  list(paths = resolved, aliases = aliases, loaded = loaded, code_hashes = hashes,
       folders = pipfun::get_pip_folders(verbose = FALSE))
}

upstream_acceptance_fixture <- function(env = parent.frame(), phase1 = FALSE,
                                        store_parent = NULL, strict_paths = FALSE) {
  preflight <- if (phase1) upstream_phase1_preflight else
    upstream_acceptance_preflight
  preflight()
  release <- if (phase1) "20261204" else "20261103"
  root <- normalizePath(getOption("pipdata.upstream_runtime_root"),
                        winslash = "/", mustWork = TRUE)
  if (!is.null(store_parent)) {
    stopifnot(phase1)
    preflight(store_parent)
  }
  block <- tempfile("acceptance-block-", tmpdir = store_parent %||% root)
  dir.create(block)
  stores <- file.path(block, "stores")
  manifest <- file.path(block, "manifest")
  dir.create(stores)
  dir.create(manifest)
  # All mappings are child-local. Restore them without removing any artifacts.
  state <- list(
    aliases = getFromNamespace(".stamp_aliases", "stamp"),
    stamp = getFromNamespace(".stamp_state", "stamp"),
    pipfun = getFromNamespace(".pipenv", "pipfun"),
    pipaux = getFromNamespace(".pipaux", "pipaux")
  )
  previous <- lapply(state, as.list)
  old_main <- gsub("\\\\", "/", getOption("pipfun.main_dir"))
  withr::defer({
    for (key in names(state)) {
      rm(list = ls(state[[key]], all.names = TRUE), envir = state[[key]])
      list2env(previous[[key]], envir = state[[key]])
    }
  }, envir = env)
  withr::local_options(list(
    pipfun.main_dir = stores, pipaux.working_dir = stores,
    pipload.working_dir = stores, pipfun.working_release = release,
    pipfun.identity = "TEST", pipdata.dependency_manifest_path = manifest,
    pipdata.dependency_scope = basename(block)
  ), .local_envir = env)
  rm(list = ls(state$aliases, all.names = TRUE), envir = state$aliases)
  folders <- pipfun::set_pip_folders(
    main_dir = stores, release = release, identity = "TEST", verbose = FALSE
  )
  aliases <- pipfun:::init_pip_aliases(folders, include_release = FALSE, verbose = FALSE)
  for (name in c("pip_deflated", "piplog")) {
    folders[[name]] <- file.path(stores, name)
    dir.create(folders[[name]])
    stamp::st_init(folders[[name]], alias = name, verbose = FALSE)
    aliases[[name]] <- name
  }
  wr <- list(release = release, identity = "TEST", ppp = 2017L)
  gls <- lapply(previous$pipfun$gls, function(value) {
    if (!is.character(value)) return(value)
    paths <- gsub("\\\\", "/", value)
    inside <- !is.na(paths) & (tolower(paths) == tolower(old_main) |
      startsWith(tolower(paths), paste0(tolower(old_main), "/")))
    value[inside] <- paste0(stores, substring(paths[inside], nchar(old_main) + 1L))
    if (strict_paths) {
      absolute <- !is.na(value) & fs::is_absolute_path(value)
      stopifnot(all(vapply(value[absolute], function(path) {
        normalized <- as.character(fs::path_norm(path))
        identical(normalized, stores) || startsWith(normalized, paste0(stores, "/"))
      }, logical(1L))))
    }
    value
  })
  for (key in c("stamp_root", "folder_paths", "pip_aliases", "wrk_release", "gls")) {
    value <- switch(key, stamp_root = folders$stamp_root, folder_paths = folders,
                     pip_aliases = aliases, wrk_release = wr, gls = gls)
    assign(key, value, envir = state$pipfun)
  }
  for (key in c("pip_folders", "aux_alias", "aux_meta_alias", "aux_data_path",
                "aux_metadata_path", "wrk_release")) {
    value <- switch(key, pip_folders = folders, aux_alias = "aux",
                     aux_meta_alias = "aux_meta", aux_data_path = folders$aux_data,
                     aux_metadata_path = folders$aux_metadata, wrk_release = wr)
    assign(key, value, envir = state$pipaux)
  }
  pd_env_rm("validation_report")
  if (phase1) {
    stamp::st_opts(store_file_hash = TRUE)
    preflight(c(stores, manifest, stamp::st_alias_list()$root))
    return(list(block = block, stores = stores, manifest = manifest,
                scope = basename(block), release = release))
  }
  return(preflight())
}

upstream_acceptance_evidence <- function(id, evidence) {
  destination <- Sys.getenv("PIPDATA_UPSTREAM_EVIDENCE_DIR")
  if (!nzchar(destination)) return(invisible(NULL))
  destination <- normalizePath(destination, winslash = "/", mustWork = TRUE)
  stopifnot(grepl("^E:/", destination, ignore.case = TRUE))
  saveRDS(as.list(evidence), file.path(destination, paste0(id, ".rds")))
}

upstream_acceptance_identity <- function() {
  list(survey_id = "AAA_2010_SYNA_V01_M_V01_A_GMD_GPWG",
       pip_id = "AAA_2010_SYNA_INC_GPWG",
       file = "AAA_2010_SYNA_V01_M_V01_A_GMD_GPWG.dta")
}

upstream_acceptance_raw <- function() {
  # Annual LCU per capita; weights are already person weights, not HH weights.
  data.table::data.table(
    countrycode = "AAA", year = 2010L, survname = "SYNA",
    hhid = c("h1", "h2", "h3", "h4"), pid = c("p1", "p2", "p3", "p4"),
    hsize = c(1, 2, 3, 4), welfare = c(365, 730, 1095, 1460),
    welfshprosperity = c(365, 730, 1095, 1460),
    weight = c(10, 20, 30, 40), urban = c(1, 0, 1, 0),
    age = c(25, 35, 45, 55), male = c(1, 0, 1, 0)
  )
}

upstream_acceptance_aux_raw <- function() {
  cpi <- data.table::data.table(
    region = "SSA", code = "AAA", countryname = "Synthetic A", year = 2010,
    survname = "SYNA", ref_year = 2010, cpi_domain = "National",
    cpi_domain_value = 0, cpi_replication = 1, cpi_data_level = 2,
    cpi2005 = TRUE, cpi2011 = 1, cpi2017 = 1.2, cpi2021 = 1.4,
    cpi2011_unadj = 1, cpi2017_unadj = 1.2, cpi2021_unadj = 1.4,
    version = "v1", comparability = 1, cur_adj = 1,
    survey_coverage = "national", comparable = 1,
    change_cpi2017 = 0, change_icp2017 = 0, change_cpi2011 = 0,
    change_icp2011 = 0, cpi_id = "synthetic-cpi", cpi_domain_var = "",
    cpi2011_SM21 = 1, cpi2017_SM21 = 1.2
  )
  ppp <- data.table::data.table(
    CountryName = "Synthetic A", code = "AAA", CoverageType = "National",
    ppp_2005_v1_v1 = 1, ppp_2011_v1_v1 = 1.1, ppp_2011_v1_v2 = 1.2,
    ppp_2011_v2_v1 = 1.3, ppp_2011_v2_v2 = 1.35,
    ppp_2017_v1_v1 = 1.4, ppp_2017_v1_v2 = 1.5,
    ppp_2021_v1_v1 = 1.6, ppp_2021_v1_v2 = 1.7,
    source_ppp_2011 = 1, source_ppp_2005 = 1, Time = "2011", datalevel = 2,
    ppp_domain = 1, ppp_domain_value = 1, ppp_domain_var = "",
    oldicp2005 = 1, oldicp2011 = 1.1, Seriesname = "Synthetic", note_may192020 = ""
  )
  pfw <- data.table::data.table(
    region = "SSA", code = "AAA", reg_pcn = "SSA", ctryname = "Synthetic A",
    year = 2010, surveyid_year = 2010L, timewp = 1, fieldwork = 2010,
    survname = "SYNA", link = "", altname = "", survey_time = "2010",
    wbint_link = 1, wbext_link = 1, alt_link = 0, pip_meta = 1,
    surv_title = "Synthetic only", surv_producer = "Test fixture",
    survey_coverage = "N", datatype = "I", use_imputed = 0,
    use_microdata = 1, use_bin = 0, use_groupdata = 0, rep_year = 2010,
    comparability = 1, comp_note = "", preferable = "", display_cp = 1,
    fieldwork_range = "", ref_year = 2010, newref = "", ref_year_des = 1,
    wf_baseprice = "", wf_baseprice_note = "", wf_baseprice_des = -9,
    wf_spatial_des = 0, wf_spatial_var = "", cpi_replication = -9,
    cpi_domain = 1, cpi_domain_var = "", wf_currency_des = 0,
    ppp_replication = -9, ppp_domain = 1, ppp_domain_var = "",
    wf_add_temp_des = -9, wf_add_temp_var = 0,
    wf_add_spatial_des = -9, wf_add_spatial_var = 0,
    tosplit = NA_real_, tosplit_var = "", inpovcal = 1,
    oth_welfare1_type = "", oth_welfare1_var = "",
    gdp_domain = 1, pce_domain = 1, pop_domain = 1, pfw_id = "synthetic-main"
  )
  raw <- list(cpi = cpi, ppp = ppp, pfw = pfw)
  for (measure in names(raw)) {
    data.table::setattr(raw[[measure]], "gh", list(
      gh_raw_sha = paste0("synthetic-", measure, "-v1"), branch = "fixture-only"
    ))
  }
  raw
}

upstream_acceptance_produce <- function(env = parent.frame()) {
  raw <- upstream_acceptance_aux_raw()
  seen <- character()
  testthat::local_mocked_bindings(
    load_from_gh = function(measure, branch = NULL, ...) {
      stopifnot(measure %in% names(raw), identical(branch, "fixture-only"))
      seen <<- c(seen, measure)
      data.table::copy(raw[[measure]])
    }, .package = "pipfun", .env = env
  )
  # Prerequisites are saved fixtures, NOT certified producer outputs.
  country <- data.table::data.table(country_code = "AAA", region_code = "SSA")
  fixtures <- list(country_list = pipaux:::pip_aux_save(
    country, id = "country_list", pk = "country_code", verbose = FALSE
  ))
  for (measure in c("pop", "gdp", "pce")) {
    dt <- data.table::data.table(country_code = "AAA", year = 2010L,
                                  reporting_level = "national")
    data.table::set(dt, j = paste0(measure, "_data_level"), value = "national")
    data.table::set(dt, j = measure,
                    value = switch(measure, pop = 1000, gdp = 3500, pce = 2400))
    fixtures[[measure]] <- pipaux:::pip_aux_save(
      dt, id = measure, pk = c("country_code", "year", "reporting_level"),
      verbose = FALSE
    )
  }
  pins <- list(
    cpi = pipaux:::aux_cpi_update(branch = "fixture-only", detail = FALSE, verbose = FALSE),
    ppp = pipaux:::aux_ppp_update(branch = "fixture-only", detail = FALSE, verbose = FALSE),
    pfw = pipaux:::aux_pfw_update(branch = "fixture-only", detail = FALSE, verbose = FALSE)
  )
  list(raw = raw, transport_calls = seen, producer_pins = pins,
       fixture_pins = fixtures,
       snapshot = pd_freeze_aux_snapshot(c("pfw", "cpi", "ppp", "pop", "gdp", "pce")))
}

upstream_acceptance_acquire <- function(env = parent.frame()) {
  id <- upstream_acceptance_identity()
  raw <- upstream_acceptance_raw()
  catalog <- data.table::data.table(
    Country = "AAA", Year = 2010L, Survey_acronym = "SYNA", Vermast = "01",
    Veralt = "01", Module = "GPWG", Collection = "GMD", FileName = id$file,
    Checksum = "synthetic-aaa-2010-syna-v1", Ext = "dta"
  )
  selection <- list(
    country_code = "AAA", surveyid_year = 2010L, survey_acronym = "SYNA",
    welfare_type = "income", module = "GPWG", FileName = id$file,
    Checksum = "synthetic-aaa-2010-syna-v1", Vermast = "01", Veralt = "01"
  )
  # Materialize through the same real storage read by the actual DLW loader.
  pin <- pipload::pip_write(raw, id = tolower(id$survey_id), alias = "dlw",
                             verbose = FALSE)
  downloads <- character()
  testthat::local_mocked_bindings(
    dlw_server_catalog = function() data.table::copy(catalog),
    dlw_get_gmd = function(filename, ...) {
      stopifnot(identical(filename, id$file))
      downloads <<- c(downloads, filename)
      pipload::pip_write(data.table::copy(raw), id = tolower(id$survey_id),
                         alias = "dlw", verbose = FALSE)
      invisible(TRUE)
    }, .package = "dlw", .env = env
  )
  result <- .acquire_and_validate_m2_one_survey(selection, verbose = FALSE)
  list(result = result, raw_pin = pin, raw = raw, catalog = catalog,
       downloads = downloads)
}

upstream_acceptance_execution <- function(aux, env = parent.frame()) {
  context <- pd_dependency_context()
  folders <- pipfun::get_pip_folders(verbose = FALSE)
  recode <- sync_recode_spec(verbose = FALSE)
  lease <- pd_lease_acquire(context, folders$dlw_metadata)
  withr::defer(pd_lease_release(lease), envir = env)
  id <- upstream_acceptance_identity()
  action <- data.table::data.table(
    stage = "clean", entity_id = id$survey_id, survey_id = id$survey_id,
    pip_id = NA_character_, action = "create",
    input_hash = pd_hash_object(aux$catalog),
    code_hash = pd_hash_object(pd_code_fingerprints()),
    expected_pip_ids = list(id$pip_id)
  )
  list(action = action, recode = recode, execution = list(
    context = context, lease = lease, manifest = pd_empty_manifest(context),
    manifest_identity = NULL, snapshot = list(
      context = context, fingerprints = pd_code_fingerprints(), aux = aux,
      catalogs = list(pip = stamp::st_catalog_query(alias = "pip"),
                      pip_meta = stamp::st_catalog_query(alias = "pip_meta"))
    )
  ))
}

upstream_acceptance_trace <- function(names, env = parent.frame()) {
  counts <- new.env(parent = emptyenv())
  for (name in names) {
    counts[[name]] <- 0L
    observer <- local({
      key <- name
      function() counts[[key]] <- counts[[key]] + 1L
    })
    option <- paste0("pipdata.upstream_call_observer.", name)
    withr::local_options(stats::setNames(list(observer), option),
                          .local_envir = env)
    tracer <- bquote(getOption(.(option))())
    trace(name, tracer = tracer, where = asNamespace("pipdata"), print = FALSE)
  }
  withr::defer({
    for (name in names) untrace(name, where = asNamespace("pipdata"))
  }, envir = env)
  counts
}

upstream_acceptance_trace_raw_reads <- function(env = parent.frame()) {
  reads <- new.env(parent = emptyenv())
  reads$calls <- list()
  # This expression executes inside the real loader's call frame. It observes
  # the requested immutable version without replacing the loader or storage.
  observer <- function(frame) {
    reads$calls[[length(reads$calls) + 1L]] <- list(
      id_name = get("id_name", envir = frame, inherits = FALSE),
      version = get("version", envir = frame, inherits = FALSE)
    )
  }
  withr::local_options(list(pipdata.upstream_raw_read_observer = observer),
                        .local_envir = env)
  tracer <- quote(getOption("pipdata.upstream_raw_read_observer")(environment()))
  trace("load_dlw_data", tracer = tracer, where = asNamespace("pipload"), print = FALSE)
  withr::defer(untrace("load_dlw_data", where = asNamespace("pipload")), envir = env)
  reads
}

upstream_phase1_preflight <- function(paths = character()) {
  testthat::skip_if(Sys.getenv("PIPDATA_UPSTREAM_PHASE1_CHILD") != "1",
                    "Requires the confined installed-package Phase 1 runner")
  root <- getOption("pipdata.upstream_runtime_root")
  resolved <- normalizePath(c(root, tempdir(), paths), winslash = "/",
                            mustWork = TRUE)
  windows <- .Platform$OS.type == "windows"
  stopifnot(is.character(root), length(root) == 1L, identical(root, resolved[1L]),
            if (windows) grepl("^E:/", root, ignore.case = TRUE) else
              identical(Sys.info()[["sysname"]], "Darwin") &&
                startsWith(root, "/Volumes/"),
            all(resolved == root | startsWith(resolved, paste0(root, "/"))))
  return(invisible(root))
}

upstream_phase1_packages <- function() {
  packages <- c("pipdata", "pipaux", "pipload", "pipfun", "stamp", "dlw", "wbpip")
  return(stats::setNames(lapply(packages, function(package) {
    list(path = normalizePath(getNamespaceInfo(asNamespace(package), "path"),
                              winslash = "/", mustWork = TRUE),
         version = as.character(utils::packageVersion(package)))
  }), packages))
}

upstream_phase1_aux <- function(second_acronym = "SYNBAD", second_cpi = 4) {
  # Normalized fixture rows; the real pipaux save supplies keys and receipts.
  # Both identities have otherwise usable inputs; a missing aux row must not
  # be able to hide a broken validation gate for the negative control.
  years <- c(2012L, 2013L)
  acronyms <- c("SYNPHASE", second_acronym)
  cpi <- data.table::data.table(
    country_code = "ZXA", year = years, survey_year = as.numeric(years),
    survey_acronym = acronyms, reporting_level = "national",
    cpi_data_level = "national", cpi_year = 2017L, cpi_value = c(4, second_cpi), ccf = 1
  )
  ppp <- data.table::data.table(
    country_code = "ZXA", reporting_level = "national", ppp_year = 2017,
    release_version = "v1", adaptation_version = "v1", ppp = 2,
    ppp_default = TRUE, ppp_default_by_year = TRUE
  )
  pfw <- data.table::data.table(
    country_code = "ZXA", surveyid_year = years, survey_year = as.numeric(years),
    survey_acronym = acronyms, welfare_type = "income", is_alt_welf = FALSE,
    survey_coverage = "national", use_imputed = FALSE, use_microdata = TRUE,
    use_bin = FALSE, use_groupdata = FALSE, reporting_year = years, inpovcal = 1,
    cpi_domain = 1, ppp_domain = 1, pop_domain = 1, gdp_domain = 1, pce_domain = 1
  )
  keys <- list(
    cpi = c("country_code", "year", "survey_acronym", "reporting_level", "cpi_year"),
    ppp = c("country_code", "reporting_level", "ppp_year", "release_version",
            "adaptation_version"),
    pfw = c("country_code", "surveyid_year", "welfare_type", "is_alt_welf"),
    country_list = "country_code"
  )
  objects <- list(cpi = cpi, ppp = ppp, pfw = pfw, country_list =
    data.table::data.table(country_code = "ZXA", region_code = "SSA"))
  for (measure in c("pop", "gdp", "pce")) {
    dt <- data.table::data.table(country_code = "ZXA", year = years,
                                 reporting_level = "national")
    data.table::set(dt, j = paste0(measure, "_data_level"), value = "national")
    data.table::set(dt, j = measure,
                    value = switch(measure, pop = 1000, gdp = 3500, pce = 2400))
    keys[[measure]] <- c("country_code", "year", "reporting_level")
    objects[[measure]] <- dt
  }
  return(lapply(stats::setNames(names(objects), names(objects)), function(measure) {
    pipaux:::pip_aux_save(objects[[measure]], id = measure, alias = "aux",
                         pk = keys[[measure]], verbose = FALSE)
  }))
}

upstream_phase1_dlw <- function(env = parent.frame(), welfare_scale = 1,
                                second_welfare_scale = NULL) {
  raw <- upstream_acceptance_raw()[1:2]
  raw[, `:=`(countrycode = "ZXA", year = 2012L, survname = "SYNPHASE",
             welfare = welfare_scale * c(5840, 23360),
             welfshprosperity = welfare_scale * c(5840, 23360),
             weight = c(1, 2))]
  second_acronym <- if (is.null(second_welfare_scale)) "SYNBAD" else "SYNPAIR"
  second <- data.table::copy(raw)
  second[, `:=`(survname = second_acronym, year = 2013L)]
  if (is.null(second_welfare_scale)) {
    second[, weight := NULL]
  } else {
    second[, `:=`(welfare = second_welfare_scale * c(5840, 23360),
                  welfshprosperity = second_welfare_scale * c(5840, 23360))]
  }
  ids <- c("ZXA_2012_SYNPHASE_V01_M_V01_A_GMD_GPWG",
           paste0("ZXA_2013_", second_acronym, "_V01_M_V01_A_GMD_GPWG"))
  catalog <- data.table::data.table(
    Country = "ZXA", Year = c(2012L, 2013L),
    Survey_acronym = c("SYNPHASE", second_acronym),
    Vermast = "01", Veralt = "01", Module = "GPWG", Collection = "GMD",
    FileName = paste0(ids, ".dta"),
    Checksum = c("phase1-good", if (is.null(second_welfare_scale))
      "phase1-no-weight" else "phase4-good"),
    Ext = "dta"
  )
  transport <- new.env(parent = emptyenv())
  transport$catalog <- if (is.null(second_welfare_scale)) catalog[1L] else catalog
  transport$raw <- list(raw, second)
  transport$pins <- list()
  transport$requests <- character()
  # The public acquisition API requires a local inventory, even at first use.
  empty <- catalog[0L]
  empty[, data_available := character()]
  pipload::pip_write(empty, id = "dlw_gmd_inv", alias = "dlw_inv", verbose = FALSE)
  testthat::local_mocked_bindings(
    dlw_server_catalog = function() data.table::copy(transport$catalog),
    dlw_get_gmd = function(filename, ...) {
      index <- match(filename, catalog$FileName)
      stopifnot(!is.na(index), filename %in% transport$catalog$FileName)
      transport$requests <- c(transport$requests, filename)
      transport$pins[[ids[[index]]]] <- pipload::pip_write(
        data.table::copy(transport$raw[[index]]),
        id = tolower(ids[[index]]), alias = "dlw", verbose = FALSE
      )
      return(invisible(TRUE))
    }, .package = "dlw", .env = env
  )
  return(list(ids = ids, catalog = catalog, transport = transport))
}

upstream_phase1_files <- function(root, exclude = character()) {
  files <- sort(as.character(fs::dir_ls(root, recurse = TRUE, all = TRUE,
                                         type = "file")))
  if (length(exclude)) {
    files <- files[!pd_normalize_path(files) %in% pd_normalize_path(exclude)]
  }
  return(data.frame(path = files, hash = unname(tools::md5sum(files)),
                    modified = file.mtime(files)))
}

upstream_phase1_products <- function(isolation, invalid_id) {
  # Ignore only the expected acquisition/validation files and committed
  # snapshots. Other files and catalog entries in these aliases still count.
  diagnostics <- list(
    dlw = paste0(tolower(invalid_id), ".qs2"),
    dlw_inv = "dlw_gmd_inv.qs2",
    dlw_meta = c("gmd_valid_inv.qs2", "validation_report.qs2")
  )
  product_aliases <- c("pip", "pip_meta", "pip_deflated", "pip_inv", "pip_master")
  aliases <- c(product_aliases, names(diagnostics))
  catalogs <- lapply(stats::setNames(aliases, aliases), stamp:::.st_catalog_read)
  exclude <- character()
  for (alias in names(diagnostics)) {
    config <- stamp::st_alias_get(alias)
    exclude <- c(exclude, file.path(config$stamp_path, "catalog.qs2"))
    for (artifact in diagnostics[[alias]]) {
      path <- file.path(config$root, artifact)
      versions <- stamp::st_versions(artifact, alias = alias)$version_id
      if (!length(versions)) next
      catalog <- catalogs[[alias]]
      keep <- pd_normalize_path(catalog$artifacts$path) != pd_normalize_path(path)
      diagnostic_ids <- catalog$artifacts$artifact_id[!keep]
      catalog$artifacts <- catalog$artifacts[keep, ]
      catalog$versions <- catalog$versions[
        !catalog$versions$artifact_id %in% diagnostic_ids, ]
      catalog$parents_index <- catalog$parents_index[
        !catalog$parents_index$child_artifact_id %in% diagnostic_ids, ]
      catalogs[[alias]] <- catalog
      version_dirs <- file.path(path, "versions", versions)
      snapshot_files <- c("artifact", "sidecar.json", "sidecar.qs2", "parents.json")
      exclude <- c(exclude, file.path(path, artifact),
                    file.path(path, paste0(artifact, ".lock")),
                   file.path(path, "stmeta",
                             paste0(artifact, ".stmeta.", c("json", "qs2"))),
                   unlist(lapply(snapshot_files, function(file) {
                     file.path(version_dirs, file)
                   })))
    }
  }
  return(list(files = upstream_phase1_files(isolation$block, exclude),
              catalog = catalogs))
}

upstream_phase1_adjust <- function(isolation, pip_id, survey_id, aux,
                                   include_mean = FALSE, release = isolation$release,
                                   test_release = NULL, prepare_only = FALSE) {
  context <- pd_dependency_context(
    release = isolation$release, identity = "TEST", main_dir = isolation$stores,
    namespace = isolation$scope
  )
  manifest <- pd_manifest_read(context, allow_absent = FALSE)
  clean <- pd_committed_output_receipt(manifest, "clean", survey_id, pip_id)
  metadata <- pd_committed_output_receipt(manifest, "metadata", pip_id, pip_id)
  pfw <- aux$pfw
  outputs <- list(clean = clean, metadata = metadata, pfw = pfw)
  root <- as.character(fs::path_real(stamp::st_alias_get("pip_deflated")$root))
  input_root <- if (is.null(test_release)) {
    as.character(fs::path_real(isolation$stores))
  } else {
    getOption("pipload.test_release_root")
  }
  withr::local_options(list(pipdata.engine_test_root = root,
                            pipdata.engine_test_input_root = input_root))
  node <- pd_engine_deflation_recipe(
    file.path(root, paste0(pip_id, ".rds")), clean, metadata, pfw,
    selections = "ppp_2017_01_01"
  )
  nodes <- list(node)
  if (include_mean) {
    mean_path <- file.path(root, paste0(pip_id, "-mean.rds"))
    # Supply both recipes, not a choice of which node needs to run.
    nodes <- c(list(pd_engine_mean_recipe(mean_path, node, "2017")), nodes)
  }
  recipes <- list(context = list(
    release = release, identity = "TEST", root = root
  ), nodes = nodes)
  if (!is.null(test_release)) recipes$test_release <- test_release
  if (prepare_only) return(recipes$nodes)
  result <- pipdata::pd_run_pipeline(recipes = recipes, verbose = FALSE)
  return(list(result = result, parents = node$parents, source_records = outputs))
}

upstream_phase1_reopen <- function(isolation, pip_id, versions, survey_id,
                                   adjustment) {
  request_file <- tempfile("reopen-request-", tmpdir = isolation$block)
  result_file <- tempfile("reopen-result-", tmpdir = isolation$block)
  script_file <- tempfile("reopen-", tmpdir = isolation$block, fileext = ".R")
  aliases <- stamp::st_alias_list()
  saveRDS(list(lib = .libPaths(), isolation = isolation, pip_id = pip_id,
                survey_id = survey_id, versions = versions, aliases = aliases,
                adjustment = adjustment,
               root = getOption("pipdata.upstream_runtime_root")),
          request_file)
  writeLines(c(
    "args <- commandArgs(trailingOnly = TRUE)",
    "request <- readRDS(args[[1L]])",
    ".libPaths(request$lib)",
    "options(pipdata.upstream_runtime_root = request$root)",
    "source(args[[3L]])",
    "saveRDS(upstream_phase1_reader(request), args[[2L]])"
  ), script_file)
  helper <- normalizePath(
    testthat::test_path("helper-one-survey-upstream-acceptance.R"),
    winslash = "/", mustWork = TRUE
  )
  output <- system2(file.path(R.home("bin"), "Rscript"),
                    shQuote(c("--vanilla", script_file, request_file, result_file,
                              helper)),
                    stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(output, "status")) || !file.exists(result_file)) {
    rlang::abort(paste(c("Fresh Phase 1 reader failed:", output), collapse = "\n"))
  }
  return(readRDS(result_file))
}

upstream_phase1_reader <- function(request) {
  upstream_phase1_preflight(c(request$isolation$block, request$aliases$root))
  packages <- upstream_phase1_packages()
  for (i in seq_len(nrow(request$aliases))) {
    stamp::st_init(request$aliases$root[[i]], alias = request$aliases$alias[[i]],
                   verbose = FALSE)
  }
  isolation <- request$isolation
  options(pipdata.dependency_manifest_path = isolation$manifest)
  # Read the retained input records as evidence only. Do not plan from them.
  context <- pipdata:::pd_dependency_context(
    release = isolation$release, identity = "TEST", main_dir = isolation$stores,
    namespace = isolation$scope
  )
  manifest <- pipdata:::pd_manifest_read(context, allow_absent = FALSE)
  versions <- request$versions
  products <- lapply(stats::setNames(names(versions), names(versions)), function(alias) {
    if (identical(alias, "pip_deflated")) {
      return(pipload::pip_read(request$adjustment$path, format = "rds",
        version = versions[[alias]], alias = alias, verbose = FALSE))
    }
    pipload::pip_read(request$pip_id, version = versions[[alias]], alias = alias,
                      verbose = FALSE)
  })
  input_root <- as.character(fs::path_real(isolation$stores))
  withr::local_options(list(stamp.execution_input_root = input_root))
  adjustment <- stamp::st_execution_info(request$adjustment$path,
    receipt_id = request$adjustment$receipt_id, alias = "pip_deflated")
  inputs <- manifest$inputs[manifest$inputs$entity_id %in%
                              c(request$survey_id, request$pip_id) &
                              manifest$inputs$name != "canonical", , drop = FALSE]
  resolved <- lapply(seq_len(nrow(inputs)), function(i) {
    name <- inputs$name[[i]]
    version <- inputs$version_id[[i]]
    if (name == "dlw") {
      return(pipload::pip_read(tolower(request$survey_id), alias = "dlw",
                               version = version, verbose = FALSE))
    }
    alias <- switch(name, clean_data = "pip", metadata = "pip_meta", "aux")
    id <- if (alias == "aux") sub("^aux_", "", name) else request$pip_id
    return(pipload::pip_read(id, version = version, alias = alias, verbose = FALSE))
  })
  inputs$resolved_hash <- vapply(resolved, stamp::st_hash_obj, character(1L))
  return(list(pid = Sys.getpid(), packages = packages, products = products,
              manifest_identity = attr(manifest, "manifest_identity"),
              records = manifest$records, inputs = inputs, adjustment = adjustment))
}
