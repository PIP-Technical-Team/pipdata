# Fixtures stay under the runner's explicitly selected TEST store. No auto helpers.
m2_run <- function(fixture, nodes, ...) {
  before <- list(options = options(), aliases = stamp::st_alias_list(),
                 stamp = stamp::st_opts(.get = TRUE))
  tryCatch(pd_run_pipeline(recipes = list(context = fixture$context, nodes = nodes),
                  verbose = FALSE, ...), error = function(error) {
    if (length(nodes) && startsWith(nodes[[1L]]$path, "bounded-")) {
      after <- options()
      changed <- union(names(before$options), names(after))
      changed <- changed[!vapply(changed, function(name)
        identical(before$options[[name]], after[[name]]), logical(1L))]
      messages <- vapply(Filter(function(x) inherits(x, "condition"), error$causes),
        conditionMessage, character(1L))
      saveRDS(list(messages = messages, changed_options = changed,
        aliases_unchanged = identical(before$aliases, stamp::st_alias_list()),
        stamp_unchanged = identical(before$stamp, stamp::st_opts(.get = TRUE)),
        feedback = error$feedback), file.path(Sys.getenv("PIPDATA_UPSTREAM_EVIDENCE_DIR"),
          paste0(tools::file_path_sans_ext(basename(nodes[[1L]]$path)), "-diagnostic.rds")))
    }
    stop(error)
  })
}

m2_bounded_state <- function() {
  run <- Sys.getenv("PDM2_RUN")
  stopifnot(nzchar(run))
  state <- readRDS(file.path(run, "evidence", "current-parents.rds"))
  stopifnot(!identical(state$parent_paths$clean, state$parent_paths$metadata))
  return(state)
}

m2_bounded_node <- function(path, data = NULL, metadata = NULL, pfw = NULL,
    selections = c("ppp_2005_01_01", "ppp_2011_02_02", "ppp_2017_01_02", "ppp_2021_01_02"),
    final_weight = c(10, 20, 30, 40), domains = c(cpi = "national", ppp = "national", pop = "national")) {
  state <- m2_bounded_state()
  path <- file.path(paste0("bounded-", basename(Sys.getenv("PIPDATA_UPSTREAM_EVIDENCE_DIR"))), path)
  root <- state$calculation_root
  catalog <- state$aux$snapshot$catalog
  original_pfw <- catalog$version_id[catalog$measure == "pfw"]
  clean <- state$clean_receipt
  meta <- state$metadata_receipt
  pfw_pin <- state$pfw_receipt
  save_parent <- function(value, suffix, alias) {
    source_pin <- if (suffix == "-clean") state$upstream_clean_receipt$version_id else
      if (suffix == "-pfw") original_pfw else state$upstream_metadata_receipt$version_id
    result <- pipload::pip_write(value,
      paste0(tools::file_path_sans_ext(path), suffix), alias = alias, verbose = FALSE,
      metadata = list(control_source = source_pin), semantic_schema = list(
        control_source = list(type = "character", shape = "scalar",
          required = TRUE, nullable = FALSE, allow_na = FALSE)))
    stopifnot(is.character(result$version_id), length(result$version_id) == 1L)
    result
  }
  if (!is.null(data)) clean <- save_parent(data, "-clean", "pip")
  if (!is.null(metadata)) meta <- save_parent(metadata, "-metadata", "pip_meta")
  if (!is.null(pfw)) pfw_pin <- save_parent(pfw, "-pfw", "aux")
  area <- if (identical(domains[["cpi"]], "area")) c("urban", "rural") else "national"
  ppp_area <- if (identical(domains[["ppp"]], "area")) c("urban", "rural") else "national"
  semantic <- list(
    source_pins = c(original_clean = state$upstream_clean_receipt$version_id,
      original_metadata = state$upstream_metadata_receipt$version_id, original_pfw = original_pfw,
      clean = clean$version_id, metadata = meta$version_id, pfw = pfw_pin$version_id),
    consumed_ppp_keys = as.character(unlist(lapply(selections, function(key) paste0(key, "_", ppp_area)))),
    consumed_cpi_keys = as.character(unlist(lapply(substr(selections, 5, 8), function(year) paste0(year, "_", area)))),
    domains = domains,
    population_keys = if (domains[["pop"]] == "area") c("2010_urban", "2010_rural") else "2010_national",
    final_weight_rule = if (domains[["pop"]] == "area") "exact-year-domain-share" else "unchanged",
    final_weight = as.double(final_weight))
  schema <- lapply(names(semantic), function(name) list(type = typeof(semantic[[name]]),
    shape = if (name == "final_weight_rule") "scalar" else "vector",
    required = TRUE, nullable = FALSE, allow_na = FALSE))
  names(schema) <- names(semantic)
  node <- list(path = path, parents = list(
    list(path = clean$path, version_id = clean$version_id),
    list(path = meta$path, version_id = meta$version_id),
    list(path = pfw_pin$path, version_id = pfw_pin$version_id)),
    calculation = function(path, parents) {
      clean <- pipload::pip_read(clean_path, format = "qs2", version = clean_pin,
                                alias = "pip", verbose = FALSE)
      metadata <- pipload::pip_read(metadata_path, format = "qs2", version = metadata_pin,
                                   alias = "pip_meta", verbose = FALSE)
      pfw <- pipload::pip_read(pfw_path, format = "qs2", version = pfw_pin,
                              alias = "aux", verbose = FALSE)
      pd_deflate_microdata(clean, metadata, pfw, selections)
    }, helpers = list(), constants = list(clean_path = clean$path, clean_pin = clean$version_id,
      metadata_path = meta$path, metadata_pin = meta$version_id,
      pfw_path = pfw_pin$path, pfw_pin = pfw_pin$version_id, selections = selections),
    semantic_schema = schema, semantic = semantic, format = "rds")
  return(list(root = root, alias = "pip_deflated", context = list(
    release = "20261103", identity = "TEST", root = root), node = node, state = state))
}

m2_bounded_read <- function(fixture, result, metadata = FALSE) {
  pipload::pip_read(result$path[[1L]], "rds", result$version_id[[1L]],
                    fixture$alias, FALSE, metadata_only = metadata)
}

test_that("bounded actual upstream parents produce exact saved numerical and semantic output", {
  f <- m2_bounded_node("bounded-primary.rds")
  result <- m2_run(f, list(f$node))
  expect_identical(result$status, "built")
  value <- m2_bounded_read(f, result)
  expect_identical(value$welfare, as.double(1:4))
  expect_identical(value$welfare_lcu, as.double(1:4))
  expect_identical(value$weight, c(10, 20, 30, 40))
  for (field in c("hhid", "pid", "area", "hsize")) {
    expect_identical(value[[field]], f$state$clean[[field]])
  }
  for (year in c(2005, 2011, 2017, 2021)) {
    factor <- c(`2005` = 1, `2011` = 20 / 27, `2017` = 5 / 9, `2021` = 50 / 119)[[as.character(year)]]
    expect_equal(value[[paste0("welfare_", year)]], (1:4) * factor)
  }
  metadata <- m2_bounded_read(f, result, TRUE)
  for (name in names(f$node$semantic)) {
    expect_identical(metadata[[name]], f$node$semantic[[name]])
  }
  expect_length(f$state$metadata$ppp, 9L)
  expect_length(metadata$consumed_ppp_keys, 4L)
  receipt <- stamp::st_execution_info(result$path, alias = f$alias,
                                      receipt_id = result$receipt_id)
  expect_identical(receipt$state, "success")
  expect_identical(receipt$version_id, result$version_id)
  expect_identical(receipt$receipt$request_id, result$request_id)
  expect_identical(m2_run(f, list(f$node))$status, "skipped")
  evidence <- list(result = result, payload = value, semantic = metadata,
    original_pins = f$node$semantic$source_pins,
    components = pd_engine_prepare(list(context = f$context, nodes = list(f$node)))$nodes[[1]]$request$components)
  saveRDS(evidence, file.path(Sys.getenv("PIPDATA_UPSTREAM_EVIDENCE_DIR"), "bounded-primary.rds"))
})

test_that("bounded saved population controls and older semantic pins remain exact", {
  state <- m2_bounded_state()
  pfw <- data.table::copy(state$aux$snapshot$objects$pfw)
  pfw$pop_domain <- 2
  meta <- state$metadata
  meta$pop <- c(`2010_urban` = 400, `2010_rural` = 600)
  domains <- c(cpi = "national", ppp = "national", pop = "area")
  f <- m2_bounded_node("bounded-population.rds", metadata = meta, pfw = pfw,
    domains = domains, final_weight = c(100, 200, 300, 400))
  first <- m2_run(f, list(f$node))
  expect_identical(first$status, "built")
  one <- m2_bounded_read(f, first)
  old_metadata <- m2_bounded_read(f, first, TRUE)
  expect_identical(one$weight, c(100, 200, 300, 400))
  expect_identical(old_metadata$final_weight, one$weight)
  meta$pop[["2010_urban"]] <- 800
  g <- m2_bounded_node("bounded-population.rds", metadata = meta, pfw = pfw,
    domains = domains, final_weight = c(200, 200, 600, 400))
  second <- m2_run(g, list(g$node))
  expect_identical(second$status, "built")
  two <- m2_bounded_read(g, second)
  expect_identical(two$weight, c(200, 200, 600, 400))
  expect_identical(two$weight[c(2, 4)], one$weight[c(2, 4)])
  for (field in c("welfare", "welfare_lcu", "welfare_2005", "welfare_2011", "welfare_2017", "welfare_2021", "hhid", "pid", "area")) {
    expect_identical(two[[field]], one[[field]])
  }
  expect_false(identical(first$request_id, second$request_id))
  expect_false(identical(first$version_id, second$version_id))
  expect_identical(m2_bounded_read(f, first, TRUE), old_metadata)
  new_metadata <- m2_bounded_read(g, second, TRUE)
  for (name in names(g$node$semantic)) expect_identical(new_metadata[[name]], g$node$semantic[[name]])
  saveRDS(list(first = first, second = second, primary = one, changed = two,
    first_metadata = old_metadata, second_metadata = new_metadata),
    file.path(Sys.getenv("PIPDATA_UPSTREAM_EVIDENCE_DIR"), "bounded-populations.rds"))
})

test_that("bounded saved dynamic year CPI controls and permuted rows use actual calculations", {
  state <- m2_bounded_state()
  meta <- state$metadata
  meta$cpi <- c(meta$cpi, `2025_national` = 2)
  meta$ppp <- c(meta$ppp, ppp_2025_03_04_national = 4)
  f <- m2_bounded_node("bounded-dynamic.rds", metadata = meta, selections = "ppp_2025_03_04")
  first <- m2_run(f, list(f$node))
  expect_identical(first$status, "built")
  value <- m2_bounded_read(f, first)
  expect_identical(value$welfare_2025, (1:4) / 8)
  expect_false(any(paste0("welfare_", c(2005, 2011, 2017, 2021)) %in% names(value)))
  meta$cpi[["2025_urban"]] <- 100
  domain <- m2_bounded_node("bounded-dynamic-unused-domain.rds", metadata = meta,
                            selections = "ppp_2025_03_04")
  unused_domain <- m2_bounded_read(domain, m2_run(domain, list(domain$node)))
  expect_identical(unused_domain$welfare_2025, value$welfare_2025)
  meta$cpi[["2025_urban"]] <- 500
  domain_changed <- m2_bounded_node("bounded-dynamic-unused-domain-changed.rds", metadata = meta,
                                    selections = "ppp_2025_03_04")
  unused_domain_changed <- m2_bounded_read(domain_changed,
    m2_run(domain_changed, list(domain_changed$node)))
  expect_identical(unused_domain_changed$welfare_2025, value$welfare_2025)
  meta$cpi[["2017_national"]] <- 900
  g <- m2_bounded_node("bounded-dynamic-unused.rds", metadata = meta, selections = "ppp_2025_03_04")
  unchanged <- m2_bounded_read(g, m2_run(g, list(g$node)))
  expect_identical(unchanged$welfare_2025, value$welfare_2025)
  meta$cpi[["2025_national"]] <- 4
  h <- m2_bounded_node("bounded-dynamic-consumed.rds", metadata = meta, selections = "ppp_2025_03_04")
  changed <- m2_bounded_read(h, m2_run(h, list(h$node)))
  expect_identical(changed$welfare_2025, value$welfare_2025 / 2)
  order <- c(3, 1, 4, 2)
  p <- m2_bounded_node("bounded-permuted.rds", data = state$clean[order],
                       final_weight = c(30, 10, 40, 20))
  permuted <- m2_bounded_read(p, m2_run(p, list(p$node)))
  expect_identical(permuted$hhid, c("h3", "h1", "h4", "h2"))
  expect_identical(permuted$pid, c("p3", "p1", "p4", "p2"))
  expect_identical(permuted$weight, c(30, 10, 40, 20))
  expect_identical(permuted$welfare_lcu, as.double(order))
  expect_equal(permuted$welfare_2021, order * 50 / 119)
})

test_that("bounded relevant component mutations change real stamp requests and unrelated edits do not", {
  f <- m2_bounded_node("bounded-mutations.rds")
  baseline <- m2_run(f, list(f$node))
  expect_identical(baseline$status, "built")
  baseline_value <- m2_bounded_read(f, baseline)
  verify_mutation <- function(result) {
    expect_identical(m2_bounded_read(f, result), baseline_value)
    receipt <- stamp::st_execution_info(result$path, alias = f$alias,
                                       receipt_id = result$receipt_id)
    expect_identical(receipt$state, "success")
    expect_identical(receipt$receipt$request_id, result$request_id)
    expect_identical(receipt$version_id, result$version_id)
    metadata <- m2_bounded_read(f, result, TRUE)
    for (field in names(f$node$semantic)) {
      expect_identical(metadata[[field]], f$node$semantic[[field]])
    }
  }
  changed_requests <- character()
  for (name in c("pd_deflate_microdata", "pd_deflation_frame", "pd_deflation_number",
                 "pd_deflation_select", "pd_deflation_domains", "pd_deflation_area", "pd_deflation_population")) {
    local({
      changed <- get(name, asNamespace("pipdata"))
      body(changed) <- substitute({ unused_marker <- 1L; BODY }, list(BODY = body(changed)))
      do.call(testthat::local_mocked_bindings, c(stats::setNames(list(changed), name),
        list(.package = "pipdata", .env = environment())))
      result <- m2_run(f, list(f$node))
      expect_identical(result$status, "built", info = name)
      expect_true(result$attempted)
      expect_false(identical(result$request_id, baseline$request_id), info = name)
      verify_mutation(result)
      changed_requests <<- c(changed_requests, result$request_id)
    })
  }
  local({
    testthat::local_mocked_bindings(.data_level_columns = c(.data_level_columns, list(unused = "unused")), .package = "pipdata")
    result <- m2_run(f, list(f$node))
    expect_identical(result$status, "built")
    expect_false(identical(result$request_id, baseline$request_id))
    verify_mutation(result)
    changed_requests <<- c(changed_requests, result$request_id)
  })
  local({
    changed <- wbpip::deflate_welfare_mean
    body(changed) <- substitute({ unused_marker <- 1L; BODY }, list(BODY = body(changed)))
    testthat::local_mocked_bindings(deflate_welfare_mean = changed, .package = "wbpip")
    result <- m2_run(f, list(f$node))
    expect_identical(result$status, "built")
    expect_false(identical(result$request_id, baseline$request_id))
    verify_mutation(result)
    changed_requests <<- c(changed_requests, result$request_id)
  })
  node <- f$node
  body(node$calculation) <- substitute({ unused_marker <- 1L; BODY }, list(BODY = body(node$calculation)))
  changed <- m2_run(f, list(node))
  expect_identical(changed$status, "built")
  expect_false(identical(changed$request_id, baseline$request_id))
  verify_mutation(changed)
  restored <- m2_run(f, list(f$node))
  testthat::local_mocked_bindings(get_data_status = function(...) NULL, .package = "pipdata")
  unrelated <- m2_run(f, list(f$node))
  expect_identical(unrelated$status, "skipped")
  expect_identical(unrelated$request_id, restored$request_id)
  expect_length(unique(changed_requests), 9L)
  saveRDS(list(baseline = baseline, mutations = changed_requests,
               calculation = changed, unrelated = unrelated),
    file.path(Sys.getenv("PIPDATA_UPSTREAM_EVIDENCE_DIR"), "bounded-mutations.rds"))
})

test_that("bounded invalid inputs add no successful output version", {
  state <- m2_bounded_state()
  cases <- list(
    function(x) { x$data <- x$data[0]; x },
    function(x) { x$data$welfare[[1]] <- -1; x },
    function(x) { x$data$welfare[[1]] <- Inf; x },
    function(x) { x$data$welfare[[1]] <- NA_real_; x },
    function(x) { x$data$weight[[1]] <- 0; x },
    function(x) { x$data$weight[[1]] <- -1; x },
    function(x) { x$data$weight[[1]] <- NaN; x },
    function(x) { x$data$year[[1]] <- 2011L; x },
    function(x) { x$metadata$surveyid_year <- 2011; x },
    function(x) { names(x$metadata)[names(x$metadata) == "cpi"] <- "cpi_backup"; x },
    function(x) { names(x$metadata)[names(x$metadata) == "ppp"] <- "ppp_backup"; x },
    function(x) { names(x$metadata)[names(x$metadata) == "pop"] <- "pop_backup"; x },
    function(x) { names(x$metadata)[names(x$metadata) == "surveyid_year"] <- "surveyid_year_backup"; x },
    function(x) { x$metadata$cpi[[1]] <- 0; x },
    function(x) { x$metadata$ppp[[1]] <- Inf; x },
    function(x) { x$metadata$cpi <- x$metadata$cpi[-1]; x },
    function(x) { names(x$metadata$cpi)[[2]] <- names(x$metadata$cpi)[[1]]; x },
    function(x) { x$metadata$pop[[1]] <- -1; x },
    function(x) { x$pfw$pop_domain <- 2; x$metadata$pop <- c(`2011_urban` = 400, `2011_rural` = 600); x },
    function(x) { x$pfw$pop_domain <- 2; x$metadata$pop <- c(`2010_urban` = 400); x },
    function(x) { x$pfw <- x$pfw[c(1, 1)]; x },
    function(x) { x$selections <- character(); x },
    function(x) { x$selections <- rep(x$selections[[1]], 2); x },
    function(x) {
      x$selections <- matrix(c("ppp_2005_01_01", "ppp_2005_02_02"), nrow = 1L)
      x$metadata$ppp <- c(x$metadata$ppp, ppp_2005_02_02_national = 2)
      x
    },
    function(x) {
      x$data <- as.data.frame(x$data)
      x$data$area <- structure(c(1L, 0L, 2L, 0L), levels = c("urban", "rural"), class = "factor")
      x$selections <- "ppp_2017_01_02"
      x$pfw$cpi_domain <- 2
      x$pfw$cpi_domain_var <- "urban"
      x$metadata$cpi <- c(`2017_urban` = 2, `2017_rural` = 4)
      x$domains <- c(cpi = "area", ppp = "national", pop = "national")
      x
    },
    function(x) { x$data <- list(welfare = 1); x },
    function(x) {
      x$data$welfare <- rep(1e-300, 4L)
      x$selections <- "ppp_2005_01_01"
      x$metadata$ppp <- c(ppp_2005_01_01_national = 1e100)
      x$metadata$cpi <- c(`2005_national` = 1e-100)
      x
    }
  )
  results <- vector("list", length(cases))
  for (i in seq_along(cases)) {
    inputs <- list(data = data.table::copy(state$clean), metadata = state$metadata,
      pfw = data.table::copy(state$aux$snapshot$objects$pfw),
      selections = c("ppp_2005_01_01", "ppp_2011_02_02", "ppp_2017_01_02", "ppp_2021_01_02"))
    inputs <- cases[[i]](inputs)
    path <- paste0("bounded-invalid-", i, ".rds")
    f <- do.call(m2_bounded_node, c(list(path = path), inputs))
    before <- stamp::st_versions(f$node$path, alias = f$alias)
    result <- m2_run(f, list(f$node))
    after <- stamp::st_versions(f$node$path, alias = f$alias)
    expect_true(result$status %in% c("failed", "blocked"), info = path)
    expect_identical(after, before, info = path)
    expect_equal(nrow(after), 0L, info = path)
    results[[i]] <- result
  }
  saveRDS(results, file.path(Sys.getenv("PIPDATA_UPSTREAM_EVIDENCE_DIR"), "bounded-invalid-no-save.rds"))
})

m2_fixture <- function() {
  mac <- identical(Sys.info()[["sysname"]], "Darwin")
  if (mac) {
    run <- Sys.getenv("PDM2_RUN")
    stopifnot(nzchar(run), fs::is_absolute_path(run), dir.exists(run))
    base <- file.path(normalizePath(run), "phase2")
  } else {
    base <- file.path(Sys.getenv("PIP_ROOT_DIR"), "..", "phase2")
    base <- normalizePath(base, winslash = "/", mustWork = FALSE)
    stopifnot(grepl("^E:/", base, ignore.case = TRUE))
  }
  dir.create(base, recursive = TRUE, showWarnings = FALSE)
  root <- tempfile("authority-", tmpdir = base)
  stopifnot(dir.create(root))
  root <- normalizePath(root, winslash = "/")
  if (mac) {
    withr::local_options(list(pipdata.engine_test_root = root),
                         .local_envir = parent.frame())
  }
  alias <- paste0("authority-", Sys.getpid(), "-", basename(root))
  stamp::st_init(root, alias = alias, verbose = FALSE)
  stamp::st_opts(versioning = "content", retain_versions = Inf,
    meta_format = "both", warn_missing_pk_on_load = FALSE,
    require_pk_on_load = FALSE)
  list(root = root, alias = alias, context = list(
    release = "m2-fixture", identity = "TEST", root = root))
}

m2_node <- function(path = "a.rds", value = 1L, parents = list()) {
  list(path = path, parents = parents,
    calculation = function(path, parents) list(x = value), helpers = list(),
    constants = list(value = value), semantic_schema = NULL,
    semantic = list(), format = tools::file_ext(path))
}

m2_read_node <- function(fixture) {
  input <- m2_run(fixture, list(m2_node("input.rds")))
  node <- m2_node(parents = list(list(path = input$path[[1L]],
                                     version_id = input$version_id[[1L]])))
  node$calculation <- function(path, parents) list(x = pipload::pip_read(
    parents[[1L]]$path, format = "rds", version = parents[[1L]]$version_id))
  node
}

m2_mock_read <- function(fn) {
  formals(fn) <- formals(pipload::pip_read)
  fn
}

test_that("Mac TEST builds only at the exact configured initialized root", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Darwin"))
  f <- m2_fixture()
  result <- m2_run(f, list(m2_node()))
  expect_identical(result$status, "built")
  expect_identical(pipload::pip_read(result$path, "rds", result$version_id,
                                    f$alias, FALSE), 1L)
})

test_that("Mac TEST rejects missing, inexact or uninitialized approval", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Darwin"))
  f <- m2_fixture()
  sibling <- paste0(f$root, "-sibling")
  expect_true(dir.create(sibling))
  area <- dirname(f$root)
  before <- fs::dir_ls(area, all = TRUE, recurse = TRUE)
  files_before <- length(fs::dir_ls(area, all = TRUE, recurse = TRUE, type = "file"))
  for (allowed in list(NULL, ".", paste0(f$root, "/."), sibling)) {
    options(pipdata.engine_test_root = allowed)
    expect_error(m2_run(f, list(m2_node())), "pipdata\\.engine_test_root",
                 class = "pipdata_engine_recipe_error")
  }
  options(pipdata.engine_test_root = sibling)
  other <- f
  other$context$root <- sibling
  expect_error(m2_run(other, list(m2_node())), "initialized in stamp",
               class = "pipdata_engine_recipe_error")
  options(pipdata.engine_test_root = f$root)
  other <- f
  other$context$identity <- "PROD"
  expect_error(m2_run(other, list(m2_node())), "Invalid explicit TEST",
               class = "pipdata_engine_recipe_error")
  expect_identical(fs::dir_ls(area, all = TRUE, recurse = TRUE), before)
  expect_length(fs::dir_ls(area, all = TRUE, recurse = TRUE, type = "file"),
                files_before)
})

test_that("Mac TEST rejects outside paths, sibling prefixes and escaping links", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Darwin"))
  f <- m2_fixture()
  sibling <- paste0(f$root, "-sibling")
  expect_true(dir.create(sibling))
  link <- file.path(f$root, ".pipdata-engine-state")
  area <- dirname(f$root)
  before <- fs::dir_ls(area, all = TRUE, recurse = TRUE)
  files_before <- length(fs::dir_ls(area, all = TRUE, recurse = TRUE, type = "file"))
  expect_error(m2_run(f, list(m2_node(file.path(sibling, "a.rds")))), "escapes")
  mismatched_case <- file.path(dirname(f$root), toupper(basename(f$root)), "a.rds")
  expect_error(m2_run(f, list(m2_node(mismatched_case))), "escapes")
  node <- m2_node(parents = list(list(path = "../a.rds", version_id = "an-exact-pin")))
  expect_error(m2_run(f, list(node)), "escapes")
  broken <- file.path(f$root, "broken")
  expect_true(file.symlink(file.path(sibling, "absent"), broken))
  expect_error(m2_run(f, list(m2_node("broken/a.rds"))), "escapes")
  expect_true(file.symlink(sibling, link))
  expect_error(m2_run(f, list(m2_node())), "escapes")
  after <- fs::dir_ls(area, all = TRUE, recurse = TRUE)
  expect_identical(after[!after %in% c(broken, link)], before)
  expect_length(fs::dir_ls(area, all = TRUE, recurse = TRUE, type = "file"),
                files_before)
  expect_false(any(file.exists(file.path(c(f$root, sibling, area), "a.rds"))))
})

test_that("Mac TEST can admit a sibling exact input without widening outputs", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Darwin"))
  output <- m2_fixture()
  input <- m2_fixture()
  withr::local_options(list(pipdata.engine_test_root = output$root,
                            pipdata.engine_test_input_root = NULL))
  # Preparation must not consult the catalog. Stamp checks the pin at execution.
  node <- m2_node(parents = list(list(path = file.path(input$root, "input.rds"),
                                     version_id = "exact-synthetic-id")))
  request <- list(context = output$context, nodes = list(node))
  expect_error(pd_engine_prepare(request), "escapes")

  options(pipdata.engine_test_input_root = dirname(output$root))
  prepared <- pd_engine_prepare(request)
  expect_identical(prepared$nodes[[1L]]$request$parents, node$parents)
  expect_identical(prepared$context$canonical_root, output$root)
  malformed <- request
  malformed$nodes[[1L]]$parents[[1L]]["version_id"] <- list(NULL)
  expect_error(pd_engine_prepare(malformed), "exact")
  misplaced <- request
  misplaced$nodes[[1L]]$path <- file.path(input$root, "output.rds")
  expect_error(pd_engine_prepare(misplaced), "escapes")
  expect_false(file.exists(misplaced$nodes[[1L]]$path))
  options(pipdata.engine_test_input_root = input$root)
  expect_error(pd_engine_prepare(request), "canonical ancestor")
  options(pipdata.engine_test_input_root = output$root)
  expect_error(pd_engine_prepare(request), "canonical ancestor")
})

test_that("Mac TEST rejects output names that differ only by case before writes", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Darwin"))
  f <- m2_fixture()
  area <- dirname(f$root)
  before <- fs::dir_ls(area, all = TRUE, recurse = TRUE)
  files_before <- length(fs::dir_ls(area, all = TRUE, recurse = TRUE, type = "file"))
  nodes <- list(m2_node("result.rds", 1L), m2_node("Result.rds", 2L))
  error <- tryCatch(m2_run(f, nodes), error = identity)
  expect_s3_class(error, "pipdata_engine_recipe_error")
  if (inherits(error, "error")) expect_match(conditionMessage(error), "differ only by case")
  expect_identical(fs::dir_ls(area, all = TRUE, recurse = TRUE), before)
  expect_length(fs::dir_ls(area, all = TRUE, recurse = TRUE, type = "file"),
                files_before)
  expect_false(any(file.exists(file.path(f$root, c("result.rds", "Result.rds")))))
})

test_that("Mac TEST restores the Stamp input root before reporting an error", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Darwin"))
  fixture <- m2_fixture()
  prior <- "prior-input-scope"
  prior_alias <- "prior-output-alias"
  root <- dirname(fixture$root)
  withr::local_options(list(pipdata.engine_test_input_root = root,
                            stamp.execution_input_root = prior,
                            stamp.execution_output_alias = prior_alias))
  observed <- character()
  testthat::local_mocked_bindings(
    st_plan_rebuild = function(targets, include_targets, requests) {
      observed <<- c(observed, getOption("stamp.execution_input_root"),
                     getOption("stamp.execution_output_alias"))
      stop("synthetic planning error")
    }, .package = "stamp"
  )
  expect_error(withCallingHandlers(
    m2_run(fixture, list(m2_node())),
    error = function(e) {
      observed <<- c(observed, getOption("stamp.execution_input_root"),
                     getOption("stamp.execution_output_alias"))
    }
  ), "synthetic planning error")
  expect_identical(observed, c(root, fixture$alias, prior, prior_alias))
  expect_identical(getOption("stamp.execution_input_root"), prior)
  expect_identical(getOption("stamp.execution_output_alias"), prior_alias)
})

test_that("Mac TEST scoped reads keep the owner and requested older pin", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Darwin"))
  output <- m2_fixture()
  input <- m2_fixture()
  old <- m2_run(input, list(m2_node("input.rds", 3L)))
  newer <- m2_run(input, list(m2_node("input.rds", 9L)))
  expect_identical(newer$status, "built")
  expect_false(identical(old$version_id, newer$version_id))
  withr::local_options(list(pipdata.engine_test_root = output$root,
                            pipdata.engine_test_input_root = dirname(output$root)))
  node <- m2_node(parents = list(list(path = old$path, version_id = old$version_id)))
  node$calculation <- function(path, parents) list(x = pipload::pip_read(
    parents[[1L]]$path, format = "rds", version = parents[[1L]]$version_id))
  built <- m2_run(output, list(node))
  expect_identical(built$status, "built")
  expect_identical(pipload::pip_read(built$path, "rds", built$version_id,
                                    output$alias, FALSE), 3L)
  node$path <- "wrong-owner.rds"
  node$constants <- list(wrong_alias = output$alias)
  node$calculation <- function(path, parents) list(x = pipload::pip_read(
    parents[[1L]]$path, format = "rds", version = parents[[1L]]$version_id,
    alias = wrong_alias))
  rejected <- m2_run(output, list(node))
  expect_identical(rejected$status, "failed")
  expect_match(rejected$message, "differs from the verified owner")
  expect_length(stamp::st_versions(rejected$path, alias = output$alias)$version_id, 0L)
})

test_that("M2 empty route and incompatible controls never invoke legacy work", {
  f <- m2_fixture()
  testthat::local_mocked_bindings(
    pd_prepare_execution_locked = function(...) stop("legacy selector"),
    pd_snapshot_facts = function(...) stop("legacy facts"),
    pd_dependency_plan = function(...) stop("legacy plan"),
    .package = "pipdata")
  empty <- m2_run(f, list())
  expect_s3_class(empty, "data.table")
  expect_identical(nrow(empty), 0L)
  expect_identical(names(empty), c("release_id", "path", "preview_decision",
    "status", "reason", "version_id", "request_id", "receipt_id", "outcome_id",
    "failure_class", "governing_failure_id", "message", "attempted"))
  before <- list.files(f$root, all.files = TRUE, recursive = TRUE)
  expect_error(m2_run(f, list(m2_node()), force = TRUE), "incremental")
  expect_error(m2_run(f, list(m2_node()), inv = data.frame()), "legacy")
  expect_identical(list.files(f$root, all.files = TRUE, recursive = TRUE), before)
})

test_that("M2 copies declared lexical proof and rejects undeclared or dynamic code", {
  f <- m2_fixture()
  node <- m2_node()
  helper <- function(x) x + offset
  node$calculation <- function(path, parents) list(x = helper(value))
  node$helpers <- list(helper = helper)
  node$constants$offset <- 2L
  first <- m2_run(f, list(node))
  expect_identical(first$status, "built")
  expect_identical(pipload::pip_read(first$path, "rds", first$version_id,
    f$alias, verbose = FALSE), 3L)
  node$constants$offset <- 3L
  expect_identical(m2_run(f, list(node))$status, "built")
  for (primitive in list(sum, max)) {
    node$helpers$helper <- primitive
    expect_error(m2_run(f, list(node)), "ordinary|primitive")
  }
  node <- m2_node()
  node$calculation <- function(path, parents) list(x = undeclared)
  expect_error(m2_run(f, list(node)), "undeclared")
  node$calculation <- function(path, parents) list(x = get("value"))
  expect_error(m2_run(f, list(node)), "Unsupported|dynamic")
  node$calculation <- function(path, parents) { value <<- 8L; list(x = value) }
  expect_error(m2_run(f, list(node)), "Unsupported|assignment")
  node <- m2_node(value = NA_integer_)
  expect_error(m2_run(f, list(node)), "missing|immutable")
})

test_that("M2 real first-build chain and retained-output cutoff belong to stamp", {
  f <- m2_fixture()
  a <- m2_node()
  b <- m2_node("b.rds", 9L, list(list(path = "a.rds", version_id = NULL)))
  b$calculation <- function(path, parents) {
    ignored <- pipload::pip_read(parents[[1L]]$path, format = "rds",
      version = parents[[1L]]$version_id, verbose = FALSE)
    list(x = value)
  }
  c <- m2_node("c.rds", 10L, list(list(path = "b.rds", version_id = NULL)))
  testthat::local_mocked_bindings(
    pd_dependency_plan = function(...) stop("shadow authority"),
    pd_snapshot_facts = function(...) stop("shadow facts"),
    pd_manifest_read = function(...) stop("shadow manifest"),
    .package = "pipdata")
  first <- m2_run(f, list(a, b, c))
  expect_identical(first$status, rep("built", 3L))
  expect_true(all(first$attempted))
  expect_equal(length(unique(first$path)), 3L)
  old <- pipload::pip_read(first$path[[2L]], "rds", first$version_id[[2L]],
    f$alias, FALSE, metadata_only = TRUE)
  repeated <- m2_run(f, list(a, b, c))
  expect_identical(repeated$status, rep("skipped", 3L))
  expect_false(any(repeated$attempted))
  expect_identical(repeated$receipt_id, first$receipt_id)
  a$constants$value <- 2L
  second <- m2_run(f, list(a, b, c))
  expect_identical(second$status, c("built", "unchanged", "skipped"))
  expect_identical(second$attempted, c(TRUE, TRUE, FALSE))
  expect_identical(second$version_id[[2L]], first$version_id[[2L]])
  expect_false(identical(second$receipt_id[[2L]], first$receipt_id[[2L]]))
  expect_identical(pipload::pip_read(first$path[[2L]], "rds", first$version_id[[2L]],
    f$alias, FALSE, metadata_only = TRUE), old)
})

test_that("M2 deterministic failure feedback preserves governing ID across blocks", {
  f <- m2_fixture()
  a <- m2_node()
  a$calculation <- function(path, parents) {
    rlang::abort("fixture failure", class = "stamp_deterministic_failure")
  }
  b <- m2_node("b.rds", parents = list(list(path = "a.rds", version_id = NULL)))
  first <- m2_run(f, list(a, b))
  expect_identical(first$status, c("failed", "blocked"))
  expect_identical(first$attempted, c(TRUE, FALSE))
  expect_identical(first$failure_class[[1L]], "deterministic")
  governing <- first$governing_failure_id[[1L]]
  expect_identical(governing, first$outcome_id[[1L]])
  for (i in 1:2) {
    blocked <- m2_run(f, list(a, b))
    expect_identical(blocked$status, c("blocked", "blocked"))
    expect_false(any(blocked$attempted))
    expect_identical(blocked$governing_failure_id[[1L]], governing)
  }
  a$calculation <- function(path, parents) list(x = value)
  expect_identical(m2_run(f, list(a, b))$status, c("blocked", "blocked"))
  a$review <- list(outcome_id = governing)
  expect_identical(m2_run(f, list(a, b))$status, c("built", "built"))
})

test_that("M2 explicit formats preserve NULL values and reject unsupported declarations", {
  for (format in c("rds", "qs2", "fst")) {
    f <- m2_fixture()
    node <- m2_node(paste0("a.", format), data.frame(id = 1:2))
    built <- m2_run(f, list(node))
    expect_identical(built$status, "built")
    expect_equal(as.data.frame(pipload::pip_read(built$path, format,
      built$version_id, f$alias, FALSE)), data.frame(id = 1:2))
    node$calculation <- function(path, parents) list(x = NULL)
    if (format == "fst") {
      expect_error(m2_run(f, list(node)), class = "pipdata_engine_integrity_error")
    } else {
      null <- m2_run(f, list(node))
      expect_identical(null$status, "built")
      expect_null(pipload::pip_read(null$path, format, null$version_id, f$alias, FALSE))
    }
  }
  f <- m2_fixture()
  node <- m2_node()
  node$format <- "RDS"
  expect_error(m2_run(f, list(node)), "format")
  node <- m2_node()
  node$parents <- list(list(path = "parent.rds", version_id = "latest"))
  expect_error(m2_run(f, list(node)), "exact")
})

test_that("M2 audit edits do not invalidate and diamond selects every supplied root", {
  f <- m2_fixture()
  a <- m2_node()
  z <- m2_node("z.rds")
  b <- m2_node("b.rds", parents = list(list(path = "a.rds", version_id = NULL),
                                      list(path = "z.rds", version_id = NULL)))
  c <- m2_node("c.rds", parents = list(list(path = "a.rds", version_id = NULL),
                                      list(path = "b.rds", version_id = NULL)))
  nodes <- list(c, b, z, a)
  first <- m2_run(f, nodes)
  expect_identical(nrow(first), 4L)
  expect_setequal(basename(first$path), c("a.rds", "b.rds", "c.rds", "z.rds"))
  expect_true(all(first$status == "built"))
  nodes[[4L]]$audit <- list(source = "description-only")
  second <- m2_run(f, nodes)
  expect_true(all(second$status == "skipped"))
  expect_identical(first$receipt_id, second$receipt_id)
  a$parents <- list(list(path = "c.rds", version_id = NULL))
  expect_error(m2_run(f, list(a, b, c, z)), "[Cc]ycl")
})

test_that("M2 typed semantic values change versions without losing NA distinctions", {
  f <- m2_fixture()
  node <- m2_node()
  node$semantic_schema <- list(unit = list(type = "integer", shape = "scalar",
    required = TRUE, nullable = TRUE, allow_na = TRUE))
  node$semantic <- list(unit = NA_integer_)
  first <- m2_run(f, list(node))
  expect_identical(first$status, "built")
  node$semantic$unit <- 1L
  second <- m2_run(f, list(node))
  expect_identical(second$status, "built")
  expect_false(identical(second$version_id, first$version_id))
  expect_identical(pipload::pip_read(first$path, "rds", first$version_id,
    f$alias, FALSE), 1L)
})

test_that("M2 unknown errors block and external failures retry only on next call", {
  for (kind in c("unknown", "external")) {
    f <- m2_fixture()
    node <- m2_node()
    node$calculation <- if (kind == "external") {
      function(path, parents) rlang::abort("transient", class = "stamp_external_failure")
    } else function(path, parents) stop("unknown actual failure")
    independent <- m2_node("z.rds")
    first <- m2_run(f, list(node, independent))
    expect_identical(first$status, c("failed", "built"))
    expect_identical(first$failure_class[[1L]], kind)
    expect_true(all(first$attempted))
    second <- m2_run(f, list(node, independent))
    expect_identical(second$status[[1L]], if (kind == "external") "failed" else "blocked")
    expect_identical(second$attempted[[1L]], kind == "external")
  }
})

test_that("M2 lease scope excludes proof and legacy no-recipes route is preserved", {
  f <- m2_fixture()
  recipes <- list(context = f$context, nodes = list(m2_node()))
  first <- pd_engine_prepare(recipes)
  recipes$nodes[[1L]]$constants$value <- 2L
  second <- pd_engine_prepare(recipes)
  expect_identical(first$context$scope_id, second$context$scope_id)
  expect_false(identical(first$context$proof_digest, second$context$proof_digest))
  lease <- pd_lease_acquire(first$context,
    root = file.path(f$root, ".pipdata-engine-state"))
  withr::defer(pd_lease_release(lease))
  expect_error(pd_run_pipeline(recipes = recipes), class = "pipdata_manifest_lease_held")
  testthat::local_mocked_bindings(
    pd_validate_pipeline_arguments = function(...) stop("entered legacy route"),
    .package = "pipdata")
  expect_error(pd_run_pipeline(recipes = NULL), "entered legacy route")
})

test_that("M2 mutation followed by classified failure still latches postguard", {
  f <- m2_fixture()
  old <- options()
  withr::defer(options(old))
  withr::defer(options(pipdata.engine_fault = NULL))
  node <- m2_read_node(f)
  testthat::local_mocked_bindings(pip_read = m2_mock_read(function(...) {
    options(pipdata.engine_fault = TRUE)
    rlang::abort("original calculation", class = "stamp_deterministic_failure")
  }), .package = "pipload")
  error <- tryCatch(m2_run(f, list(node, m2_node("z.rds"))), error = identity)
  expect_s3_class(error, "pipdata_engine_integrity_error")
  expect_identical(error$feedback$attempted, c(TRUE, FALSE))
  expect_true(any(vapply(error$causes, function(cnd)
    inherits(cnd, "stamp_deterministic_failure"), logical(1L))))
  expect_false(any(error$feedback$status %in% c("built", "unchanged")))
})

test_that("M2 lost lease retains feedback and secondary release failure", {
  f <- m2_fixture()
  node <- m2_read_node(f)
  context <- pd_engine_prepare(list(context = f$context, nodes = list(node)))$context
  owner <- file.path(f$root, ".pipdata-engine-state", "dependency-manifest",
                     context$scope_id, "writer.lease", "owner.rds")
  original <- NULL
  testthat::local_mocked_bindings(pip_read = m2_mock_read(function(...) {
    original <<- readRDS(owner)
    changed <- original
    changed$token <- "another-owner"
    saveRDS(changed, owner)
    1L
  }), .package = "pipload")
  withr::defer({
    if (!is.null(original)) {
      saveRDS(original, owner)
      pd_lease_release(original)
    }
  })
  error <- tryCatch(m2_run(f, list(node, m2_node("z.rds"))), error = identity)
  expect_s3_class(error, "pipdata_engine_integrity_error")
  expect_identical(error$feedback$attempted, c(TRUE, FALSE))
  expect_true(sum(vapply(error$causes, function(cnd)
    inherits(cnd, "pipdata_manifest_lease_lost"), logical(1L))) >= 2L)
  expect_identical(readRDS(owner)$token, "another-owner")
})

test_that("M2 cancellation remains cancellation after cleanup fails", {
  f <- m2_fixture()
  node <- m2_read_node(f)
  cancelled <- structure(list(message = "cancel fixture", call = NULL,
    marker = "original-cancel"), class = c("interrupt", "condition"))
  cleanup_error <- simpleError("release fixture")
  testthat::local_mocked_bindings(pip_read = m2_mock_read(function(...) {
    signalCondition(cancelled)
  }), .package = "pipload")
  release <- pd_lease_release
  testthat::local_mocked_bindings(pd_lease_release = function(lease) {
    release(lease)
    stop(cleanup_error)
  }, .package = "pipdata")
  error <- tryCatch(m2_run(f, list(node)), interrupt = identity)
  expect_s3_class(error, "interrupt")
  expect_identical(error$marker, "original-cancel")
  expect_true(error$feedback$attempted[[1L]])
  expect_true(any(vapply(error$secondary, identical, logical(1L), cleanup_error)))
  expect_false(length(list.files(f$root, pattern = "owner.rds", recursive = TRUE,
                                 all.files = TRUE)) > 0L)
})

test_that("M2 deterministic review resumes in a fresh process using public feedback", {
  f <- m2_fixture()
  mac <- identical(Sys.info()[["sysname"]], "Darwin")
  node <- m2_node()
  node$calculation <- function(path, parents) {
    rlang::abort("restart fixture", class = "stamp_deterministic_failure")
  }
  failed <- m2_run(f, list(node))
  for (i in 1:2) expect_identical(m2_run(f, list(node))$status, "blocked")
  environment(node$calculation) <- baseenv()
  input <- file.path(f$root, "restart-input.rds")
  output <- file.path(f$root, "restart-output.rds")
  script <- file.path(f$root, "restart.R")
  source <- getNamespaceInfo(asNamespace("pipdata"), "path")
  saveRDS(list(root = f$root, governing = failed$governing_failure_id[[1L]],
               recipes = list(context = f$context, nodes = list(node)),
               source = source, libraries = .libPaths(), output = output), input)
  mac_options <- if (mac) {
    "options(pipdata.engine_test_root = input$root)"
  } else character()
  writeLines(c(
    "args <- commandArgs(trailingOnly = TRUE)",
    "input <- readRDS(args[[1L]])",
    "options(pipfun.log.auto = FALSE, pipfun.main_dir = Sys.getenv('PIP_ROOT_DIR'),",
    "  pipdata.dependency_manifest_path = file.path(Sys.getenv('PIP_ROOT_DIR'), 'manifest'))",
    ".libPaths(input$libraries, include.site = FALSE)",
    "if (file.exists(file.path(input$source, 'Meta', 'package.rds'))) {",
    "  library(pipdata)",
    "} else {",
    "  pkgload::load_all(input$source, helpers = FALSE, quiet = TRUE)",
    "}",
    mac_options,
    "stamp::st_init(input$root, alias = 'restart', verbose = FALSE)",
    "stamp::st_opts(versioning = 'content', retain_versions = Inf, meta_format = 'both')",
    "options(warn = 2)",
    "blocked <- pipdata::pd_run_pipeline(recipes = input$recipes, verbose = FALSE)",
    "stopifnot(identical(blocked$status, 'blocked'), !blocked$attempted,",
    " identical(blocked$governing_failure_id, input$governing))",
    "input$recipes$nodes[[1L]]$calculation <- function(path, parents) list(x = value)",
    "input$recipes$nodes[[1L]]$review <- list(outcome_id = blocked$governing_failure_id[[1L]])",
    "result <- pipdata::pd_run_pipeline(recipes = input$recipes, verbose = FALSE)",
    "saveRDS(result, input$output)"), script)
  executable <- file.path(R.home("bin"), if (mac) "Rscript" else "Rscript.exe")
  status <- system2(executable,
    c("--vanilla", shQuote(script), shQuote(input)),
    stdout = file.path(f$root, "restart.stdout.log"),
    stderr = file.path(f$root, "restart.stderr.log"), timeout = 120)
  expect_identical(status, 0L)
  result <- readRDS(output)
  expect_identical(result$status, "built")
  expect_true(result$attempted)
  info <- stamp::st_execution_info(result$path, result$receipt_id, f$alias)
  expect_identical(info$state, "success")
})

test_that("M2 missing parent, returned NULL and omitted x have distinct facts", {
  f <- m2_fixture()
  child <- m2_node("child.rds", parents = list(list(path = "absent.rds", version_id = "exact-missing")))
  missing <- m2_run(f, list(child))
  expect_identical(missing$status, "blocked")
  expect_false(missing$attempted)
  expect_true(is.na(missing$version_id))
  omitted <- m2_node()
  omitted$calculation <- function(path, parents) list(metadata = list())
  failed <- m2_run(f, list(omitted))
  expect_identical(failed$status, "failed")
  expect_true(failed$attempted)
  expect_identical(failed$failure_class, "unknown")
})

test_that("M2 exact receipt removal never falls back to an earlier success", {
  f <- m2_fixture()
  node <- m2_node()
  earlier <- m2_run(f, list(node))
  node$constants$unused <- 1L
  first <- m2_run(f, list(node))
  expect_identical(first$status, "built")
  expect_false(identical(first$receipt_id, earlier$receipt_id))
  receipt <- file.path(first$path, "executions", first$receipt_id, "receipt.json")
  expect_true(file.exists(receipt))
  expect_true(startsWith(tolower(normalizePath(receipt, winslash = "/")),
                         paste0(tolower(f$root), "/")))
  # Only this captured public-created receipt is changed; keep evidence backup.
  backup <- file.path(f$root, "captured-receipt.json")
  expect_true(file.rename(receipt, backup))
  error <- tryCatch(m2_run(f, list(node)), error = identity)
  expect_s3_class(error, "pipdata_engine_integrity_error")
  expect_false(any(error$feedback$status %in% c("built", "unchanged", "skipped")))
})

test_that("M2 corrupted exact metadata and cyclic outcome links fail closed", {
  for (kind in c("metadata", "history")) {
    f <- m2_fixture()
    node <- m2_node()
    if (kind == "history") {
      node$calculation <- function(path, parents) stop("history fixture")
    }
    first <- m2_run(f, list(node))
    target <- if (kind == "metadata") {
      file.path(first$path, "versions", first$version_id, "sidecar.json")
    } else file.path(first$path, "executions", first$outcome_id, "receipt.json")
    expect_true(file.exists(target))
    expect_true(startsWith(tolower(normalizePath(target, winslash = "/")),
                           paste0(tolower(f$root), "/")))
    writeLines("{invalid captured proof", target)
    expect_error(m2_run(f, list(node)), class = "pipdata_engine_integrity_error")
  }
})

test_that("M2 exact outcome traversal rejects cycles and cross-artifact links", {
  # Real public records are used. Corruption is limited to captured receipt paths.
  for (kind in c("cycle", "missing", "cross")) {
    f <- m2_fixture()
    node <- m2_node()
    node$calculation <- function(path, parents) stop("failure fixture")
    first <- m2_run(f, list(node))
    blocked <- m2_run(f, list(node))
    receipt <- file.path(blocked$path, "executions", blocked$outcome_id, "receipt.json")
    expect_true(file.exists(receipt))
    expect_true(startsWith(tolower(normalizePath(receipt, winslash = "/")),
                           paste0(tolower(f$root), "/")))
    record <- jsonlite::read_json(receipt, simplifyVector = FALSE)
    if (kind == "cycle") record$previous_id <- record$id
    if (kind == "missing") record$previous_id <- "exact-absent-id"
    if (kind == "cross") record$artifact$path <- "different.rds"
    jsonlite::write_json(record, receipt, auto_unbox = TRUE, null = "null")
    # Keep the integrity marker valid so these cases reach envelope/chain checks,
    # rather than merely repeating the separate checksum-corruption test.
    writeLines(secretbase::siphash13(file = receipt),
               file.path(dirname(receipt), "COMMITTED"))
    error <- tryCatch(m2_run(f, list(node)), error = identity)
    expect_s3_class(error, "pipdata_engine_integrity_error")
    expect_true(any(grepl(if (kind == "cross") "envelope" else "chain",
                         error$feedback$message)))
  }
})

test_that("M2 helper-only changes and omitted subscripts have truthful proof", {
  f <- m2_fixture()
  node <- m2_node()
  node$calculation <- function(path, parents) list(x = helper(value))
  node$helpers <- list(helper = function(x) x + 1L)
  first <- m2_run(f, list(node))
  proof1 <- pd_engine_proof(node$calculation, node$helpers, node$constants)
  node$helpers$helper <- function(x) x + 2L
  proof2 <- pd_engine_proof(node$calculation, node$helpers, node$constants)
  expect_false(identical(proof1$components[["helper:helper"]],
                         proof2$components[["helper:helper"]]))
  second <- m2_run(f, list(node))
  expect_identical(second$status, "built")
  expect_identical(pipload::pip_read(second$path, "rds", second$version_id, f$alias, FALSE), 3L)
  node <- m2_node("matrix.rds", matrix(1:4, ncol = 2L))
  node$calculation <- function(path, parents) list(x = value[, 1L])
  expect_identical(m2_run(f, list(node))$status, "built")
})

test_that("M2 rejects ambient conversion, hidden S3 dispatch and undeclared reads", {
  for (calculation in list(
    function(path, parents) list(x = sort(value)),
    function(path, parents) list(x = as.character(value)),
    function(path, parents) list(x = mean(structure(1L, class = "hidden"))))) {
    expect_error(pd_engine_proof(calculation, list(), list(value = 1L)), "Unsupported")
  }
  for (kind in c("missing", "NULL", "latest", "numeric", "undeclared")) {
    f <- m2_fixture()
    node <- m2_read_node(f)
    node$calculation <- switch(kind,
      missing = function(path, parents) list(x = pipload::pip_read(parents[[1L]]$path, format = "rds")),
      NULL = function(path, parents) list(x = pipload::pip_read(parents[[1L]]$path, format = "rds", version = NULL)),
      latest = function(path, parents) list(x = pipload::pip_read(parents[[1L]]$path, format = "rds", version = "latest")),
      numeric = function(path, parents) list(x = pipload::pip_read(parents[[1L]]$path, format = "rds", version = 0L)),
      undeclared = function(path, parents) list(x = pipload::pip_read(path, format = "rds", version = parents[[1L]]$version_id)))
    result <- m2_run(f, list(node))
    expect_identical(result$status, "failed")
    expect_match(result$message, if (kind == "undeclared")
      "not an effective declared parent" else "explicit exact declared parent pin")
  }
})

test_that("M2 explicit cancellation prevents independent attempts and preserves condition", {
  f <- m2_fixture()
  node <- m2_node()
  node$calculation <- function(path, parents) rlang::abort("explicit cancel",
    class = "pipdata_pipeline_cancellation", marker = "original-explicit")
  error <- tryCatch(m2_run(f, list(node, m2_node("z.rds"))), error = identity)
  expect_s3_class(error, "pipdata_pipeline_cancellation")
  expect_identical(error$marker, "original-explicit")
  expect_false(error$feedback$attempted[[2L]])
})

test_that("M2 save failure after calculation is integrity feedback, never success", {
  f <- m2_fixture()
  # fst cannot serialize NULL: a real producer publication failure, no API mocks.
  node <- m2_node("failure.fst")
  node$calculation <- function(path, parents) list(x = NULL)
  error <- tryCatch(m2_run(f, list(node)), error = identity)
  expect_s3_class(error, "pipdata_engine_integrity_error")
  expect_identical(error$feedback$reason, "publication_failed")
  expect_true(error$feedback$attempted)
  expect_true(is.na(error$feedback$version_id))
})

test_that("M2 retained success cannot replace a later governing failure", {
  f <- m2_fixture()
  first <- m2_run(f, list(m2_node()))
  node <- m2_node()
  node$calculation <- function(path, parents) stop("changed-proof failure")
  failed <- m2_run(f, list(node))
  for (i in 1:2) {
    blocked <- m2_run(f, list(node))
    expect_identical(blocked$status, "blocked")
    expect_identical(blocked$governing_failure_id, failed$outcome_id)
    expect_true(is.na(blocked$version_id))
  }
  expect_error(pd_engine_outcome(blocked$path, blocked$outcome_id, f$alias,
    tolower(f$root), max_records = 1L), "bounded lookup limit")
  expect_identical(pipload::pip_read(first$path, "rds", first$version_id, f$alias, FALSE), 1L)
})

test_that("M2 same-pin semantic metadata retains types, shapes and nullability", {
  values <- list(TRUE, 1L, 1, "one", NA_integer_, NULL, integer(), c(1L, 2L))
  types <- c("logical", "integer", "double", "character", rep("integer", 4L))
  for (i in seq_along(values)) {
    f <- m2_fixture()
    node <- m2_node()
    node$semantic_schema <- list(unit = list(type = types[[i]],
      shape = if (i >= 7L) "vector" else "scalar", required = FALSE,
      nullable = TRUE, allow_na = TRUE))
    node$semantic <- list(unit = values[[i]])
    built <- m2_run(f, list(node))
    expect_identical(built$status, "built")
    metadata <- pipload::pip_read(built$path, "rds", built$version_id, f$alias,
                                 FALSE, metadata_only = TRUE)
    expect_identical(metadata$unit, values[[i]])
    expect_true("unit" %in% names(metadata))
    if (i == 1L) {
      node$semantic <- list()
      absent <- m2_run(f, list(node))
      expect_false(identical(absent$version_id, built$version_id))
      expect_false("unit" %in% names(pipload::pip_read(absent$path, "rds",
        absent$version_id, f$alias, FALSE, metadata_only = TRUE)))
      node$semantic <- list(unit = "wrong-type")
      expect_identical(m2_run(f, list(node))$status, "blocked")
    }
  }
  f <- m2_fixture()
  node <- m2_node()
  node$semantic_schema <- list(unit = list(type = "integer", shape = "scalar",
    required = TRUE, nullable = FALSE, allow_na = FALSE))
  node$semantic <- list(unit = 1L)
  node$calculation <- function(path, parents) list(x = value, metadata = list(unit = 2L))
  expect_identical(m2_run(f, list(node))$status, "failed")
})

test_that("M2 ignores contradictory legacy manifests while real stamp governs", {
  f <- m2_fixture()
  legacy_root <- file.path(f$root, "legacy-only")
  withr::local_options(list(pipdata.dependency_manifest_path = legacy_root))
  first <- m2_run(f, list(m2_node()))
  context <- pd_dependency_context(release = f$context$release, identity = "TEST",
    main_dir = f$root, namespace = "legacy-only")
  stale <- pd_empty_manifest(context)
  current <- pd_empty_manifest(context)
  current$records <- data.table::data.table(stage = "clean", entity_id = "a.rds",
    output_version_id = first$version_id, output_hash = "legacy-current-claim",
    input_hash = "legacy-input-claim", code_hash = "legacy-code-claim",
    output_receipts = list(list(list(alias = f$alias, artifact = "a.rds",
      path = first$path, version_id = first$version_id, content_hash = "legacy-current-claim"))))
  current$inputs <- data.table::data.table(stage = "clean", entity_id = "a.rds",
    name = "canonical", version_id = "legacy-input-claim", content_hash = "legacy-input-claim")
  publish <- function(payload, root) {
    lease <- pd_lease_acquire(context, root)
    on.exit(pd_lease_release(lease))
    pd_manifest_publish(payload, context, lease, root)
  }
  publish(stale, legacy_root)
  current_root <- file.path(f$root, "legacy-current")
  publish(current, current_root)
  testthat::local_mocked_bindings(pd_manifest_read = function(...) stop("legacy authority"),
    pd_dependency_plan = function(...) stop("legacy selector"), .package = "pipdata")
  expect_identical(m2_run(f, list(m2_node()))$status, "skipped")
  options(pipdata.dependency_manifest_path = current_root)
  node <- m2_node(value = 2L)
  expect_identical(m2_run(f, list(node))$status, "built")
  node$calculation <- function(path, parents) stop("current legacy cannot override failure")
  expect_identical(m2_run(f, list(node))$status, "failed")
  expect_identical(m2_run(f, list(node))$status, "blocked")
})

test_that("M2 ambient conversions and implicit operator methods cannot supply hidden inputs", {
  f <- m2_fixture()
  node <- m2_node(value = as.POSIXct(0, origin = "1970-01-01", tz = "UTC"))
  node$calculation <- function(path, parents) list(x = as.character(value))
  for (timezone in c("UTC", "America/New_York")) {
    withr::local_envvar(c(TZ = timezone))
    expect_error(m2_run(f, list(node)), "Unsupported")
  }
  original <- getS3method("+", "Date")
  withr::defer(registerS3method("+", "Date", original, envir = baseenv()))
  for (value in c(10L, 20L)) {
    registerS3method("+", "Date", function(e1, e2) value, envir = baseenv())
    node <- m2_node(value = as.Date("2026-01-01"))
    node$calculation <- function(path, parents) list(x = value + 1L)
    result <- m2_run(f, list(node))
    expect_true(result$status %in% c("failed", "blocked"))
    expect_false(result$status %in% c("built", "skipped", "unchanged"))
  }
})

test_that("M2 rejects a pre-existing escaping lease junction before writing", {
  skip_if_not(.Platform$OS.type == "windows", "Requires a native Windows junction")
  f <- m2_fixture()
  outside <- m2_fixture()$root
  link <- file.path(f$root, ".pipdata-engine-state")
  status <- system2("cmd.exe", c("/c", "mklink", "/J", shQuote(link), shQuote(outside)),
    stdout = file.path(f$root, "junction.stdout"), stderr = file.path(f$root, "junction.stderr"))
  expect_identical(status, 0L)
  withr::defer(system2("cmd.exe", c("/c", "rmdir", shQuote(link))))
  before <- list.files(outside, all.files = TRUE, recursive = TRUE)
  expect_error(m2_run(f, list(m2_node())), "escapes")
  expect_identical(list.files(outside, all.files = TRUE, recursive = TRUE), before)
})

test_that("M2 character ordering cannot introduce ambient collation into proof", {
  for (op in c("<", ">", "<=", ">=", "min", "max", "range")) {
    boundary <- pd_engine_base_boundary(op)
    expect_error(boundary("Z", "a"), "Ambient character collation")
    expect_error(boundary(1L, "a"), "Ambient character collation")
  }
  expect_error(pd_engine_base_boundary("range")(list("Z", "a")),
               "Ambient character collation")
})

test_that("M2 nested registered methods cannot change results outside proof", {
  f <- m2_fixture()
  methods <- get(".__S3MethodsTable__.", asNamespace("base"))
  existed <- exists("length.Date", methods, inherits = FALSE)
  previous <- if (existed) get("length.Date", methods, inherits = FALSE) else NULL
  withr::defer({
    if (existed) registerS3method("length", "Date", previous, envir = baseenv())
    else rm(list = "length.Date", envir = methods)
  })
  node <- m2_node(value = as.Date("2026-01-01"))
  node$calculation <- function(path, parents) list(x = lengths(list(value)))
  for (answer in c(10L, 20L)) {
    calls <- 0L
    registerS3method("length", "Date", function(x) {
      calls <<- calls + 1L
      answer
    }, envir = baseenv())
    expect_identical(lengths(list(as.Date("2026-01-01"))), answer)
    calls <- 0L
    result <- m2_run(f, list(node))
    expect_true(result$status %in% c("failed", "blocked"))
    expect_true(is.na(result$version_id))
    expect_identical(calls, 0L)
  }
  expect_identical(pd_engine_base_boundary("lengths")(list(1:3)), 3L)
})

test_that("M2 incompatible pipload is rejected before any write-side work", {
  f <- m2_fixture()
  before <- list.files(f$root, recursive = TRUE, all.files = TRUE)
  lease_calls <- 0L
  acquire <- pd_lease_acquire
  testthat::local_mocked_bindings(pd_lease_acquire = function(...) {
    lease_calls <<- lease_calls + 1L
    acquire(...)
  }, .package = "pipdata")
  testthat::local_mocked_bindings(pip_read = function(id, format = NULL,
    version = NULL, alias = NULL, verbose = TRUE, pk = NULL) {
      stop("Incompatible adapter must not be invoked")
    }, .package = "pipload")
  expect_error(m2_run(f, list(m2_node())), "pipload::pip_read.*metadata_only",
               class = "pipdata_engine_dependency_error")
  expect_identical(lease_calls, 0L)
  expect_false(dir.exists(file.path(f$root, "a.rds")))
  expect_identical(list.files(f$root, recursive = TRUE, all.files = TRUE), before)
})

test_that("M2 incompatible stamp requests are rejected before lease or planning", {
  f <- m2_fixture()
  before <- list.files(f$root, recursive = TRUE, all.files = TRUE)
  lease_calls <- 0L
  planner_calls <- 0L
  acquire <- pd_lease_acquire
  testthat::local_mocked_bindings(pd_lease_acquire = function(...) {
    lease_calls <<- lease_calls + 1L
    acquire(...)
  }, .package = "pipdata")
  testthat::local_mocked_bindings(st_plan_rebuild = function(targets,
    include_targets = FALSE) {
      planner_calls <<- planner_calls + 1L
      stop("Incompatible planner must not be invoked")
    }, .package = "stamp")
  expect_error(m2_run(f, list(m2_node())), "stamp::st_plan_rebuild.*requests",
               class = "pipdata_engine_dependency_error")
  expect_identical(lease_calls, 0L)
  expect_identical(planner_calls, 0L)
  expect_identical(list.files(f$root, recursive = TRUE, all.files = TRUE), before)
})

test_that("M2 unavailable codetools fails actionably before lease without bypass", {
  f <- m2_fixture()
  before <- list.files(f$root, recursive = TRUE, all.files = TRUE)
  lease_calls <- 0L
  acquire <- pd_lease_acquire
  available <- base::requireNamespace
  testthat::local_mocked_bindings(pd_lease_acquire = function(...) {
    lease_calls <<- lease_calls + 1L
    acquire(...)
  }, .package = "pipdata")
  # Controlled availability seam; the real package/library stays untouched.
  testthat::local_mocked_bindings(requireNamespace = function(package, ...,
    quietly = FALSE) {
      if (identical(package, "codetools")) return(FALSE)
      available(package, ..., quietly = quietly)
    }, .package = "base")
  expect_error(m2_run(f, list(m2_node())), "codetools.*approved library",
               class = "pipdata_engine_dependency_error")
  expect_identical(lease_calls, 0L)
  expect_identical(list.files(f$root, recursive = TRUE, all.files = TRUE), before)
})
