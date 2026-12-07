test_that("canonical fingerprints ignore source references and preserve formals", {
  f <- function(x = 1) x + 1
  a <- pd_hash_object(pd_canonical_function(f))
  attr(body(f), "srcref") <- structure(integer(), class = "srcref")
  expect_identical(pd_hash_object(pd_canonical_function(f)), a)
  formals(f)$x <- 2
  expect_false(identical(pd_hash_object(pd_canonical_function(f)), a))
})

test_that("M2 descriptors hash exactly the locked callback copies with SHA-256", {
  value <- 900L
  calculation <- function(path, parents) list(x = helper(value))
  helper <- function(x) x + offset
  proof <- pd_engine_proof(calculation, list(helper = helper),
                           list(value = 1L, offset = 2L))
  value <- 999L
  expect_identical(proof$calculation("unused", list())$x, 3L)
  expect_true(environmentIsLocked(proof$environment))
  component <- proof$components$calculation
  expect_identical(component$algorithm, "sha256")
  expect_identical(component$schema, "pipdata-r-function-v1")
  expect_identical(component$hash, digest::digest(serialize(
    pd_canonical_function(proof$calculation), NULL, version = 3L),
    serialize = FALSE, algo = "sha256"))
  expect_match(component$hash, "^[0-9a-f]{64}$")
  reordered <- pd_engine_proof(calculation, list(helper = helper),
                               list(offset = 2L, value = 1L))
  expect_identical(proof$components, reordered$components)
  changed <- pd_engine_proof(calculation, list(helper = helper),
                             list(offset = 3L, value = 1L))
  expect_false(identical(proof$components, changed$components))
  expect_error(assign("value", 10L, proof$environment), "locked")
})

test_that("component ordering is deterministic", {
  env <- new.env(parent = emptyenv())
  env$a <- function() 1
  env$b <- function() 2
  x <- pd_code_fingerprints(list(clean = c("b", "a")), env)
  y <- pd_code_fingerprints(list(clean = c("a", "b")), env)
  expect_identical(x$summary$hash, y$summary$hash)
})

test_that("bounded mean runs the numeric methods recorded in its proof", {
  skip_if_not_installed("pipster")
  skip_if_not("pipmd_mean" %in% getNamespaceExports("pipster"))
  adapter <- pd_mean_adapter()
  resolver <- get("::", environment(adapter$calculation), inherits = FALSE)
  for (name in c("fmean", "fsum")) {
    method <- utils::getS3method(name, "default", envir = asNamespace("collapse"))
    selected <- eval(call("resolve", quote(collapse), as.name(name)),
                     envir = list(resolve = resolver))
    expect_identical(selected, method)
    expect_identical(adapter$components[[paste0("collapse::", name)]],
                     pd_canonical_function(method))
  }
  expect_identical(adapter$calculation(c(2, 8), c(1, 2)), list(mean = 6))
  expect_identical(adapter$calculation(2^1020 * c(7, -3), c(3, 7)), list(mean = 0))
})

test_that("mean recipe uses the selected PPP year and saved final weights", {
  skip_if_not_installed("pipster")
  skip_if_not("pipmd_mean" %in% getNamespaceExports("pipster"))
  adjustment <- list(path = "adjusted.rds", constants = list(
    selections = c("ppp_2017_01_01", "ppp_2021_01_01")
  ))
  plan_calls <- 0L
  testthat::local_mocked_bindings(
    st_plan_rebuild = function(...) plan_calls <<- plan_calls + 1L,
    .package = "stamp"
  )
  expect_error({
    node <- pd_engine_mean_recipe("mean.rds", adjustment, "2022")
    stamp::st_plan_rebuild(targets = node$path)
  }, "does not select welfare_2022")
  expect_identical(plan_calls, 0L)
  node <- pd_engine_mean_recipe("mean.rds", adjustment, "2021")
  adjusted <- list(welfare_2017 = c(20, 40), welfare_2021 = c(2, 8),
                   weight = c(3, 1), original_weight = c(1, 2))
  pin <- list(path = as.character(fs::path_abs("adjusted.rds")),
              version_id = "synthetic-exact-adjustment")
  testthat::local_mocked_bindings(
    st_load_version = function(path, version_id, verbose = TRUE, ..., alias = NULL) {
      stopifnot(identical(path, pin$path), identical(version_id, pin$version_id))
      return(adjusted)
    },
    .package = "stamp"
  )
  proof <- pd_engine_proof(node$calculation, node$helpers, node$constants)
  proof$access$parents <- list(pin)
  expect_identical(proof$calculation("mean.rds", list(pin)),
                   list(x = list(mean = 3.5)))
})

test_that("curated fingerprint closure passes codetools audit", {
  expect_identical(pd_fingerprint_audit(), character())
  fingerprints <- pd_code_fingerprints()
  expect_true(all(!is.na(fingerprints$components$hash)))
  expect_true("recode_spec.yml" %in% fingerprints$components$component)
  expect_true("wbpip::md_clean_data" %in% fingerprints$components$component)
  expect_true("wbpip::gd_clean_data" %in% fingerprints$components$component)
  expect_true("wbpip::md_compute_quantiles" %in% fingerprints$components$component)
  expect_true("wbpip::deflate_welfare_mean" %in% fingerprints$components$component)
  expect_true(".DOMAIN_COLS" %in% fingerprints$components$component)
  expect_true(all(c(
    "dlw_clean.pipmd", "dlw_clean.pipgd", "wbpip_clean.pipmd",
    "wbpip_clean.pipgd", "deflation.pipmd", "deflation.pipgd"
  ) %in% fingerprints$components$component))
})

fingerprint_hashes <- function() {
  stats::setNames(pd_code_fingerprints()$summary$hash,
                  pd_code_fingerprints()$summary$stage)
}

test_that("constant mutation invalidates only its owning stage", {
  before <- fingerprint_hashes()
  testthat::local_mocked_bindings(
    .DOMAIN_COLS = c(.DOMAIN_COLS, "mutation"), .package = "pipdata"
  )
  after <- fingerprint_hashes()
  expect_false(identical(after[["clean"]], before[["clean"]]))
  expect_identical(after[c("metadata", "deflate")],
                   before[c("metadata", "deflate")])
})

test_that("active S3 method mutation invalidates only clean", {
  before <- fingerprint_hashes()
  testthat::local_mocked_bindings(
    wbpip_clean.pipmd = function(df, ...) df[0], .package = "pipdata"
  )
  after <- fingerprint_hashes()
  expect_false(identical(after[["clean"]], before[["clean"]]))
  expect_identical(after[c("metadata", "deflate")],
                   before[c("metadata", "deflate")])
})

test_that("post-format validation helper mutation invalidates only clean", {
  before <- fingerprint_hashes()
  testthat::local_mocked_bindings(
    .validate_clean_survey = function(dt, pip_id = NULL) invisible(FALSE),
    .package = "pipdata"
  )
  after <- fingerprint_hashes()
  expect_false(identical(after[["clean"]], before[["clean"]]))
  expect_identical(after[c("metadata", "deflate")],
                   before[c("metadata", "deflate")])
})

test_that("quantile implementation mutation invalidates only clean", {
  before <- fingerprint_hashes()
  testthat::local_mocked_bindings(
    md_compute_quantiles = function(...) "mutation", .package = "wbpip"
  )
  after <- fingerprint_hashes()
  expect_false(identical(after[["clean"]], before[["clean"]]))
  expect_identical(after[c("metadata", "deflate")],
                   before[c("metadata", "deflate")])
})

test_that("external deflation mutation invalidates only deflate", {
  before <- fingerprint_hashes()
  testthat::local_mocked_bindings(
    deflate_welfare_mean = function(...) "mutation", .package = "wbpip"
  )
  after <- fingerprint_hashes()
  expect_false(identical(after[["deflate"]], before[["deflate"]]))
  expect_identical(after[c("clean", "metadata")],
                   before[c("clean", "metadata")])
})

test_that("recode component change has exclusive recode reason ownership", {
  context <- list(scope_id = "scope")
  manifest <- pd_empty_manifest(context)
  receipt <- list(alias = "pip", artifact = "p1", path = "p1.qs2",
                  version_id = "v1", content_hash = "h1")
  inputs <- pd_build_input_rows(
    "clean", "survey",
    data.table::data.table(
      name = c("dlw", "pfw"), version_id = c("d1", "p1"),
      content_hash = c("dh1", "ph1")
    )
  )
  manifest$inputs <- inputs
  manifest$records <- data.table::data.table(
    stage = "clean", entity_id = "survey", output_version_id = "out-v1",
    output_hash = "out-h1", input_hash = inputs[
      name == "canonical", content_hash
    ], code_hash = "old-summary", output_receipts = list(list(receipt))
  )
  manifest$fingerprints <- data.table::data.table(
    stage = "clean", component = c("recode_spec.yml", "clean_fn"),
    hash = c("recode-old", "fn-same")
  )
  snapshot <- list(
    current = data.table::data.table(
      stage = "clean", entity_id = "survey", survey_id = "survey",
      pip_id = NA_character_, output_version_id = "out-v1",
      output_hash = "out-h1", input_hash = inputs[
        name == "canonical", content_hash
      ], legacy_input_hash = "legacy", code_hash = "new-summary",
      input_rows = list(inputs),
      output_receipts = list(data.table::as.data.table(receipt))
    ),
    fingerprints = list(
      summary = data.table::data.table(stage = "clean", hash = "new-summary"),
      components = data.table::data.table(
        stage = "clean", component = c("recode_spec.yml", "clean_fn"),
        hash = c("recode-new", "fn-same")
      )
    )
  )

  facts <- pd_snapshot_facts(snapshot, manifest)
  expect_identical(facts$reason, "recode_spec_changed")
  expect_identical(facts$input, "recode_spec.yml")
})

test_that("non-recode component and legacy summary own stage-code reasons", {
  context <- list(scope_id = "scope")
  manifest <- pd_empty_manifest(context)
  receipt <- list(alias = "pip", artifact = "p1", path = "p1.qs2",
                  version_id = "v1", content_hash = "h1")
  inputs <- pd_build_input_rows(
    "clean", "survey",
    data.table::data.table(
      name = c("dlw", "pfw"), version_id = c("d1", "p1"),
      content_hash = c("dh1", "ph1")
    )
  )
  manifest$inputs <- inputs
  manifest$records <- data.table::data.table(
    stage = "clean", entity_id = "survey", output_version_id = "out-v1",
    output_hash = "out-h1", input_hash = inputs[
      name == "canonical", content_hash
    ], code_hash = "old-summary", output_receipts = list(list(receipt))
  )
  current <- data.table::data.table(
    stage = "clean", entity_id = "survey", survey_id = "survey",
    pip_id = NA_character_, output_version_id = "out-v1",
    output_hash = "out-h1", input_hash = inputs[
      name == "canonical", content_hash
    ], legacy_input_hash = "legacy", code_hash = "new-summary",
    input_rows = list(inputs),
    output_receipts = list(data.table::as.data.table(receipt))
  )
  snapshot <- list(
    current = current,
    fingerprints = list(
      summary = data.table::data.table(stage = "clean", hash = "new-summary"),
      components = data.table::data.table(
        stage = "clean", component = "clean_fn", hash = "fn-new"
      )
    )
  )
  manifest$fingerprints <- data.table::data.table(
    stage = "clean", component = "clean_fn", hash = "fn-old"
  )

  component_fact <- pd_snapshot_facts(snapshot, manifest)
  expect_identical(component_fact$reason, "clean_code_changed")
  expect_identical(component_fact$input, "clean_fn")

  manifest$fingerprints <- manifest$fingerprints[0]
  legacy_fact <- pd_snapshot_facts(snapshot, manifest)
  expect_identical(legacy_fact$reason, "clean_code_changed")
  expect_identical(legacy_fact$input, "code")
})

test_that("bounded adapter proof binds actual helpers registry and arithmetic", {
  calculation <- function(path, parents) {
    pd_deflate_microdata(NULL, NULL, NULL, NULL)
  }
  fingerprint <- function() pd_engine_components(pd_engine_proof(
    calculation, list(), list()))
  original <- fingerprint()
  required <- c("pd_deflate_microdata", "pd_deflation_frame",
    "pd_deflation_number", "pd_deflation_select", "pd_deflation_domains",
    "pd_deflation_area", "pd_deflation_population", "pd_deflation_adapter",
    "pd_deflation_namespace", "wbpip::deflate_welfare_mean", ".data_level_columns")
  expect_true(all(paste0("adapter:", required) %in% names(original)))
  for (name in required[!required %in%
      c("wbpip::deflate_welfare_mean", ".data_level_columns")]) {
    local({
      changed <- get(name, asNamespace("pipdata"))
      body(changed) <- substitute({ unused_marker <- 1L; BODY },
                                  list(BODY = body(changed)))
      do.call(testthat::local_mocked_bindings, c(stats::setNames(list(changed), name),
        list(.package = "pipdata", .env = environment())))
      expect_false(identical(fingerprint(), original), info = name)
    })
  }
  local({
    registry <- c(.data_level_columns, list(unused = "unused"))
    testthat::local_mocked_bindings(.data_level_columns = registry,
                                    .package = "pipdata")
    expect_false(identical(fingerprint(), original))
  })
  local({
    changed <- wbpip::deflate_welfare_mean
    body(changed) <- substitute({ unused_marker <- 1L; BODY }, list(BODY = body(changed)))
    testthat::local_mocked_bindings(deflate_welfare_mean = changed, .package = "wbpip")
    expect_false(identical(fingerprint(), original))
  })
  testthat::local_mocked_bindings(get_data_status = function(...) NULL,
                                  .package = "pipdata")
  expect_identical(fingerprint(), original)
  expect_error(pd_engine_proof(calculation,
    list(pd_deflate_microdata = function(...) NULL), list()), "reserved|overlap")
})
