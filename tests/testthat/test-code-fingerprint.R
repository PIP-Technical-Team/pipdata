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
    ], code_hash = "old-summary", output_receipts = list(list())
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
      input_rows = list(inputs)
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
    ], code_hash = "old-summary", output_receipts = list(list())
  )
  current <- data.table::data.table(
    stage = "clean", entity_id = "survey", survey_id = "survey",
    pip_id = NA_character_, output_version_id = "out-v1",
    output_hash = "out-h1", input_hash = inputs[
      name == "canonical", content_hash
    ], legacy_input_hash = "legacy", code_hash = "new-summary",
    input_rows = list(inputs)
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

test_that("planning leaves the snapshot's fingerprints exactly as they were", {
  context <- list(scope_id = "scope")
  manifest <- pd_empty_manifest(context)
  inputs <- pd_build_input_rows(
    "clean", "survey",
    data.table::data.table(
      name = c("dlw", "pfw"), version_id = c("d1", "p1"),
      content_hash = c("dh1", "ph1")
    )
  )
  manifest$inputs <- inputs
  # A record of an earlier run: only then are the fingerprints compared
  manifest$records <- data.table::data.table(
    stage = "clean", entity_id = "survey", output_version_id = "out-v1",
    output_hash = "out-h1", input_hash = inputs[
      name == "canonical", content_hash
    ], code_hash = "same-summary", output_receipts = list(list())
  )
  manifest$fingerprints <- data.table::data.table(
    stage = "clean", component = c("recode_spec.yml", "clean_fn"),
    hash = c("recode-same", "fn-same")
  )
  snapshot <- list(
    current = data.table::data.table(
      stage = "clean", entity_id = "survey", survey_id = "survey",
      pip_id = NA_character_, output_version_id = "out-v1",
      output_hash = "out-h1", input_hash = inputs[
        name == "canonical", content_hash
      ], legacy_input_hash = "legacy", code_hash = "same-summary",
      input_rows = list(inputs)
    ),
    fingerprints = list(
      summary = data.table::data.table(stage = "clean", hash = "same-summary"),
      components = data.table::data.table(
        stage = "clean", component = c("recode_spec.yml", "clean_fn"),
        hash = c("recode-same", "fn-same")
      )
    )
  )
  fingerprints_before <- data.table::copy(snapshot$fingerprints)

  pd_snapshot_facts(snapshot, manifest)

  # pd_revalidate_snapshot() compares with identical(): an index left on the
  # table by a filter would make an unchanged snapshot look changed
  expect_identical(snapshot$fingerprints, fingerprints_before)
  expect_null(data.table::indices(snapshot$fingerprints$components))
})
