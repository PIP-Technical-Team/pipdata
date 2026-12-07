# Offline integration only: real validators/producers/workers/storage, transport
# substituted. This does not certify live DLW, supplemental producers, or M2.

test_that("V1: real selected GPWG validation associates severity and gates missing weight", {
  isolation <- upstream_acceptance_fixture()
  evidence <- new.env(parent = emptyenv())
  evidence$isolation <- isolation
  withr::defer(upstream_acceptance_evidence("V1-validation-gate", evidence))
  id <- upstream_acceptance_identity()
  acquired <- upstream_acceptance_acquire()
  evidence$acquisition <- acquired
  expect_true(acquired$result$eligible_for_clean)
  expect_identical(acquired$result$selection$survey_id, id$survey_id)
  expect_identical(acquired$result$selection$pip_id, id$pip_id)
  inv <- acquired$result$validation$inventory
  expect_identical(inv$survey_id, id$survey_id)
  expect_identical(inv$status, "valid")
  expect_identical(inv$latest_version_id, acquired$raw_pin$version_id)
  expect_identical(inv$content_hash, acquired$raw_pin$metadata$content_hash)
  report <- pipload::load_gmd_valid_report(verbose = FALSE)
  evidence$valid_report <- report
  expect_true(nrow(report) > 0L)
  expect_true(all(report$table_name == id$survey_id))
  # Match description AND severity on the same record, never sorted multisets.
  expect_true(any(report$description == "weight variable should be in the data" &
                    report$type == "success"))
  expect_true(any(report$description == "countrycode is character" &
                    report$type == "success"))
  expect_false(any(report$type == "error"))
  expect_identical(nrow(.filter_completed_dlw_validation_inventory(inv)), 1L)

  bad <- upstream_acceptance_raw()
  bad[, weight := NULL]
  evidence$invalid_raw_pin <- pipload::pip_write(
    bad, id = tolower(id$survey_id), alias = "dlw", verbose = FALSE
  )
  candidate <- data.table::copy(acquired$catalog)
  candidate[, data_available := "Yes"]
  pd_env_rm("validation_report")
  rejected <- .validate_one_gmd(candidate, next_pipeline_version = 2L, verbose = FALSE)
  evidence$invalid_validation <- rejected
  expect_identical(rejected$survey_id, id$survey_id)
  expect_identical(rejected$status, "invalid")
  expect_identical(rejected$inventory_row$status, "invalid")
  expect_true(all(rejected$report_rows$table_name == id$survey_id))
  expect_true(any(rejected$report_rows$description ==
                    "weight variable should be in the data" &
                    rejected$report_rows$type == "error"))
  expect_identical(nrow(.filter_completed_dlw_validation_inventory(
    rejected$inventory_row)), 0L)

  counts <- upstream_acceptance_trace(
    c("inv_dlw_load", "pd_dlw_clean", "pd_aux_attr", "pd_save_receipt")
  )
  before <- lapply(c("pip", "pip_meta"), function(a) stamp::st_catalog_query(alias = a))
  action <- data.table::data.table(survey_id = id$survey_id)
  # The real eligibility guard must return before it needs execution or recode.
  result <- pd_execute_clean(action, rejected$inventory_row, execution = NULL,
                             recode_spec = NULL, verbose = FALSE)
  evidence$invalid_clean <- result
  evidence$worker_calls <- as.list(counts)
  expect_false(result$success)
  expect_identical(result$condition$code, "pipdata_clean_validation_error")
  expect_identical(unname(unlist(as.list(counts))), rep(0L, 4L))
  after <- lapply(c("pip", "pip_meta"), function(a) stamp::st_catalog_query(alias = a))
  evidence$output_catalogs <- list(before = before, after = after)
  expect_equal(after, before)
})

test_that("V2: actual CPI PPP PFW producers persist literal keys values and consumer pins", {
  isolation <- upstream_acceptance_fixture()
  evidence <- new.env(parent = emptyenv())
  evidence$isolation <- isolation
  withr::defer(upstream_acceptance_evidence("V2-producer-consumer", evidence))
  aux <- upstream_acceptance_produce()
  evidence$aux <- aux
  expect_identical(aux$transport_calls, c("cpi", "ppp", "pfw"))
  country <- pipload::load_aux_data("country_list", verbose = FALSE)
  expect_identical(country$country_code, "AAA")
  expect_identical(country$region_code, "SSA")
  for (measure in c("country_list", "pop", "gdp", "pce")) {
    fixture <- pipload::load_aux_data(
      measure, version = aux$fixture_pins[[measure]]$version_id, verbose = FALSE
    )
    expect_identical(fixture$country_code, "AAA")
    if (measure != "country_list") {
      expect_identical(fixture$year, 2010L)
      expect_identical(fixture$reporting_level, "national")
      expect_identical(fixture[[measure]],
                        switch(measure, pop = 1000, gdp = 3500, pce = 2400))
      expect_identical(stamp::st_hash_obj(fixture),
                        stamp::st_hash_obj(aux$snapshot$objects[[measure]]))
    }
  }
  keys <- list(
    cpi = c("country_code", "year", "survey_acronym", "reporting_level", "cpi_year"),
    ppp = c("country_code", "reporting_level", "ppp_year", "release_version", "adaptation_version"),
    pfw = c("country_code", "surveyid_year", "welfare_type", "is_alt_welf")
  )
  for (measure in names(keys)) {
    actual <- aux$snapshot$objects[[measure]]
    pin <- aux$producer_pins[[measure]]
    target_measure <- measure
    row <- aux$snapshot$catalog[aux$snapshot$catalog$measure == target_measure]
    expect_identical(nrow(row), 1L)
    sidecar <- stamp::st_read_sidecar(paste0(measure, ".qs2"), alias = "aux")
    expect_s3_class(actual, "data.table")
    expect_identical(stamp::st_get_pk(actual), keys[[measure]])
    expect_identical(data.table::key(actual), keys[[measure]])
    expect_identical(row$version_id, pin$version_id)
    expect_identical(row$content_hash, stamp::st_hash_obj(actual))
    exact <- pipload::load_aux_data(
      measure, version = pin$version_id, ppp_defaults = FALSE, verbose = FALSE
    )
    expect_identical(stamp::st_hash_obj(exact), row$content_hash)
    expect_identical(sidecar$gh$gh_raw_sha, paste0("synthetic-", measure, "-v1"))
    expect_identical(sidecar$code_label, paste0("aux_", measure, "_update"))
    producer <- get(paste0("aux_", measure, "_update"), asNamespace("pipaux"))
    expect_identical(sidecar$code_hash, stamp:::st_hash_code(producer))
  }
  cpi <- aux$snapshot$objects$cpi
  expect_identical(cpi$country_code, rep("AAA", 4L))
  expect_identical(cpi$year, rep(2010L, 4L))
  expect_identical(cpi$survey_acronym, rep("SYNA", 4L))
  expect_identical(cpi$reporting_level, rep("national", 4L))
  expect_identical(cpi$cpi_year, c(2005L, 2011L, 2017L, 2021L))
  expect_identical(cpi$cpi_value, c(1, 1, 1.2, 1.4))
  expect_identical(cpi$survey_year, rep(2010, 4L))
  expect_identical(cpi$ccf, rep(1, 4L))
  ppp <- aux$snapshot$objects$ppp
  expect_identical(ppp$country_code, rep("AAA", 9L))
  expect_identical(ppp$reporting_level, rep("national", 9L))
  expect_identical(ppp$ppp_year, c(2005, 2011, 2011, 2011, 2011, 2017, 2017, 2021, 2021))
  expect_identical(ppp$release_version, c("v1", "v1", "v1", "v2", "v2", "v1", "v1", "v1", "v1"))
  expect_identical(ppp$adaptation_version, c("v1", "v1", "v2", "v1", "v2", "v1", "v2", "v1", "v2"))
  expect_identical(ppp$ppp, c(1, 1.1, 1.2, 1.3, 1.35, 1.4, 1.5, 1.6, 1.7))
  expect_identical(ppp$ppp_default, c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_identical(ppp$ppp_default_by_year, c(TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE))
  pfw <- aux$snapshot$objects$pfw
  expect_identical(nrow(pfw), 1L)
  expect_identical(pfw$country_code, "AAA")
  expect_identical(pfw$surveyid_year, 2010L)
  expect_identical(pfw$survey_year, 2010)
  expect_identical(pfw$survey_acronym, "SYNA")
  expect_identical(pfw$welfare_type, "income")
  expect_identical(pfw$is_alt_welf, FALSE)
  expect_identical(pfw$survey_coverage, "national")
  expect_identical(unlist(pfw[, c("cpi_domain", "ppp_domain", "pop_domain",
                                  "gdp_domain", "pce_domain"), with = FALSE],
                         use.names = FALSE), rep(1, 5L))
})

test_that("V3: exact validated raw pin survives a newer decoy and real clean metadata readback", {
  isolation <- upstream_acceptance_fixture()
  evidence <- new.env(parent = emptyenv())
  evidence$isolation <- isolation
  withr::defer(upstream_acceptance_evidence("V3-clean-readback", evidence))
  aux <- upstream_acceptance_produce()
  acquired <- upstream_acceptance_acquire()
  evidence$aux <- aux
  evidence$acquisition <- acquired
  id <- upstream_acceptance_identity()
  inv <- acquired$result$validation$inventory
  expect_true(acquired$result$eligible_for_clean)
  expect_identical(inv$latest_version_id, acquired$raw_pin$version_id)
  decoy <- upstream_acceptance_raw()
  decoy[, welfare := c(3650, 7300, 10950, 14600)]
  evidence$decoy_pin <- pipload::pip_write(
    decoy, id = tolower(id$survey_id), alias = "dlw", verbose = FALSE
  )
  expect_false(identical(evidence$decoy_pin$version_id, acquired$raw_pin$version_id))
  reads <- upstream_acceptance_trace_raw_reads()
  consumed <- inv_dlw_load(inv)
  evidence$consumed_raw <- consumed
  evidence$consumer_raw_reads <- reads$calls
  expect_identical(reads$calls[[1L]]$id_name, tolower(id$survey_id))
  expect_identical(reads$calls[[1L]]$version, acquired$raw_pin$version_id)
  expect_identical(consumed$welfare, c(365, 730, 1095, 1460))
  expect_identical(consumed$weight, c(10, 20, 30, 40))
  exact_raw <- pipload::load_dlw_data(id_name = tolower(id$survey_id),
                                     version = inv$latest_version_id, verbose = FALSE)
  expect_identical(stamp::st_hash_obj(exact_raw), acquired$raw_pin$metadata$content_hash)
  counts <- upstream_acceptance_trace(c("pd_dlw_clean", "pd_aux_attr"))
  x <- upstream_acceptance_execution(aux$snapshot)
  evidence$recode_pin <- x$recode$version_id
  clean <- pd_execute_clean(x$action, inv, x$execution, x$recode, verbose = FALSE)
  evidence$clean_result <- clean
  evidence$consumer_raw_reads <- reads$calls
  expect_identical(reads$calls[[length(reads$calls)]]$version,
                    acquired$raw_pin$version_id)
  evidence$worker_calls <- as.list(counts)
  expect_identical(counts$pd_dlw_clean, 1L)
  expect_identical(counts$pd_aux_attr, 1L)
  expect_true(clean$success)
  expect_identical(clean$expected_pip_ids, id$pip_id)
  expect_identical(nrow(clean$receipts), 1L)
  receipt <- as.list(clean$receipts[1L])
  expect_no_error(pd_revalidate_receipt(receipt))
  saved <- pipload::pip_read(id$pip_id, version = receipt$version_id,
                             alias = "pip", verbose = FALSE)
  evidence$clean_readback <- saved
  evidence$oracle <- data.table::data.table(
    hhid = c("h1", "h2", "h3", "h4"), pid = c("p1", "p2", "p3", "p4"),
    welfare = c(1, 2, 3, 4), weight = c(10, 20, 30, 40),
    area = c("urban", "rural", "urban", "rural")
  )
  expect_identical(stamp::st_hash_obj(saved), receipt$content_hash)
  expect_s3_class(saved, "pipmd")
  expect_s3_class(saved, "data.table")
  # Preserve row correspondence: do not sort welfare or weights independently.
  expect_identical(saved$hhid, c("h1", "h2", "h3", "h4"))
  expect_identical(saved$pid, c("p1", "p2", "p3", "p4"))
  expect_identical(saved$welfare, c(1, 2, 3, 4))
  expect_identical(saved$weight, c(10, 20, 30, 40))
  expect_identical(as.character(saved$area), c("urban", "rural", "urban", "rural"))
  expect_identical(as.character(saved$gender), c("male", "female", "male", "female"))
  expect_identical(saved$age, c(25, 35, 45, 55))
  expect_identical(attr(saved, "survey_id"), id$survey_id)
  expect_identical(attr(saved, "country_code"), "AAA")
  expect_identical(attr(saved, "survey_acronym"), "SYNA")
  expect_equal(attr(saved, "surveyid_year"), 2010)
  expect_identical(attr(saved, "welfare_type"), "income")
  expect_identical(attr(saved, "reporting_level"), "1")
  expect_identical(attr(saved, "distribution_type"), "micro")
  expect_identical(attr(saved, "aux_data_levels"), "same")
  for (measure in c("cpi", "ppp", "pop", "gdp", "pce")) {
    expect_identical(attr(saved, paste0(measure, "_data_level")), "national")
  }
  metadata <- clean$metadata[[id$pip_id]]
  evidence$metadata_receipt <- pd_save_receipt(
    metadata, id$pip_id, "pip_meta", verbose = FALSE, lease = x$execution$lease
  )
  expect_true(evidence$metadata_receipt$success)
  expect_no_error(pd_revalidate_receipt(evidence$metadata_receipt))
  meta <- pipload::pip_read(id$pip_id, version = evidence$metadata_receipt$version_id,
                            alias = "pip_meta", verbose = FALSE)
  evidence$metadata_readback <- meta
  expect_identical(stamp::st_hash_obj(meta), evidence$metadata_receipt$content_hash)
  expect_identical(meta$survey_id, id$survey_id)
  expect_identical(meta$country_code, "AAA")
  expect_identical(meta$survey_acronym, "SYNA")
  expect_identical(meta$welfare_type, "income")
  expect_identical(meta$distribution_type, "micro")
  expect_identical(meta$reporting_level, "1")
  expect_identical(meta$cpi, c(`2005_national` = 1, `2011_national` = 1,
                              `2017_national` = 1.2, `2021_national` = 1.4))
  expect_identical(meta$ppp, c(
    ppp_2005_01_01_national = 1, ppp_2011_01_01_national = 1.1,
    ppp_2011_01_02_national = 1.2, ppp_2011_02_01_national = 1.3,
    ppp_2011_02_02_national = 1.35, ppp_2017_01_01_national = 1.4,
    ppp_2017_01_02_national = 1.5, ppp_2021_01_01_national = 1.6,
    ppp_2021_01_02_national = 1.7
  ))
  expect_identical(meta$pop, c(`2010_national` = 1000))
  expect_identical(meta$gdp, c(`2010_national` = 3500))
  expect_identical(meta$pce, c(`2010_national` = 2400))
})

test_that("V4: missing or ambiguous required aux rows reject before any downstream save", {
  isolation <- upstream_acceptance_fixture()
  evidence <- new.env(parent = emptyenv())
  evidence$isolation <- isolation
  withr::defer(upstream_acceptance_evidence("V4-aux-negative-controls", evidence))
  aux <- upstream_acceptance_produce()
  acquired <- upstream_acceptance_acquire()
  evidence$aux <- aux
  evidence$acquisition <- acquired
  inv <- acquired$result$validation$inventory
  expect_true(acquired$result$eligible_for_clean)
  counts <- upstream_acceptance_trace("pd_save_receipt")
  x <- upstream_acceptance_execution(aux$snapshot)
  controls <- list()
  for (measure in c("pfw", "cpi", "ppp")) {
    for (mode in c("missing", "ambiguous")) {
      selected <- paste(measure, mode, sep = "-")
      execution <- x$execution
      objects <- lapply(aux$snapshot$objects, data.table::copy)
      object <- objects[[measure]]
      # Mutate only the input to this negative control, not the producer store.
      objects[[measure]] <- if (mode == "missing") object[0L] else
        object[c(seq_len(nrow(object)), 1L)]
      execution$snapshot$aux$objects <- objects
      before <- lapply(c("pip", "pip_meta"), function(a) stamp::st_catalog_query(alias = a))
      counts$pd_save_receipt <- 0L
      result <- tryCatch(
        pd_execute_clean(x$action, inv, execution, x$recode, verbose = FALSE),
        error = identity
      )
      after <- lapply(c("pip", "pip_meta"), function(a) stamp::st_catalog_query(alias = a))
      controls[[selected]] <- list(result = result, saves = counts$pd_save_receipt,
                                    before = before, after = after)
      evidence$controls <- controls
      expect_true(inherits(result, "condition") || identical(result$success, FALSE),
                  info = selected)
      expected_code <- if (measure == "pfw") {
        if (mode == "missing") "info_pfw" else "no_unq_pfw"
      } else if (mode == "missing") {
        "pipdata_dependency_input_missing"
      } else {
        "pipdata_dependency_input_ambiguous"
      }
      if (inherits(result, "condition")) {
        expect_true(inherits(result, expected_code), info = selected)
      } else {
        expect_identical(result$condition$code, expected_code, info = selected)
      }
      expect_identical(counts$pd_save_receipt, 0L, info = selected)
      expect_equal(after, before, info = selected)
    }
  }
})

test_that("Phase 1: public one-survey workflow saves exact outputs and rejects missing weight", {
  isolation <- upstream_acceptance_fixture(phase1 = TRUE)
  packages <- upstream_phase1_packages()
  aux <- upstream_phase1_aux()
  input <- upstream_phase1_dlw()
  valid_id <- input$ids[[1L]]
  invalid_id <- input$ids[[2L]]
  pip_id <- "ZXA_2012_SYNPHASE_INC_GPWG"
  expect_identical(basename(stamp::st_alias_get("pip_meta")$root), "20261204_TEST")

  acquired <- pipdata::pipdata_get_gmd(verbose = FALSE)
  expect_identical(acquired$outcome, "success", info = format(acquired$failures))
  expect_named(input$transport$pins, valid_id)
  validation <- pipdata::pipdata_validate_gmd(verbose = FALSE)
  expect_identical(validation$outcome, "success", info = format(validation$failures))
  expect_identical(validation$inventory$survey_id, valid_id)
  expect_identical(validation$inventory$status, "valid")
  raw <- input$transport$pins[[valid_id]]
  expect_identical(validation$inventory$latest_version_id, raw$version_id)

  clean <- pipdata::pd_process_data(inv = validation$inventory, bootstrap = TRUE,
                                   verbose = FALSE)
  expect_identical(clean$pip_id, pip_id)

  # Check rejection independently, before the valid survey enters deflation.
  before <- upstream_phase1_products(isolation, invalid_id)
  input$transport$catalog <- input$catalog
  acquired <- pipdata::pipdata_get_gmd(verbose = FALSE)
  expect_identical(acquired$outcome, "success", info = format(acquired$failures))
  expect_named(input$transport$pins, c(valid_id, invalid_id))
  validation <- pipdata::pipdata_validate_gmd(verbose = FALSE)
  expect_identical(validation$outcome, "success", info = format(validation$failures))
  expect_identical(validation$summary$surveys_invalid, invalid_id)
  expect_identical(validation$summary$n_failed, 0L)
  rejected <- validation$inventory[validation$inventory$survey_id == invalid_id]
  expect_identical(rejected$status, "invalid")
  expect_identical(rejected$latest_version_id,
                   input$transport$pins[[invalid_id]]$version_id)
  report <- pipload::load_gmd_valid_report(verbose = FALSE)
  missing_weight <- report[report$table_name == invalid_id &
                             report$type == "error" &
                             report$description == "weight variable should be in the data"]
  expect_equal(nrow(missing_weight), 1L)
  expect_equal(upstream_phase1_products(isolation, invalid_id), before)

  no_clean <- pipdata::pd_process_data(inv = validation$inventory,
                                      bootstrap = TRUE, verbose = FALSE)
  expect_identical(no_clean$pip_id, pip_id)
  expect_equal(upstream_phase1_products(isolation, invalid_id), before)

  # Change latest only after checking V2. The original metadata pin must
  # still supply CPI 4, not the decoy CPI 8, in adjustment and fresh R.
  metadata_file <- paste0(pip_id, ".qs2")
  decoy <- pipload::pip_read(pip_id, version = clean$version_id_metadata,
                            alias = "pip_meta", verbose = FALSE)
  decoy$cpi <- c(`2017_national` = 8)
  decoy_pin <- pipload::pip_write(decoy, id = metadata_file, alias = "pip_meta",
                                 verbose = FALSE)
  expect_false(identical(decoy_pin$version_id, clean$version_id_metadata))
  expect_identical(stamp::st_latest(metadata_file, alias = "pip_meta"),
                   decoy_pin$version_id)
  expect_false(identical(decoy_pin$metadata$content_hash,
                         clean$content_hash_metadata))

  context <- pd_dependency_context()
  manifest <- pd_manifest_read(context, allow_absent = FALSE)
  manifest_identity <- attr(manifest, "manifest_identity")
  expect_gt(manifest_identity$generation, 0L)
  expect_identical(manifest_identity$filename,
                   basename(pd_manifest_files(context)[[1L]]))
  producer_aliases <- c("pip", "pip_meta", "aux")
  producer_roots <- vapply(producer_aliases, function(alias) {
    stamp::st_alias_get(alias)$root
  }, character(1L))
  producers_before <- lapply(producer_roots, upstream_phase1_files)
  calculation <- upstream_phase1_adjust(isolation, pip_id, valid_id, aux)
  expect_equal(lapply(producer_roots, upstream_phase1_files), producers_before)
  adjusted <- calculation$result
  versions <- c(pip = clean$version_id_data, pip_meta = clean$version_id_metadata,
                 pip_deflated = adjusted$version_id)
  expect_identical(adjusted$status, "built", info = format(adjusted))
  expect_identical(adjusted$attempted, TRUE)
  expect_identical(calculation$source_records$clean$version_id,
                   clean$version_id_data)
  expect_identical(calculation$source_records$metadata$version_id,
                   clean$version_id_metadata)
  expect_identical(calculation$source_records$pfw$version_id, aux$pfw$version_id)
  expect_named(versions, c("pip", "pip_meta", "pip_deflated"))
  expect_true(all(!is.na(versions) & nzchar(versions)))
  reopened <- upstream_phase1_reopen(isolation, pip_id, versions, valid_id,
                                     adjusted)
  expect_false(identical(reopened$pid, Sys.getpid()))
  expect_identical(reopened$packages, packages)
  expect_identical(reopened$manifest_identity, manifest_identity)
  saved <- reopened$products$pip
  meta <- reopened$products$pip_meta
  price_adjusted <- reopened$products$pip_deflated
  expect_identical(stamp::st_hash_obj(saved), clean$content_hash_data)
  expect_identical(stamp::st_hash_obj(meta), clean$content_hash_metadata)
  expect_identical(reopened$adjustment$state, "success")
  expect_identical(reopened$adjustment$version_id, adjusted$version_id)
  exact_parents <- calculation$parents
  parent_paths <- vapply(exact_parents, `[[`, character(1L), "path")
  expect_identical(reopened$adjustment$receipt$request$parents,
                   exact_parents[order(parent_paths, method = "radix")])
  expect_identical(reopened$adjustment$receipt$output$content_hash,
                   stamp::st_hash_obj(price_adjusted))
  output_id <- if (.Platform$OS.type == "windows") tolower(pip_id) else pip_id
  expect_identical(basename(adjusted$path), paste0(output_id, ".rds"))
  expect_identical(attr(saved, "survey_id"), valid_id)
  expect_identical(meta$survey_id, valid_id)
  expect_identical(meta$cpi, c(`2017_national` = 4))
  expect_identical(meta$ppp, c(ppp_2017_01_01_national = 2))
  expect_identical(as.character(saved$hhid), c("h1", "h2"))
  expect_identical(as.character(saved$pid), c("p1", "p2"))
  expect_equal(saved$welfare, c(16, 64))
  expect_equal(saved$weight, c(1, 2))
  # Annual welfare / 365 days / CPI 4 / PPP 2 gives (2, 8).
  hhid <- as.character(price_adjusted$hhid)
  pid <- as.character(price_adjusted$pid)
  rows <- order(hhid, pid, method = "radix")
  expect_identical(list(hhid = hhid[rows], pid = pid[rows]),
                   list(hhid = c("h1", "h2"), pid = c("p1", "p2")))
  expect_identical(grep("^welfare_(ppp_)?[0-9]{4}", names(price_adjusted),
                        value = TRUE), "welfare_2017")
  expect_equal(price_adjusted$weight[rows], c(1, 2))
  expect_equal(price_adjusted[["welfare_2017"]][rows], c(2, 8))

  stages <- c(pip = "clean", pip_meta = "metadata")
  entities <- c(pip = valid_id, pip_meta = pip_id)
  for (alias in names(stages)) {
    records <- reopened$records
    row <- records[records$stage == stages[[alias]] &
                     records$entity_id == entities[[alias]]]
    expect_equal(nrow(row), 1L)
    receipts <- pd_output_receipts(row$output_receipts[[1L]])
    expect_length(receipts, 1L)
    receipt <- receipts[[1L]]
    expect_identical(receipt$alias, alias)
    expect_identical(receipt$path, calculation$parents[[match(alias, names(stages))]]$path)
    expect_identical(receipt$version_id, versions[[alias]])
    expect_identical(receipt$content_hash,
                     stamp::st_hash_obj(reopened$products[[alias]]))
  }

  raw_input <- c(version = raw$version_id, hash = raw$metadata$content_hash)
  aux_input <- lapply(aux, function(pin) {
    c(version = pin$version_id, hash = pin$metadata$content_hash)
  })
  expected_inputs <- list(
    clean = list(dlw = raw_input, pfw = aux_input$pfw),
    metadata = c(list(clean_data = c(version = clean$version_id_data,
                                     hash = clean$content_hash_data)),
                 stats::setNames(aux_input[c("cpi", "ppp", "pop", "gdp", "pce")],
                                 paste0("aux_", c("cpi", "ppp", "pop", "gdp", "pce"))))
  )
  # These manifest fingerprints describe consumed values, not whole aux files.
  expected_aux_values <- list(
    aux_cpi = c(`2017_national` = 4),
    aux_ppp = c(ppp_2017_01_01_national = 2),
    aux_pop = c(`2012_national` = 1000),
    aux_gdp = c(`2012_national` = 3500),
    aux_pce = c(`2012_national` = 2400)
  )
  expected_fingerprints <- c(
    dlw = raw$metadata$content_hash, clean_data = clean$content_hash_data,
    vapply(expected_aux_values, function(value) {
      pd_hash_object(list(data_level = "national", value = value))
    }, character(1L))
  )
  input_entities <- c(clean = valid_id, metadata = pip_id)
  for (stage_name in names(expected_inputs)) {
    pins <- expected_inputs[[stage_name]]
    observed <- reopened$inputs[reopened$inputs$stage == stage_name]
    expect_setequal(observed$name, names(pins))
    expect_false(anyDuplicated(observed$name) > 0L)
    observed <- observed[match(names(pins), observed$name)]
    expect_identical(observed$entity_id,
                     rep(input_entities[[stage_name]], nrow(observed)))
    expect_identical(observed$version_id, vapply(pins, `[[`, "", "version") |> unname())
    expect_identical(observed$resolved_hash, vapply(pins, `[[`, "", "hash") |> unname())
    checked <- observed$name %in% names(expected_fingerprints)
    expect_identical(observed$content_hash[checked],
                      unname(expected_fingerprints[observed$name[checked]]))
  }
})

test_that("Phase 2: one request saves the mean of its exact adjusted survey", {
  isolation <- upstream_acceptance_fixture(phase1 = TRUE)
  aux <- upstream_phase1_aux()
  input <- upstream_phase1_dlw()
  survey_id <- input$ids[[1L]]
  pip_id <- "ZXA_2012_SYNPHASE_INC_GPWG"
  acquired <- pipdata::pipdata_get_gmd(verbose = FALSE)
  expect_identical(acquired$outcome, "success", info = format(acquired$failures))
  validation <- pipdata::pipdata_validate_gmd(verbose = FALSE)
  expect_identical(validation$inventory$status, "valid")
  clean <- pipdata::pd_process_data(inv = validation$inventory, bootstrap = TRUE,
                                    verbose = FALSE)
  expect_identical(clean$pip_id, pip_id)

  # Enumerate the expected graph from the producer pins, not the recipe result.
  output_id <- if (.Platform$OS.type == "windows") tolower(pip_id) else pip_id
  inputs <- c(pip = clean$version_id_data, pip_meta = clean$version_id_metadata,
              aux = aux$pfw$version_id)
  input_files <- c(rep(paste0(output_id, ".qs2"), 2L), "pfw.qs2")
  input_paths <- vapply(names(inputs), function(alias) {
    stamp::st_alias_get(alias)$root
  }, character(1L))
  input_paths <- file.path(input_paths, input_files)
  if (.Platform$OS.type == "windows") input_paths <- tolower(input_paths)
  expected_inputs <- Map(function(path, version_id) {
    list(path = path, version_id = version_id)
  }, input_paths, unname(inputs))
  expected_outputs <- paste0(output_id, c(".rds", "-mean.rds"))
  calculation <- upstream_phase1_adjust(isolation, pip_id, survey_id, aux,
                                       include_mean = TRUE)
  result <- calculation$result
  expect_equal(nrow(result), 2L)
  expect_setequal(basename(result$path), expected_outputs)
  expect_identical(result$status, rep("built", 2L), info = format(result))
  expect_identical(result$attempted, rep(TRUE, 2L))
  adjusted <- result[match(expected_outputs[[1L]], basename(result$path))]
  mean_result <- result[match(expected_outputs[[2L]], basename(result$path))]

  alias <- "pip_deflated"
  surveyed <- stamp::st_load_version(adjusted$path, adjusted$version_id,
                                     alias = alias, verbose = FALSE)
  expect_equal(surveyed[["welfare_2017"]], c(2, 8))
  expect_equal(surveyed$weight, c(1, 2))
  saved <- stamp::st_load_version(mean_result$path, mean_result$version_id,
                                  alias = alias, verbose = FALSE)
  # (2 * 1 + 8 * 2) / (1 + 2) = 6.
  expect_identical(saved, list(mean = 6))

  input_root <- as.character(fs::path_real(isolation$stores))
  withr::local_options(list(stamp.execution_input_root = input_root))
  adjustment_info <- stamp::st_execution_info(adjusted$path, adjusted$receipt_id,
                                              alias = alias)
  mean_info <- stamp::st_execution_info(mean_result$path, mean_result$receipt_id,
                                        alias = alias)
  expect_identical(adjustment_info$version_id, adjusted$version_id)
  expect_identical(adjustment_info$receipt$request$parents,
                    unname(expected_inputs[order(input_paths, method = "radix")]))
  expect_identical(mean_info$version_id, mean_result$version_id)
  expect_identical(mean_info$receipt$request$parents,
                    list(list(path = adjusted$path, version_id = adjusted$version_id)))
  producer <- mean_info$receipt$request$components[["adapter:mean:pipster::pipmd_mean"]]
  expect_identical(producer$hash,
                     pd_engine_digest(pd_canonical_function(pipster::pipmd_mean)))
  for (name in c("fmean", "fsum")) {
    component <- paste0("adapter:mean:collapse::", name)
    method <- utils::getS3method(name, "default", envir = asNamespace("collapse"))
    expect_identical(mean_info$receipt$request$components[[component]]$hash,
                     pd_engine_digest(pd_canonical_function(method)), info = name)
  }
})
