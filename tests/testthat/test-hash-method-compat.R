local_hash_stores <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  stamp_state <- getFromNamespace(".stamp_state", "stamp")
  stamp_aliases <- getFromNamespace(".stamp_aliases", "stamp")
  old_state <- as.list(stamp_state, all.names = TRUE)
  old_aliases <- as.list(stamp_aliases, all.names = TRUE)
  withr::defer({
    rm(list = ls(stamp_state, all.names = TRUE), envir = stamp_state)
    list2env(old_state, envir = stamp_state)
    rm(list = ls(stamp_aliases, all.names = TRUE), envir = stamp_aliases)
    list2env(old_aliases, envir = stamp_aliases)
  }, envir = env)

  suppressMessages(stamp::st_opts(
    meta_format = "json", versioning = "content", retain_versions = Inf,
    verify_on_load = TRUE, warn_missing_pk_on_load = FALSE
  ))
  for (alias in c("pip_pc", "pip_meta", "aux")) {
    stamp::st_init(file.path(root, alias), alias = alias, verbose = FALSE)
  }
  root
}

record_legacy_hash <- function(object, receipt) {
  alias <- receipt$alias
  legacy_hash <- stamp::st_hash_obj(object, method = "obj-v1")
  file <- fs::path_file(receipt$path)
  current <- stamp:::.st_sidecar_path(file, ext = "json", alias = alias)
  retained <- fs::path(
    stamp:::.st_version_dir(file, receipt$version_id, alias = alias),
    "sidecar.json"
  )
  for (sidecar in c(current, retained)) {
    metadata <- jsonlite::read_json(sidecar)
    metadata$content_hash <- legacy_hash
    metadata$hash_method <- NULL
    jsonlite::write_json(metadata, sidecar, auto_unbox = TRUE, digits = NA)
  }
  catalog <- stamp:::.st_catalog_read(alias = alias)
  catalog$versions$content_hash <- legacy_hash
  catalog$versions$hash_method <- NULL
  stamp:::.st_catalog_write(catalog, alias = alias)
  legacy_hash
}

hash_compat_objects <- function() {
  id <- "ABC_2015_TST_INC_GPWG"
  clean <- data.table::data.table(
    welfare = c(5, 10, 15), weight = c(100, 200, 100), year = 2015L
  )
  attrs <- list(
    class = c("pipmd", "data.table", "data.frame"), survey_id = id,
    country_code = "ABC", surveyid_year = 2015L, survey_acronym = "TST",
    reporting_level = 1L, ppp_data_level = "national",
    cpi_data_level = "national", pop_data_level = "national"
  )
  for (name in names(attrs)) {
    data.table::setattr(clean, name, attrs[[name]])
  }
  metadata <- list(
    cpi = c("2017_national" = 1.25),
    pop = c("2015_national" = 400),
    ppp = c("ppp_2017_01_01_national" = 2)
  )
  attr(metadata, "pip_id") <- id
  list(id = id, clean = clean, metadata = metadata,
       aux = data.table::data.table(country_code = "ABC", factor = 1.25))
}

test_that("skipped saves return the old version and its stored hash", {
  local_hash_stores()
  x <- data.table::data.table(value = c(1L, 2L))
  original <- pd_save_receipt(x, "sample", "pip_pc")
  expect_true(original$success)
  old_hash <- record_legacy_hash(x, original)
  expect_null(stamp::st_read_sidecar(original$path, alias = "pip_pc")$hash_method)
  before <- stamp::st_versions(original$path, alias = "pip_pc")
  expect_identical(before$hash_method, "obj-v1")

  receipt <- pd_save_receipt(x, "sample", "pip_pc")
  expect_true(receipt$skipped)
  expect_true(receipt$success)
  expect_identical(receipt$version_id, original$version_id)
  expect_identical(receipt$content_hash, old_hash)
  expect_identical(
    nrow(stamp::st_versions(receipt$path, alias = "pip_pc")), nrow(before)
  )
})

for (hash_method in c("obj-v1", "obj-v2")) {
  test_that(paste("exact input checks accept", hash_method), {
    root <- local_hash_stores()
    objects <- hash_compat_objects()
    clean <- pd_save_receipt(objects$clean, objects$id, "pip_pc")
    metadata <- pd_save_receipt(objects$metadata, objects$id, "pip_meta")
    aux <- pd_save_receipt(objects$aux, "cpi", "aux")
    expect_true(all(vapply(list(clean, metadata, aux), function(receipt) {
      receipt$success
    }, logical(1L))))
    if (hash_method == "obj-v1") {
      clean$content_hash <- record_legacy_hash(objects$clean, clean)
      metadata$content_hash <- record_legacy_hash(objects$metadata, metadata)
      aux$content_hash <- record_legacy_hash(objects$aux, aux)
    }
    wrong_hash <- stamp::st_hash_obj(list(value = -1L), method = hash_method)

    for (deflate in list(pd_deflation_exact, pd_deflation_exact_strict)) {
      result <- deflate(
        objects$id, clean$version_id, metadata$version_id,
        clean$content_hash, metadata$content_hash
      )
      expect_equal(result$welfare_ppp_2017_01_01, c(2, 4, 6))
      expect_error(
        deflate(objects$id, clean$version_id, metadata$version_id,
                wrong_hash, metadata$content_hash),
        "Exact cleaned-data hash mismatch", class = "pd_deflation_exact_hash"
      )
      expect_error(
        deflate(objects$id, clean$version_id, metadata$version_id,
                clean$content_hash, wrong_hash),
        "Exact metadata hash mismatch", class = "pd_deflation_exact_hash"
      )
    }

    withr::local_options(list(
      pipfun.working_release = "20261103", pipfun.identity = "TEST",
      pipfun.main_dir = root,
      pipdata.dependency_manifest_path = file.path(root, "manifest")
    ))
    context <- pd_dependency_context()
    lease <- pd_lease_acquire(context)
    withr::defer(pd_lease_release(lease))
    snapshot <- list(
      aux = list(objects = list()), context = context,
      fingerprints = pd_code_fingerprints()
    )
    execution <- list(context = context, snapshot = snapshot, lease = lease)
    action <- data.table::data.table(
      pip_id = objects$id,
      data_version_id = clean$version_id, data_hash = clean$content_hash,
      metadata_version_id = metadata$version_id,
      metadata_hash = metadata$content_hash, input_hash = "input",
      code_hash = "code"
    )
    action[, aux_projection := list(list(cpi = objects$metadata$cpi))]
    reconstructed <- pd_reconstruct_metadata_base(action, snapshot, objects$id)
    expect_identical(reconstructed$country_code, "ABC")
    expect_error(
      pd_reconstruct_metadata_base(
        data.table::copy(action)[, data_hash := wrong_hash], snapshot, objects$id
      ),
      "Pinned cleaned artifact failed", class = "pipdata_metadata_base_invalid"
    )
    refreshed <- pd_execute_metadata(action, snapshot, execution)
    expect_true(refreshed$success)
    expect_identical(refreshed$version_id, metadata$version_id)
    expect_error(
      pd_execute_metadata(
        data.table::copy(action)[, metadata_hash := wrong_hash],
        snapshot, execution
      ),
      "Pinned metadata failed", class = "pipdata_metadata_base_invalid"
    )

    rlang::local_bindings(
      folder_paths = list(aux_data = file.path(root, "aux")),
      wrk_release = list(release = "20261103", identity = "TEST", ppp = 2017L),
      .env = getFromNamespace(".pipenv", "pipfun")
    )
    pinned <- pd_freeze_aux_snapshot("cpi")
    expect_identical(pinned$catalog$content_hash, aux$content_hash)
    expect_identical(pinned$catalog$hash_method, hash_method)
    expect_equal(pinned$objects$cpi, objects$aux)
    catalog <- stamp:::.st_catalog_read(alias = "aux")
    catalog$versions$content_hash <- wrong_hash
    stamp:::.st_catalog_write(catalog, alias = "aux")
    expect_error(pd_freeze_aux_snapshot("cpi"),
                 class = "pipdata_dependency_aux_drift")
  })
}

test_that("stored versions are matched with one hash per method", {
  object <- data.table::data.table(value = 1:3)
  v1 <- stamp::st_hash_obj(object, method = "obj-v1")
  v2 <- stamp::st_hash_obj(object, method = "obj-v2")
  # 300 stored versions, one match per method, and older rows that
  # recorded no method (stamp reads them as obj-v1).
  hashes <- c(rep("other", 297L), v1, v2, v1)
  methods <- c(
    rep(c("obj-v1", "obj-v2"), length.out = 297L), "obj-v1", "obj-v2", NA
  )

  calls <- 0L
  original <- stamp::st_hash_obj
  local_mocked_bindings(
    st_hash_obj = function(x, ...) {
      calls <<- calls + 1L
      original(x, ...)
    },
    .package = "stamp"
  )
  matches <- pd_hash_matches_rows(object, hashes, methods)

  expect_identical(which(matches), 298:300)
  expect_identical(calls, 2L)
  expect_identical(
    pd_hash_matches_rows(object, character(), character()),
    logical()
  )
})
