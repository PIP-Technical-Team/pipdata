test_that("dependency contracts reject invalid keys and stages", {
  context <- list(scope_id = "x")
  manifest <- pd_empty_manifest(context)
  manifest$records <- data.table::data.table(
    stage = "bad", entity_id = "x", output_version_id = "v",
    output_hash = "h", input_hash = "i", code_hash = "c"
  )
  expect_error(pd_validate_manifest(manifest), class = "pipdata_dependency_manifest_invalid")
})

test_that("scope includes release identity roots and namespace", {
  local_mocked_bindings(
    st_alias_list = function() data.frame(alias = character(), root = character(),
                                          state_dir = character(), stamp_path = character()),
    .package = "stamp"
  )
  a <- pd_dependency_context("r1", "TEST", "C:/repo", "a")
  b <- pd_dependency_context("r2", "TEST", "C:/repo", "a")
  c <- pd_dependency_context("r1", "PROD", "C:/repo", "a")
  expect_length(unique(c(a$scope_id, b$scope_id, c$scope_id)), 3L)
  # Stores not registered yet get the folders they will be registered at.
  expect_match(a$roots$pip_pc, "pip_repository/pc_data/surveys$")
  expect_match(a$roots$pip_tm, "pip_repository/tm_data/surveys$")
})

test_that("context takes the release from pipfun when no option is set", {
  withr::local_options(
    pipfun.working_release = NULL,
    pipfun.identity = NULL
  )
  local_mocked_bindings(
    st_alias_list = function() data.frame(alias = character(), root = character(),
                                          state_dir = character(), stamp_path = character()),
    .package = "stamp"
  )
  # pipfun hands the working release to its caller by assigning it there.
  local_mocked_bindings(
    get_wrk_release = function(name = "wrk_release", verbose = TRUE) {
      assign(
        name,
        list(release = 20261207L, identity = "TEST", ppp = 2021),
        envir = parent.frame()
      )
    },
    .package = "pipfun"
  )

  context <- pd_dependency_context(main_dir = "C:/repo", namespace = "a")
  expect_identical(context$release, "20261207")
  expect_identical(context$identity, "TEST")

  # An option still wins over pipfun's working release.
  withr::local_options(
    pipfun.working_release = "20200101",
    pipfun.identity = "INT"
  )
  from_options <- pd_dependency_context(main_dir = "C:/repo", namespace = "a")
  expect_identical(from_options$release, "20200101")
  expect_identical(from_options$identity, "INT")
})

test_that("context still fails when no release is set anywhere", {
  withr::local_options(
    pipfun.working_release = NULL,
    pipfun.identity = NULL
  )
  local_mocked_bindings(
    get_wrk_release = function(...) {
      rlang::abort("Working release has not been set up")
    },
    .package = "pipfun"
  )
  expect_error(
    pd_dependency_context(main_dir = "C:/repo", namespace = "a"),
    class = "pipdata_dependency_context_error"
  )
})

test_that("pipeline stores are registered, and only the missing ones on request", {
  registered <- character()
  local_mocked_bindings(
    st_init = function(root, alias, ...) {
      registered <<- c(registered, stats::setNames(as.character(root), alias))
      invisible(NULL)
    },
    st_alias_list = function() {
      data.frame(alias = c("pip", "pip_tm", "piplog"))
    },
    .package = "stamp"
  )

  .pd_register_pipeline_stores("C:/repo")
  expect_identical(
    registered,
    c(
      pip_pc       = "C:/repo/pip_repository/pc_data/surveys",
      pip_tm       = "C:/repo/pip_repository/tm_data/surveys",
      pip_deflated = "C:/repo/pip_repository/pip_deflated",
      pip_means    = "C:/repo/pip_repository/pip_means",
      piplog       = "C:/repo/pip_repository/pip_logs"
    )
  )

  registered <- character()
  .pd_register_pipeline_stores("C:/repo", only_missing = TRUE)
  expect_identical(
    registered,
    c(
      pip_pc       = "C:/repo/pip_repository/pc_data/surveys",
      pip_deflated = "C:/repo/pip_repository/pip_deflated",
      pip_means    = "C:/repo/pip_repository/pip_means"
    )
  )
})
