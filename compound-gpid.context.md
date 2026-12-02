# Project Context

Additional context for Copilot and the Compound GPID plugin. Edit freely
— this file is committed to git and shared with the team.

## Pipeline Architecture

The **PIP (Poverty and Inequality Platform)** data ingestion pipeline
transforms raw survey microdata and grouped distributions from
Datalibweb (DLW) into cleaned, versioned, analysis-ready datasets. The
operational lifecycle has three entry points:

1.  **Auxiliary Data Refresh** (`update_aux_measures()` in pipaux) —
    Refresh CPI, PPP, population, GDP, PCE, PFW, etc. from GitHub and
    Y-drive
2.  **DLW Data Acquisition & Validation**
    ([`pipdata_dlw_process()`](https://pip-technical-team.github.io/pipdata/reference/pipdata_dlw_process.md)
    in pipdata) — Download GMD survey files and validate them
3.  **Incremental Processing**
    ([`pd_run_pipeline()`](https://pip-technical-team.github.io/pipdata/reference/pd_run_pipeline.md)
    in pipdata) - Execute the durable clean, metadata, and deflate
    stages from completed validation state

For detailed technical walkthrough, see `docs/pipeline_overview.qmd`.

## Data Sources

- **Datalibweb (DLW)**: Source of raw household survey microdata and
  grouped distributions; accessed via `dlw` package
- **GitHub repositories**: Auxiliary data (CPI, PPP, population, GDP,
  PCE, PFW) sourced via pipaux dependency manifests
- **Y-drive storage**: Canonical locations for DLW inventory, PIP
  cleaned data, auxiliary metadata, and versioned artifacts (managed via
  pipload and stamp)
- **PIP Master Inventory**: Versioned catalogue of all cleaned surveys
  with deflation parameters and metadata attributes

## Domain Rules

- All processing is versioned via release dates (e.g., “20260401”)
- Survey identity types (e.g., “TEST”) control folder isolation during
  pipeline runs
- Auxiliary data refresh must complete before survey cleaning begins
  (strict ordering)
- All pipeline steps are logged via typed
  [`pipfun::log_info()`](https://pip-technical-team.github.io/pipfun/reference/log_info.html)
  and
  [`pipfun::log_error()`](https://pip-technical-team.github.io/pipfun/reference/log_info.html)
  entries into the unified `piplog` object. The active DLW wrappers no
  longer accept `log`/`save_log`; logging is unconditional.
- Error handling uses custom `piperr` conditions for graceful recovery
  without silencing failures
- `dplyr`, `tidyr`, and `tibble` are **not** in `DESCRIPTION Imports` —
  use `data.table` (`:=`, `rbindlist`, `[, .N, by]`) and `collapse`
  (`fcase`, `ftransform`, `fmutate`) instead. Do not add new
  dplyr/tidyr/tibble calls anywhere. `dlw_scan_and_validate.R` still has
  ~19 legacy dplyr calls (Phase 2 migration, tracked in roadmap as
  `dplyr-to-collapse-phase2`).
- Always qualify `fcase()` and `fifelse()` with `data.table::`
  (i.e. `data.table::fcase(...)`) even when called inside
  [`collapse::ftransform()`](https://fastverse.org/collapse/reference/ftransform.html)
  or
  [`collapse::fmutate()`](https://fastverse.org/collapse/reference/ftransform.html).
  This makes the dependency surface explicit and avoids ambiguity with
  similarly-named collapse functions.
- The pipeline emits 13 canonical logmeta entry types, parsed by
  [`log_report()`](https://pip-technical-team.github.io/pipdata/reference/log_report.md)
  to build report sections. Their `info`/`error` field values are:
  - `"process_summary_inf"` — emitted by
    [`pd_process_data()`](https://pip-technical-team.github.io/pipdata/reference/pd_process_data.md)
  - `"aux_changes_inf"` — emitted by
    [`valid_dlw_load()`](https://pip-technical-team.github.io/pipdata/reference/valid_dlw_load.md)
    when auxiliary files change and at least one survey is affected
  - `"aux_no_changes_inf"` — emitted by
    [`valid_dlw_load()`](https://pip-technical-team.github.io/pipdata/reference/valid_dlw_load.md)
    when no auxiliary file changes were detected at all
  - `"aux_changes_no_surveys_inf"` — emitted by
    [`valid_dlw_load()`](https://pip-technical-team.github.io/pipdata/reference/valid_dlw_load.md)
    when auxiliary files changed but no surveys in the inventory were
    affected
  - `"surveys_to_clean_inf"` — emitted by
    [`valid_dlw_load()`](https://pip-technical-team.github.io/pipdata/reference/valid_dlw_load.md)
    once after combining/deduplicating DLW-new and aux-changed surveys;
    includes counts of new, aux-changed, and total unique surveys
  - `"null_svys_inf"` — emitted by `update_pip_inventory()` when surveys
    fail (NULL)
  - `"inv_update_inf"` — emitted by `update_pip_inventory()` for
    inventory verification (info if all confirmed, error if any missing)
  - `"release_write_err"` — emitted by `update_pip_inventory()` when the
    release inventory write fails (error-level; includes
    `condition_msg`)
  - `"missing_metadata_err"` — emitted by `update_pip_inventory()` when
    pip_ids have no corresponding metadata entry after the version join;
    those pip_ids are excluded from the inventory (error-level; includes
    `pip_ids` and `surveys` arrays)
  - `"dlw_acquisition_inf"` - emitted by
    [`pipdata_get_gmd()`](https://pip-technical-team.github.io/pipdata/reference/pipdata_get_gmd.md)
    for acquisition start, completion, no-op, and per-survey download
    failures
  - `"dlw_validation_inf"` - emitted by
    [`pipdata_validate_gmd()`](https://pip-technical-team.github.io/pipdata/reference/pipdata_validate_gmd.md)
    for validation start, workflow phases, and per-survey failures
  - `"dlw_summary_inf"` - emitted by
    [`pipdata_dlw_process()`](https://pip-technical-team.github.io/pipdata/reference/pipdata_dlw_process.md)
    at stage completion and used as the DLW stage marker
  - `"pipeline_run_summary_inf"` - emitted once by
    [`pd_run_pipeline()`](https://pip-technical-team.github.io/pipdata/reference/pd_run_pipeline.md)
    with compact run, state, stage-status, and manifest-generation
    counts These strings are used as string literals across multiple
    files; any typo silently breaks the corresponding report section.
    The report suppresses internal summary/marker types in
    `.log_internal_types`; genuine error types remain in the
    type-summary table.
- **`logmeta$error` and `logmeta$info` are always string type
  discriminators** — never R condition objects. Caught condition
  messages go in `logmeta$condition_msg = conditionMessage(e)`. The old
  pattern `logmeta = list(error = e)` (passing the condition object
  directly) is incorrect and will break
  [`parse_log_meta()`](https://pip-technical-team.github.io/pipdata/reference/parse_log_meta.md)
  which uses `vapply(..., character(1))`.
- **Logging inside `tryCatch` error handlers and `lapply` callbacks**:
  `capture_log_args()` in pipfun resolves to the anonymous handler’s
  frame (`function(e)`), so `args` will contain `list(e = <condition>)`
  rather than the enclosing function’s context. This is expected and
  harmless — put all structured context in `logmeta` instead of relying
  on `args` auto-capture. See
  `.cg-docs/solutions/testing-patterns/2026-04-29-logging-in-trycatch-handlers.md`.
- **Avoid typed logging in hot per-survey functions whose formals
  include large objects**:
  [`pipfun::log_info()`](https://pip-technical-team.github.io/pipfun/reference/log_info.html)
  / `log_warn()` / `log_error()` capture the caller’s formals into
  persistent log state (`.piplogenv`) via `capture_log_args()`. In
  functions like `apply_recode_spec(dt, ...)`, a per-survey typed log
  call can retain the full cleaned survey `dt` by reference across the
  run, defeating [`rm()`](https://rdrr.io/r/base/rm.html) /
  [`gc()`](https://rdrr.io/r/base/gc.html) and causing runaway RAM
  growth. Keep typed logging at orchestration boundaries; for per-survey
  provenance prefer compact attributes or inventory columns (for example
  `recode_spec_version_id`, `version_id_recode_spec`). See
  `.cg-docs/solutions/performance-issues/2026-07-22-per-survey-logging-retains-large-survey-objects.md`.
- **Archiving R files to `old_files/`**: When moving files to
  `old_files/`, always: (1) check `R/` for active callers of functions
  defined in the archived file — if still needed, move them to the
  calling file as `@noRd` internal; (2) move the corresponding
  `tests/testthat/test-<stem>.R` alongside; (3) delete `man/<fun>.Rd`
  files manually (`devtools::document()` does not remove stale `.Rd`
  files); (4) wrap any `@examples` in other files that referenced the
  archived functions in `\dontrun{}` — bare calls to those symbols are
  now undefined and will fail R CMD check. Note: `:::` calls in examples
  suppress R CMD check static analysis, so replacing them with bare
  calls re-exposes the symbol to the checker. See
  `.cg-docs/solutions/build-errors/2026-04-30-r-package-file-archival-checklist.md`.
- **Legacy column migration in
  [`build_pip_inventory()`](https://pip-technical-team.github.io/pipdata/reference/build_pip_inventory.md)**:
  When a column is removed from the inventory schema
  (e.g. `reporting_level` moved from persisted to on-the-fly
  enrichment), add it to the `legacy_cols` drop-list in Step 1 of
  [`build_pip_inventory()`](https://pip-technical-team.github.io/pipdata/reference/build_pip_inventory.md).
  The assembler strips these from `old_inv` before the upsert, migrating
  any on-disk master to the new schema on the next run. Pattern:
  `drop_cols <- intersect(legacy_cols, names(old_inv)); old_inv[, (drop_cols) := NULL]`.
  See
  `.cg-docs/solutions/data-quality/2026-05-27-legacy-column-persistence-in-on-disk-inventory.md`.
- **stamp versioning: `version_id` ≠ `content_hash`, and
  `ventry$version_id` ≠ `ventry$metadata$version_id`**: Two distinct
  traps. (1) `content_hash` and `version_id` are different stamp
  concepts — `pip_read(version=)` always expects a `version_id`; passing
  a `content_hash` directly always fails. (2) `pip_write()` /
  [`stamp::st_save()`](https://randrescastaneda.github.io/stamp/reference/st_save.html)
  returns
  `list(version_id = <artifact_version>, metadata = list(version_id = <metadata_file_version>, ...), ...)`.
  The top-level `ventry$version_id` is the data artifact’s version —
  this is what to store in the inventory and pass to `pip_read()`. The
  nested `ventry$metadata$version_id` is stamp’s internal metadata-file
  version for the sidecar record — **not** the artifact version and not
  useful for loading. `format_vrs()` now captures `ventry$version_id`
  (top level) into `version_id_data` / `version_id_metadata` columns in
  the master inventory; `.load_deflation_aux()` reads these directly.
  The old hash-based `pip_read(version = "available")` lookup path has
  been removed. Never use `stamp::st_versions(raw_unc_path)` — it
  resolves against a different registry than `pip_read`. See
  `.cg-docs/solutions/bugs/2026-05-05-stamp-version-id-vs-content-hash.md`
  and
  `.cg-docs/solutions/bugs/2026-05-19-version-id-vs-metadata-version-id-in-format-vrs.md`.
- **`*_data_level` values are attributes only — never columns**:
  `ppp_data_level`, `cpi_data_level`, and `pop_data_level` are scalar
  attributes on `pipmd`/`pipgd` objects. They are never materialised as
  columns in the data.table.
  [`add_ppp()`](https://pip-technical-team.github.io/pipdata/reference/add_ppp.md)
  and
  [`add_cpi()`](https://pip-technical-team.github.io/pipdata/reference/add_cpi.md)
  read them via `attr(dt, "ppp_data_level")` etc. — do not add these as
  columns to `dt` before calling deflation functions.
  `restore_data_level_cols()` and `add_rep_lvl()` have been removed. All
  survey attributes (`survey_id`, `country_code`, etc.) are always plain
  scalars — never wrapped as `list(values=X)`. See
  `.cg-docs/solutions/bugs/2026-05-06-attribute-list-values-wrapper-pipeline-vs-stamp-path.md`.
- **`*_data_level = "area"` is a column pointer, not a level name**: The
  internal `.data_level_columns` registry and `data_level_column()`
  resolver map registered sentinel strings to column names. `"area"`
  currently resolves to the per-row `area` column; it is not a literal
  level name. Unregistered literals such as `"national"` use scalar
  broadcast, while missing, empty, multi-element, and non-character
  inputs safely return `NA_character_`.
  [`add_ppp()`](https://pip-technical-team.github.io/pipdata/reference/add_ppp.md)
  and
  [`add_cpi()`](https://pip-technical-team.github.io/pipdata/reference/add_cpi.md)
  use the resolved column for per-row named-vector lookup, and
  [`add_dom_vars()`](https://pip-technical-team.github.io/pipdata/reference/add_dom_vars.md)
  continues to emit the unchanged string `"area"`. `adjust_population()`
  and output ordering remain area-specific consumers and must be updated
  before any new sentinel is enabled. See
  `.cg-docs/solutions/bugs/2026-08-21-explicit-data-level-sentinel-registry.md`
  and
  `.cg-docs/solutions/bugs/2026-05-06-subnational-deflation-area-attribute-not-resolved.md`.
- **Each deflation function branches on its own `*_data_level` attr —
  never use the integer `reporting_level` attribute as a shared branch
  discriminator**: `ppp_data_level`, `cpi_data_level`, and
  `pop_data_level` are set independently by
  [`add_dom_vars()`](https://pip-technical-team.github.io/pipdata/reference/add_dom_vars.md).
  The mixed-domain case (`reporting_level == 2` for a subnational survey
  but e.g. `ppp_domain == 1` -\> `ppp_data_level = "national"`) means
  the same survey can have `ppp_data_level = "national"` and
  `cpi_data_level = "area"` simultaneously.
  [`add_ppp()`](https://pip-technical-team.github.io/pipdata/reference/add_ppp.md)
  must resolve `ppp_data_level`,
  [`add_cpi()`](https://pip-technical-team.github.io/pipdata/reference/add_cpi.md)
  must resolve `cpi_data_level`, and the `adj_pop` guard must resolve
  `pop_data_level`. The resolver centralizes dispatch without changing
  the producer or attribute type.
- **[`pd_deflation()`](https://pip-technical-team.github.io/pipdata/reference/pd_deflation.md)
  output contract**: The deflated survey `data.table` always has
  `welfare_lcu` (LCU value) and `weight` as the first two columns,
  followed by `welfare_ppp_*` columns (newest base year first), then
  `area`, `ppp_*`, `cpi*`, and remaining survey columns. The original
  `welfare` column is dropped — `welfare_lcu` is the canonical
  pre-deflation variable. Three attributes are always set on the result:
  `welfare_vars` (character vector of all `welfare_*` column names, for
  discovery without grepping), `adj_pop` (logical; `TRUE` if
  `adjust_population()` was applied, always `FALSE` for `pipgd`), and
  `ppp_sort` (integer; the base year of the `welfare_ppp_*` column used
  for row sorting, e.g. `2017L`; `NULL` when no `welfare_ppp_*` columns
  are present). See
  `.cg-docs/solutions/data-quality/2026-05-07-deflation-output-contract.md`.
- **Typed stage boundary**: Internal `pipeline_context` and
  `pipdata_stage_result` S3 lists expose the unchanged C2 dependency
  context, accepted plan identity, compact unit outcomes, stable
  condition records, and finalized artifact references. C2 remains
  authoritative for actions, hashes, receipts, currentness, and
  manifests; B2 `pipdata_log` remains the sole persistent log. Portable
  RDS-v3 projections exclude runtime environments, inventories,
  household data, raw conditions, and log rows. Deflation uses a shared
  core: the public wrapper still returns the master inventory, while the
  internal typed entry point returns the stage result. Survey-domain
  failures may continue; lease, exact-hash, manifest, receipt,
  checkpoint, and other integrity failures stop later writes. This
  interface does not activate production: signed Windows/SMB fencing and
  immutable unique-rename evidence remain required.
- **data.table `DT[i, ]` scoping: function arguments do NOT shadow
  columns**: Inside `DT[i, ]`, bare names resolve to **columns** before
  looking up in the parent frame. When a function argument shares a name
  with a column (e.g. `pip_id`), the expression
  `inv[inv$col == pip_id, ]` becomes a tautology — `pip_id` resolves to
  the column, so all rows match. Always break the name collision by
  renaming the local binding (`target_id <- pip_id`) or using the `..`
  prefix (`inv[col == ..pip_id, ]`). This is a silent bug — no error is
  thrown. See
  `.cg-docs/solutions/bugs/2026-05-19-datatable-scoping-column-vs-argument.md`.
- **`pipdata.verbose` option controls downstream I/O messages — not
  structured logging**: `getOption("pipdata.verbose", default = TRUE)`
  is the single switch for verbosity of `pipload`/`stamp`/`pipaux` I/O
  calls (e.g., `pip_read()`, `pip_write()`,
  `load_pip_master_inventory()`, `load_aux_data()`). All exported
  functions read this option via
  `verbose = getOption("pipdata.verbose", default = TRUE)` in their
  formals and propagate the resolved value to **all** downstream calls
  without exception. Internal helpers accept `verbose` as an explicit
  parameter — they never call
  [`getOption()`](https://rdrr.io/r/base/options.html) themselves. The
  only calls that stay `verbose = FALSE` unconditionally are `joyn::`
  join diagnostics (not I/O messages). Set
  `options(pipdata.verbose = FALSE)` at the top of batch/orchestration
  scripts. Structured pipeline logging
  ([`pipfun::log_add()`](https://pip-technical-team.github.io/pipfun/reference/log_add.html),
  [`pipfun::log_info()`](https://pip-technical-team.github.io/pipfun/reference/log_info.html)
  into `pipdata_log`) is **never** affected by this option. See
  `?pipdata-options` and
  `.cg-docs/plans/2026-05-08-verbose-option-propagation.md`.
- **All `joyn::` join calls feeding production data must include
  `reportvar = FALSE`**: `joyn::` functions append a `.joyn` factor
  column by default (`reportvar = TRUE`). Without `reportvar = FALSE`,
  this column leaks into downstream
  `rbind`/[`unique()`](https://rdrr.io/r/base/unique.html) operations
  and silently defeats deduplication —
  [`unique()`](https://rdrr.io/r/base/unique.html) treats `.joyn = "x"`
  and `.joyn = NA` (from `fill = TRUE`) as distinct rows for the same
  key. Separately, any column shared by both tables but absent from `by`
  is suffixed `.x`/`.y` — never persist raw `joyn::` output without
  auditing [`names()`](https://rdrr.io/r/base/names.html) for these.
  Rule: every
  [`joyn::anti_join`](https://randrescastaneda.github.io/joyn/reference/anti_join.html),
  `inner_join`, `left_join` call in a production data path must carry
  `reportvar = FALSE`. The `verbose = FALSE` argument controls message
  output only — it does not suppress the `.joyn` column. See
  `.cg-docs/solutions/data-quality/2026-06-05-joyn-diagnostic-column-discipline.md`.
- **Auxiliary re-cleaning requires two gates**: compare the current aux
  artifact `content_hash` from `stamp::st_catalog_query(alias = "aux")`
  with the per-survey hash stored in the master inventory, then run
  [`valid_aux_load()`](https://pip-technical-team.github.io/pipdata/reference/valid_aux_load.md)/`compare_aux_*`
  only for globally changed measures and intersect the changed
  country/year keys with requested surveys. Match master rows by both
  `survey_id` and the current DLW `content_hash_dlw`; when a survey is
  reprocessed, replace all its current master rows by `survey_id` so
  stale welfare-type `pip_id` rows are removed. Stamp retains prior
  master snapshots for recovery. See
  `.cg-docs/solutions/data-quality/2026-08-07-aux-content-hash-gated-recleaning.md`.
- **Retiring an exported R API requires installed-surface evidence**:
  Before deletion, confirm there are no active callers and capture a
  built-package baseline using the same library, isolated environment,
  and safety flags as the final check. Delete orphaned `.Rd` files
  explicitly, regenerate once, require the complete ordered `NAMESPACE`
  to differ only by the intended export, and query the independently
  installed final namespace and help database to prove only the target
  disappeared. Compare complete normalized baseline/final diagnostics
  rather than counts. See
  `.cg-docs/solutions/testing-patterns/2026-08-25-verify-exported-r-api-retirement.md`.
- **Dependency invalidation separates exact provenance from semantic
  change**: Named manifest components retain exact immutable
  `version_id` and `content_hash` values, but shared auxiliary and PFW
  artifacts invalidate an entity only when its keyed semantic projection
  hash changes. Missing selected-node records must emit `new_entity` or
  `unknown_provenance`, never default to cached work. Before inventory
  writes, checkpoint inputs and stage code hashes must match accepted C2
  fingerprints and exact committed receipts. See
  `.cg-docs/solutions/data-quality/2026-08-28-separate-exact-provenance-from-semantic-invalidation.md`.
- **Executable staged invalidation**:
  [`pd_run_pipeline()`](https://pip-technical-team.github.io/pipdata/reference/pd_run_pipeline.md)
  is the exported top-level processing API after DLW validation. Its
  only durable nodes are `clean:<survey_id>`, `metadata:<pip_id>`, and
  `deflate:<pip_id>`. Internal load, PFW merge, recode, auxiliary
  attachment, and save functions remain fingerprint components. Stamp is
  authoritative for immutable versions and exact receipts; the C2
  manifest is the only pipdata currentness/provenance index. States are
  current/stale/forced and cached/runnable/success/failed/
  skipped/blocked. Targeted force is additive. Unknown legacy provenance
  needs explicit bootstrap. Keyed auxiliary invalidation means a
  Colombia 2018 CPI change does not run another Colombia year or an
  unrelated country/year. Recoverable failures block descendants; retry
  creates a new authoritative plan from the last valid manifest. No run
  cursor is persisted. Existing stage wrapper signatures, aliases, and
  master-inventory returns remain compatible. Production activation is
  blocked until signed target Windows/SMB fencing and immutable
  unique-rename evidence are complete.
- **Stage failure status is separate from condition provenance**:
  Recoverable worker failures use the controlled unit reason
  `entity_failed`; exact worker condition classes and messages stay in
  typed condition records. Clean and metadata failures persist narrowed
  release/master invalidation under the C2 fence even when no sibling
  checkpoint follows. Artifact-bearing results are built only after the
  final retained manifest is reloaded and verified. See
  `.cg-docs/solutions/bugs/2026-09-01-separate-stage-failure-status-from-condition-provenance.md`.
- **Restart currentness requires both catalog evidence and durable
  pointers**: A surviving Stamp artifact is historical evidence, not
  proof that the failed stage remains current. Clean and metadata
  receipts are current only when their exact versions and hashes match
  complete master inventory pointers. Clearing a pointer makes the stage
  stale on the next authoritative plan while preserving immutable
  history. See
  `.cg-docs/solutions/data-quality/2026-09-01-consume-durable-invalidation-during-restart-planning.md`.

### Private M2 Microdata Contract (2026-11-06)

- The private `pd_deflate_microdata()` route is distinct from public
  legacy
  [`pd_deflation()`](https://pip-technical-team.github.io/pipdata/reference/pd_deflation.md):
  retain daily-LCU `welfare` and `welfare_lcu`, emit dynamic
  `welfare_YYYY` from explicit vintage selections, and preserve input
  row order. CPI, PPP and population domains resolve independently. The
  bounded primary leaves weights unchanged; area controls use exact-year
  population shares with aligned weights, never `hsize`. This does not
  activate production or supersede the public output contract above.
- Frozen code is insufficient without strict admission: require exact
  consumed metadata names, reject matrix selections, and validate factor
  levels/codes before decoding. Reject positive-welfare/zero-result
  underflow while keeping genuine zeros valid. All retained
  helper/registry/arithmetic/admission code enters request proof. See
  `.cg-docs/solutions/data-quality/2026-11-06-strict-admission-for-frozen-numerical-calculations.md`.

## Work in Progress

Currently tracked via `.cg-docs/plans/`: - **Active**: Code Quality &
Refactoring milestone — standardizing logging patterns, migrating dplyr
to collapse/data.table, decomposing large functions, and expanding test
coverage. See `roadmap.json` for individual feature tracking.

## Testing Patterns

- **`expect_warning()` returns the condition, not the expression value**
  (testthat 3.2.1.1+): `result <- expect_warning(expr)` captures the
  warning condition object — not the return value of `expr`. Always use
  the block assignment pattern:
  `result <- NULL; expect_warning({ result <- expr }, ...)`. The same
  applies to `expect_error()`, `expect_message()`, and
  `expect_condition()`. See
  `.cg-docs/solutions/testing-patterns/2026-05-29-expect-warning-returns-condition-not-value.md`.

### Contained Recipe Verification (2026-11-06)

- On macOS, the private M2 TEST runner must set
  `pipdata.engine_test_root` to the exact absolute directory after
  resolving symbolic links. The recipe context must resolve to that same
  directory and match an initialized Stamp alias. Recipe paths are
  case-sensitive and cannot resolve through a link to a different path.
  The option has no default and does not configure release storage.
  Windows still requires `E:`; other platforms are not enabled.
- Hook decoding can load namespaces: the isolated preparation must prove
  zero added namespaces, restore both temporary namespace lookups,
  inspect source hooks before actual loads, and bind child
  home/cache/temp/library/output paths to resolved E locations. The
  tested Windows alias-spelling workaround is not a portable storage
  design; prove one physical store and preserve explicit recipe aliases
  and legacy fixture path auto-detection.
- Exact legacy parent reads do not prove persisted byte checksums.
  Preserve actual producer pins, create public-API checksum-bearing
  consumer parents with a nonempty typed source-pin field, and compare
  exact payload readback. Final success still requires request-aware
  calculation and exact receipt, payload and semantic metadata checks;
  test exceptions alone do not prove no save. The six-file TEST proof
  does not replace built-package/production validation. See
  `.cg-docs/solutions/environment-issues/2026-11-06-contained-r-preflight-and-certified-parents.md`.

## Workspace Notes

- **pipaux**: Auxiliary data package (CPI, PPP, population refresh)
- **pipfun**: Core functions and utilities package (release management,
  folder paths, logging)
- **pipload**: Data loading and integration package (I/O, inventory
  management)
- **wbpip**: World Bank PIP package (microdata and grouped-data cleaning
  methods)
- **dlw**: DLW API client (authentication, survey download)
- **stamp**: Versioned artifact storage with metadata and pluggable
  serialisation

See `docs/pipeline_overview.qmd` for full technical documentation.
