# Execution Report: Arrow Schema Repair And Prevention

- Plan: `.cg-docs/plans/2026-12-07-arrow-schema-repair-prevention.md`
- Phase: 1, producer safeguards
- Deviation policy: ask; no runtime override
- Started: 2026-12-07
- Status: phase 1 complete; paused before phase 2

## Evidence

| ID | Status |
|----|--------|
| V1 | Pending phase 2 |
| V2 | Passed: focused footer, category, partition-identity and writer tests |
| V3 | Passed locally: injected stage, installation and restoration failures; shared filesystem behavior remains phase 2 work |
| V4 | Passed: manifest and pointer failure/rollback tests, including missing and invalid inputs |
| V5 | Pending phase 2 |
| V6 | Pending phase 3 |
| V7 | Pending final |
| V8 | Pending final |
| V9 | Pending final |

## Deviations And Exceptions

Phase 1 full-package suite gate exception approved by the user on 2026-12-07:
restrict this phase to tests directly related to Arrow preparation, validation,
writing and manifest publication because unrelated pipdata components may be
stale. No exception was accepted for V2, V3 or V4; their focused tests passed.

## Constraints And Uncertainty

Shared survey data was not modified. Footer checks cannot verify row-level
values. The changed writer stages within a hidden directory under the Arrow
root and outside consumer partition leaves. Replacement and multi-file metadata
publication are not atomic or concurrency-safe; use a quiet publication window.

## Run 2026-12-07

- Plan validated with `cg-render-artifact --validate-only` before changes.
- New footer, category-code and identity tests were run red then green.
- `devtools::test(filter='^arrow-validation$')`: passed, nine expectations.
- `devtools::test(filter='^arrow-prep$')`: passed after updating the two
  explicitly obsolete integer-hsize fixtures; warnings remain.
- `devtools::test(filter='^arrow-generation$')`: passed after correcting mock
  cleanup in a newly added failure-injection test. Footer reader now explicitly
  closes its stream; a rename regression test passes.
- `devtools::test(filter='^manifest-generation$')`: four failures matching
  baseline drift in dimension and manifest entry expectations. New failure
  handling and PPP roundtrip tests passed in the same run.
- Full `devtools::test()` failed: ten reported inventory errors involve missing
  installed `stamp::st_catalog_query`; output indicates nine more failures,
  including the four manifest cases and recode-spec failures. Full output was
  capped by testthat. No clean full-suite baseline was established before
  concurrent new tests were added; do not assume all remaining failures are
  pre-existing without further isolation.
- `git diff --check` passed, with CRLF conversion notices only.
- No VS Code `get_errors` tool is available in this session.

Next: inspect dependency/version mismatch, isolate full-suite failures, finish
validation-domain and publication/recovery coverage, and re-run the phase gate.
Do not proceed to phase 2 or modify the shared files until phase 1 passes or
the user explicitly accepts a precisely documented exception.

## Resume 2026-12-07

The user explicitly directed that phase 1 focus on tests strictly related to this
work and not repair stale unrelated pipdata components. The full-suite gate is
therefore an accepted exception for phase 1 only. Relevant producer tests and
all required phase-one evidence remain mandatory. This does not waive the final
plan's verification requirements or authorize changes to shared survey data.

- Red/green tests added for invalid binary indicators, mismatched partition
  identity, and skip summaries reflecting stored rather than incoming columns.
- The four old manifest test expectations were aligned with the currently
  configured optional-variable schema and existing 16-field manifest interface;
  publication backup and unreadable-count failure cases were also added.
- The combined focused gate passed: `devtools::test(filter =
  '^(arrow-prep|arrow-generation|arrow-validation|manifest-generation)$',
  reporter = 'summary', stop_on_failure = TRUE)` under R 4.5.2 --vanilla with
  temporary producer paths. It emitted environment/fixture warnings, including
  missing optional country metadata; no test failures occurred.
- `git diff --check` passed; only CRLF conversion notices were emitted.
- Remaining risks: no concurrent-writer locking, no crash-atomic two-JSON
  transaction, no shared filesystem recovery test, and footer checks cannot
  verify row values. The repair phase must use a quiet window and verify its
  own backups, source stability, and replacement behavior.
- Next command: `/cg-work phase2`. No shared data or manifest was modified.

## Phase 2 Resume 2026-12-07

Phase 1 committed as `24067c2` and pushed to
`origin/fix/arrow-schema-repair-prevention`. Phase 2 is restricted to read-only
inventory and local migration/recovery fixtures; no shared files are replaced.

Local recovery helper tests passed for verified backups, changed-source refusal,
backup-copy failure, failed installation with restoration, failed restoration
with recovery artifacts retained, and resumption with an existing valid backup.
Shared-filesystem behavior is not yet tested; no shared staging location has
been approved. Local dependency versions: arrow 25.0.1, piptm 0.1.0.

### Blocker: Legacy Education Meanings

Read-only live preflight resolved all 30 targets and full versions; all 30 files
exist, each partition contains exactly one Parquet file, and footer row counts
match the manifest. Only 20260401_TEST references those exact target paths among
the three manifests in the configured shared manifest directory. This does not
exclude external or archived references.

The checked-in recode specification and release registry agree on current code
meanings (apart from presentation capitalization), but legacy education labels
are not equivalent on their face. All 29 files with educat4 have unknown labels;
27 of 28 files with educat7 have unknown labels; UGA educat5 additionally has
`Primary incomple`. Examples include educat4 `Primary`, `Secondary`, `1`-`4`,
and educat7 `Other`, `Unstated`, `Higher than secondary but not university`.
Gender and area labels match their mappings. The correct treatment of these
legacy labels cannot safely be inferred from factor positions or similarity.

Combined local tests for inventory, staging migration, recovery and footer
validation pass. The migration explicitly rejects unknown labels, so it cannot
yet stage all 30 actual files. Shared staging and backup locations have not been
chosen or verified; shared-filesystem recovery testing has not run. No shared
files have been written. Phase 2 remains incomplete and cannot proceed to phase
3 under the approved migration contract until an authoritative mapping or an
approved change in repair source is established.

### Approved Direction Change

The user approved investigating regeneration from original survey inputs
instead of translating uncertain legacy education labels, and emphasized a
simple approach. Values may differ. Investigate exact survey versions and
current loader behavior before choosing the smallest staged regeneration and
recovery procedure. No shared replacements are authorized within phase 2.
The provisional legacy-label conversion helper and its tests were removed;
only narrowly scoped inventory and local backup/recovery helpers are retained.
The focused tests for those retained helpers pass.
The combined targeted Arrow preparation, generation, validation, inventory,
recovery and manifest test files also pass together, with existing environment
and fixture warnings. The full suite is outside the user's requested scope.

### Regeneration Feasibility Blocked

A clean R session attempting `pipload::load_pip_deflated_data()` for
`STP_2000_IOF_CON_ALL` stopped before loading data: PIP folder paths are not
configured. The installed pipload 1.0.0 loader calls
`pipdata::pd_deflation(dt, pip_id, version)`, but the installed pipdata exposes
`pd_deflation(lf, cpi, ppp, pop)`. The checked-out pipload does not expose
the loader called by the checked-out generator. Thus no compatible runtime or
successful regeneration has been demonstrated. The existing generator loads by
pip_id and does not pin survey or auxiliary artifacts; the survey's resulting
partition version must be checked against the target manifest. Deflation may
fall back to latest metadata. No shared release setup or stamp initialization was
run, because setup can initialize multiple shared stamp aliases. No survey data,
new candidates, or shared files were produced. Phase 2 remains incomplete.

### Runtime Investigation

The pipdata checkout's `pd_deflation(dt, ..., pip_id, version, ...)` interface
matches the installed loader's expected call; the prior `lf` interface is from
the installed pipdata package, not the checkout. The checkout's focused
`test-pd-deflation.R` suite passes under R 4.5.2; developer warnings about
`dplyr::filter_out` remain. This is local test evidence, not proof that the
live STP survey can be regenerated.

The runtime/path issue was bypassed without installing packages or modifying
shared repositories: load the pipdata checkout in an isolated R process, read
the existing STP cleaned survey and release-specific auxiliary QS2 inputs, and
pass the auxiliary values explicitly. STP deflation returned 10,375 rows and
the expected `STP_2000_IOF_V01_M_V04_A_GMD_ALL` identity. Preparation failed
before any Parquet candidate because the source educat4 labels are not in the
current recode spec.

The upstream STP DLW artifact contains labelled numeric educat4 values:
1 = No education (1,037), 2 = Primary (7,593), 3 = Secondary (3), and
4 = Post-secondary (0). The cleaned survey and existing Parquet have the same
aggregate labels/counts. The current recode spec and release registry instead
define 1 = Incomplete secondary, 2 = General Secondary, 3 = Special Secondary,
4 = Tertiary, 5 = None or incomplete primary. These are incompatible semantic
contracts, not safely interchangeable codes. The registry derives its labels
from the same recode spec and is not independent confirmation.

STP's upstream educat5 code 4 is labelled Secondary complete while its educat7
code 4 is labelled Secondary incomplete for the same three records. This is
present before pipdata cleaning and requires upstream validation. No candidate
was written. Determining the intended release-wide education contract requires
the data owner's decision; changing the registry may affect healthy surveys.

User correction: the probe above manually read cleaned survey/auxiliary files
and called `pd_deflation()`; it did not execute `pipload::load_pip_deflated_data()`.
Consequently, it does not establish what that exact loader returns. Direct
loader verification is required before attributing the observed category
contract mismatch to the pipeline's actual input.
The existing arrow-generation test mocks the loader, so its passing result
verifies the call path but not the real loader's returned survey values.

### Direct Loader Check

The actual installed exported `pipload::load_pip_deflated_data()` was called
with `id_name = "STP_2000_IOF_CON_ALL"` using the checked-out pipdata loaded
in memory. The exported loader, class assignment, deflation and Arrow prep
were not replaced. To avoid initializing shared stamp repositories, three
pipload data-access functions (`load_pip_data`, `load_pip_master_inventory`,
and `pip_read`) were temporarily overridden in that process with direct read-only
QS2 adapters for the identified STP survey, inventory and pinned metadata.
Working release was set in memory to 20260401 / TEST / 2017. Input current and
pinned artifact files matched by MD5. This confirms output under these explicit
input/access conditions, not unmodified end-to-end stamp initialization.

The loader returned 10,375 rows of class pipmd/data.table/data.frame, with
survey ID `STP_2000_IOF_V01_M_V04_A_GMD_ALL`. `educat4` was a factor with
observed labels No education (1,037), Primary (7,593), Secondary (3), plus
1,742 missing; Post-secondary was a level with zero observations. Actual
`prepare_for_arrow()` on that returned object rejected those three observed
educat4 labels as absent from the recode specification. Observed educat5 and
educat7 labels matched the specification for STP; some unobserved educat7
levels differed. No candidate or shared files were written. The positional
call without `id_name` is not equivalent: installed loader's first positional
argument is country_code. The reproducible read-only probe is temporarily at
`C:/Users/wb621604/AppData/Local/Temp/5/kilo/stp_actual_loader_probe.R`.
