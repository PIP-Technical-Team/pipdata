---
date: 2026-12-07
title: "Repair legacy Arrow schemas and prevent incompatible publication"
status: active
scope: "Deep"
brainstorm: "../brainstorms/2026-12-07-arrow-schema-repair-prevention.md"
language: "R"
estimated-effort: "medium"
deviation-policy: "ask"
execution-report: ".cg-docs/work-reports/2026-12-07-arrow-schema-repair-prevention.md"
current-phase: 2
completed-phases: [1]
artifact-schema-version: 1
phases: 3
tags: [arrow, parquet, schema, migration, validation, manifest, piptm]
---

# Plan: Repair Legacy Arrow Schemas And Prevent Incompatible Publication

## Objective

Correct the 30 confirmed legacy Parquet files at their existing shared paths
and make producer reuse, writing, and manifest publication reject incompatible
data. Use a bounded migration and practical validation, not a general data
reconciliation or storage-versioning project.

## Context

Target repository: pipdata. Branch: fix/arrow-schema-repair-prevention.
The interactive session originated in sibling piptm; use explicit repository
paths for commands. The linked brainstorm records the decisions and exact
affected IDs. A live 20260401_TEST footer scan found 30 surveys and 201 type
mismatches among 1,460 entries, with no unreadable files. ZAF_2005_IES_CON_ALL
uses v02_v01; full versions must be resolved from the manifest.

Current producer seams are R/arrow_prep.R, R/arrow_generation.R, and
R/manifest_generation.R. piptm/R/schema.R supplies executable physical types.
Existence-only skipping and manifest discovery without type certification can
preserve legacy files. The older piptm JSON schema matches their categorical
representation; exact historical producer provenance is unproven.

The user approved the completion contract, then clarified that value differences
are not a major operational concern because the data is not yet fully used.
Do not build historical input reconstruction, exhaustive reconciliation, or a
general provenance system. Prefer migrating existing observations, with simple
equivalence checks that catch accidental transformation errors. A failed check
must be explained, but do not turn incidental differences into a new research
project or claim the user authorized arbitrary silent data changes.

No repair, code implementation, or data publication occurred during planning.
Roadmap registration was explicitly declined. Charter alignment: consistent
with pipdata's R-package standards constraint.

## Requirements

| ID | Requirement | Source |
|----|-------------|--------|
| R1 | Repair exactly the 30 confirmed IDs at their manifest-resolved paths | Live audit and user |
| R2 | Map labels to verified canonical int32 codes; widen age/hsize to float64 | User-approved migration |
| R3 | Keep basic content checks practical; avoid historical reconstruction | User clarification, 2026-12-07 |
| R4 | Enforce schema and consistency checks for every producer caller | Brainstorm |
| R5 | Reject incompatible existing files instead of silently skipping or repairing | User decision |
| R6 | Stage writes and preserve recoverable originals on failure | Approved contract |
| R7 | Block invalid manifest publication without changing existing metadata | Approved contract |
| R8 | Use layered checks: values for preparation/staging/repair, footers for reuse/publication | User decision |
| R9 | Verify release-wide schemas and repaired consumer requests | Approved contract |
| R10 | Keep one effective contract and document bounded operational behavior | Approved contract |

## Phase 1: Producer Safeguards

### 1. Establish Baseline And Shared Contract

- **Requirements**: R4, R8, R10
- **Files**: R/arrow_prep.R, R/arrow_generation.R, relevant schema/cache
  initialization in R/aaa.R and R/zzz.R only if necessary; existing tests.
- **Details**: Run focused tests against the checked-out sources, record existing
  failures, and inspect the actually loaded dependencies. Resolve one consistent
  schema per operation rather than mixing stale caches and current options.
  Reuse existing mapping and schema helpers; add a small internal validator only
  where needed by multiple boundaries. Avoid new packages.
- **Test Scenarios**: Current float64 hsize versus obsolete int32 fixtures;
  changed optional-variable options; missing registry/domain mappings.
- **Tests**: test-arrow-prep.R, test-arrow-generation.R,
  test-manifest-generation.R; narrowly necessary new validation tests.
- **Acceptance criteria**: Baseline failures recorded and effective physical
  types and domain sources established without duplicate schema authorities.

### 2. Enforce Layered Validation And Existing-File Reuse

- **Requirements**: R2, R4, R5, R8, R10
- **Files**: R/arrow_prep.R, R/arrow_generation.R; corresponding tests.
- **Details**: Value validation covers required columns, types, constant
  identifiers including pip_id, expected partition identity, welfare/weights,
  and categorical domains. Footer validation covers physical types, required
  fields, dimension/welfare presence, and available identity metadata. Do not
  claim footer checks prove constant row-level identifiers or code domains.
  Exported write_survey_parquet must enforce checks even when called directly.
  Before skipping an existing destination, inspect and reject incompatible
  contents. Report the path, ID, and all actionable incompatibilities. Preserve
  batch reporting conventions, but never report an incompatible skip as success.
- **Test Scenarios**: Valid reuse; legacy dictionaries; missing fields;
  mismatched partition expectations; invalid or unavailable code mappings;
  optional absent dimensions; unknown welfare columns.
- **Tests**: Focused producer tests with conforming positive fixtures and legacy
  fixtures retained as negative cases.
- **Acceptance criteria**: Direct writer and batch callers cannot silently reuse
  demonstrated incompatible files; prepared values receive domain checks.

### 3. Stage Writes And Fail Closed On Manifest Publication

- **Requirements**: R4, R6, R7, R8
- **Files**: R/arrow_generation.R, R/manifest_generation.R; corresponding tests.
- **Details**: Write candidates away from consumer-discoverable Parquet leaves,
  reopen and validate before installation, and never delete a previous valid
  destination on a failed write. Check operation results and preserve recovery
  artifacts if restoration fails. Preflight all manifest candidates before
  publishing; schema-invalid or unreadable referenced inputs abort publication.
  Stage metadata writes and preserve prior manifest/current pointer on failure,
  including pointer failure recovery. Do not introduce a new implicit partial
  publication mode. Validate PPP metadata extraction against the production
  writer: top-level ppp_sort and R-attribute representations currently differ.
  Routine added schema checks are footer-based; existing observation-count reads
  in manifest generation are not misrepresented as footer-only processing.
- **Test Scenarios**: Failed conversion, write, validation, install, and restore;
  mixed valid/invalid manifest inputs; pointer failure; absent previous files;
  metadata extraction through actual writer output.
- **Tests**: Producer fixtures and failure injection; assert previous files and
  JSON contents remain intact when publication fails.
- **Acceptance criteria**: Failed operations retain originals or clearly report
  recovery failure; invalid inputs do not publish new metadata.

## Phase 2: Bounded Migration Tooling

### 4. Inventory The Exact Repair Set

- **Requirements**: R1, R2, R3, R10
- **Files**: A narrowly scoped R migration/admin entry point and its tests;
  repair evidence location chosen explicitly before shared writes.
- **Details**: Resolve the brainstorm's 30 IDs against 20260401_TEST. Record full
  versions, paths, current schema, category labels, required metadata, and
  referencing manifests. Compare recode mappings with registry code meanings,
  allowing presentation casing differences but not semantic ambiguity. educat4
  has five defined codes; do not infer its domain from its name. No broad
  country/year selection and no new full-release value audit.
- **Test Scenarios**: Missing/duplicate targets; unexpected version; unknown or
  duplicate labels; stale mapping; extra Parquet files in a partition.
- **Tests**: Local manifest/registry/Parquet fixtures; read-only live preflight.
- **Acceptance criteria**: Exact repair set and safe paths verified, mappings
  unambiguous, and staging/backup destinations outside consumer discovery.

### 5. Implement Minimal Value-Preserving Migration

- **Requirements**: R1, R2, R3, R6, R8
- **Files**: Migration entry point, shared validators, migration tests.
- **Details**: Read the existing files and change only affected categorical
  representations and age/hsize types. Never route migration through
  prepare_for_arrow: it may drop columns, inject metadata, or derive binaries.
  Map decoded labels explicitly, not factor indices. Preserve NA locations,
  row order, column set, identifiers, and required metadata. Preserve unrelated
  metadata where supported; explain any serialization-only differences rather
  than demanding byte-identical Parquet or R metadata. Check row count,
  unchanged welfare/weight vectors, unaffected values, and semantic equivalence
  of converted columns using straightforward comparisons. No upstream reload.
- **Test Scenarios**: Reordered dictionary levels; missing labels; exact
  int32-to-double widening; all-NA/absent optional fields; unchanged welfare and
  weights; PPP metadata roundtrip; idempotent handling of conforming input.
- **Tests**: Small synthetic files with production-like metadata and values.
- **Acceptance criteria**: Staged outputs conform and simple comparisons prove
  intended conversion without accidental data changes.

### 6. Test Backup And Recovery Procedure

- **Requirements**: R3, R6, R10
- **Files**: Migration entry point, operational documentation, tests.
- **Details**: Use verified backup copies and a small per-file status record or
  equivalent restartable report, not a transaction framework. Capture an input
  fingerprint to detect concurrent changes; this is a repair safety check, not
  a general checksum catalog. Check shared-filesystem rename/copy behavior;
  do not assume SMB atomicity. Coordinate a quiet publication window where
  needed. Stop on restoration failure and retain all recovery artifacts.
- **Test Scenarios**: Interrupted run; changed source; failed backup; failed
  replacement; successful restore; failed restore; resumed completed file.
- **Tests**: Temporary local files and bounded shared-filesystem preflight only
  in explicitly approved staging locations, not live survey leaves.
- **Acceptance criteria**: Recovery demonstrated and operational steps are
  short, explicit, and safe before replacing any survey.

## Phase 3: Repair And Verify

### 7. Stage All 30 Corrected Files

- **Requirements**: R1, R2, R3, R6, R8
- **Files**: Existing shared data read-only; approved staging/backup locations.
- **Details**: Execute migration staging and full candidate checks. Retain a
  compact per-file report of IDs, paths, mismatches corrected, row counts,
  mapping results, and comparison outcomes. Do not reconstruct historical
  auxiliary inputs or pursue incidental differences beyond identifying their
  cause and proposing the smallest justified adjustment.
- **Test Scenarios**: All candidates pass; one candidate fails; source changes
  after staging. No live replacements if preflight is incomplete.
- **Tests**: Real staged-file schema and direct value comparisons.
- **Acceptance criteria**: All 30 candidates validated and recoverable backups
  verified before controlled publication begins.

### 8. Replace Shared Files And Reconcile Metadata

- **Requirements**: R1, R6, R7, R9
- **Files**: Exact 30 existing shared paths; affected full manifests only if
  required for consistency; approved recovery report.
- **Details**: Run the tested installation procedure, check source fingerprints,
  and verify each installed file. All referencing releases intentionally receive
  the repair. Verify manifest dimensions, counts, welfare fields and PPP sort;
  regenerate full manifests only if necessary, never publish a 30-entry subset.
  Do not rebuild registries without a demonstrated mapping/metadata need.
- **Test Scenarios**: Successful installation; interrupted mixed state;
  failed verification and recovery; metadata unchanged versus update required.
- **Tests**: Reopen installed files and compare against staged candidates.
- **Acceptance criteria**: Exactly intended files installed, all readable and
  conforming, backups retained, metadata consistent, no silent partial success.

### 9. Verify Release And Consumer Behavior

- **Requirements**: R3, R9, R10
- **Files**: Producer and narrowly necessary consumer tests/docs; repair report.
- **Details**: Rerun the complete 20260401_TEST footer audit. Test mixed healthy
  and repaired survey requests and integer filters, including actual STP CON.
  Run focused and full package suites against controlled dependency versions;
  distinguish baseline failures from regressions. Record limitations and final
  repair evidence. Do not claim unrelated data-quality certification.
- **Test Scenarios**: Multi-survey categorical request succeeds; single repaired
  survey integer filters work; legacy negative fixtures still diagnose errors.
- **Tests**: Commands below plus real configured audit/request replay.
- **Acceptance criteria**: Zero release footer issues, successful representative
  requests, no unexplained regressions, and concise reproducible repair report.

## Testing Strategy

Use testthat fixtures with shared production paths disabled during development.
Load checked-out sources, not accidentally installed older producer code.

```r
devtools::test(
  pkg = "E:/PovcalNet/01.personal/wb621604/R_packages/pipdata",
  filter = "^(arrow-prep|arrow-generation|manifest-generation|arrow-migration|arrow-validation)$",
  reporter = "summary", stop_on_failure = TRUE
)
devtools::test(
  pkg = "E:/PovcalNet/01.personal/wb621604/R_packages/piptm",
  filter = "^(schema|api-table-mixed-schema)$",
  reporter = "summary", stop_on_failure = TRUE
)
```

Adapt filter suffixes to actual new test filenames. Run full devtools::test()
for each affected package and package checks where feasible. Establish baseline
before correcting fixtures that assume integer hsize or old dictionary schemas.
The audit currently exists in sibling piptm-schema-audit/R/audit_schema.R;
load it explicitly against the intended contract if not integrated. Do not
assume package version strings distinguish checkouts. Consumer negative tests
must remain negative; add corrected-file success coverage separately.

## Documentation Checklist

- Document incompatible-existing-file behavior and fail-closed publication.
- Document layered checks and their footer-only limitations.
- Document migration invocation, dry-run/staging, backups, recovery, and report.
- Clarify executable schema authority and retire misleading legacy-schema
  references where necessary, without unrelated documentation expansion.
- Document metadata preservation, tested replacement guarantees, and any brief
  maintenance window. Do not claim an atomic 30-file transaction.

## Risks & Mitigations

| Risk | Mitigation |
|------|------------|
| Wrong label-to-code mapping | Verify code meanings, reject ambiguity, test reordered levels |
| Unintended data changes | Existing files as inputs; simple direct content checks |
| Metadata loss or wrong PPP sort | Actual writer/reader roundtrip tests and installed-file checks |
| Failed shared-path replacement | Staging, verified backups, tested recovery, checked operations |
| Concurrent consumers/writers | Quiet window where necessary and source-change detection |
| Divergent cached/current schemas | One effective contract per operation and focused tests |
| Old fixtures obscure regressions | Baseline first; correct positives, retain legacy negatives |
| Excess complexity | No historical reconstruction, storage redesign, or generalized transaction system |

## Out of Scope

Upstream refresh; historical auxiliary reconstruction; release isolation; new
partition/version architecture; comprehensive provenance/checksum platform;
full-release value certification; unrelated ingestion fixes; automatic repair
of incompatible files during routine generation; roadmap changes.

## Completion Contract

### Outcome

The 30 shared files are schema-correct with recoverable originals, and producer
boundaries prevent incompatible reuse/publication. Evidence is practical and
bounded rather than an exhaustive historical reconciliation.

### Verification Surface

| ID | Evidence Required | Command/Artifact | Required | Phase |
|----|-------------------|------------------|----------|-------|
| V1 | Exact IDs, paths, versions, mappings, metadata | Repair preflight report | yes | 2 |
| V2 | Shared schema/value and reuse checks | Focused test results | yes | 1 |
| V3 | Failed writes preserve originals | Failure-injection tests | yes | 1 |
| V4 | Invalid manifest leaves prior JSON intact | Manifest/pointer tests | yes | 1 |
| V5 | Practical conversion/content checks pass | Staged candidate report | yes | 2 |
| V6 | Backup/install/recovery verified | Tests and installation report | yes | 3 |
| V7 | Zero issues across 1,460 release entries, or explained membership change | Release footer audit | yes | final |
| V8 | Repaired mixed requests and filters succeed | Consumer replay/tests | yes | final |
| V9 | No unexplained regressions | Baseline and final suite results | yes | final |

### Constraints

| ID | Constraint | Check |
|----|------------|-------|
| C1 | No unnecessary upstream recalculation | Existing Parquet inputs |
| C2 | No inferred factor-position codes | Mapping tests and review |
| C3 | Simple value checks, no historical reconciliation | Bounded migration report |
| C4 | No backup/staging Parquets discoverable by consumers | Path preflight |
| C5 | No unsupported atomicity claims | Tested operational procedure |
| C6 | Invalid inputs never silently reused or published | Negative tests |

### Boundaries

- Allowed: focused pipdata changes, necessary piptm coordination, exact shared
  repair, backups/staging, tests and operational evidence under implementation
  permissions. Confirm concrete write locations before creating external data.
- Out of scope: architecture/provenance overhaul, upstream refresh, unrelated
  pipeline work, and broader data certification.

### Iteration Policy

1. Establish baseline; implement/test safeguards before shared writes.
2. Inventory, stage, and validate all candidates with simple direct checks.
3. Verify backup/recovery readiness and replacement window.
4. Replace exact targets, verify installed files, reconcile metadata as needed.
5. Run release audit, consumer checks, and test comparisons.
6. Explain unexpected differences and use the smallest justified correction;
   seek approval for substantive scope or semantic changes, not serialization
   trivia. Do not expand into historical data reconstruction.

### Blocked-Stop Conditions

- Unknown/ambiguous mapping or unexpected target set.
- Unexplained substantive content difference or lost required metadata.
- Unverified backup, failed restore, unsafe replacement behavior, or concurrent
  source modification.
- New unexplained regressions or failed final release/consumer verification.

Deviation policy: ask. Plan approval does not execute data replacement.
