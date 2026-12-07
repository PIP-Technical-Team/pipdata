---
date: 2026-12-07
title: "Repair legacy Arrow survey schemas and prevent incompatible publication"
status: decided
scope: "Deep"
artifact-schema-version: 1
chosen-approach: "Controlled migration plus mandatory layered producer safeguards"
tags: [arrow, parquet, schema, repair, validation, manifest, piptm]
---

# Repair Legacy Arrow Survey Schemas And Prevent Incompatible Publication

## Context

Table Maker cannot safely combine legacy dictionary-string categorical columns
with the current integer-coded survey columns. A read-only live footer scan of
all 1,460 manifest entries in `20260401_TEST` on 2026-12-07 independently
confirmed 30 affected surveys, 201 column-type mismatches, and zero unreadable
files. The scan took 66.78 seconds. Older releases were not audited.

Mismatch counts are gender 27, area 29, educat4 29, educat5 28, educat7 28,
age 30, and hsize 30. Categories are dictionary<string> instead of int32;
age/hsize are int32 instead of float64. Missing optional dimensions explain
why not every categorical column appears in all 30 files.

The affected IDs, all with `_CON_ALL` appended, are:

BEN_2003_QUIBB, BFA_2003_ECVM, CIV_2002_ENV, CMR_2001_ECAM-II,
COG_2005_ECOM, EGY_2004_HIECS, ETH_2004_HICES, GIN_2002_EIBEP,
GMB_2003_HIS, IRN_2005_HEIS, LSO_2002_HBS, MDG_2001_EPM,
MOZ_2002_IAF, MRT_2004_EPCV, MUS_2006_HBS, MWI_2004_IHS-II,
NAM_2003_NHIES, NGA_2003_LSS, RWA_2000_EICV-I, SEN_2001_ESAM-II,
SLE_2003_SLIHS, STP_2000_IOF, SWZ_2000_HIES, TCD_2003_ECOSIT-II,
TGO_2006_QUIBB, TZA_2000_HBS, UGA_2002_UNHS, UZB_2003_HBS,
ZAF_2005_IES, ZMB_2006_LCMS-V.

Correction to earlier incident notes: ZAF_2005_IES_CON_ALL is at v02_v01,
not a v01 master version. Full partition versions must come from the audited
manifest rather than assumptions about the cohort.

The leading explanation is legacy-schema files surviving a schema transition.
The older piptm JSON schema explicitly describes dictionary-string categories.
The current writer skips existing filenames without schema checks, and
manifest generation does not certify physical column types. This mechanism
is supported by source inspection; the exact historical producing run is
not established.

This is a new incident topic, not a continuation of the earlier PPP brainstorm.
The target repository is pipdata, on branch
`fix/arrow-schema-repair-prevention`. The interactive session originated in
the sibling piptm directory; implementation must explicitly target pipdata.

## Requirements

- Repair the confirmed 30 files at their existing shared Arrow paths.
- Stage and validate corrected files and retain recoverable originals before
  replacement. No direct unvalidated overwrite of the shared originals.
- Use existing Parquet observations as repair inputs, not refreshed upstream
  survey or auxiliary inputs.
- Convert categorical labels to verified canonical integer codes using the
  recode mappings, checking agreement with registry semantics. Never use
  internal factor positions or alphabetic ordering as category codes.
- Abort on unknown or ambiguous labels. Preserve missingness.
- Widen age/hsize from int32 to float64 exactly; do not impute, round, or
  invent fractional information.
- Preserve row count, row order, observations, welfare columns and values,
  weights, identifiers, full partition versions, unaffected columns, and
  required metadata including PPP sorting information.
- Apply safeguards to every generation and manifest-publication caller.
- Existing incompatible files must fail and be reported, not silently skipped
  or automatically regenerated.
- Validate physical types, required fields, partition identity, declared
  dimensions/welfare columns, and category-code domains at appropriate layers.
- Validate values during preparation, staged-file validation, and this repair.
  Use footer checks for routine existing-file reuse and manifest publication.
  Perform an explicit baseline value audit; its exact coverage and runtime
  must be specified during planning rather than claimed as already completed.
- Block publication of manifests referencing incompatible files. Validation
  failure must leave the previous manifest/current pointer intact.
- Keep piptm's executable schema as the physical-type authority and avoid
  divergent validation definitions across producer stages.

## Approaches Considered

### Approach 1: Controlled Migration Plus Producer Safeguards

Rewrite existing observations into schema-conforming staged Parquet files,
verify semantic/numerical equivalence, and replace their original paths after
backup. Add shared validation at preparation, writing/reuse, and manifest
publication boundaries.

Pros: directly repairs the demonstrated defect without welfare recalculation;
mandatory safeguards address the skip-and-publish loophole for all callers.
Cons: requires verified category mappings, careful metadata preservation, and
a recoverable replacement procedure. Effort: medium, subject to planning.

### Approach 2: Regenerate From Pinned Upstream Inputs

Reload exact original survey and auxiliary versions and regenerate through the
producer, with the same prevention safeguards.

Pros: exercises the full generation pipeline. Cons: original inputs may not
be reproducible, and upstream defaults could introduce unrelated value
changes. Effort: medium to large. Not chosen for this value-preserving repair.

### Approach 3: Repair Plus External Audit Procedure

Migrate existing files but depend primarily on a separately run audit before
publication, with fewer mandatory producer changes.

Pros: smaller initial change. Cons: callers can omit the audit; does not meet
the requirement to protect every run. Effort: small to medium. Not chosen.

## Decision

Choose Approach 1. The user explicitly agreed to replacing the existing
shared files after staging, validation, and backup, and subsequently agreed
to migrating existing contents rather than refreshing upstream inputs.

Releases are not an isolation requirement: all consumers referencing repaired
paths should receive the correction. Identify referencing manifests as an
impact and consistency check, not as a reason to create separate releases.

Layered checks deliberately trade exhaustive routine data reads for lower
shared-drive I/O. Footer checks do not detect later value-only corruption in
otherwise schema-conforming files. Schema correctness alone also does not
prove semantic correctness, so mapping verification is mandatory.

The defect is pre-validated by the live scan and reported consumer failures.
A new storage layout, schema-version partition design, comprehensive checksum
catalog, and broad provenance architecture are out of scope. Do not turn the
bounded repair into a general pipeline redesign. The approach aligns with
the pipdata charter's R-package standards constraint.

## Next Steps

1. Produce an implementation plan targeting pipdata/R/arrow_prep.R,
   pipdata/R/arrow_generation.R, and pipdata/R/manifest_generation.R, with
   narrowly necessary piptm contract/test coordination.
2. Specify one shared validation contract, layered checks, failure reporting,
   staging, replacement/recovery behavior, and fail-closed metadata publication.
3. Reconfirm the exact repair set and paths; inspect labels and metadata;
   verify canonical mappings and identify all referencing manifests.
4. Implement and test the migration with semantic/numerical equivalence checks
   and recoverable backups. Do not infer codes from factor indices.
5. Execute staged repair and validate every candidate before controlled
   replacement. Reconcile full manifest metadata rather than publishing a
   manifest containing only repaired surveys.
6. Add regression tests for incompatible existing-file reuse, unknown labels,
   failed writes/replacements, and blocked manifest publication, alongside
   schema and value-consistency cases.
7. Rerun the full 20260401_TEST footer audit and representative mixed-survey
   requests and integer filters, including STP_2000_IOF_CON_ALL.

This artifact records a brainstorm decision, not completed implementation,
data replacement, a passed baseline value audit, or publication approval for
unreviewed changes. No survey files were changed during brainstorming.

## Evidence

- pipdata/R/arrow_prep.R: factor mapping, preparation, and validation.
- pipdata/R/arrow_generation.R: generation orchestration, existence-only skip,
  explicit Arrow schema, and direct-write failure cleanup.
- pipdata/R/manifest_generation.R: discovery and publication behavior.
- piptm/R/schema.R: current executable Arrow type contract.
- piptm/inst/schema/arrow-schema.json: older categorical representation.
- piptm-schema-audit/R/audit_schema.R: read-only footer audit used in session.
- piptm/.cg-docs/solutions/bugs/2026-12-01-legacy-schema-survey-breaks-multi-survey-table.md:
  original incident and consumer diagnostics.
