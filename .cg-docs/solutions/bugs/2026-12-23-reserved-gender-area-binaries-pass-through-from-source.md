---
date: 2026-12-23
title: "prepare_for_arrow() passes source female/male/urban/rural through when gender/area is absent"
category: "bugs"
type: "bug"
language: "R"
tags: [arrow-prep, prepare_for_arrow, derive_gender_area_binaries, female, male, urban, rural, haven_labelled, reserved-columns, schema]
root-cause: "Derived binaries were only overwritten when gender/area existed, so same-named source columns leaked through otherwise"
severity: "P1"
test-written: "yes"
fix-confirmed: "yes"
red-phase-confirmed: "yes"
expected-behavior-source: "user-requirement"
test-gap: "edge-case-gap"
---

# prepare_for_arrow() passes source female/male/urban/rural through when gender/area is absent

## Symptom
`EGY_2004_HIECS_CON_ALL` failed validation with
`Type mismatch — female: expected int32 but found R type 'haven_labelled'`.
The deflated data had a source `female` column (haven_labelled, 0/1) and an
`area` column (factor urban/rural), but no `gender` and no `male` column.

## Expected Behavior Source
User requirement (decided rule). `female`, `male`, `urban` and `rural` are
RESERVED derived columns. They always come from `gender`/`area`
(`female = gender==0`, `male = gender==1`, `rural = area==0`, `urban = area==1`,
with NA carried through). They never come from same-named source columns,
because those may mean something else. If `gender` or `area` is absent, its
derived columns are omitted. Coercing `haven_labelled` values is not an
acceptable fix. For the EGY pattern, the output has no female/male columns,
`urban = c(1,0,1)` and `rural = c(0,1,0)`, and it passes validation.

## Root Cause
`.derive_gender_area_binaries()` (`R/arrow_prep.R`) only wrote `female`/`male`
when `gender` existed, and `urban`/`rural` when `area` existed. These four
names are valid schema columns, so step 2 (drop columns not in the schema) kept
them. When the canonical variable was missing, the source column passed
through to validation unchanged, with whatever type and meaning it had in the
source.

## Reproduction Test
`tests/testthat/test-arrow-prep.R`:
- `source female/male/urban/rural are replaced by values derived from gender/area`
- `missing gender => no female/male even when source columns exist`
- `missing area => no urban/rural even when source columns exist`
- `EGY pattern (haven_labelled female, factor area, no gender) passes validation`
- `prepare_for_arrow does not modify the caller's source binary columns`

## Test Gap
edge-case-gap. The existing tests covered data where `gender`/`area` were
present, or where no binary columns existed. None covered a same-named source
binary column with its canonical variable absent, which is the only case where
the overwrite does not happen.

## Fix
`R/arrow_prep.R`, `prepare_for_arrow()`. A new step 0 runs right after copying
the input:

```r
reserved <- intersect(c("female", "male", "urban", "rural"), names(dt))
if (length(reserved) > 0L) dt[, (reserved) := NULL]
```

Step 4c (`.derive_gender_area_binaries()`) then derives them only from
`gender`/`area`. The caller's object is never changed. The roxygen step list
was updated to match.

## Lessons Learned
- A derived column must be derived **unconditionally or removed**. "Overwrite if
  the source variable exists" leaves a pass-through path for the case where it
  does not.
- When a derived column's name is also a valid schema column, the schema
  whitelist will not protect against collisions with source columns.
  Reserved names need an explicit drop step.
- To close this class of edge-case gap, test each derivation with the source
  variable present *and* absent, with conflicting same-named input columns.
- Open risk, not fixed: `age_group`, `age_group2`, `hsize_group`, `wquintile`,
  `youth`, `prime_work_age`, `elderly`, and the labour indicators (`employed`,
  `unemployed`, `in_labor_force`, `paid_emp`, `self_emp`, `employer`,
  `inf_emp`, `emp_*`) are not derived in `prepare_for_arrow()`. They pass
  through from the source, so they carry the same meaning-collision risk.
  Whether they should be reserved and derived needs a separate decision.

## Related
- `2026-12-23-generate-arrow-dataset-module-welfare-filter-lost.md`: found
  during the same regeneration run.
